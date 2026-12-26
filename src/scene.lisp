(in-package #:ui-backend-rendered)

;;; What stands in the window, back to front, as entries. A new list is compared with the
;;; last one: what differs is the damage. Pictures are made when they are asked for, and
;;; kept on the native as long as its entry says the same.

(defstruct (entry (:constructor make-entry (native layer rectangle clip states tick context
                                            ink))
                  (:copier nil))
  "LAYER of NATIVE's picture. INK is what it may paint, for the damage. Two entries that say
the same have the same picture."
  (native nil :read-only t)
  (layer :under :read-only t)           ; :under :over :float, :shade or :tooltip
  (rectangle nil :read-only t)
  (clip nil :read-only t)
  (states '() :read-only t)
  (tick 0 :read-only t)
  (context nil :read-only t)
  (ink nil :read-only t))

(defun same-picture-p (one other)
  (and (eq (entry-native one) (entry-native other))
       (eql (entry-tick one) (entry-tick other))
       (eq (entry-context one) (entry-context other))
       (equal (entry-rectangle one) (entry-rectangle other))
       (equal (entry-states one) (entry-states other))))

;;; ---- the states of a native ----

(defun state-of-part (part index)
  "How PART INDEX stands in a widget's states: T for the whole node."
  (if (or index (not (member part '(:self :box :label :title))))
      (list part index)
      t))

(defun cursor-part (backend native)
  "The part of NATIVE that has the focus: a row, an option, a tab, or T for all of it."
  (let ((props (widget-props (backend-run backend) native)))
    (flet ((at (part index) (if index (list part index) t)))
      (case (native-kind native)
        (:radio-group (at :option (or (value-index props) 0)))
        (:tabs (at :tab (or (position (getf props :active) (getf props :tabs)
                                      :key #'car :test #'equal)
                            0)))
        (:table (if (view native :column)
                    (list :header (view native :column))
                    (at :row (view native :row))))
        ((:listbox :tree) (at :row (view native :row)))
        (:alert (at :button (or (view native :button) 0)))
        (:file-chooser (if (view native :button) (list (view native :button) nil) t))
        (t t)))))

(defun value-index (props)
  "The position of the option that is the value, or NIL."
  (and (getf props :value)
       (position (getf props :value) (getf props :options) :key #'option-key :test #'equal)))

(defun text-ends (backend native)
  "The anchor and the caret of a text field, two indices of its text."
  (let* ((length (length (field-text (native-kind native)
                                     (widget-props (backend-run backend) native)
                                     (native-view native))))
         (caret (min length (or (view native :caret) 0))))
    (values (min length (or (view native :anchor) caret)) caret)))

(defun text-states (backend native)
  "The caret and the selection of the focused text field."
  (when (and (eq native (stage-focus (backend-stage backend)))
             (member (native-kind native) +text-kinds+))
    (multiple-value-bind (anchor caret) (text-ends backend native)
      (list* :caret caret
             (when (/= anchor caret)
               (list :selection (cons (min anchor caret) (max anchor caret))))))))

(defun scroll-states (native)
  "The offset, and for a viewport of the layout what a scroll bar needs."
  (append (unless (equal (offset native) '(0 0)) (list :scroll (offset native)))
          (when (and (native-viewport-path native) (native-extent native))
            (list :extent (native-extent native) :viewport (native-viewport native)))))

(defun list-states (backend native window)
  "The open list of a select or a menu."
  (cond ((eq native (stage-open-list (backend-stage backend)))
         (list :open (list-side backend native window) :option (view native :option)))
        ((native-list native)
         (list :list (native-list native)))))

(defun list-side (backend native window)
  "T, or :ABOVE when the options of NATIVE have room only above it."
  (let* ((kind (native-kind native)) (context (backend-context backend))
         (props (widget-props (backend-run backend) native))
         (control (nth-value 1 (field-bands kind props (native-given native)
                                            (native-rectangle native) context)))
         (high (fourth (option-list-rectangle kind props '() control context)))
         (bottom (+ (second control) (fourth control))))
    (if (and (> (+ bottom high) (+ (second window) (fourth window)))
             (>= (- (second control) high) (second window)))
        :above
        t)))

(defun native-states (backend native)
  "The states NATIVE is drawn with."
  (let* ((stage (backend-stage backend)) (window (native-rectangle (stage-window stage))))
    (flet ((state (name hit)
             (when (and hit (eq (hit-native hit) native))
               (list name (state-of-part (hit-part hit) (hit-index hit))))))
      (append (native-given native)
              (state :hover (stage-hover stage))
              (state :pressed (stage-pressed stage))
              (when (and (eq native (stage-focus stage))
                         (or (stage-focus-shown-p stage)
                             (member (native-kind native) +text-kinds+)))
                (list :focused (cursor-part backend native)))
              (unless (native-enabled-p native) (list :disabled t))
              (scroll-states native)
              (text-states backend native)
              (list-states backend native window)
              (when (view native :path) (list :path (view native :path)))
              (when (eq (native-kind native) :item-list)
                (list :children (loop for child in (flow-children native)
                                      when (native-rectangle child)
                                        collect (native-rectangle child))))))))

;;; ---- entries ----

(defun shadow-reach (look)
  "How far the shadows of LOOK are seen round its frame."
  (loop for shadow in (getf look :shadow)
        maximize (+ (canvas:theme-shadow-blur shadow)
                    (max (abs (canvas:theme-shadow-x shadow))
                         (abs (canvas:theme-shadow-y shadow))))))

(defun float-rectangle (backend native states rectangle)
  "The rectangle of what NATIVE shows over the window."
  (or (getf states :list)
      (let ((kind (native-kind native)) (context (backend-context backend))
            (props (widget-props (backend-run backend) native)))
        (option-list-rectangle kind props states
                               (nth-value 1 (field-bands kind props states rectangle context))
                               context))))

(defun ink (backend native layer rectangle states)
  "The rectangle LAYER of NATIVE may paint in."
  (let ((context (backend-context backend)))
    (case layer
      ((:shade :tooltip) rectangle)
      (:float (grow (float-rectangle backend native states rectangle)
                    (shadow-reach (look context :menu))))
      (t (let ((focus (if (getf states :focused)
                          (max (metric context :focus-ring)
                               (+ (metric context :focus-width) (metric context :focus-offset)))
                          0))
               (component (widget-theme (native-kind native) '() '())))
           (grow rectangle (max focus (or (shadow-reach (look context component)) 0))))))))

(defun entries-of (backend native clip entries)
  "ENTRIES, front first, with those of NATIVE and what is in its flow in front of them."
  (let ((rectangle (native-rectangle native)))
    (if (null rectangle)
        entries
        (let ((states (native-states backend native))
              (inside (if (and clip (native-viewport-path native) (native-viewport native))
                          (or (meet clip (native-viewport native)) (list 0 0 0 0))
                          clip)))
          (flet ((add (layer)
                   (let ((ink (ink backend native layer rectangle states)))
                     (when (or (null clip) (meet ink clip))
                       (push (make-entry native layer rectangle clip states
                                         (native-tick native) (backend-context backend) ink)
                             entries)))))
            (add :under)
            ;; the items of a menu show when it is open, and then over the window
            (unless (eq (native-kind native) :menu)
              (dolist (child (flow-children native))
                (setf entries (entries-of backend child inside entries))))
            (when (or (native-viewport-path native) (eq (native-kind native) :split))
              (add :over))
            entries)))))

(defun modal-p (native)
  "True for what covers the window with a shade."
  (case (native-kind native)
    ((:alert :file-chooser) t)
    (:dialog (prop native :modal t))))

(defun surface-order (native)
  "Where a float stands: in front of those with a smaller number."
  (cond ((not (modal-p native)) 0)
        (t (position (native-kind native) '(nil :dialog :file-chooser :alert)))))

(defun make-entries (backend)
  "Everything that shows, back to front: the window, floats, an open list, modal surfaces,
the open menu, the tooltip."
  (let* ((stage (backend-stage backend))
         (window (stage-window stage))
         (whole (and window (native-rectangle window)))
         (entries '()))
    (labels ((add-float (native layer rectangle)
               (let ((states (native-states backend native)))
                 (push (make-entry native layer rectangle whole states (native-tick native)
                                   (backend-context backend)
                                   (ink backend native layer rectangle states))
                       entries)))
             (add (native) (setf entries (entries-of backend native whole entries)))
             (add-list (surface)
               (let ((native (stage-open-list stage)))
                 (when (and native (native-rectangle native)
                            (eq (modal-ancestor native) surface))
                   (add-float native :float (native-rectangle native))))))
      (when whole
        (add window)
        (let ((floats (stable-sort (shown-floats window) #'< :key #'surface-order)))
          (dolist (float (remove-if #'modal-p floats)) (add float))
          (add-list nil)
          (dolist (float (remove-if-not #'modal-p floats))
            (add-float float :shade whole)
            (add float)
            (add-list float)))
        (dolist (menu (open-menus stage))
          (when (native-list menu)
            (add-float menu :float (or (native-rectangle menu) (native-list menu)))
            (dolist (item (flow-children menu)) (add item))))
        (let ((native (stage-tooltip stage)))
          (when (and native (native-rectangle native))
            (add-float native :tooltip (tooltip-rectangle backend native whole))))))
    (nreverse entries)))

(defun modal-ancestor (native)
  "The modal surface NATIVE is in, or NIL."
  (loop for each = native then (native-parent each)
        while each
        when (modal-p each) return each))

(defun tooltip-rectangle (backend native window)
  (let ((context (backend-context backend)))
    (multiple-value-bind (width height) (tooltip-size context (prop native :tooltip))
      (multiple-value-bind (x y)
          (place-under (native-rectangle native) (list width height) window
                       (metric context :gap-xs) context)
        (list x y width height)))))

;;; ---- damage ----

(defun changed-ink (old new)
  "What the entries of the one list paint that is not in the other, clipped."
  (let ((table (make-hash-table :test 'equal)) (damage '()))
    (flet ((key (entry) (list (native-handle (entry-native entry)) (entry-layer entry)))
           (note (entry)
             (let ((ink (if (entry-clip entry)
                            (meet (entry-ink entry) (entry-clip entry))
                            (entry-ink entry))))
               (when ink (push ink damage)))))
      (dolist (entry old) (setf (gethash (key entry) table) entry))
      (dolist (entry new)
        (let ((before (gethash (key entry) table)))
          (remhash (key entry) table)
          (unless (and before (same-picture-p before entry)
                       (equal (entry-clip before) (entry-clip entry)))
            (note entry)
            (when before (note before)))))
      (loop for entry being the hash-values of table do (note entry)))
    (nreverse damage)))

(defun kept-order-p (old new)
  "True when the natives in both lists stand in the same order in both."
  (let ((places (make-hash-table :test 'equal)) (last -1))
    (flet ((key (entry) (list (native-handle (entry-native entry)) (entry-layer entry))))
      (loop for entry in old for place from 0 do (setf (gethash (key entry) places) place))
      (loop for entry in new
            for place = (gethash (key entry) places)
            always (or (null place) (> place last))
            when place do (setf last place)))))

(defun merged (rectangles)
  "RECTANGLES without those that lie in another."
  (let ((kept '()))
    (dolist (rectangle rectangles (nreverse kept))
      (unless (some (lambda (other) (within-p rectangle other)) kept)
        (setf kept (cons rectangle
                         (remove-if (lambda (other) (within-p other rectangle)) kept)))))))

(defun repaint (backend)
  "Make the entries anew, note the damage and tell the host."
  (let* ((stage (backend-stage backend))
         (old (stage-entries stage))
         (new (make-entries backend))
         (whole (and (stage-window stage) (native-rectangle (stage-window stage))))
         (damage (merged (if (and whole (not (kept-order-p old new)))
                             (list whole)
                             (changed-ink old new)))))
    (setf (stage-entries stage) new
          (stage-damage stage) (merged (append (stage-damage stage) damage)))
    (dolist (rectangle damage)
      (apply #'host-request-redraw (rendered-backend-host backend) rectangle))))

;;; ---- pictures ----

(defun picture (backend entry)
  "The operations of ENTRY. A native's own layers are made once for all entries that say the
same; a shade and a tooltip are a shape or two."
  (if (member (entry-layer entry) '(:shade :tooltip))
      (draw-entry backend entry)
      (let* ((native (entry-native entry)) (kept (native-picture native)))
        (unless (and kept (same-picture-p (first kept) entry))
          (count-one backend :pictures)
          (setf kept (list entry)
                (native-picture native) kept))
        (let ((layer (assoc (entry-layer entry) (rest kept))))
          (unless layer
            (setf layer (cons (entry-layer entry) (draw-entry backend entry)))
            (push layer (rest kept)))
          (rest layer)))))

(defun draw-entry (backend entry)
  (let* ((native (entry-native entry)) (kind (native-kind native))
         (props (widget-props (backend-run backend) native))
         (context (entry-context entry)) (rectangle (entry-rectangle entry)))
    (case (entry-layer entry)
      (:shade (filled rectangle (getf (part-look context kind props '() :self) :shade)))
      (:tooltip (draw-tooltip context (prop native :tooltip) rectangle))
      (t (draw-widget kind props (list* :layer (entry-layer entry) (entry-states entry))
                      rectangle context)))))

(defun window-picture (backend)
  "The draw list of the window shown."
  (loop for entry in (stage-entries (backend-stage backend))
        for operations = (picture backend entry)
        append (if (or (null operations) (null (entry-clip entry))
                       (within-p (entry-ink entry) (entry-clip entry)))
                   operations
                   (clipped (entry-clip entry) 0 operations))))
