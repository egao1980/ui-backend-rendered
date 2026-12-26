(in-package #:ui-backend-rendered)

;;; What stands in the window, back to front, as entries. A new list is compared with the
;;; last one: what differs is the damage. Pictures are made when they are asked for, and
;;; kept on the native as long as its entry says the same.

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
        (:tabs (list :tab (active-tab props)))
        (:table (if (view native :column)
                    (list :header (view native :column))
                    (at :row (current-row backend native))))
        ((:listbox :tree) (at :row (current-row backend native)))
        (:alert (list :button (alert-button props (view native :button))))
        (:file-chooser (list (or (view native :button) :text) nil))
        (t t)))))

(defun value-index (props)
  "The index of the option that is the value, or NIL."
  (let ((at (and (getf props :value)
                 (position (getf props :value) (getf props :options)
                           :key #'option-key :test #'equal))))
    (and at (given-index props at))))

(defun ends-in (native length)
  "The anchor and the caret of a text field, held to a text of LENGTH."
  (let ((caret (min length (or (view native :caret) 0))))
    (values (min length (or (view native :anchor) caret)) caret)))

(defun text-ends (backend native)
  "The anchor and the caret of a text field, two indices of its text."
  (ends-in native (length (real-text backend native))))

(defun text-states (backend native)
  "The caret and the selection of the focused text field, or what is composed in it."
  (when (and (eq native (stage-focus (backend-stage backend)))
             (member (native-kind native) +text-kinds+))
    (or (composition-states backend native)
        (multiple-value-bind (anchor caret) (text-ends backend native)
          (list* :caret caret :lean (or (view native :lean) :after)
                 (when (/= anchor caret)
                   (list :selection (cons (min anchor caret) (max anchor caret)))))))))

(defun scroll-states (backend native)
  "The offset, and what a scroll bar needs when it is not a widget's own."
  (let ((stage (backend-stage backend)))
    (append (unless (or (equal (offset native) '(0 0))
                        ;; a line shows its start without the focus
                        (and (line-field-p native)
                             (not (eq native (stage-focus stage)))
                             (not (eq native (stage-open-list stage)))))
              (list :scroll (offset native)))
            (when (native-strip native) (list :strip (view native :strip)))
            (when (and (scrolls-children-p native) (native-extent native))
              (list :extent (native-extent native) :viewport (native-viewport native))))))

(defun list-states (backend native)
  "The open list of a select or a menu."
  (when (native-list native)
    (append (list :list (native-list native))
            (when (eq native (stage-open-list (backend-stage backend)))
              (list :open t :option (view native :option))))))

(defun native-states (backend native)
  "The states NATIVE is drawn with."
  (let ((stage (backend-stage backend)))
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
              (scroll-states backend native)
              (text-states backend native)
              (list-states backend native)
              (loop for name in '(:path :typed)
                    when (view native name) append (list name (view native name)))
              (when (and (native-rectangle native) (windowed-p native))
                (list :missing (missing-rows backend native)))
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

(defun ink (backend native layer rectangle states)
  "The rectangle LAYER of NATIVE may paint in."
  (let ((context (backend-context backend)))
    (case layer
      ((:shade :tooltip) rectangle)
      (:float (grow (getf states :list) (shadow-reach (look context :menu))))
      (t (let ((focus (if (getf states :focused)
                          (max (metric context :focus-ring)
                               (+ (metric context :focus-width) (metric context :focus-offset)))
                          0))
               (component (widget-theme (native-kind native) '() '())))
           (grow rectangle (max focus (or (shadow-reach (look context component)) 0))))))))

(defun ring-states (backend rectangle clip states)
  "STATES, and :RING-INSIDE when CLIP leaves no room for a focus ring round RECTANGLE."
  (if (and clip (getf states :focused)
           (not (within-p (grow rectangle (ring-reach (backend-context backend))) clip)))
      (list* :ring-inside t states)
      states))

(defun entries-of (backend native clip entries)
  "ENTRIES, front first, with those of NATIVE and what is in its flow in front of them."
  (let ((rectangle (native-rectangle native)))
    (if (null rectangle)
        entries
        (let ((states (ring-states backend rectangle clip (native-states backend native)))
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
                (setf entries (entries-of backend child
                                          (if (scrolled-by-p child native) inside clip)
                                          entries))))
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
            (let ((rectangle (or (native-rectangle menu) (native-list menu))))
              (add-float menu :float rectangle)
              (dolist (item (flow-children menu))
                (setf entries (entries-of backend item (native-viewport menu) entries)))
              ;; the scroll bar, over the items
              (when (scrolls-p menu) (add-float menu :over (native-list menu))))))
        (let ((native (stage-tooltip stage)))
          (when (and native (standing-rectangle backend native))
            (add-float native :tooltip (tooltip-rectangle backend native whole))))))
    (nreverse entries)))

(defun modal-ancestor (native)
  "The modal surface NATIVE is in, or NIL."
  (loop for each = native then (native-parent each)
        while each
        when (modal-p each) return each))

(defun tooltip-rectangle (backend native window)
  (let ((context (backend-context backend)))
    (multiple-value-bind (width height) (tooltip-size context (shown-prop native :tooltip))
      (multiple-value-bind (x y)
          (place-under (standing-rectangle backend native) (list width height) window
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
      (:tooltip (draw-tooltip context (shown-prop native :tooltip) rectangle))
      (t (draw-widget kind props (list* :layer (entry-layer entry) (entry-states entry))
                      rectangle context)))))

(defun captured (entry)
  "What a capture draws for ENTRY, a secret field: nothing of the text, the caret, the selection,
the pointer or the place in an open list. NIL for anything else."
  (let* ((native (entry-native entry)) (kind (native-kind native)))
    (when (and (secret-p (list :a11y (prop native :a11y)))
               (or (member kind +text-kinds+) (eq kind :select-input)))
      (make-entry native (entry-layer entry) (entry-rectangle entry) (entry-clip entry)
                  (list* :capture t
                         (loop for (name state) on (entry-states entry) by #'cddr
                               unless (member name '(:caret :lean :selection :composed :composition
                                                     :typed :path :scroll :option :hover :pressed))
                                 append (list name state)))
                  (entry-tick entry) (entry-context entry) (entry-ink entry)))))

(defun window-picture (backend &optional capture)
  "The draw list of the window shown. With CAPTURE that of a picture for a reader, whose own
entries are not kept: the screen's stay."
  (loop for entry in (stage-entries (backend-stage backend))
        for other = (and capture (captured entry))
        for operations = (if other (draw-entry backend other) (picture backend entry))
        append (if (or (null operations) (null (entry-clip entry))
                       (within-p (entry-ink entry) (entry-clip entry)))
                   operations
                   (clipped (entry-clip entry) 0 operations))))
