(in-package #:ui-backend-rendered)

;;; What a user sets: text fields, fields with arrows, sliders, check boxes, radio groups.

;;; ---- fields of text ----

(defun control-item (kind props states context control)
  (make-item :control nil control
             :frame t :look (part-look context kind props states :control)))

(define-widget (:text-input) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (labelled kind props states context label hint
                      (control-item kind props states context control)
                      (line-text-item kind props states control context)
                      nil))))

(define-widget (:textarea) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:viewport (rectangle)
             (let* ((control (nth-value 1 (field-bands kind props states rectangle context)))
                    (room (text-room kind props states control context)))
               (values room (third room) (area-extent kind props states room context))))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (labelled kind props states context label hint
                      (control-item kind props states context control)
                      (area-items kind props states control context)))))

;;; ---- fields with arrows ----

(defun arrow-content (context look rectangle direction)
  "A triangle as the theme has it: its place from the right edge, in the middle."
  (destructuring-bind (x y width height) rectangle
    (let* ((side (look-metric context look :arrow-size))
           (left (- (+ x width) (look-metric context look :arrow-inset) side side)))
      `(:triangle ,(list left (+ y (snap context (/ (- height side) 2))) (+ side side) side)
                  ,direction ,(getf look :arrow)))))

(defun arrow-item (kind props states context part rectangle direction)
  (let ((look (part-look context kind props states part)))
    (make-item part nil rectangle :look look
                                  :content (list (arrow-content context look rectangle
                                                                direction)))))

(defun arrow-column (kind context control)
  "The rectangle of the arrows at the right end of a control."
  (destructuring-bind (x y width height) control
    (let ((room (min width (arrow-room kind context))))
      (list (- (+ x width) room) y room height))))

(define-widget (:number-input :date-input) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (let* ((arrows (arrow-column kind context control))
                   (half (snap context (/ (fourth arrows) 2))))
              (labelled kind props states context label hint
                        (control-item kind props states context control)
                        (line-text-item kind props states control context)
                        (arrow-item kind props states context :up (top-band arrows half) :up)
                        (arrow-item kind props states context :down (without-top arrows half) :down)
                        nil)))))

;;; ---- a list of options under its field ----

(defun option-viewport (context look list count)
  "What scrolls inside the frame LIST of COUNT options: the rectangle, the height of all of
them, and how far each is below the one before, three values."
  (let ((row (metric context :control)) (gap (look-metric context look :gap)))
    (values (inset list (frame-insets context look))
            (+ (* count row) (* (max 0 (1- count)) gap))
            (+ row gap))))

(defun option-list-rectangle (kind props states control context)
  "The frame of the open list: :LIST of STATES, which a run knows to fit its window, else
with all options under the control, or above it when :OPEN is :ABOVE."
  (or (getf states :list)
      (let* ((look (part-look context kind props states :list))
             (height (+ (nth-value 1 (option-viewport context look '(0 0 0 0)
                                                      (all-rows kind props)))
                        (inset-height (frame-insets context look)))))
        (destructuring-bind (x y width own) control
          (list x (if (eq (getf states :open) :above) (- y height) (+ y own)) width height)))))

(defun option-item (kind props states context index row clip)
  "The option at INDEX in the open list."
  (let ((look (part-look context kind props states :option index))
        (option (row-datum kind props index)))
    (if option
        (make-item :option index row
                   :look look :frame t :layer :float :clip clip
                   :content `((:text ,(inset row (sides-only (look-padding context look)))
                                     ,(option-text option) ,look)))
        (missing-row-item context :option index row clip :float))))

(defun option-items (kind props states control context)
  "The open list: its frame, the options that show, and a scroll bar when not all do."
  (let* ((look (part-look context kind props states :list))
         (list (option-list-rectangle kind props states control context))
         (count (all-rows kind props))
         ;; the highlighted option looks as if the pointer were on it
         (states (if (getf states :option)
                     (list* :hover (list :option (getf states :option)) states)
                     states)))
    (multiple-value-bind (viewport extent step) (option-viewport context look list count)
      (destructuring-bind (x y width height) viewport
        (let ((offset (row-offset states height extent))
              (clip (when (plusp (offset-limit height extent)) (list viewport 0))))
          (multiple-value-bind (first end) (visible-rows height step count offset)
            (append
             (list (make-item :list nil list :look look :frame t :layer :float))
             (loop for index from first below end
                   collect (option-item kind props states context index
                                        (list x (- (+ y (* index step)) offset) width
                                              (metric context :control))
                                        clip))
             (bar-items context viewport extent offset :layer :float))))))))

(define-widget (:select-input :combobox) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (labelled kind props states context label hint
                      (control-item kind props states context control)
                      (line-text-item kind props states control context)
                      (arrow-item kind props states context :arrow
                                  (arrow-column kind context control) :down)
                      (when (getf states :open)
                        (option-items kind props states control context))))))

;;; ---- a value on a line ----

(defun value-fraction (kind props)
  "Where the value stands between the ends, 0 to 1. A progress without one, or with a secret
one, is a third."
  (let* ((low (or (getf props :min) 0))
         (high (or (getf props :max) (if (eq kind :progress) 1 100)))
         (value (getf props :value)))
    (cond ((and (eq kind :progress) (or (null value) (secret-p props))) (/ (+ 1 2)))
          ((<= high low) 0)
          (t (clamp (/ (- (rational (or value low)) (rational low))
                       (- (rational high) (rational low)))
                    0 1)))))

(defun line-fills (look rectangle filled)
  "The track, and its first FILLED in the accent."
  (list (list :fill rectangle (getf look :track) (getf look :radius))
        (list :fill (list (first rectangle) (second rectangle) filled (fourth rectangle))
              (getf look :accent) (getf look :radius))))

(define-widget (:progress) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (let ((look (part-look context kind props states :control))
                  (filled (snap context (* (third control) (value-fraction kind props)))))
              (labelled kind props states context label hint
                        (make-item :control nil control
                                   :look look :content (line-fills look control filled))
                        nil)))))

(defun thumb-rectangle (kind props states control context)
  "A slider's thumb, inside the ends of the control."
  (destructuring-bind (x y width height) control
    (let ((side (look-metric context (part-look context kind props states :thumb) :size)))
      (list (+ x (snap context (* (max 0 (- width side)) (value-fraction kind props))))
            y side height))))

(define-widget (:slider) (kind props states context)
  (:size (width) (field-size kind props states context))
  (:line () (field-line kind props states context))
  (:items (rectangle)
          (multiple-value-bind (label control hint) (field-bands kind props states rectangle context)
            (destructuring-bind (x y width height) control
              (let* ((look (part-look context kind props states :thumb))
                     (thumb (thumb-rectangle kind props states control context))
                     (line (look-metric context look :height))
                     (track (list x (+ y (snap context (/ (- height line) 2))) width line))
                     (filled (- (+ (first thumb) (/ (third thumb) 2)) x)))
                (labelled kind props states context label hint
                          (make-item :control nil control :content (line-fills look track filled))
                          (make-item :thumb nil thumb
                                     :frame t :look (list* :background (getf look :thumb) look))
                          nil))))))

;;; ---- marks ----

(defun box-item (context look index line)
  "The box of a check or a radio button, at the start of the rectangle LINE, with its mark."
  (destructuring-bind (x y width height) line
    (declare (ignore width))
    (let* ((side (look-metric context look :size))
           (box (list x (+ y (snap context (/ (- height side) 2))) side side)))
      (make-item :box index box
                 :look look :frame t
                 :content (cond ((null (getf look :mark)) nil)
                                ((getf look :mark-size)
                                 (let ((dot (look-metric context look :mark-size)))
                                   `((:fill ,(inset box (even-insets (/ (- side dot) 2)))
                                            ,(getf look :mark) ,(getf look :radius)))))
                                (t `((:check ,box ,look))))))))

(defun mixed-item (context item)
  "ITEM, a checked box, with a bar for its mark."
  (destructuring-bind (x y width height) (item-rectangle item)
    (let* ((look (item-look item))
           (thick (look-metric context look :mark-width)))
      (make-item :box nil (item-rectangle item)
                 :look look :frame t
                 :content `((:fill ,(list (+ x (snap context (/ width 4)))
                                          (+ y (snap context (/ (- height thick) 2)))
                                          (snap context (/ width 2)) thick)
                                   ,(getf look :mark)))))))

(defun after-box (context box line)
  "What is left of LINE for the label after BOX."
  (let ((taken (+ (third (item-rectangle box))
                  (look-metric context (look context :label :variant :check) :gap))))
    (inset line (list 0 0 0 taken))))

(define-widget (:checkbox :switch) (kind props states context)
  (:size (width)
         (let* ((look (part-look context kind props states :label))
                (side (look-metric context (part-look context kind props states :box) :size))
                (label (text-width context look (shown (getf props :label))))
                (hint (text-width context (part-look context kind props states :hint)
                                  (hint-text props))))
           (values (+ (max (+ side (look-metric context look :gap) label) hint)
                      (if (getf states :label-width)
                          (+ (snap-up context (getf states :label-width)) (metric context :gap-pair))
                          0))
                   (+ (max side (line-height context look))
                      (hint-room context kind props states)))))
  (:line ()
         (let ((look (part-look context kind props states :label)))
           (values look 0 (max (look-metric context (part-look context kind props states :box) :size)
                               (line-height context look)))))
  (:items (rectangle)
          (let* ((beside (or (beside-label states (third rectangle) context) 0))
                 (whole (inset rectangle (list 0 0 0 beside)))
                 (hint (hint-room context kind props states))
                 (line (top-band whole (- (fourth whole) hint)))
                 (box (box-item context (part-look context kind props states :box) nil line)))
            (labelled kind props states context nil
                      (when (plusp hint)
                        (without-top whole (+ (fourth line) (metric context :gap-xs))))
                      (if (eq (getf props :checked) :mixed) (mixed-item context box) box)
                      (text-item :label nil (after-box context box line)
                                 (shown (getf props :label))
                                 (part-look context kind props states :label))
                      nil))))

(define-widget (:radio-group) (kind props states context)
  (:size (width)
    (let* ((frame (part-look context kind props states :self))
           (insets (frame-insets context frame))
           (gap (look-metric context frame :gap))
           (options (getf props :options))
           (look (part-look context kind props states :option 0))
           (box (look-metric context (part-look context kind props states :box 0) :size))
           (legend (shown (getf props :legend)))
           (heights (append (unless (blank-p legend)
                              (list (part-line context kind props states :legend)))
                            (loop repeat (length options)
                                  collect (max box (line-height context look)))
                            (unless (blank-p (hint-text props))
                              (list (part-line context kind props states :hint))))))
      (values (+ (inset-width insets)
                 (max (text-width context (part-look context kind props states :legend) legend)
                      (text-width context (part-look context kind props states :hint)
                                  (hint-text props))
                      (+ box (look-metric context look :gap)
                         (widest context look options 'option-text))))
              (+ (inset-height insets) (reduce #'+ heights)
                 (* gap (max 0 (1- (length heights))))))))
  (:items (rectangle)
    (let* ((frame (part-look context kind props states :self))
           (gap (look-metric context frame :gap))
           (rest (inset rectangle (frame-insets context frame)))
           (items (list (make-item :self nil rectangle :look frame :frame t))))
      (flet ((next (height)
               (prog1 (top-band rest height)
                 (setf rest (without-top rest (+ height gap))))))
        (unless (blank-p (getf props :legend))
          (push (text-item :legend nil (next (part-line context kind props states :legend))
                           (shown (getf props :legend))
                           (part-look context kind props states :legend))
                items))
        (loop for option in (getf props :options)
              for index from 0
              for look = (part-look context kind props states :option index)
              for box-look = (part-look context kind props states :box index)
              for line = (next (max (look-metric context box-look :size)
                                    (line-height context look)))
              for box = (box-item context box-look index line)
              do (push (make-item :option index line) items)
                 (push box items)
                 (push (make-item nil nil line
                                  :content `((:text ,(after-box context box line)
                                                    ,(shown (option-label option)) ,look)))
                       items))
        (unless (blank-p (hint-text props))
          (push (text-item :hint nil (next (part-line context kind props states :hint))
                           (hint-text props) (part-look context kind props states :hint))
                items)))
      (nreverse items))))
