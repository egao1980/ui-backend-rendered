(in-package #:ui-backend-rendered)

;;; The field family: a label, a control, and a hint for :ERROR or :DESCRIPTION. The label
;;; stands above the control, or beside it in a column of :LABEL-WIDTH.

(defun hint-text (props)
  (shown (or (getf props :error) (getf props :description))))

(defun part-line (context kind props states part)
  "The height of a line of a part's text."
  (line-height context (part-look context kind props states part)))

(defun hint-room (context kind props states)
  "What a hint and the gap above it take."
  (if (blank-p (hint-text props))
      0
      (+ (metric context :gap-xs) (part-line context kind props states :hint))))

(defun control-height (kind props states context)
  (let ((look (part-look context kind props states :control)))
    (case kind
      (:slider (look-metric context look :size))
      (:textarea (+ (* (or (getf props :rows) 2) (line-height context look))
                    (inset-height (frame-insets context look))))
      (t (look-metric context look :height)))))

(defun beside-label (states width context)
  "How far from the left the controls of a form start: NIL when labels stand above."
  (when (getf states :label-width)
    (+ (min (snap-up context (getf states :label-width)) (snap context (/ width 2)))
       (metric context :gap-pair))))

(defun field-bands (kind props states rectangle context)
  "The rectangles of label, control and hint, three values; NIL for one that is not there."
  (destructuring-bind (x y width height) rectangle
    (let* ((labelled (not (blank-p (getf props :label))))
           (beside (beside-label states width context))
           (line (if labelled (part-line context kind props states :label) 0))
           (own (control-height kind props states context))
           (hint (hint-room context kind props states))
           (left (+ x (or beside 0)))
           (room (max 0 (- width (or beside 0))))
           (above (if (and labelled (not beside)) (+ line (metric context :gap-xs)) 0))
           ;; text of several lines takes what there is
           (control (if (eq kind :textarea) (max own (- height above hint)) own))
           (row (if beside (max line control) control))
           (top (+ y above)))
      (values (when labelled
                (if beside
                    (list x y (- beside (metric context :gap-pair)) row)
                    (list x y width line)))
              (list left (+ top (snap context (/ (- row control) 2))) room control)
              (when (plusp hint)
                (list left (+ top row (metric context :gap-xs)) room
                      (- hint (metric context :gap-xs))))))))

(defun label-text (kind props)
  "The label of a field is its name; that of a progress is what it says."
  (if (eq kind :progress)
      (shown-of props (getf props :label))
      (shown (getf props :label))))

(defun field-size (kind props states context)
  (let* ((labelled (not (blank-p (getf props :label))))
         (label (if labelled
                    (text-width context (part-look context kind props states :label)
                                (label-text kind props))
                    0))
         (line (if labelled (part-line context kind props states :label) 0))
         (control (control-height kind props states context))
         (hint (hint-room context kind props states))
         (room (* 4 (metric context :control))))
    (if (getf states :label-width)
        (values (+ (snap-up context (getf states :label-width)) (metric context :gap-pair) room)
                (+ (max line control) hint))
        (values (max label room)
                (+ (if labelled (+ line (metric context :gap-xs)) 0) control hint)))))

(defun labelled (kind props states context label hint &rest items)
  "ITEMS, a list's elements and at last a list, between the label and the hint of a field."
  (append (when label
            (list (text-item :label nil label (label-text kind props)
                             (part-look context kind props states :label))))
          (apply #'list* items)
          (when hint
            (list (text-item :hint nil hint (hint-text props)
                             (part-look context kind props states :hint))))))

;;; ---- the text in a control ----

(defun chosen-label (props)
  (let ((option (find (getf props :value) (getf props :options)
                      :key #'option-key :test #'equal)))
    (cond ((null (getf props :value)) "")
          (option (shown (option-label option)))
          (t (shown (getf props :value))))))

(defun field-value (kind props states)
  "The text a control holds. What was typed into a combobox shows until an option is chosen or the
program sets another; the path of a file chooser is its own."
  (case kind
    (:select-input (chosen-label props))
    (:combobox (cond ((getf states :typed))
                     ((blank-p (getf props :text)) (chosen-label props))
                     (t (getf props :text))))
    (:file-chooser (shown (or (getf states :path) (getf props :directory))))
    (t (shown (getf props :value)))))

(defun field-text (kind props states)
  "The text in the control, without its placeholder: what the caret moves in, with what an input
method composes in its place. Of a secret the person sees a mark for each character, and a
:CAPTURE has the marks of any secret."
  (let ((text (or (getf states :composed) (field-value kind props states))))
    (if (and (secret-p props) (not (getf states :capture)))
        (make-string (length text) :initial-element (char +marks+ 0))
        (shown-of props text))))

(defun arrow-room (kind context)
  "The width the arrows of a control take at its right end, or NIL."
  (when (member kind '(:select-input :combobox :number-input :date-input))
    (metric context :arrow-room)))

(defun text-room (kind props states control context)
  "The rectangle of a control's text."
  (let* ((look (part-look context kind props states :control))
         (insets (frame-insets context look)))
    (if (eq kind :textarea)
        (inset control insets)
        (destructuring-bind (x y width height) control
          (let ((line (min height (line-height context look)))
                (right (or (arrow-room kind context) (second insets))))
            (list (+ x (fourth insets)) (+ y (snap context (/ (- height line) 2)))
                  (max 0 (- width (fourth insets) right))
                  line))))))

(defun field-line (kind props states context)
  "The :LINE of a field: that of the text in its control, the first of several. The label above
it is none. A control with no text stands as if there were one in the middle of it."
  (multiple-value-bind (width height) (field-size kind props states context)
    (let* ((look (part-look context kind props states :control))
           (control (nth-value 1 (field-bands kind props states (list 0 0 width height) context)))
           (room (if (member kind '(:progress :slider))
                     control
                     (text-room kind props states control context))))
      (values look (second room)
              (if (eq kind :textarea) (line-height context look) (fourth room))))))

(defun field-places (kind props states room context)
  "The PLACES of the text in a control whose text has ROOM."
  (let ((lines-p (eq kind :textarea)))
    (text-places context (part-look context kind props states :control)
                 (field-text kind props states) (when lines-p (third room)) :lines-p lines-p)))

(defun text-shift (places distance width)
  "How far a line in WIDTH is scrolled at the least so that a caret DISTANCE from its start shows."
  (max 0 (- (+ distance (caret-width (places-context places))) width)))

(defun shift-limit (places width)
  "How far a line in WIDTH can be scrolled: no further than its text and the caret need."
  (let ((end (places-length places)))
    (multiple-value-bind (row paragraph) (row-of places 0)
      (max (text-shift places (start-distance places 0 end :before) width)
           (if (paragraph-mixed-p paragraph)
               (text-shift places (row-extent places row paragraph) width)
               0)))))

(defun state-caret (states places)
  "The index and the lean of the caret STATES have, held to the text, two values, or NIL."
  (when (getf states :caret)
    (values (min (getf states :caret) (places-length places)) (getf states :lean :after))))

(defun line-shift (states places room)
  "How far a control of one line is scrolled: as STATES say, else as its caret needs."
  (multiple-value-bind (caret lean) (state-caret states places)
    (cond ((getf states :scroll)
           (clamp (first (getf states :scroll)) 0 (shift-limit places (third room))))
          (caret (text-shift places (start-distance places 0 caret lean) (third room)))
          (t 0))))

(defun caret-rectangle (kind props states control context)
  "Where the caret stands in CONTROL: as high as a line is set. NIL with no :CARET."
  (when (getf states :caret)
    (let* ((look (part-look context kind props states :control))
           (room (text-room kind props states control context))
           (places (field-places kind props states room context))
           (line (caret-width context)) (height (line-height context look)))
      (multiple-value-bind (caret lean) (state-caret states places)
        (if (eq kind :textarea)
            (let ((row (row-at places caret lean)))
              ;; white space may hang out of the room; the caret behind it does not
              (list (clamp (+ (row-left places row room) (caret-x places row caret lean))
                           (first room) (- (+ (first room) (third room)) line))
                    (- (+ (second room) (* row height))
                       (area-offset kind props states room context))
                    line height))
            (list (+ (row-left places 0 room (line-shift states places room))
                     (caret-x places 0 caret lean))
                  (second room) line height))))))

(defun row-spans (places row range room top height shift)
  "The rectangles the characters of RANGE, (START . END), have in ROW, which stands at TOP."
  (when range
    (loop with left = (row-left places row room shift)
          for (from width) in (selection-spans places row (car range) (cdr range))
          collect (list (+ left from) top width height))))

(defun row-content (context look places row states room top height shift)
  "What stands in ROW of a field at TOP: the selection, the text, and the line under what an input
method composes, twice as thick under its clause."
  (multiple-value-bind (line paragraph) (row-of places row)
    (let ((under (caret-width context)) (string (row-string line)))
      (flet ((spans (range) (row-spans places row range room top height shift))
             (line-under (rectangle thick)
               (destructuring-bind (x y width height) rectangle
                 (list :fill (list x (- (+ y height) thick) width thick) (token context :fg)))))
        (destructuring-bind (&optional composed clause) (getf states :composition)
          (append
           (loop for rectangle in (spans (getf states :selection))
                 collect (list :fill rectangle
                               (or (getf look :selection) (token context :accent-soft))))
           (list `(:text ,(list (first room) top (third room) height)
                         ,(string-right-trim '(#\Return) string) ,look :shift ,shift
                         ,@(when (eq (paragraph-direction paragraph) :rtl)
                             (list :left (- (row-left places row room shift)
                                            (snap context (row-origin line)))))))
           (loop for rectangle in (spans composed) collect (line-under rectangle under))
           (loop for rectangle in (spans clause)
                 collect (line-under rectangle (* 2 under)))))))))

(defun caret-fill (kind props states control context)
  (let ((caret (caret-rectangle kind props states control context)))
    (when caret (list :fill caret (token context :fg)))))

(defun placeholder-color (look)
  (fainter (getf look :placeholder) (getf look :placeholder-opacity)))

(defun line-text-item (kind props states control context)
  "The :TEXT of a control of one line, with its selection behind it and its caret."
  (let* ((look (part-look context kind props states :control))
         (room (text-room kind props states control context))
         (places (field-places kind props states room context))
         (shift (line-shift states places room)))
    (make-item :text nil room
               :look look
               :clip (when (plusp shift) (list room 0))
               :content
               (append (if (and (zerop (places-length places)) (getf look :placeholder))
                           (list `(:text ,room ,(shown (getf props :placeholder)) ,look
                                   :color ,(placeholder-color look)))
                           (row-content context look places 0 states room (second room)
                                        (fourth room) shift))
                       (remove nil (list (caret-fill kind props states control context)))))))

;;; ---- text of several lines ----

(defun area-extent (kind props states room context)
  "The height of all lines of a text area."
  (* (line-height context (part-look context kind props states :control))
     (places-row-count (field-places kind props states room context))))

(defun area-offset (kind props states room context)
  (row-offset states (fourth room) (area-extent kind props states room context)))

(defun area-items (kind props states control context)
  "The :TEXT of a text area, its lines that show, and its scroll bar."
  (let* ((look (part-look context kind props states :control))
         (room (text-room kind props states control context))
         (places (field-places kind props states room context))
         (line (line-height context look))
         (extent (area-extent kind props states room context))
         (offset (area-offset kind props states room context))
         (content '()))
    (destructuring-bind (x y width height) room
      (multiple-value-bind (first end) (visible-rows height line (/ extent line) offset)
        (loop for row from first below end
              do (push (row-content context look places row states room
                                    (- (+ y (* row line)) offset) line 0)
                       content)))
      (when (and (zerop (places-length places)) (getf look :placeholder))
        (push `((:text ,(list x y width line) ,(shown (getf props :placeholder)) ,look
                 :color ,(placeholder-color look)))
              content))
      (push (remove nil (list (caret-fill kind props states control context))) content)
      (cons (make-item :text nil room
                       :look look :content (apply #'append (nreverse content))
                       :clip (when (> extent height) (list room 0)))
            (bar-items context (inset control (even-insets (metric context :line-width)))
                       (+ extent (inset-height (look-padding context look))) offset)))))

(defun field-rectangles (kind props states control context)
  "Where the caret, and what is selected, show in the room of a control's text, two values: a
rectangle or NIL, and a list of them."
  (let* ((look (part-look context kind props states :control))
         (room (text-room kind props states control context))
         (places (field-places kind props states room context))
         (caret (caret-rectangle kind props states control context))
         (line (line-height context look)))
    (flet ((shown-part (rectangle) (and rectangle (meet rectangle room))))
      (values (shown-part caret)
              (multiple-value-bind (first end offset shift)
                  (if (eq kind :textarea)
                      (let ((offset (area-offset kind props states room context)))
                        (multiple-value-bind (first end)
                            (visible-rows (fourth room) line (places-row-count places) offset)
                          (values first end offset 0)))
                      (values 0 1 0 (line-shift states places room)))
                (loop for row from first below end
                      nconc (remove nil (mapcar #'shown-part
                                                (row-spans places row (getf states :selection) room
                                                           (- (+ (second room) (* row line)) offset)
                                                           line shift)))))))))
