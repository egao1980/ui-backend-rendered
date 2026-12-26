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
  "The text a control holds."
  (case kind
    (:select-input (chosen-label props))
    (:combobox (if (blank-p (getf props :text))
                   (chosen-label props)
                   (getf props :text)))
    (:file-chooser (shown (getf states :path (getf props :directory))))
    (t (shown (getf props :value)))))

(defun field-text (kind props states)
  "The text in the control, without its placeholder: what the caret moves in. Of a secret the
person sees a mark for each character, and a :CAPTURE has the marks of any secret."
  (let ((text (field-value kind props states)))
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

(defun text-shift (context look string caret width)
  "How much of the start of STRING is scrolled away so that CARET shows in WIDTH."
  (if caret
      (max 0 (- (+ (caret-offset context look string caret) (metric context :line-width))
                width))
      0))

(defun caret-rectangle (kind props states control context)
  "Where the caret stands in CONTROL: as high as a line is set. NIL with no :CARET."
  (when (getf states :caret)
    (let* ((look (part-look context kind props states :control))
           (room (text-room kind props states control context))
           (string (field-text kind props states))
           (caret (min (getf states :caret) (length string)))
           (line (metric context :line-width)))
      (destructuring-bind (x y width height) room
        (declare (ignore height))
        (if (eq kind :textarea)
            (destructuring-bind (row start end) (line-of context look string width caret)
              (list (+ x (caret-offset context look (subseq string start end) (- caret start)))
                    (- (+ y (* row (line-height context look)))
                       (area-offset kind props states room context))
                    line (line-height context look)))
            (list (- (+ x (caret-offset context look string caret))
                     (text-shift context look string caret width))
                  y line (line-height context look)))))))

(defun selection-fill (context look string selection x y height shift)
  "The background of the characters of SELECTION, (START . END), in the line STRING at X, Y."
  (let ((start (clamp (car selection) 0 (length string)))
        (end (clamp (cdr selection) 0 (length string))))
    (when (< start end)
      (let ((left (caret-offset context look string start))
            (right (caret-offset context look string end)))
        (list :fill (list (- (+ x left) shift) y (- right left) height)
              (or (getf look :selection) (token context :accent-soft)))))))

(defun caret-fill (kind props states control context)
  (let ((caret (caret-rectangle kind props states control context)))
    (when caret (list :fill caret (token context :fg)))))

(defun placeholder-color (look)
  (fainter (getf look :placeholder) (getf look :placeholder-opacity)))

(defun line-text-item (kind props states control context)
  "The :TEXT of a control of one line, with its selection behind it and its caret."
  (let* ((look (part-look context kind props states :control))
         (room (text-room kind props states control context))
         (string (field-text kind props states))
         (caret (getf states :caret))
         (shift (text-shift context look string (and caret (min caret (length string)))
                            (third room))))
    (make-item :text nil room
               :look look
               :clip (when (plusp shift) (list room 0))
               :content
               (remove nil
                       (list (when (getf states :selection)
                               (selection-fill context look string (getf states :selection)
                                               (first room) (second room) (fourth room) shift))
                             (if (and (string= string "") (getf look :placeholder))
                                 `(:text ,room ,(shown (getf props :placeholder)) ,look
                                   :color ,(placeholder-color look))
                                 `(:text ,room ,string ,look :shift ,shift))
                             (caret-fill kind props states control context))))))

;;; ---- text of several lines ----

(defun line-of (context look string width caret)
  "(ROW START END) of the line CARET stands in, STRING wrapped at WIDTH."
  (let ((lines (text-lines context look string width)))
    (loop for (line . more) on lines
          for row from 0
          when (or (null more) (< caret (first (first more))))
            return (cons row line))))

(defun area-extent (kind props states room context)
  "The height of all lines of a text area."
  (let ((look (part-look context kind props states :control)))
    (* (line-height context look)
       (length (text-lines context look (field-text kind props states) (third room))))))

(defun area-offset (kind props states room context)
  (row-offset states (fourth room) (area-extent kind props states room context)))

(defun area-items (kind props states control context)
  "The :TEXT of a text area, its lines that show, and its scroll bar."
  (let* ((look (part-look context kind props states :control))
         (room (text-room kind props states control context))
         (string (field-text kind props states))
         (selection (getf states :selection))
         (line (line-height context look))
         (extent (area-extent kind props states room context))
         (offset (area-offset kind props states room context))
         (content '()))
    (destructuring-bind (x y width height) room
      (multiple-value-bind (first end) (visible-rows height line (/ extent line) offset)
        (loop for (from to) in (subseq (text-lines context look string width) first end)
              for row from first
              for top = (- (+ y (* row line)) offset)
              for text = (string-right-trim '(#\Newline #\Return) (subseq string from to))
              do (when selection
                   (push (selection-fill context look text
                                         (cons (- (car selection) from) (- (cdr selection) from))
                                         x top line 0)
                         content))
                 (push `(:text ,(list x top width line) ,text ,look) content)))
      (when (and (string= string "") (getf look :placeholder))
        (push `(:text ,(list x y width line) ,(shown (getf props :placeholder)) ,look
                :color ,(placeholder-color look))
              content))
      (push (caret-fill kind props states control context) content)
      (cons (make-item :text nil room
                       :look look :content (nreverse (remove nil content))
                       :clip (when (> extent height) (list room 0)))
            (bar-items context (inset control (even-insets (metric context :line-width)))
                       (+ extent (inset-height (look-padding context look))) offset)))))
