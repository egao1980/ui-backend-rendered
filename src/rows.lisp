(in-package #:ui-backend-rendered)

;;; Rows of equal height, placed by arithmetic: list boxes, trees, tables, lines of code,
;;; pairs. Only the rows that show become items.

(defun row-items (viewport row count offset make)
  "What MAKE answers, lists of items, for each row that shows, given its index and its
rectangle; COUNT rows ROW high, OFFSET scrolled away."
  (destructuring-bind (x y width height) viewport
    (unless (empty-rectangle-p viewport)
      (multiple-value-bind (first end) (visible-rows height row count offset)
        (loop for index from first below end
              append (funcall make index
                              (list x (- (+ y (* index row)) offset) width row)))))))

(defun inner-clip (context look rectangle &key (top t))
  "The clip of what fills RECTANGLE inside the border of the frame LOOK: the frame's
corners, those at the top only with TOP."
  (let* ((radius (held-radius rectangle
                              (max 0 (- (getf look :radius 0) (metric context :line-width)))))
         (above (if top radius 0)))
    (list rectangle (list above above radius radius))))

(defun row-pad (context)
  (look-padding context (look context :tree-item)))

(defun row-height (kind context)
  "The height of a row of KIND."
  (ecase kind
    ((:listbox :tree) (+ (line-height context (look context :tree-item))
                         (inset-height (row-pad context))))
    (:table (let ((look (look context :table-cell)))
              (+ (line-height context look) (inset-height (look-padding context look))
                 (metric context :line-width))))
    (:code-block (line-height context (look context :code :variant :block)))))

;;; ---- list box and tree ----

(defun list-label-room (kind props states context)
  (title-room context kind props states :label (metric context :gap-xs)))

(defun list-label (kind props states rectangle context)
  (unless (blank-p (getf props :label))
    (text-item :label nil (top-band rectangle (part-line context kind props states :label))
               (shown (getf props :label)) (part-look context kind props states :label))))

(define-widget (:listbox) (kind props states context)
  (:size (width)
    (let ((line (metric context :line-width))
          (options (getf props :options)))
      (values (max (title-width context kind props states :label)
                   (+ line line (inset-width (row-pad context))
                      (or (widest context (part-look context kind props states :row)
                                  (loop for option in options
                                        collect (shown (option-label option))))
                          0)))
              (+ (list-label-room kind props states context) line line
                 (* (length options) (row-height kind context))))))
  (:viewport (rectangle)
    (let ((inside (inset (without-top rectangle (list-label-room kind props states context))
                         (even-insets (metric context :line-width)))))
      (values inside (third inside)
              (* (length (getf props :options)) (row-height kind context)))))
  (:items (rectangle)
    (multiple-value-bind (viewport width extent) (viewport kind props states rectangle context)
      (declare (ignore width))
      (let* ((frame (part-look context kind props states :self))
             (offset (row-offset states (fourth viewport) extent)))
        (append (list (list-label kind props states rectangle context)
                      (make-item :self nil
                                 (without-top rectangle
                                              (list-label-room kind props states context))
                                 :look frame :frame t))
                (row-items viewport (row-height kind context) (length (getf props :options))
                           offset
                           (lambda (index row)
                             (let ((look (part-look context kind props states :row index)))
                               (list (make-item
                                      :row index row
                                      :look look :frame t
                                      :clip (inner-clip context frame viewport)
                                      :content `((:text
                                                  ,(inset row (sides-only (row-pad context)))
                                                  ,(shown (option-label
                                                           (nth index (getf props :options))))
                                                  ,look)))))))
                (bar-items context viewport extent offset))))))

(defun tree-indent (context item)
  "How far the triangle of ITEM is from the start of its row's text."
  (* (max 0 (1- (second item))) (look-metric context (look context :tree) :indent)))

(defun tree-row-items (kind props states context index row clip)
  (destructuring-bind (label level expanded &key leaf &allow-other-keys)
      (nth index (getf props :items))
    (declare (ignore level))
    (let* ((look (part-look context kind props states :row index))
           (inside (inset row (sides-only (row-pad context))))
           (toggle (metric context :indent))
           (line (inset inside (list 0 0 0 (tree-indent context
                                                        (nth index (getf props :items)))))))
      (list (make-item :row index row
                       :look look :frame t :clip clip
                       :content `((:text ,(inset line (list 0 0 0 toggle)) ,(shown label)
                                         ,look)))
            (unless leaf
              (let ((place (destructuring-bind (x y width height) line
                             (list x y (min toggle width) height))))
                (make-item :toggle index place
                           :look look :clip clip
                           :content (list (turning-triangle context place expanded
                                                            (getf look :text))))))))))

(define-widget (:tree) (kind props states context)
  (:size (width)
    (let ((items (getf props :items)))
      (values (max (title-width context kind props states :label)
                   (+ (inset-width (row-pad context)) (metric context :indent)
                      (loop for item in items
                            for index from 0
                            maximize (+ (tree-indent context item)
                                        (text-width context
                                                    (part-look context kind props states
                                                               :row index)
                                                    (shown (first item)))))))
              (+ (list-label-room kind props states context)
                 (* (length items) (row-height kind context))))))
  (:viewport (rectangle)
    (let ((inside (without-top rectangle (list-label-room kind props states context))))
      (values inside (third inside)
              (* (length (getf props :items)) (row-height kind context)))))
  (:items (rectangle)
    (multiple-value-bind (viewport width extent) (viewport kind props states rectangle context)
      (declare (ignore width))
      (let ((offset (row-offset states (fourth viewport) extent)))
        (append (list (list-label kind props states rectangle context))
                (row-items viewport (row-height kind context) (length (getf props :items))
                           offset
                           (lambda (index row)
                             (tree-row-items kind props states context index row
                                             ;; a focus outline stands outside its row
                                             (when (plusp (offset-limit (fourth viewport) extent))
                                               (list viewport 0)))))
                (bar-items context viewport extent offset))))))

(define-widget (:option :tree-item) (kind props states context)
  (:size (width)
    (let ((look (part-look context kind props states :self)))
      (values (+ (text-width context look (shown (getf props :label)))
                 (inset-width (look-padding context look)))
              (+ (line-height context look) (inset-height (look-padding context look))))))
  (:items (rectangle)
    (let ((look (part-look context kind props states :self)))
      (list (make-item :self nil rectangle
                       :look look :frame t
                       :content `((:text ,(inset rectangle (sides-only
                                                            (look-padding context look)))
                                         ,(shown (getf props :label)) ,look)))))))

;;; ---- code ----

(defun code-lines (props)
  (let ((text (shown (getf props :text))))
    (loop for start = 0 then (1+ end)
          for end = (position #\Newline text :start start)
          collect (string-right-trim '(#\Return) (subseq text start end))
          while end)))

(define-widget (:code-block) (kind props states context)
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (lines (code-lines props))
           (insets (frame-insets context look)))
      (values (+ (widest context look lines) (inset-width insets))
              (+ (* (length lines) (row-height kind context)) (inset-height insets)))))
  (:viewport (rectangle)
    (multiple-value-bind (width height) (widget-size kind props states context)
      (let ((line (metric context :line-width)))
        (values (inset rectangle (even-insets line)) (- width line line) (- height line line)))))
  (:items (rectangle)
    (multiple-value-bind (viewport width extent) (viewport kind props states rectangle context)
      (let* ((look (part-look context kind props states :self))
             (padding (look-padding context look))
             (lines (code-lines props))
             (row (row-height kind context))
             (offset (row-offset states (fourth viewport) extent))
             (left (clamp (or (first (getf states :scroll)) 0)
                          0 (offset-limit (third viewport) width))))
        (destructuring-bind (x y room height) viewport
          (append
           (list (frame-item context kind props states rectangle)
                 (make-item nil nil viewport
                            :look look :clip (inner-clip context look viewport)
                            :content (loop for index from (max 0 (floor (- offset (first padding))
                                                                        row))
                                             below (length lines)
                                           for top = (- (+ y (first padding) (* index row)) offset)
                                           while (< top (+ y height))
                                           collect `(:text
                                                     ,(list (- (+ x (fourth padding)) left) top
                                                            (max 0 (- (+ (max room width) 0)
                                                                      (inset-width padding)))
                                                            row)
                                                     ,(nth index lines) ,look))))
           (bar-items context viewport extent offset)
           (bar-items context viewport width left :direction :horizontal)))))))

;;; ---- keys and values ----

(defun pair-columns (kind props states width context)
  "The widths of the keys and of the values."
  (let* ((keys (or (widest context (part-look context kind props states :key)
                           (loop for (key) in (getf props :pairs) collect (shown key)))
                   0))
         (gap (look-metric context (part-look context kind props states :self) :column-gap)))
    (values keys (max 0 (- width keys gap)))))

(define-widget (:kv-list) (kind props states context)
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (pairs (getf props :pairs))
           (line (part-line context kind props states :value)))
      (values (+ (pair-columns kind props states 0 context) (look-metric context look :column-gap)
                 (or (widest context (part-look context kind props states :value)
                             (loop for (nil . value) in pairs collect (shown value)))
                     0))
              (+ (* line (length pairs))
                 (* (look-metric context look :gap) (max 0 (1- (length pairs))))))))
  (:items (rectangle)
    (destructuring-bind (x y width height) rectangle
      (declare (ignore height))
      (multiple-value-bind (keys values) (pair-columns kind props states width context)
        (loop with line = (part-line context kind props states :value)
              with step = (+ line (look-metric context (part-look context kind props states :self)
                                               :gap))
              for (key . value) in (getf props :pairs)
              for index from 0
              for top = (+ y (* index step))
              collect (text-item :key index (list x top (min keys width) line) (shown key)
                                 (part-look context kind props states :key))
              collect (text-item :value index (list (- (+ x width) values) top values line)
                                 (shown value)
                                 (part-look context kind props states :value)))))))
