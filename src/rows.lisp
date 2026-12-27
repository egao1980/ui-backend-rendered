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

(defparameter +missing-row+ "…" "What stands where a row is that the program did not give.")

(defun missing-row-item (context part index row clip &optional (layer :under))
  (make-item part index row :clip clip :layer layer
                            :content `((:text ,(inset row (sides-only (row-pad context)))
                                              ,+missing-row+ ,(look context :hint)))))

(define-widget (:collection) (kind props states context)
  (:size (width) (values 0 0))
  ;; the rows are natives of their own; a placeholder stands for one that is not mounted
  (:items (rectangle)
          (loop for (index row) in (getf states :missing)
                collect (missing-row-item context :row index row nil))))

(defun row-look (context kind props states index)
  "The style of the row at INDEX. A focused one is no other: its ring says so, and the theme's
background of it is the one of a selected row."
  (part-look context kind props (list* :focused nil states) :row index))

(defun box-ring (states context box radius)
  "The ring round the BOX of a widget of rows that has the focus, a list of one item or none."
  (when (getf states :focused)
    (list (ring-item context box radius :inside (getf states :ring-inside)))))

(defun cursor-ring (states context part index rectangle clip &optional (radius 0))
  "The ring inside RECTANGLE when the cursor is on the part there, a row or a header: a list of
one item or none."
  (when (state-on-part-p (getf states :focused) part index)
    (list (ring-item context rectangle radius :inside t :clip clip))))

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
         (let ((line (metric context :line-width)))
           (values (max (title-width context kind props states :label)
                        (+ line line (inset-width (row-pad context))
                           (widest context (part-look context kind props states :row)
                                   (getf props :options) 'option-text)))
                   (+ (list-label-room kind props states context) line line
                      (* (all-rows kind props) (row-height kind context))))))
  (:viewport (rectangle)
    (let ((inside (inset (without-top rectangle (list-label-room kind props states context))
                         (even-insets (metric context :line-width)))))
      (values inside (third inside)
              (* (all-rows kind props) (row-height kind context)))))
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
                (row-items viewport (row-height kind context) (all-rows kind props) offset
                           (lambda (index row)
                             (let ((look (row-look context kind props states index))
                                   (clip (inner-clip context frame viewport))
                                   (option (row-datum kind props index)))
                               (list* (if option
                                          (make-item :row index row
                                                     :look look :frame t :clip clip
                                                     :content `((:text
                                                                 ,(inset row (sides-only (row-pad context)))
                                                                 ,(option-text option) ,look)))
                                          (missing-row-item context :row index row clip))
                                      (cursor-ring states context :row index row clip)))))
                (append (bar-items context viewport extent offset)
                        (box-ring states context
                                  (without-top rectangle
                                               (list-label-room kind props states context))
                                  (getf frame :radius 0))))))))

(defun tree-indent (context item)
  "How far the triangle of ITEM is from the start of its row's text."
  (* (max 0 (1- (second item))) (look-metric context (look context :tree) :indent)))

(defun tree-row-items (kind props states context index row clip)
  (let* ((item (row-datum kind props index))
         (look (row-look context kind props states index))
         (inside (inset row (sides-only (row-pad context))))
         (toggle (metric context :indent))
         (line (inset inside (list 0 0 0 (tree-indent context item)))))
    (destructuring-bind (label level expanded &key leaf &allow-other-keys) item
      (declare (ignore level))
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
                      (let ((look (part-look context kind props states :row)))
                        (kept (context items :tree (text-font context look))
                          (loop for item in items
                                maximize (+ (tree-indent context item)
                                            (text-width context look (shown (first item)))))))))
              (+ (list-label-room kind props states context)
                 (* (all-rows kind props) (row-height kind context))))))
  (:viewport (rectangle)
    (let ((inside (without-top rectangle (list-label-room kind props states context))))
      (values inside (third inside)
              (* (all-rows kind props) (row-height kind context)))))
  (:items (rectangle)
    (multiple-value-bind (viewport width extent) (viewport kind props states rectangle context)
      (declare (ignore width))
      (let ((offset (row-offset states (fourth viewport) extent)))
        (append (list (list-label kind props states rectangle context))
                (row-items viewport (row-height kind context) (all-rows kind props) offset
                           (lambda (index row)
                             (let ((clip (when (plusp (offset-limit (fourth viewport) extent))
                                           (list viewport 0))))
                               (append
                                (if (row-datum kind props index)
                                    (tree-row-items kind props states context index row clip)
                                    (list (missing-row-item context :row index row clip)))
                                (cursor-ring states context :row index row clip
                                             (getf (look context :tree-item) :radius 0))))))
                (append (bar-items context viewport extent offset)
                        (box-ring states context viewport 0)))))))

(define-widget (:option :tree-item) (kind props states context)
  (:size (width)
    (let ((look (part-look context kind props states :self)))
      (values (+ (text-width context look (shown-of props (getf props :label)))
                 (inset-width (look-padding context look)))
              (+ (line-height context look) (inset-height (look-padding context look))))))
  (:items (rectangle)
    (let ((look (part-look context kind props states :self)))
      (list (make-item :self nil rectangle
                       :look look :frame t
                       :content `((:text ,(inset rectangle (sides-only
                                                            (look-padding context look)))
                                         ,(shown-of props (getf props :label)) ,look)))))))

;;; ---- code ----

(defun code-lines (context props)
  "The lines of a code block, without their ends."
  (let ((text (shown-of props (getf props :text))))
    (kept (context text :code)
          (loop for start = 0 then (1+ end)
                for end = (position #\Newline text :start start)
                collect (string-right-trim '(#\Return) (subseq text start end))
                while end))))

(defun code-room (context look viewport width offset left)
  "Where the lines of a code block WIDTH wide stand in its VIEWPORT, scrolled by OFFSET down and LEFT
to the right: their left edge, the top of the first and how wide each is, three values."
  (let ((padding (look-padding context look)))
    (destructuring-bind (x y room height) viewport
      (declare (ignore height))
      (values (- (+ x (fourth padding)) left) (- (+ y (first padding)) offset)
              (max 0 (- (max room width) (inset-width padding)))))))

(define-widget (:code-block) (kind props states context)
  (:size (width)
         (let* ((look (part-look context kind props states :self))
                (lines (code-lines context props))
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
                   (lines (code-lines context props))
                   (row (row-height kind context))
                   (offset (row-offset states (fourth viewport) extent))
                   (left (clamp (or (first (getf states :scroll)) 0)
                                0 (offset-limit (third viewport) width)))
                   (bottom (+ (second viewport) (fourth viewport))))
              (multiple-value-bind (x y room) (code-room context look viewport width offset left)
                (append
                 (list (frame-item context kind props states rectangle)
                       (make-item nil nil viewport
                                  :look look :clip (inner-clip context look viewport)
                                  :content (let ((first (max 0 (floor (- (second viewport) y) row))))
                                             (loop for index from first
                                                   for line in (nthcdr first lines)
                                                   for top = (+ y (* index row))
                                                   while (< top bottom)
                                                   collect `(:text ,(list x top room row) ,line ,look)))))
                 (bar-items context viewport extent offset)
                 (bar-items context viewport width left :direction :horizontal)))))))

;;; ---- keys and values ----

(defun pair-key (pair)
  (shown (car pair)))

(defun pair-value (pair)
  (shown (cdr pair)))

(defun pair-columns (kind props states width context)
  "The widths of the keys and of the values."
  (let* ((keys (widest context (part-look context kind props states :key) (getf props :pairs) 'pair-key))
         (gap (look-metric context (part-look context kind props states :self) :column-gap)))
    (values keys (max 0 (- width keys gap)))))

(define-widget (:kv-list) (kind props states context)
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (pairs (getf props :pairs))
           (line (part-line context kind props states :value)))
      (values (+ (pair-columns kind props states 0 context) (look-metric context look :column-gap)
                 (let ((look (part-look context kind props states :value)))
                   (if (secret-p props)
                       (text-width context look +marks+)
                       (widest context look pairs 'pair-value))))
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
                                 (shown-of props value)
                                 (part-look context kind props states :value)))))))
