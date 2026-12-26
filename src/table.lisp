(in-package #:ui-backend-rendered)

;;; Tables: a caption, a frame with a header and rows, a pager. From top to bottom the
;;; bands of TABLE-BANDS.

(defun header-height (context)
  (let ((look (look context :table-header)))
    (+ (line-height context look) (inset-height (look-padding context look))
       (metric context :line-width))))

(defun caption-room (context props)
  (if (blank-p (getf props :caption))
      0
      (let ((look (look context :table-caption)))
        (+ (line-height context look) (inset-height (look-padding context look))))))

(defun pager-room (context props)
  (if (> (or (getf props :page-count) 0) 1)
      (+ (metric context :control) (inset-height (look-padding context (look context :pager))))
      0))

(defun table-bands (props rectangle context)
  "The rectangles of the caption, the frame, the header, the rows' room and the pager."
  (let* ((caption (caption-room context props))
         (pager (pager-room context props))
         (frame (inset rectangle (list caption 0 pager 0)))
         (inside (inset frame (even-insets (metric context :line-width))))
         (header (header-height context)))
    (values (top-band rectangle caption) frame
            (top-band inside header) (without-top inside header)
            (without-top rectangle (+ caption (fourth frame))))))

(defparameter +sampled-rows+ (* 4 100)
  "The rows a table's columns are measured from. All of them up to this number.")

(defun sampled-rows (rows)
  "ROWS, or of more than +SAMPLED-ROWS+ that many, spread evenly from the first to the last."
  (let ((count (length rows)))
    (if (<= count +sampled-rows+)
        rows
        (loop with all = (coerce rows 'vector)
              for index below +sampled-rows+
              collect (aref all (floor (* index (1- count)) (1- +sampled-rows+)))))))

(defun natural-columns (context props)
  "The width of each column's widest cell or header, with its padding."
  (let* ((header (look context :table-header))
         (cell (look context :table-cell))
         (header-pad (inset-width (look-padding context header)))
         (cell-pad (inset-width (look-padding context cell)))
         (columns (getf props :columns))
         (rows (getf props :rows)))
    (kept (context rows :columns columns (secret-p props))
      (loop with sample = (sampled-rows rows)
            for column in columns
            for index from 1
            collect (reduce #'max sample
                            :key (lambda (row)
                                   (+ cell-pad
                                      (text-width context cell
                                                  (shown-of props (nth index row)))))
                            :initial-value (+ header-pad
                                              (text-width context header
                                                          (shown (getf column :header)))))))))

(defun column-edges (context props left width)
  "The left edge of each column, and the right edge of the last. Room to spare is shared
equally; with too little every column gives up the same part of its width."
  (let* ((natural (natural-columns context props))
         (total (reduce #'+ natural))
         (spare (- width total)))
    (loop with at = left
          initially (when (zerop total) (return (list left)))
          for (column . more) on natural
          collect (snap context at) into edges
          do (incf at (if (minusp spare)
                          (/ (* column width) total)
                          (+ column (/ spare (length natural)))))
          unless more return (append edges (list (+ left width))))))

(defun column-align (column)
  (case (getf column :align)
    ((:end :right) :end)
    (:center :center)
    (t :start)))

(defun header-item (kind props states context index column cell clip)
  (let* ((look (part-look context kind props states :header index))
         (room (inset cell (add-insets (look-padding context look)
                                       (list 0 0 (metric context :line-width) 0))))
         (direction (sort-direction props index))
         (width (min (third room) (text-width context look (shown (getf column :header))))))
    (make-item :header index cell
               :look (list* :border nil :outline nil look) :frame t :clip clip
               :content
               (append
                `((:line ,(without-top cell (- (fourth cell) (metric context :line-width)))
                         ,(getf look :border))
                  (:text ,room ,(shown (getf column :header)) ,look :align ,(column-align column)))
                (when direction
                  ;; right after the text, in the padding when there is no more room
                  (let* ((wide (look-metric context look :arrow-size))
                         (high (snap context (/ wide 2)))
                         (gap (* 2 (metric context :line-width)))
                         (at (if (eq (column-align column) :start)
                                 (+ (first room) width gap)
                                 (+ (first room) (third room) gap))))
                    `((:triangle ,(list at (+ (second room)
                                              (snap context (/ (- (fourth room) high) 2)))
                                        wide high)
                                 ,(if (eq direction :ascending) :up :down)
                                 ,(getf look :text)))))))))

(defun table-row-items (kind props states context edges index rectangle clip)
  "The row at INDEX and its cells. Below the last row stands the frame, not a line."
  (let ((row (row-look context kind props states index))
        (cell (part-look context kind props states :cell index))
        (line (metric context :line-width)))
    (destructuring-bind (x y width height) rectangle
      (cons (make-item :row index rectangle
                       :look row :frame t :clip clip
                       :content (when (< (1+ index) (length (getf props :rows)))
                                  `((:line ,(list x (- (+ y height) line) width line)
                                           ,(getf cell :border)))))
            (loop for (left right) on edges
                  while right
                  for column in (getf props :columns)
                  for value in (rest (nth index (getf props :rows)))
                  for number from 0
                  for place = (list left y (- right left) (- height line))
                  collect (make-item :cell (list index number) place
                                     :look cell :clip clip
                                     :content `((:text ,(inset place (look-padding context cell))
                                                       ,(shown-of props value) ,cell
                                                       :align ,(column-align column)))))))))

(defun pager-items (kind props states context rectangle)
  "Where one is, and the two buttons, from the start of the row."
  (let* ((look (part-look context kind props states :pager))
         (inside (inset rectangle (look-padding context look)))
         (page (or (getf props :page) 1))
         (count (getf props :page-count))
         (at (first inside)))
    (flet ((place (width)
             (prog1 (list at (second inside) width (fourth inside))
               (incf at (+ width (look-metric context look :gap)))))
           (button (part place label off)
             (let* ((states (if off (list* :disabled t states) states))
                    (item (button-item context (part-look context kind props states part)
                                       part nil place label)))
               (when off (setf (item-opacity item) (token context :disabled-opacity)))
               item)))
      (flet ((width (part label) (button-size context (part-look context kind props states part)
                                              label)))
        (let ((where (format nil "~D / ~D" page count)))
          (list (button :previous (place (width :previous "Previous")) "Previous" (<= page 1))
                (text-item :pager nil (place (text-width context look where)) where look)
                (button :next (place (width :next "Next")) "Next" (>= page count))))))))

(defun row-count (props)
  "The rows of a table, one when it is empty: the row that says so."
  (max 1 (length (getf props :rows))))

(defun header-items (kind props states context header)
  "The header's cells, clipped to the upper corners of the frame."
  (unless (empty-rectangle-p header)
    (let* ((look (part-look context kind props states :self))
           (radius (held-radius header (max 0 (- (getf look :radius 0)
                                                 (metric context :line-width)))))
           (clip (list header (list radius radius 0 0))))
      (loop for (left right) on (column-edges context props (first header) (third header))
                  while right
                  for column in (getf props :columns)
                  for index from 0
                  for cell = (list left (second header) (- right left) (fourth header))
                  collect (header-item kind props states context index column cell clip)
                  ;; the theme's outline would stand outside the cell, where CLIP cuts it
                  append (cursor-ring states context :header index cell clip)))))

(defun table-body-items (kind props states context header body offset)
  "The rows that show in BODY, or the text that says there are none."
  (let ((row (row-height kind context))
        (edges (column-edges context props (first header) (third header)))
        (clip (inner-clip context (part-look context kind props states :self) body :top nil)))
    (if (getf props :rows)
        (row-items body row (length (getf props :rows)) offset
                   (lambda (index rectangle)
                     (append (table-row-items kind props states context edges index rectangle clip)
                             (cursor-ring states context :row index rectangle clip))))
        (list (text-item nil nil
                         (top-band (inset body (sides-only
                                                (look-padding context
                                                              (look context :table-cell))))
                                   row)
                         (shown (getf props :empty)) (look context :hint))))))

(define-widget (:table) (kind props states context)
  (:size (width)
         (let ((line (metric context :line-width)))
           (values (max (+ line line (reduce #'+ (natural-columns context props)))
                        (if (blank-p (getf props :caption))
                            0
                            (text-width context (look context :table-caption) (getf props :caption))))
                   (+ (caption-room context props) (pager-room context props) line line
                      (header-height context) (* (row-count props) (row-height kind context))))))
  (:viewport (rectangle)
             (multiple-value-bind (caption frame header body) (table-bands props rectangle context)
               (declare (ignore caption frame header))
               (values body (third body) (* (row-count props) (row-height kind context)))))
  (:items (rectangle)
          (multiple-value-bind (caption frame header body pager) (table-bands props rectangle context)
            (let* ((look (part-look context kind props states :self))
                   (caption-look (part-look context kind props states :caption))
                   (row (row-height kind context))
                   (extent (* (row-count props) row))
                   (offset (row-offset states (fourth body) extent)))
              (append
               (list (unless (blank-p (getf props :caption))
                       (text-item :caption nil (inset caption (look-padding context caption-look))
                                  (shown (getf props :caption)) caption-look))
                     (make-item :self nil frame :look look :frame t))
               (header-items kind props states context header)
               (table-body-items kind props states context header body offset)
               (append (bar-items context body extent offset)
                       (box-ring states context frame (getf look :radius 0)))
               (when (plusp (pager-room context props))
                 (pager-items kind props states context pager)))))))
