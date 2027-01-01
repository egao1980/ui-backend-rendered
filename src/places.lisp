(in-package #:ui-backend-rendered)

;;; Where the characters of a field stand: its rows, the places of a caret, what a point hits and
;;; what a selection covers. All of it is about the text that shows, a mark for each character of a
;;; secret. It knows no node and no run. A text is laid out by paragraph; a paragraph is measured
;;; once for its width and font and says nothing about its place, so equal ones are one object.
;;;
;;; A caret is an index and a LEAN, :BEFORE or :AFTER: the cluster it stands at the edge of. Where
;;; the direction changes one index has two places. A cell is a cluster in the order of the screen.
;;; Every X is from the start of the row's text at its left, on the grid.

(defstruct (cell (:constructor make-cell (start end left right direction)) (:copier nil))
  "LEFT and RIGHT are NIL in a row that goes from left to right as a whole."
  start end left right direction)

(defstruct (row (:constructor make-row (start end string)) (:copier nil))
  "A line of a paragraph as it shows: START and END are indices of the paragraph."
  start end string
  (cells nil)
  (offsets '())                         ; (INDEX . X), measured so far, of a row all :LTR
  (width nil)                           ; what the row takes of its line, on the grid
  (origin 0)                            ; from the left of the measurer's box to the text
  (placed '()))                         ; its PLACED-CLUSTERS, made for a client

(defstruct (paragraph (:copier nil))
  source                                ; as the field has it
  string                                ; as it is drawn, character for character
  direction
  (mixed-p nil)                         ; true when a character goes from right to left
  (rows #())
  (gaps nil)                            ; the ends of its clusters
  (pieces '()))                         ; its PIECEs, made for a client

(defstruct (places (:copier nil))
  context look width
  (paragraphs #()) (starts #()) (first-rows #())
  (row-count 0) (length 0))

(defmethod print-object ((places places) stream)
  (print-unreadable-object (places stream :type t :identity t)))

(defmethod print-object ((paragraph paragraph) stream)
  (print-unreadable-object (paragraph stream :type t :identity t)))

(defmethod print-object ((row row) stream)
  (print-unreadable-object (row stream :type t :identity t)))

;;; ---- layout ----

(defun both-ways-p (context)
  "True when the measurer can say where text from right to left stands."
  (loop for ability in '(:bidi :cluster-boxes :hit-testing)
        always (canvas:measurer-supports-p (draw-context-measurer context) ability)))

(defun directions (string)
  "The direction of a paragraph, that of its first strong character, and whether any goes from
right to left, two values."
  (loop with direction = nil and mixed = nil
        for character across string
        ;; asking for the class of each of thousands of letters takes longer than to lay them out
        do (unless (and direction (left-to-right-p character))
             (case (unicode:bidi-class character)
               (:l (unless direction (setf direction :ltr)))
               ((:r :al) (unless direction (setf direction :rtl)) (setf mixed t))
               ((:an :rle :rlo :rli) (setf mixed t))))
        until (and direction mixed)
        finally (return (values (or direction :ltr) mixed))))

(defun caret-width (context)
  (metric context :line-width))

(defun lay-out-paragraph (context look source width lines-p &aux (string (drawn-text source lines-p)))
  (multiple-value-bind (direction mixed-p)
      (if (both-ways-p context) (directions string) (values :ltr nil))
    (flet ((row (start end)
             (make-row start end (if (= (- end start) (length string))
                                     string
                                     (subseq string start end)))))
      (make-paragraph
       :source source :string string :direction direction :mixed-p mixed-p
       :rows
       (if (and lines-p (wrap-width width) (string/= string ""))
           (canvas:with-text-layout
               (layout (draw-context-measurer context) string
                       (text-style context look (look-color context look) direction)
                       ;; the caret at the beginning of a line from the right shows as well
                       (wrap-width (if (eq direction :rtl) (- width (caret-width context)) width)))
             (map 'vector (lambda (line) (row (getf line :start) (getf line :end)))
                  (canvas:text-layout-lines layout)))
           (vector (row 0 (length string))))))))

(defun paragraph-table (context key &aux (measures (context-measures context)))
  "The paragraphs measured for KEY, a width and a font: string -> PARAGRAPH."
  (cdr (or (assoc key (measures-paragraphs measures) :test #'equal)
           (first (push (cons key (make-hash-table :test 'equal))
                        (measures-paragraphs measures))))))

(defun text-paragraphs (string lines-p)
  "(START . END) of each paragraph of STRING, without its line break."
  (if lines-p
      (loop with index = 0
            for (start end) = (multiple-value-list (paragraph-bounds string index))
            collect (cons start end)
            do (setf index (+ end (break-length string end)))
            until (= index end))
      (list (cons 0 (length string)))))

(defun lay-out-text (context look string width key)
  (let* ((lines-p (first key)) (table (paragraph-table context key))
         (measures (context-measures context))
         (bounds (text-paragraphs string lines-p))
         (paragraphs
           (map 'vector
                (lambda (bound)
                  (let ((text (subseq string (car bound) (cdr bound))))
                    (or (gethash text table)
                        (progn
                          (incf (measures-laid-out measures))
                          (setf (gethash text table)
                                (lay-out-paragraph context look text width lines-p))))))
                bounds))
         (rows 0))
    (incf (measures-laid-out measures))
    (make-places :context context :look look :width width :length (length string)
                 :paragraphs paragraphs :starts (map 'vector #'car bounds)
                 :first-rows (map 'vector (lambda (paragraph)
                                            (prog1 rows
                                              (incf rows (length (paragraph-rows paragraph)))))
                                  paragraphs)
                 :row-count rows)))

(defun keep-texts (context strings)
  "Forget the texts laid out in CONTEXT but for STRINGS, and every paragraph none of them has."
  (let* ((measures (context-measures context))
         (before (measures-texts measures)) (texts (make-hash-table :test 'eq)))
    (setf (measures-texts measures) texts
          (measures-paragraphs measures) '()
          (measures-laid-out measures) 0)
    (dolist (string strings)
      (loop for (key . places) in (setf (gethash string texts) (gethash string before))
            for table = (paragraph-table context key)
            do (loop for paragraph across (places-paragraphs places)
                     do (setf (gethash (paragraph-source paragraph) table) paragraph))))))

(defun text-places (context look string width &key lines-p)
  "The PLACES of STRING wrapped at WIDTH, NIL for not at all. Without LINES-P it is one line, line
breaks and all. Made in one scheme they serve in the other: nothing reads a colour in them."
  (let ((key (list lines-p width (text-font context look))) (measures (context-measures context)))
    (cdr (or (assoc key (gethash string (measures-texts measures)) :test #'equal)
             (let ((new (progn
                          ;; a run forgets in SETTLE; this is for a context with no run
                          (when (> (measures-laid-out measures) +most-paragraphs+)
                            (keep-texts context '()))
                          (cons key (lay-out-text context look string width key))))
                   (others (gethash string (measures-texts measures))))
               (setf (gethash string (measures-texts measures))
                     (cons new (subseq others 0 (min (length others) (1- +kept-measures+)))))
               new)))))

;;; ---- rows ----

(defun last-at-most (vector number &key (key #'identity))
  "The index of the last element of the rising VECTOR that is no more than NUMBER."
  (loop with low = 0 and high = (length vector)
        while (< (1+ low) high)
        do (let ((middle (floor (+ low high) 2)))
             (if (<= (funcall key (aref vector middle)) number)
                 (setf low middle)
                 (setf high middle)))
        finally (return low)))

(defun row-at (places index lean)
  "The number of the row a caret stands in. Where a word is cut in two, a caret that leans on the
cluster before is at the end of the upper row."
  (let* ((which (last-at-most (places-starts places) index))
         (paragraph (aref (places-paragraphs places) which))
         (at (- index (aref (places-starts places) which)))
         (row (last-at-most (paragraph-rows paragraph) at :key #'row-start)))
    (when (and (eq lean :before) (plusp row)
               (= at (row-start (aref (paragraph-rows paragraph) row)))
               (not (white-p (char (paragraph-string paragraph) (1- at)))))
      (decf row))
    (+ row (aref (places-first-rows places) which))))

(defun row-of (places number)
  "The ROW with NUMBER, its paragraph and where that begins, three values."
  (let* ((which (last-at-most (places-first-rows places) number))
         (paragraph (aref (places-paragraphs places) which)))
    (values (aref (paragraph-rows paragraph) (- number (aref (places-first-rows places) which)))
            paragraph (aref (places-starts places) which))))

(defun row-start-of (places number)
  (multiple-value-bind (row paragraph start) (row-of places number)
    (declare (ignore paragraph))
    (+ start (row-start row))))

(defun row-direction (places number)
  (paragraph-direction (nth-value 1 (row-of places number))))

(defun gaps-of (paragraph)
  (or (paragraph-gaps paragraph)
      (setf (paragraph-gaps paragraph)
            ;; of the text itself: a CR LF drawn as spaces is one cluster
            (map 'vector #'cdr (segments :grapheme (paragraph-source paragraph) 0
                                         (length (paragraph-source paragraph)))))))

(defun row-end-of (places number)
  "The index and the lean of the last caret of a row. Where the text wraps behind white space it is
before that, as the gap behind it is the start of the next row."
  (multiple-value-bind (row paragraph start) (row-of places number)
    (let ((end (row-end row)) (string (paragraph-string paragraph)))
      (cond ((and (< end (length string)) (< (row-start row) end)
                  (white-p (char string (1- end))))
             (let* ((gaps (gaps-of paragraph)) (at (last-at-most gaps (1- end)))
                    (before (if (<= (aref gaps at) (1- end)) (aref gaps at) 0)))
               (if (<= before (row-start row))
                   (values (+ start (row-start row)) :after)
                   (values (+ start before) :before))))
            (t (values (+ start end) :before))))))

;;; ---- cells ----

(defun measure-row (places row paragraph)
  "The cells of a row with text from right to left, and its width, from the measurer."
  (let ((context (places-context places)) (look (places-look places)) (start (row-start row)))
    (canvas:with-text-layout
        (layout (draw-context-measurer context) (row-string row)
                (text-style context look (look-color context look) (paragraph-direction paragraph)))
      (let* ((line (first (canvas:text-layout-lines layout))) (origin (getf line :x)))
        (setf (row-origin row) origin
              (row-width row) (snap context (getf line :width))
              (row-cells row)
              (stable-sort
               (loop for (from . to) in (segments :grapheme (row-string row) 0
                                                  (length (row-string row)))
                     collect (multiple-value-bind (box direction)
                                 (canvas:text-index-box layout from)
                               (destructuring-bind (x y width height) box
                                 (declare (ignore y height))
                                 (make-cell (+ start from) (+ start to)
                                            (- x origin) (- (+ x width) origin) direction)))
                       into cells
                     finally (return (coerce cells 'vector)))
               #'< :key #'cell-left))))))

(defun cells-of (places row paragraph)
  "The cells of ROW in the order of the screen."
  (or (row-cells row)
      (if (paragraph-mixed-p paragraph)
          (progn (measure-row places row paragraph) (row-cells row))
          (setf (row-cells row)
                (coerce (loop with from = (row-start row)
                              for gap across (gaps-of paragraph)
                              when (< (row-start row) gap (1+ (row-end row)))
                                collect (make-cell from gap nil nil :ltr)
                                and do (setf from gap))
                        'vector)))))

(defun row-extent (places row paragraph)
  "The width of ROW on the grid."
  (or (row-width row)
      (setf (row-width row)
            (if (paragraph-mixed-p paragraph)
                (progn (measure-row places row paragraph) (row-width row))
                (snap (places-context places)
                      (text-extent (places-context places) (places-look places)
                                   (row-string row)))))))

(defun offset-in (places row index)
  "How far the gap before INDEX is from the start of a row that goes from left to right."
  (cdr (or (assoc index (row-offsets row))
           (let ((new (cons index (caret-offset (places-context places) (places-look places)
                                                (row-string row) (- index (row-start row))))))
             (push new (row-offsets row))
             new))))

(defun nearest-gap (cells index lean)
  "How many of CELLS are to the left of a caret, and the cell it leans on, two values. NIL without
cells."
  (flet ((leaning (lean)
           (let ((at (if (eq lean :before)
                         (position index cells :key #'cell-end)
                         (position index cells :key #'cell-start))))
             (when at
               (let ((cell (aref cells at)))
                 (values (if (eq (eq lean :before) (eq (cell-direction cell) :ltr)) (1+ at) at)
                         cell))))))
    (multiple-value-bind (gap cell) (leaning lean)
      (if gap (values gap cell) (leaning (if (eq lean :before) :after :before))))))

(defun caret-x (places number index lean)
  "How far a caret of row NUMBER is from the left of the row's text."
  (multiple-value-bind (row paragraph start) (row-of places number)
    (let ((at (- index start)))
      (if (paragraph-mixed-p paragraph)
          (let ((cells (cells-of places row paragraph)))
            (multiple-value-bind (gap cell) (nearest-gap cells at lean)
              (snap (places-context places)
                    (cond (cell (if (eq cell (and (plusp gap) (aref cells (1- gap))))
                                    (cell-right cell)
                                    (cell-left cell)))
                          ((eq (paragraph-direction paragraph) :rtl) (row-width row))
                          (t 0)))))
          (offset-in places row (min at (row-end row)))))))

(defun start-distance (places number index lean)
  "How far a caret is from the edge its row starts at."
  (let ((x (caret-x places number index lean)))
    (multiple-value-bind (row paragraph) (row-of places number)
      (if (eq (paragraph-direction paragraph) :rtl)
          (- (row-extent places row paragraph) x)
          x))))

(defun row-left (places number room &optional (shift 0))
  "The left of the text of row NUMBER in the window: ROOM is that of the text, SHIFT how far a
line is scrolled. A line from right to left ends before the caret's width."
  (destructuring-bind (x y width height) room
    (declare (ignore y height))
    (multiple-value-bind (row paragraph) (row-of places number)
      (if (eq (paragraph-direction paragraph) :rtl)
          (- (+ x width shift) (caret-width (places-context places))
             (row-extent places row paragraph))
          (- x shift)))))

;;; ---- hits ----

(defun caret-hit (places number x)
  "The caret of row NUMBER nearest to X, its index and its lean, and the start of the cluster under
X, three values."
  (multiple-value-bind (row paragraph start) (row-of places number)
    (let* ((context (places-context places)) (look (places-look places))
           (cells (cells-of places row paragraph)) (count (length cells)))
      (if (zerop count)
          (values (+ start (row-start row)) :after (+ start (row-start row)))
          (multiple-value-bind (cell far-p)
              (cond ((paragraph-mixed-p paragraph)
                     (let ((cell (or (find-if (lambda (cell) (< x (cell-right cell))) cells)
                                     (aref cells (1- count)))))
                       (values cell (>= x (/ (+ (cell-left cell) (cell-right cell)) 2)))))
                    ((canvas:measurer-supports-p (draw-context-measurer context) :hit-testing)
                     (canvas:with-text-layout (layout (draw-context-measurer context)
                                                      (row-string row) (text-style context look))
                       (multiple-value-bind (index far-p)
                           (canvas:text-index-at layout x (/ (canvas:text-layout-height layout) 2))
                         (values (aref cells (last-at-most cells (+ index (row-start row))
                                                           :key #'cell-start))
                                 far-p))))
                    (t (let ((cell (or (find-if (lambda (cell)
                                                  (< x (offset-in places row (cell-end cell))))
                                                cells)
                                       (aref cells (1- count)))))
                         (values cell (>= x (/ (+ (offset-in places row (cell-start cell))
                                                  (offset-in places row (cell-end cell)))
                                               2))))))
            (multiple-value-bind (index lean)
                ;; the far half is the right one: the end of a cell that goes right
                (if (eq (and far-p t) (eq (cell-direction cell) :ltr))
                    (values (+ start (cell-end cell)) :before)
                    (values (+ start (cell-start cell)) :after))
              (multiple-value-bind (end end-lean) (row-end-of places number)
                (if (> index end)
                    (values end end-lean (+ start (cell-start cell)))
                    (values index lean (+ start (cell-start cell)))))))))))

;;; ---- moving on the screen ----

(defun edge-of (cell start way)
  "The caret at the edge of CELL that is to the WAY, :LEFT or :RIGHT."
  (if (eq (eq way :right) (eq (cell-direction cell) :ltr))
      (values (+ start (cell-end cell)) :before)
      (values (+ start (cell-start cell)) :after)))

(defun gap-caret (places number gap way)
  "The caret of row NUMBER with GAP of its cells to the left of it. It leans on the cell an arrow to
the WAY has just crossed, or else on the other one; NIL when neither is a place of this row, as
behind the white space it wraps at."
  (multiple-value-bind (row paragraph start) (row-of places number)
    (let ((cells (cells-of places row paragraph)))
      (flet ((try (at side)
               (when (< -1 at (length cells))
                 (multiple-value-bind (index lean) (edge-of (aref cells at) start side)
                   (when (= number (row-at places index lean))
                     (return-from gap-caret (values index lean)))))))
        (if (eq way :right)
            (progn (try (1- gap) :right) (try gap :left))
            (progn (try gap :left) (try (1- gap) :right)))
        nil))))

(defun entrance (places number forward-p)
  "The caret an arrow enters row NUMBER with, from the row above when FORWARD-P, else from the one
below: at its edge on screen on the side its paragraph begins or ends at. The white space it wraps
at is not counted."
  (multiple-value-bind (row paragraph start) (row-of places number)
    (multiple-value-bind (index lean)
        (if forward-p (values (+ start (row-start row)) :after) (row-end-of places number))
      (let* ((cells (cells-of places row paragraph)) (count (length cells))
             (left-p (eq forward-p (eq (paragraph-direction paragraph) :ltr))))
        (if (or (not (paragraph-mixed-p paragraph)) (zerop count))
            (values index lean)
            (let* ((last (aref cells (if left-p 0 (1- count))))
                   (hangs-p (and (not forward-p)
                                 (= (cell-end last) (row-end row))
                                 (< index (+ start (row-end row)))))
                   (inset (if hangs-p 1 0)))
              (multiple-value-bind (at at-lean)
                  (gap-caret places number (if left-p inset (- count inset))
                             (if left-p :left :right))
                (if at (values at at-lean) (values index lean)))))))))

(defun step-caret (places index lean way)
  "The caret one cluster on to the WAY. At the edge of a row it goes on to the next or the one before,
as the paragraph goes."
  (let ((number (row-at places index lean)))
    (multiple-value-bind (row paragraph start) (row-of places number)
      (let* ((cells (cells-of places row paragraph))
             (gap (or (nearest-gap cells (- index start) lean) 0))
             (next (if (eq way :right) gap (1- gap)))
             (forward-p (eq (eq way :right) (eq (paragraph-direction paragraph) :ltr))))
        (multiple-value-bind (at at-lean)
            (cond ((not (< -1 next (length cells))) nil)
                  ((paragraph-mixed-p paragraph)
                   (gap-caret places number (if (eq way :right) (1+ gap) next) way))
                  (t (edge-of (aref cells next) start way)))
          (cond (at (values at at-lean))
                ((< -1 (if forward-p (1+ number) (1- number)) (places-row-count places))
                 (entrance places (if forward-p (1+ number) (1- number)) forward-p))
                (t (values index lean))))))))

;;; ---- selections ----

(defun selected-cells (places number start end)
  "The runs of adjoining cells of row NUMBER between START and END: (FIRST . LAST) each."
  (multiple-value-bind (row paragraph from) (row-of places number)
    (let ((runs '()) (before nil))
      (loop for cell across (cells-of places row paragraph)
            for in = (and (<= start (+ from (cell-start cell))) (<= (+ from (cell-end cell)) end))
            do (cond ((not in))
                     (before (setf (cdr (first runs)) cell))
                     (t (push (cons cell cell) runs)))
               (setf before in))
      (nreverse runs))))

(defun selection-spans (places number start end)
  "What of row NUMBER the characters from START to END cover: (LEFT WIDTH) each, left to right."
  (multiple-value-bind (row paragraph from) (row-of places number)
    (if (paragraph-mixed-p paragraph)
        (loop with context = (places-context places)
              for (first . last) in (selected-cells places number start end)
              for left = (snap context (cell-left first))
              collect (list left (- (snap context (cell-right last)) left)))
        (let ((low (max (row-start row) (- start from))) (high (min (row-end row) (- end from))))
          (when (< low high)
            (let ((left (offset-in places row low)))
              (list (list left (- (offset-in places row high) left)))))))))

(defun selection-edge (places start end caret way)
  "The caret an arrow to the WAY makes of a selection: its edge on the screen in one row, else its
start or its end as the paragraph of CARET goes."
  (let* ((number (row-at places start :after))
         (runs (and (= number (row-at places (1- end) :after))
                    (selected-cells places number start end)))
         (base (nth-value 2 (row-of places number))))
    (cond (runs (if (eq way :right)
                    (edge-of (cdr (first (last runs))) base way)
                    (edge-of (car (first runs)) base way)))
          ((eq (eq way :right) (eq (row-direction places (row-at places caret :after)) :ltr))
           (values end :before))
          (t (values start :after)))))
