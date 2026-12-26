(in-package #:ui-backend-rendered/tests)

;;; A measurer double with right-to-left runs. Every cluster is 10 units wide and a line 20 high,
;;; whatever the font size. A text breaks only at its line ends. The order of the runs is that of
;;; UAX #9 as far as letters, digits and neutrals between them go: no brackets, no controls.
;;; TEXT-BIDI-TEST holds it against orders written down by hand.

(defclass bidi-measurer (canvas:text-measurer) ())

(defclass bidi-layout (canvas:text-layout)
  ((lines :initarg :lines :reader bidi-lines
          :documentation "(START END X WIDTH CELLS) each; CELLS are (START END LEFT DIRECTION)."))
  (:documentation "What a BIDI-MEASURER measured."))

(defmethod canvas:measurer-capabilities ((measurer bidi-measurer))
  '(:cluster-boxes :hit-testing :bidi))

(defun cluster-ranges (string)
  (let ((ranges '()))
    (unicode-protocol:map-breaks (lambda (start end) (push (cons start end) ranges)) string
                                 :kind :grapheme)
    (nreverse ranges)))

(defun levels (classes base)
  "The embedding level of each of CLASSES, unicode-protocol's bidi classes, in a line of BASE."
  (let* ((base-level (if (eq base :rtl) 1 0)) (count (length classes))
         (kinds (make-array count)) (strong (if (eq base :rtl) :r :l)))
    (loop for class in classes
          for i from 0
          do (setf (aref kinds i)
                   (case class
                     (:l (setf strong :l))
                     ((:r :al) (setf strong :r))
                     (:en (if (eq strong :r) :number :l))
                     (t :neutral))))
    (flet ((side (i step)
             ;; what a neutral at I has at its one side; a number counts as right to left
             (loop for at = (+ i step) then (+ at step)
                   while (< -1 at count)
                   do (case (aref kinds at) (:l (return :l)) ((:r :number) (return :r)))
                   finally (return (if (eq base :rtl) :r :l)))))
      (loop for i below count
            for kind = (aref kinds i)
            for kind* = (if (eq kind :neutral)
                            (if (eq (side i -1) (side i 1))
                                (side i 1)
                                (if (eq base :rtl) :r :l))
                            kind)
            collect (ecase kind*
                      (:l (if (= base-level 0) 0 2))
                      (:r 1)
                      (:number 2))))))

(defun visual-order (levels)
  "The numbers 0 up to the length of LEVELS in the order they stand on the line."
  (let ((order (loop for i below (length levels) collect i)))
    (loop for level from (reduce #'max levels :initial-value 0) downto 1
          do (setf order
                   (loop with rest = order
                         while rest
                         append (flet ((high-p (i) (>= (nth i levels) level)))
                                  (if (high-p (first rest))
                                      (let ((end (or (position-if-not #'high-p rest)
                                                     (length rest))))
                                        (prog1 (reverse (subseq rest 0 end))
                                          (setf rest (nthcdr end rest))))
                                      (list (pop rest)))))))
    order))

(defun bidi-line (string start end base align width)
  "The line from START to END of STRING, its line break included."
  (let* ((ranges (loop for (from . to) in (cluster-ranges (subseq string start end))
                       unless (find (char string (+ start from)) '(#\Newline #\Return))
                         collect (cons (+ start from) (+ start to))))
         (levels (levels (loop for (from) in ranges
                               collect (unicode-protocol:bidi-class (char string from)))
                         base))
         (wide (* 10 (length ranges)))
         (right-p (or (eq align :right) (eq align (if (eq base :rtl) :start :end))))
         (x (cond ((null width) 0)
                  ((eq align :center) (/ (- width wide) 2))
                  (right-p (- width wide))
                  (t 0))))
    (list start end x wide
          (loop for i in (visual-order levels)
                for left from x by 10
                collect (list (car (nth i ranges)) (cdr (nth i ranges)) left
                              (if (oddp (nth i levels)) :rtl :ltr))))))

(defmethod canvas:layout-text ((measurer bidi-measurer) string style width)
  (let ((base (getf style :direction :ltr)) (align (getf style :align :start)))
    (make-instance
     'bidi-layout
     :measurer measurer :string string :style style :wrap-width width
     :lines (loop for start = 0 then (1+ break)
                  for break = (position #\Newline string :start start)
                  collect (bidi-line string start (if break (1+ break) (length string))
                                     base align width)
                  while break))))

(defmethod canvas:text-layout-width ((layout bidi-layout))
  (reduce #'max (bidi-lines layout) :key #'fourth))
(defmethod canvas:text-layout-height ((layout bidi-layout)) (* 20 (length (bidi-lines layout))))
(defmethod canvas:text-layout-baseline ((layout bidi-layout)) 15)
(defmethod canvas:text-layout-lines ((layout bidi-layout))
  (loop for (start end x width) in (bidi-lines layout)
        for y from 0 by 20
        collect (list :start start :end end :x x :y y :width width :height 20
                      :baseline (+ y 15))))

(defmethod canvas:text-index-box ((layout bidi-layout) index)
  (loop with length = (length (canvas:text-layout-string layout))
        with base = (getf (canvas:text-layout-style layout) :direction :ltr)
        for (line . more) on (bidi-lines layout)
        for (start end x width cells) = line
        for y from 0 by 20
        when (or (< index end) (null more))
          do (let ((cell (find-if (lambda (cell) (and (<= (first cell) index)
                                                      (< index (second cell))))
                                  cells)))
               (assert (<= start index length))
               (return (if cell
                           (values (list (third cell) y 10 20) (fourth cell))
                           ;; a line break, or the end of the text
                           (values (list (if (eq base :rtl) x (+ x width)) y 0 20) base))))))

(defmethod canvas:text-index-at ((layout bidi-layout) x y)
  (let* ((lines (bidi-lines layout))
         (row (max 0 (min (floor y 20) (1- (length lines)))))
         (cells (fifth (nth row lines))))
    (if (null cells)
        (values (first (nth row lines)) nil)
        (let* ((cell (or (find-if (lambda (cell) (< x (+ 10 (third cell)))) cells)
                         (first (last cells))))
               (right-p (>= (- x (third cell)) 5)))
          (values (first cell) (if (eq (fourth cell) :rtl) (not right-p) right-p))))))
