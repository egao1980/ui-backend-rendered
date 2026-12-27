(in-package #:ui-backend-rendered)

;;; Rows the program did not mount. A list, a tree, a combobox and a collection may hold a
;;; window of their rows only (:TOTAL, :OFFSET, :INDICES). A row in view that is not mounted
;;; is a placeholder, and the program is asked for it with one :RANGE when the view rests.

(defparameter +range-rest+ (/ 1/4 2)
  "Seconds the rows in view stay the same before missing ones are asked for.")

;;; ---- which rows are in view ----

(defun index-in-parent (native)
  (first (find native (numbered-children (native-parent native)) :key #'second)))

(defun row-place (native number)
  "(PARENT INDEX MOUNTED) for the row of NATIVE numbered NUMBER."
  (let ((row (row-native native number)))
    (if row
        (list (native-parent row) (index-in-parent row) t)
        (destructuring-bind (start count parent index)
            (find-if (lambda (gap) (< -1 (- number (first gap)) (second gap)))
                     (row-table-gaps (rows-of native)))
          (declare (ignore count))
          (list parent (+ index (- number start)) nil)))))

(defun own-rows-in-view (backend native)
  "ROW-PLACE of each row in the viewport of a widget that draws its rows itself."
  (let* ((context (backend-context backend)) (viewport (native-viewport native))
         (count (row-table-total (rows-of native)))
         (step (if (eq (native-kind native) :combobox)
                   (nth-value 2 (option-viewport
                                 context
                                 (part-look context :combobox
                                            (widget-props (backend-run backend) native) '() :list)
                                 viewport count))
                   (row-height (native-kind native) context))))
    (multiple-value-bind (first end)
        (visible-rows (fourth viewport) step count (second (offset native)))
      (loop for number from first below end collect (row-place native number)))))

(defun collection-rows-in-view (backend native)
  (let ((visible (visible-part backend native)))
    (append (loop for (index child) in (numbered-children native)
                  when (and visible (native-rectangle child)
                            (meet visible (native-rectangle child)))
                    collect (list native index t))
            (loop for (index) in (missing-rows backend native)
                  collect (list native index nil)))))

(defun rows-in-view (backend native)
  "ROW-PLACE of each row of NATIVE that shows; NIL when all rows are mounted."
  (case (native-kind native)
    ((:listbox :tree :combobox)
     (when (and (native-viewport native) (row-table-gaps (rows-of native)))
       (own-rows-in-view backend native)))
    (:collection
     (when (and (native-rectangle native) (windowed-p native))
       (collection-rows-in-view backend native)))))

;;; ---- what to ask for ----

(defun rows-given (parent)
  "What changes when the program answers with other rows."
  (list (copy-list (native-children parent))
        (prop parent :offset) (prop parent :indices) (prop parent :total)))

(defun asked-p (parent low high)
  "True when the rows from LOW to HIGH were asked for and the program did not answer yet."
  (destructuring-bind (&optional offset count given) (view parent :asked)
    (and offset (<= offset low) (< high (+ offset count)) (equal given (rows-given parent)))))

(defun wanted-range (parent rows page)
  "(PARENT OFFSET COUNT) for ROWS, the places in view of rows of PARENT: these and a page
before and after them. NIL when nothing is to be asked; one that is disabled asks once it is
enabled."
  (let ((low (reduce #'min rows :key #'second)) (high (reduce #'max rows :key #'second)))
    (when (and (prop parent :on-range) (notevery #'third rows) (native-enabled-p parent)
               (not (asked-p parent low high)))
      (let ((offset (max 0 (- low page))))
        (list parent offset
              (- (min (+ high 1 page) (nth-value 1 (numbered-children parent))) offset))))))

(defun wanted-ranges (backend)
  (let ((ranges '()))
    (walk-stage
     (lambda (native)
       (let ((rows (rows-in-view backend native)))
         (dolist (parent (remove-duplicates (mapcar #'first rows)))
           (let ((range (wanted-range parent (remove parent rows :key #'first :test-not #'eq)
                                      (length rows))))
             (when range (push range ranges))))))
     (backend-stage backend))
    (nreverse ranges)))

(defun ask-range (backend parent offset count)
  (setf (view parent :asked) (list offset count (rows-given parent)))
  (send backend parent :range offset count))

;;; ---- when ----

(defun ask-ranges (backend)
  "The view has rested: ask for what is missing now."
  (let ((stage (backend-stage backend)))
    (setf (stage-range-timer stage) nil (stage-ranges stage) '())
    (loop for (parent offset count) in (wanted-ranges backend)
          when (mounted-p backend parent)
            do (ask-range backend parent offset count))))

(defun forget-ranges (backend)
  "Ask for nothing that was missed until now."
  (let ((stage (backend-stage backend)))
    (when (stage-range-timer stage)
      (ui:backend-cancel-scheduled backend (stage-range-timer stage)))
    (setf (stage-ranges stage) '() (stage-range-timer stage) nil)))

(defun watch-ranges (backend)
  "Expect the rows in view to be missed. Other ones than before begin a new rest."
  (let* ((stage (backend-stage backend)) (ranges (wanted-ranges backend)))
    (unless (equal ranges (stage-ranges stage))
      (forget-ranges backend)
      (when ranges
        (setf (stage-ranges stage) ranges
              (stage-range-timer stage)
              (ui:backend-schedule backend +range-rest+
                                   (lambda ()
                                     (with-stage (backend stage) (ask-ranges backend)))))))))

(defun ask-first-rows (backend tree item)
  "A lazy ITEM of TREE was opened: ask for two pages of its rows."
  (when (and (prop item :on-range) (null (native-children item)))
    (let ((count (* 2 (page-rows backend tree))))
      (ask-range backend item 0 (if (prop item :total)
                                    (min count (prop item :total))
                                    count)))))
