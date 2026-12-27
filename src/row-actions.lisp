(in-package #:ui-backend-rendered)

;;; Rows: the cursor, the selection, trees, columns and pages.

(defun row-total (backend native)
  (all-rows (native-kind native) (props-of backend native)))

(defun row-mark (kind props index)
  "What the row at INDEX is known by when the rows change: its record, or its key."
  (or (row-record kind props index) (row-key kind props index)))

(defun marked-number (kind props mark)
  "The number of the row with the ROW-MARK MARK, or NIL."
  ;; the key of a table's row is a number, so a list is a record
  (if (and (eq kind :table) (consp mark))
      (position (rest mark) (getf props :row-keys) :test #'equal)
      (row-number kind props mark)))

(defun follow-row (kind props index mark)
  "The number and the ROW-MARK now of the row that was number INDEX and had MARK, two values: by
its mark, and when it is gone the nearest number."
  (let ((total (all-rows kind props)))
    (if (or (null index) (zerop total))
        (values index mark)             ; its row may come back
        (flet ((mark-at (index) (when (< index total) (row-mark kind props index))))
          (let ((index (clamp (or (and mark (not (equal mark (mark-at index)))
                                       (marked-number kind props mark))
                                  index)
                              0 (1- total))))
            ;; a row that is not mounted says no key; it is the same one when it is again
            (values index (or (mark-at index) mark)))))))

(defun marked-row (backend native mark)
  "The number of the row MARK is on, or NIL: :ROW, the cursor, or :ROW-ANCHOR, where the
selection began. Both stay with their rows when the rows change."
  (let ((props (props-of backend native)) (kind (native-kind native)))
    (destructuring-bind (&optional known row-key anchor-key) (view native :row-places)
      (unless (eq props known)
        (setf (values (view native :row) row-key)
              (follow-row kind props (view native :row) row-key)
              (values (view native :row-anchor) anchor-key)
              (follow-row kind props (view native :row-anchor) anchor-key)
              (view native :row-places) (list props row-key anchor-key))))
    (view native mark)))

(defun mark-row (backend native mark index)
  "Put MARK on the row at INDEX."
  (marked-row backend native mark)
  (setf (view native mark) index
        (nth (if (eq mark :row) 1 2) (view native :row-places))
        (row-mark (native-kind native) (props-of backend native) index)))

(defun current-row (backend native)
  "The row the cursor is on; the first before it was moved. NIL when there are no rows."
  (when (plusp (row-total backend native))
    (or (marked-row backend native :row) 0)))

(defun show-row (backend native index)
  "Scroll NATIVE by the least that shows the row at INDEX."
  (when (native-viewport native)
    (destructuring-bind (x y width height) (native-viewport native)
      (declare (ignore height))
      (let ((row (row-height (native-kind native) (backend-context backend))))
        (destructuring-bind (from-x from-y) (offset native)
          (scroll-into-view backend native
                            (list (- x from-x) (- (+ y (* index row)) from-y) width row)))))))

(defun move-row (backend native index)
  "Put the cursor on the row at INDEX, held to the rows there are."
  (let ((total (row-total backend native)))
    (when (plusp total)
      (mark-row backend native :row (clamp index 0 (1- total)))
      (setf (view native :column) nil)
      (show-row backend native (view native :row)))))

(defun page-rows (backend native)
  "How many rows a page moves."
  (if (native-viewport native)
      (max 1 (1- (floor (fourth (native-viewport native))
                        (row-height (native-kind native) (backend-context backend)))))
      1))

(define-action (:row-next :row-previous :row-first :row-last :row-page-down :row-page-up)
    (backend native hit)
  (let ((row (current-row backend native)))
    (when row
      (move-row backend native
                (ecase action
                  (:row-next (1+ row))
                  (:row-previous (1- row))
                  (:row-first 0)
                  (:row-last (1- (row-total backend native)))
                  (:row-page-down (+ row (page-rows backend native)))
                  (:row-page-up (- row (page-rows backend native))))))))

;;; ---- the selection ----

(defun selection-mode (native)
  (or (prop native :selection-mode)
      (if (eq (native-kind native) :table) :none :single)))

(defun send-selection (backend native keys)
  (unless (equal keys (prop native :selected))
    (send backend native :select keys)))

(defun row-barred-p (backend native index)
  "True when the row or option at INDEX is disabled or not mounted, and so not for taking."
  (let ((props (props-of backend native)))
    (and (member (native-kind native) '(:listbox :tree :combobox))
         (or (member index (getf props :off-rows))
             (null (row-datum (native-kind native) props index)))
         t)))

(defun row-keys (backend native from to)
  "The keys of the rows from FROM to TO, both in it, in either order, that can be taken."
  (let* ((props (props-of backend native)) (off (getf props :off-rows))
         (indices (getf props :indices)) (first (min from to)) (last (max from to)))
    (flet ((key (index)
             (unless (member index off) (row-key (native-kind native) props index))))
      (remove nil (if indices
                      (loop for index in indices
                            when (<= first index last) collect (key index))
                      (loop for index from first to last collect (key index)))))))

(defun toggled-keys (backend native index)
  "The selection with the row at INDEX in it or out of it. Keys of rows that are not here,
those of another page, stay."
  (let* ((selected (prop native :selected))
         (key (first (row-keys backend native index index)))
         (here (row-keys backend native 0 (1- (row-total backend native))))
         (kept (if (member key selected :test #'equal)
                   (remove key selected :test #'equal)
                   (cons key selected))))
    (append (remove-if-not (lambda (each) (member each kept :test #'equal)) here)
            (remove-if (lambda (each) (member each here :test #'equal)) kept))))

(defun extend-to (backend native index)
  "Select from the row where the selection began to the one at INDEX."
  (let ((from (or (marked-row backend native :row-anchor) (current-row backend native))))
    (move-row backend native index)
    (mark-row backend native :row-anchor from)
    (ecase (selection-mode native)
      (:none)
      (:single (let ((keys (row-keys backend native (view native :row) (view native :row))))
                 (when keys (send-selection backend native keys))))
      (:multiple (send-selection backend native
                                 (row-keys backend native from (view native :row)))))))

(define-action (:select) (backend native hit)
  (let ((row (if hit (hit-index hit) (current-row backend native)))
        (mode (selection-mode native)))
    (when (and row (< row (row-total backend native)))
      (if (and hit (eq mode :multiple) (member :shift (hit-modifiers hit)))
          (extend-to backend native row)
          (progn
            (move-row backend native row)
            (mark-row backend native :row-anchor row)
            (cond ((eq mode :none))
                  ((and (eq mode :multiple)
                        (or (null hit) (member :control (hit-modifiers hit))))
                   (send-selection backend native (toggled-keys backend native row)))
                  (t (send-selection backend native (row-keys backend native row row)))))))))

(define-action (:extend-next :extend-previous) (backend native hit)
  (let ((row (current-row backend native)))
    (when row
      (extend-to backend native (if (eq action :extend-next) (1+ row) (1- row))))))

(define-action (:select-all) (backend native hit)
  (when (and (eq (selection-mode native) :multiple) (plusp (row-total backend native)))
    (send-selection backend native
                    (row-keys backend native 0 (1- (row-total backend native))))))

(define-action (:activate) (backend native hit)
  (let ((row (if hit (hit-index hit) (current-row backend native))))
    (when (and row (< row (row-total backend native)))
      (move-row backend native row)
      (send backend native :activate (first (row-keys backend native row row))))))

;;; ---- a tree ----

(defun toggle-item (backend native row open)
  "Open or close the item in ROW of a tree. The event is the item's own."
  (let ((item (row-native native row)))
    (when (and item (native-enabled-p item)
               (opens-p item)
               (not (eq (and (prop item :expanded) t) open)))
      (send backend item :toggle open)
      (when open (ask-first-rows backend native item))
      (touch item)
      t)))

(define-action (:toggle-row) (backend native hit)
  (let ((item (row-native native (hit-index hit))))
    (toggle-item backend native (hit-index hit) (not (prop item :expanded)))))

(define-action (:expand) (backend native hit)
  (let* ((row (current-row backend native)) (item (and row (row-native native row))))
    (when item
      (cond ((not (prop item :expanded)) (toggle-item backend native row t))
            ((some #'native-visible-p (native-children item))
             (move-row backend native (1+ row)))))))

(define-action (:collapse) (backend native hit)
  (let* ((row (current-row backend native)) (table (rows-of native))
         (item (and row (row-native native row))))
    (when item
      (if (prop item :expanded)
          (toggle-item backend native row nil)
          (let ((parent (position (native-parent item) (row-table-natives table))))
            (when parent
              (move-row backend native (nth parent (row-table-indices table)))))))))

;;; ---- the columns and pages of a table ----

(define-action (:column-next :column-previous) (backend native hit)
  (let ((count (length (prop native :columns))))
    (when (plusp count)
      (setf (view native :column)
            (next-index (view native :column) (if (eq action :column-next) 1 -1) count)))))

(define-action (:sort) (backend native hit)
  (let* ((index (if hit (hit-index hit) (or (view native :column) 0)))
         (column (nth index (prop native :columns)))
         (name (getf column :name)))
    (when (and name (getf column :sortable))
      (send backend native :sort
            (if (eq (sort-direction (props-of backend native) index) :ascending)
                (concatenate 'string "-" name)
                name)))))

(define-action (:page-next :page-previous) (backend native hit)
  (let* ((page (or (prop native :page) 1))
         (next (clamp (if (eq action :page-next) (1+ page) (1- page))
                      1 (or (prop native :page-count) 1))))
    (unless (= page next)
      (send backend native :page next))))
