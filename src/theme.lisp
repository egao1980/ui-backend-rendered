(in-package #:ui-backend-rendered)

;;; From a node to the theme: which component, variant and states a part has. The table is
;;; vocabulary.lisp; what depends on the state of a node is here.

(defun named-kind (class)
  "The keyword of the node class named CLASS when it has a row of its own."
  (and (symbolp class)
       (member (symbol-package class) (list (symbol-package 'ui:button)
                                            (symbol-package 'canvas:form)))
       (first (find (symbol-name class) +widgets+ :key #'first :test #'string=))))

(defparameter +node-classes+
  (let ((classes '()))
    (do-external-symbols (name (symbol-package 'ui:button) classes)
      (when (and (named-kind name) (find-class name nil)) (push name classes))))
  "The names of the node classes of ui-protocol that have a row.")

(defun nearest-class (class)
  "The nearest superclass of the node class named CLASS that has a row, or NIL. Of two with
nothing between them it is either."
  (when (and (symbolp class) (find-class class nil) (subtypep class 'ui:ui-node))
    (let ((above (remove-if-not (lambda (known) (subtypep class known)) +node-classes+)))
      (find-if (lambda (known)
                 (notany (lambda (other) (and (not (eq other known)) (subtypep other known)))
                         above))
               above))))

(defun widget-kind (class)
  "The keyword of the node class named CLASS, 'UI:BUTTON -> :BUTTON; also for the canvas
class of the same name. A subclass of a node class is what its nearest superclass with a row
is. NIL for anything else."
  (or (named-kind class) (named-kind (nearest-class class))))

;;; ---- rows given as data ----

(defun option-key (option)
  "The key of an element of :OPTIONS, (KEY . LABEL) or a string that is both."
  (if (consp option) (car option) option))

(defun option-label (option)
  (if (consp option) (cdr option) option))

(defun item-key (item)
  "The key of a row of a tree, (LABEL LEVEL EXPANDED [:KEY KEY] [:LEAF T])."
  (getf (cdddr item) :key))

;;; The data may be some of the rows only: :TOTAL says how many there are, and :OFFSET, the
;;; index of the first one given, or :INDICES, that of each, says which these are.

(defun given-rows (kind props)
  (getf props (ecase kind
                (:table :rows)
                (:tree :items)
                ((:listbox :combobox :select-input :radio-group) :options))))

(defun all-rows (kind props)
  "The number of rows, given or not."
  (let ((given (length (given-rows kind props))) (indices (getf props :indices)))
    (cond ((eq kind :table) given)
          (indices (max (or (getf props :total) 0) (1+ (first (last indices)))))
          (t (max (or (getf props :total) 0) (+ (or (getf props :offset) 0) given))))))

(defun row-datum (kind props index)
  "The row at INDEX as data, or NIL when it is not given."
  (let* ((indices (and (not (eq kind :table)) (getf props :indices)))
         (at (cond (indices (position index indices))
                   ((eq kind :table) index)
                   (t (- index (or (getf props :offset) 0))))))
    (when (and at (>= at 0))
      (nth at (given-rows kind props)))))

(defun given-index (props at)
  "The index of the row given as the one numbered AT."
  (if (getf props :indices)
      (nth at (getf props :indices))
      (+ at (or (getf props :offset) 0))))

(defun row-key (kind props index)
  "What :SELECTED holds for the row at INDEX, or NIL when the row is not given."
  (let ((row (row-datum kind props index)))
    (ecase kind
      (:table (or (first row) index))
      (:listbox (option-key row))
      (:tree (item-key row)))))

(defun row-number (kind props key)
  "The number of the row whose ROW-KEY is KEY, or NIL when no such row is given."
  (let ((at (position key (given-rows kind props) :test #'equal
                                                  :key (ecase kind
                                                         (:table #'first) (:listbox #'option-key) (:tree #'item-key))))
        (indices (getf props :indices)))
    (cond ((null at) nil)
          (indices (nth at indices))
          (t (+ at (or (getf props :offset) 0))))))

(defun row-record (kind props index)
  "(:RECORD . KEY) for the row at INDEX of a table with keys, which is its record wherever it stands;
NIL for every other row."
  (let ((keys (when (eq kind :table) (nthcdr index (getf props :row-keys)))))
    (when keys (cons :record (first keys)))))

(defun row-selected-p (kind props index)
  "True when the row at INDEX is selected; INDEX is NIL for no row in particular."
  (let ((key (and index (row-key kind props index))))
    (and key (member key (getf props :selected) :test #'equal) t)))

(defun active-tab (props)
  "The index of the active tab; the first when none is said to be."
  (or (position (getf props :active) (getf props :tabs) :key #'car :test #'equal) 0))

(defun sort-direction (props index)
  ":ASCENDING or :DESCENDING when the table is sorted by the column at INDEX, else NIL."
  (let ((name (getf (nth index (getf props :columns)) :name))
        (sort (getf props :sort)))
    (cond ((or (null name) (null sort)) nil)
          ((equal sort name) :ascending)
          ((equal sort (concatenate 'string "-" name)) :descending))))

;;; ---- states ----

(defun part-p (kind part)
  "True when widgets of KIND have PART."
  (and (assoc part (cddr (assoc kind +widgets+))) t))

(defun part-group (part)
  "The part that carries the states of PART: a field's text is as focused as its control."
  (case part
    ((:text :arrow :up :down) :control)
    (:box :option)
    (t part)))

(defun state-on-part-p (state part index)
  "True when STATE, T or (PART INDEX), is about the part PART INDEX. T is the whole node:
each part that is not one of a row."
  (cond ((null state) nil)
        ((eq state t) (null index))
        (t (and (eq (part-group (first state)) (part-group part))
                (eql (second state) index)))))

(defun part-selected-p (kind props part index)
  (case part
    (:box (if (eq kind :radio-group)
              (and (getf props :value)
                   (equal (option-key (nth index (getf props :options))) (getf props :value)))
              (and (getf props :checked) t)))
    (:tab (eql index (active-tab props)))
    (:header (and (sort-direction props index) t))
    (:row (row-selected-p kind props index))))

(defun row-off-p (props part index)
  "True for a part of a row that is not enabled itself."
  (and (member part '(:row :option :toggle)) (member index (getf props :off-rows)) t))

(defun disabled-p (props states &optional part index)
  "True when the node or something above it is not enabled, or its row at INDEX is not."
  (or (getf states :disabled) (not (getf props :enabled t)) (row-off-p props part index)))

(defun theme-variant (kind props states part index variant)
  "The variant of the part; VARIANT is what its row in the table says."
  (cond ((consp variant)
         (destructuring-bind (prop . rows) variant
           (or (second (assoc (getf props prop) rows)) :base)))
        ((and (eq part :hint) (getf props :error)) :error)
        ((and (eq part :divider) (getf props :on-change)) :resizable)
        ((and (eq kind :button) (getf states :primary)) :primary)
        ((and (eq kind :alert) (eq part :button) (eql index 0)) :primary)
        (t (or variant :base))))

(defun widget-theme (kind props states &optional (part :self))
  "The theme's component, its variant (:BASE for none) and the theme's states of PART, a
name or (NAME INDEX), of a widget: three values."
  (destructuring-bind (part &optional index) (if (consp part) part (list part))
    (destructuring-bind (&optional component variant)
        (rest (assoc part (cddr (assoc kind +widgets+))))
      (let ((component (if (and (eq component :button) (getf states :toolbar))
                           :toolbar-button
                           component))
            (entry-p (member component '(:field :checkbox :radio :slider))))
        (values component
                (theme-variant kind props states part index variant)
                (append
                 (when (disabled-p props states part index) '(:disabled))
                 (when (state-on-part-p (getf states :hover) part index) '(:hover))
                 (when (state-on-part-p (getf states :pressed) part index) '(:pressed))
                 (when (state-on-part-p (getf states :focused) part index) '(:focused))
                 (when (part-selected-p kind props part index) '(:selected))
                 (when (and entry-p (getf props :error)) '(:invalid))
                 (when (and entry-p (getf props :read-only)) '(:read-only))))))))

(defun part-look (context kind props states part &optional index)
  "The style of a part of a widget."
  (multiple-value-bind (component variant states)
      (widget-theme kind props states (list part index))
    (look context component :variant variant :states states)))
