(in-package #:ui-backend-rendered)

;;; The parts of widgets that are nodes of the tree: rows, options, tabs, cells, buttons. They stand
;;; where the widget draws them; of rows there are those that show and one more at each edge, so
;;; that a client can always go on to the next.

(defgeneric voices-inside (kind backend native props natives)
  (:documentation "What stands right below a widget of KIND, in the order of the tree: the voices of
its parts, and NATIVES, the nodes of the program.")
  (:method (kind backend native props natives)
    (declare (ignore kind backend native props))
    natives))

(defmacro define-voices (kinds (backend native props natives) &body body)
  "The VOICES-INSIDE widgets of KINDS."
  `(progn
     ,@(loop for kind in kinds
             collect `(defmethod voices-inside ((kind (eql ,kind)) ,backend ,native ,props ,natives)
                        (declare (ignorable ,backend ,native ,props ,natives))
                        ,@body))))

(defun distinct-keys (keys)
  "KEYS, and for one that was there before (KEY NUMBER), the second being 1."
  (let ((counts (make-hash-table :test 'equal)))
    (loop for key in keys
          for count = (gethash key counts 0)
          do (setf (gethash key counts) (1+ count))
          collect (if (zerop count) key (list key count)))))

(defun parts-of (backend native &rest names)
  "The rows (PART INDEX RECTANGLE) of the parts NAMES as they show."
  (remove-if-not (lambda (row) (member (first row) names)) (native-parts backend native)))

(defun click-part (backend native part index label rectangle &key off)
  "The voice of a button that is a part of NATIVE."
  (part-voice backend native part index
              (list :label label :bounds (pixels backend rectangle)
                    :disabled (or off (not (native-enabled-p native)))
                    :actions (offered-actions backend native part :off off))))

(defun text-part (backend native part index text rectangle &key (property :value))
  "The voice of a part of NATIVE that is a text."
  (part-voice backend native part index
              (list property text :bounds (pixels backend rectangle)
                    :actions (offered-actions backend native part))))

;;; ---- rows ----

(defun row-rectangle (viewport pitch index offset)
  (destructuring-bind (x y width height) viewport
    (declare (ignore height))
    (list x (- (+ y (* index pitch)) offset) width pitch)))

(defun rows-near (viewport pitch count offset)
  "(INDEX RECTANGLE) for the rows that show in VIEWPORT, PITCH apart, and one more at each edge."
  (multiple-value-bind (first end) (visible-rows (fourth viewport) pitch count offset)
    (loop for index from (max 0 (1- first)) below (min count (1+ end))
          collect (list index (row-rectangle viewport pitch index offset)))))

(defun rows-scrolled-p (native)
  "True when the rows NATIVE draws are in something that can scroll, NATIVE or what it is in."
  (or (scrolls-p native) (scrolled-p native)))

(defun row-voice (backend native props part index rectangle
                  &key (scrolled (rows-scrolled-p native)) (position index) size below)
  "The voice of the row at INDEX of NATIVE, which is a node of the program: it has that node's id,
and is a PART for a pointer. NIL for a row that is not mounted, or hidden. POSITION is its place in
its group. SIZE is how many rows are right below it, and BELOW makes the voices of those."
  (let ((row (row-native native index)))
    (when (and row (not (a11y row :hidden)))
      (let* ((name (told-name backend row)) (role (told-role row name)) (id (native-id backend row)))
        (new-voice backend id role
                   (in-order
                    (append (unless (native-secrecy row)
                              (list* :size-of-set size
                                     (row-properties native props part index position)))
                            (shared-properties backend row role name rectangle
                                               :scrolled scrolled)))
                   :native native :part part :index index
                   ;; what is merged into its name is no node
                   :inside (when (and below (not (a11y row :merge))) (funcall below)))))))

(defun row-properties (native props part index &optional (position index))
  (let ((kind (native-kind native)))
    (append (list :position-in-set position)
            (cond ((eq part :option) (list :selected (eql index (value-index props))))
                  ((not (eq (selection-mode native) :none))
                   (list :selected (and (row-selected-p kind props index) t))))
            (when (eq kind :tree) (list :level (1- (second (row-datum kind props index))))))))

(define-voices (:listbox) (backend native props natives)
  (when (native-viewport native)
    (loop for (index rectangle)
            in (rows-near (native-viewport native) (row-height :listbox (backend-context backend))
                          (all-rows :listbox props) (second (offset native)))
          for voice = (row-voice backend native props :row index rectangle)
          when voice collect voice)))

(defun told-items (backend native props)
  "(ITEM INDEX RECTANGLE) of the items of the tree NATIVE a client is told of, in their order: those
near what shows, and the ones these are in, which may be scrolled away."
  (let* ((table (rows-of native)) (viewport (native-viewport native))
         (pitch (row-height :tree (backend-context backend))) (offset (second (offset native)))
         (told (loop for (index rectangle) in (rows-near viewport pitch (all-rows :tree props) offset)
                     for item = (row-native native index)
                     when item collect (list item index rectangle))))
    (loop for (item) in told
          do (loop for parent = (native-parent item) then (native-parent parent)
                   until (or (eq parent native) (assoc parent told))
                   do (let ((index (nth (position parent (row-table-natives table))
                                        (row-table-indices table))))
                        (push (list parent index (row-rectangle viewport pitch index offset))
                              told))))
    (sort told #'< :key #'second)))

(define-voices (:tree) (backend native props natives)
  (when (native-viewport native)
    (let ((told (told-items backend native props)) (scrolled (rows-scrolled-p native)))
      (labels ((size (item)
                 (when (and (prop item :expanded) (opens-p item))
                   (nth-value 1 (placed-children item))))
               (below (parent)
                 (loop with placed = (placed-children parent) ; in the order of TOLD
                       for (item index rectangle) in told
                       for voice = (when (eq (native-parent item) parent)
                                     (setf placed (member item placed :key #'second))
                                     (let ((item item))
                                       (row-voice backend native props :row index rectangle
                                                  :scrolled scrolled
                                                  :position (first (first placed)) :size (size item)
                                                  :below (lambda () (below item)))))
                       when voice collect voice)))
        (below native)))))

;;; ---- the list of a field ----

(defun option-voice (backend native props index rectangle key)
  "The voice of an option in the open list: of a combobox it is a node of the program, of a select a
part that goes by KEY."
  (if (eq (native-kind native) :combobox)
      (row-voice backend native props :option index rectangle :scrolled t)
      (part-voice backend native :option index
                  (append (list :label (shown (option-label (row-datum :select-input props index)))
                                :bounds (pixels backend rectangle)
                                :actions (offered-actions backend native :option :scrolled t))
                          (row-properties native props :option index))
                                 :key key)))

(defun list-voice (backend native props)
  "The voice of the open list of options of NATIVE, a select or a combobox."
  (let* ((context (backend-context backend)) (kind (native-kind native))
         (count (all-rows kind props))
         (keys (when (eq kind :select-input)
                 (distinct-keys (mapcar #'option-key (getf props :options))))))
    (multiple-value-bind (viewport extent step)
        (option-viewport context (part-look context kind props '() :list) (native-list native) count)
      (declare (ignore extent))
      (part-voice backend native :list nil
                  (append (list :label (told-name backend native)
                                :bounds (pixels backend (native-list native))
                                :clips-children t :size-of-set count
                                :actions (scroll-actions backend native))
                          (scroll-properties backend native))
                                 :inside (loop for (index (x y width))
                                                 in (rows-near viewport step count (second (offset native)))
                                               for voice = (option-voice backend native props index
                                                                         (list x y width
                                                                               (metric context :control))
                                                                         (nth index keys))
                                               when voice collect voice)))))

(defun open-list-voices (backend native props)
  (when (and (open-list-p backend native) (native-list native))
    (list (list-voice backend native props))))

(define-voices (:select-input) (backend native props natives)
  (open-list-voices backend native props))

;;; ---- fields of text ----

(define-voices (:text-input :textarea :number-input :date-input) (backend native props natives)
  (run-voices backend native))

(define-voices (:combobox) (backend native props natives)
  (append (run-voices backend native) (open-list-voices backend native props)))

;;; ---- one of several ----

(define-voices (:radio-group) (backend native props natives)
  (loop with options = (getf props :options)
        with keys = (distinct-keys (mapcar #'option-key options))
        for (nil index rectangle) in (parts-of backend native :option)
        for option = (nth index options)
        collect (part-voice backend native :option index
                            (list :label (shown (option-label option))
                                  :bounds (pixels backend rectangle)
                                  :disabled (not (native-enabled-p native))
                                  :toggled (toggled (eql index (value-index props)))
                                  :position-in-set index
                                  :actions (offered-actions backend native :option))
                            :key (nth index keys))))

(define-voices (:tabs) (backend native props natives)
  (let ((tabs (getf props :tabs)))
    (append
     (loop with keys = (distinct-keys (mapcar #'car tabs))
           for (nil index rectangle) in (parts-of backend native :tab)
           collect (part-voice backend native :tab index
                               (list :label (shown (cdr (nth index tabs)))
                                     :bounds (pixels backend rectangle)
                                     :disabled (not (native-enabled-p native))
                                     :selected (eql index (active-tab props))
                                     :position-in-set index
                                     :actions (offered-actions backend native :tab))
                               :key (nth index keys)))
     (loop for (nil index rectangle) in (parts-of backend native :pane)
           collect (part-voice backend native :pane index
                               (list :label (shown (cdr (nth (active-tab props) tabs)))
                                     :bounds (pixels backend rectangle)
                                     :actions (offered-actions backend native :pane))
                               :inside natives)))))

;;; ---- tables ----

(defun header-voices (backend native props header edges)
  "The row of headers of a table, that stands in HEADER."
  (let* ((columns (getf props :columns))
         (keys (distinct-keys (loop for column in columns collect (getf column :name))))
         (cells (loop for (left right) on edges
                      while right
                      for column in columns
                      for key in keys
                      for index from 0
                      collect (part-voice
                               backend native :header index
                               (list :label (shown (getf column :header))
                                     :bounds (pixels backend (list left (second header) (- right left)
                                                                   (fourth header)))
                                     :disabled (not (native-enabled-p native))
                                     :sort-direction (sort-direction props index)
                                     :row-index 0 :column-index index
                                     :actions (offered-actions backend native :header
                                                               :off (not (getf column :sortable))))
                               :key key))))
    (when cells
      (list (part-voice backend native :headers nil
                        (list :bounds (pixels backend header) :row-index 0
                              :actions (offered-actions backend native :headers))
                        :inside cells)))))

(defun cell-voices (backend native index record values rectangle edges)
  "The cells of the row at INDEX of a table, above the line the row ends with. They go by the key of
its RECORD when it has one."
  (destructuring-bind (x y width height) rectangle
    (declare (ignore x width))
    (loop with line = (metric (backend-context backend) :line-width)
          for (left right) on edges
          while right
          for value in values
          for column from 0
          collect (part-voice backend native :cell (list index column)
                              (list :label (shown value)
                                    :bounds (pixels backend (list left y (- right left) (- height line)))
                                    :row-index (1+ index) :column-index column
                                    :actions (offered-actions backend native :cell
                                                              :scrolled (rows-scrolled-p native)))
                              ;; the key last, for the hash of a list is of its first few levels
                                             :key (if record (cons column (rest record)) (list index column))))))

(defun row-name (cells)
  "The name of a row of a table with CELLS, voices: their texts, joined. A client makes none from
what is below a row. A cell with no text gives nothing."
  (format nil "~{~A~^, ~}" (loop for cell in cells
                                 for text = (getf (third (voice-node cell)) :label)
                                 when text collect text)))

(defun forget-records (native props columns)
  "Let the ids of rows and cells go whose records the table NATIVE no longer has, once they are more
than those it has."
  (let ((keys (getf props :row-keys)) (parts (account-parts (account-of native))))
    (when (and keys parts
               (> (hash-table-count parts) (+ 100 (* 2 (length keys) (1+ columns)))))
      (let ((known (make-hash-table :test 'equal)))
        (dolist (key keys) (setf (gethash key known) t))
        (loop for name being the hash-keys of parts
              unless (or (not (member (first name) '(:row :cell)))
                         (and (consp (rest name)) (gethash (cddr name) known)))
                do (remhash name parts))))))

(defun table-row-voices (backend native props edges)
  (forget-records native props (length (rest edges)))
  (loop for (index rectangle)
          in (rows-near (native-viewport native) (row-height :table (backend-context backend))
                        (length (getf props :rows)) (second (offset native)))
        for record = (row-record :table props index)
        for cells = (cell-voices backend native index record (rest (nth index (getf props :rows)))
                                 rectangle edges)
        collect (part-voice backend native :row index
                            (append (list :label (row-name cells)
                                          :bounds (pixels backend rectangle) :row-index (1+ index)
                                          :disabled (not (native-enabled-p native))
                                          :actions (offered-actions backend native :row
                                                                    :scrolled (rows-scrolled-p native)))
                                    (row-properties native props :row index))
                                           :key (or record index) :inside cells)))

(defun empty-table-voices (backend native props)
  (unless (blank-p (getf props :empty))
    (destructuring-bind (x y width height) (native-viewport native)
      (declare (ignore height))
      (list (text-part backend native :empty nil (shown (getf props :empty))
                       (list x y width (row-height :table (backend-context backend))))))))

(defun pager-voices (backend native props)
  (let ((page (or (getf props :page) 1)) (count (getf props :page-count)))
    (loop for (part nil rectangle) in (parts-of backend native :previous :pager :next)
          collect (ecase part
                    (:previous (click-part backend native part nil "Previous" rectangle
                                           :off (<= page 1)))
                    (:pager (text-part backend native part nil (format nil "~D / ~D" page count)
                                       rectangle))
                    (:next (click-part backend native part nil "Next" rectangle
                                       :off (>= page count)))))))

(define-voices (:table) (backend native props natives)
  (let* ((context (backend-context backend))
         (header (nth-value 2 (table-bands props (native-rectangle native) context)))
         (edges (column-edges context props (first header) (third header))))
    (append (header-voices backend native props header edges)
            (if (getf props :rows)
                (table-row-voices backend native props edges)
                (empty-table-voices backend native props))
            (pager-voices backend native props))))

;;; ---- lines and pairs ----

(define-voices (:code-block) (backend native props natives)
  (let* ((context (backend-context backend)) (lines (code-lines context props))
         (row (row-height :code-block context)) (viewport (native-viewport native)))
    (multiple-value-bind (x top width)
        (code-room context (part-look context :code-block props '() :self) viewport
                   (first (native-extent native)) (second (offset native)) (first (offset native)))
      (loop for (index (nil y)) in (rows-near (list x (second viewport) width (fourth viewport)) row
                                              (length lines) (- (second viewport) top))
            for line = (nth index lines)
            unless (blank-p line)
              collect (part-voice backend native :line index
                                  (list :value line :bounds (pixels backend (list x y width row))
                                        :actions (offered-actions backend native :line
                                                                  :scrolled (rows-scrolled-p native))))))))

(define-voices (:kv-list) (backend native props natives)
  (loop for (part index rectangle) in (parts-of backend native :key :value)
        for pair = (nth index (getf props :pairs))
        collect (text-part backend native part index
                           (shown (if (eq part :key) (pair-key pair) (pair-value pair)))
                           rectangle :property :label)))

;;; ---- containers ----

(define-voices (:card) (backend native props natives)
  (append natives
          (loop for (part index rectangle) in (parts-of backend native :footer)
                collect (text-part backend native part index (shown (getf props :footer)) rectangle))))

(define-voices (:split) (backend native props natives)
  (let ((divider
          (loop for (part index rectangle) in (parts-of backend native :divider)
                collect (part-voice
                         backend native part index
                         (append (numbers (split-position props) 1 (1- 100) 1)
                                 (list :bounds (pixels backend rectangle)
                                       :disabled (not (native-enabled-p native))
                                       :actions (offered-actions backend native part
                                                                 :off (not (resizable-p native)))))))))
    (append (subseq natives 0 (min 1 (length natives))) divider (rest natives))))

;;; ---- surfaces ----

(define-voices (:menu) (backend native props natives)
  (cond ((float-p native) natives)
        ((menu-open-p backend native)
         (list (part-voice backend native :list nil
                           (append (list :label (told-name backend native)
                                         :bounds (pixels backend (native-list native)))
                                   (unless (native-secrecy native)
                                     (list* :actions (scroll-actions backend native)
                                            (scroll-properties backend native))))
                           :inside natives)))))

(defun button-voices (backend native labels)
  "The buttons of an alert with LABELS."
  (loop for (part index rectangle) in (parts-of backend native :button)
        for label in labels
        collect (click-part backend native part index (shown label) rectangle)))

(define-voices (:alert) (backend native props natives)
  (append (loop for (part index rectangle) in (parts-of backend native :message)
                collect (text-part backend native part index (shown (getf props :text)) rectangle))
          (button-voices backend native (mapcar #'car (alert-buttons props)))
          natives))

(define-voices (:file-chooser) (backend native props natives)
  (let ((runs (run-voices backend native)))
    (append
     (list (part-voice backend native :control nil
                       (list :label (told-name backend native)
                             :bounds (pixels backend (control-of backend native))
                             :disabled (not (native-enabled-p native))
                             :actions (offered-actions backend native :control)
                             :text-selection (text-selection backend native))
                       :inside runs))
     (loop for (part nil label) in (chooser-parts)
           for (nil index rectangle) = (first (parts-of backend native part))
           collect (click-part backend native part index label rectangle))
     natives)))

;;; ---- secrets ----

(defun told-buttons (backend native props)
  "The labels of the buttons of a secret alert, as far as ui-protocol tells them."
  (if (getf props :buttons)
      (let ((told (ui:ui-told-prop (backend-run backend) (native-handle native)
                                   :buttons (getf props :buttons))))
        (when (consp told) (mapcar #'car told)))
      (mapcar #'car (alert-buttons props))))

(defun secret-voices (backend native props natives)
  "What a client is told is below a secret: the nodes of the program, which are secret too, and no
part made from what it holds."
  (cond ((secret-field-p native) '())
        ((eq (native-kind native) :alert)
         (append (button-voices backend native (told-buttons backend native props)) natives))
        ((member (native-kind native) '(:menu :listbox :tree))
         (voices-inside (native-kind native) backend native props natives))
        (t natives)))
