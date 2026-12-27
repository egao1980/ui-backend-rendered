(in-package #:ui-backend-rendered)

;;; The native tree: what the ops of ui-protocol build. A native holds what the program
;;; gave (props), what the user did to it (view) and where it stands.

(defparameter +typed-kinds+ (remove :date-input +text-kinds+)
  "The fields that take typed text.")

(defstruct (native (:copier nil))
  "A mounted node."
  (handle 0 :read-only t)
  (class nil :read-only t)              ; the node class's name
  (kind nil :read-only t)
  (node nil)                            ; the node of the program, for its name and its role
  (props '())                           ; an alist, in the order of the ops
  (secrecy nil)                         ; UI:UI-NODE-SECRECY of it: :OWN, :INSIDE or NIL
  (parent nil)
  (children '())
  (tick 0)                              ; counts the changes of what it shows
  (plist nil)                           ; WIDGET-PROPS, NIL when it must be made again
  (table nil)                           ; its ROW-TABLE, NIL when it must be made again
  (view '())
  ;; view state: a plist of :SCROLL (X Y), :ROW, :ROW-ANCHOR, :ROW-PLACES, :COLUMN, :OPTION,
  ;; :ANCHOR, :CARET, :BUTTON, :PATH, :STRIP, :STRIP-SHOWS, :ASKED. It lives as long as the node.
  (given '())                           ; states its container gives: :LABEL-WIDTH :TOOLBAR
  (path nil)                            ; of its box; NIL when it has none
  (viewport-path nil)                   ; of the box that scrolls its children, or NIL
  (rectangle nil)                       ; in the window, scrolled, not clipped
  (viewport nil)
  (extent nil)                          ; (WIDTH HEIGHT) of what is in the viewport
  (list nil)                            ; the rectangle of an open menu's list
  (strip nil)                           ; how far tabs can be scrolled that do not fit, or NIL
  (moved nil)                           ; when a drawing was told a move last
  (unread nil)                          ; an alert: :NEW until its question was drawn, :ANSWERED until
  ; the program has handled the answer
  (picture nil)
  (account nil))                        ; its ACCOUNT for assistive clients, NIL until one asks

(defmethod print-object ((native native) stream)
  (print-unreadable-object (native stream :type t)
    (format stream "~S ~D" (native-kind native) (native-handle native))))

(defun prop (native name &optional default)
  "The prop NAME of NATIVE as the program gave it, DEFAULT when it is absent."
  (let ((cell (assoc name (native-props native))))
    (if cell (cdr cell) default)))

(defun view (native name)
  (getf (native-view native) name))

(defun (setf view) (value native name)
  (setf (getf (native-view native) name) value))

(defun touch (native)
  "What NATIVE shows changed. Rows are drawn by the widget they are in, so it changed too."
  (loop for each = native then (native-parent each)
        while each
        do (incf (native-tick each))
           (setf (native-plist each) nil
                 (native-table each) nil)
        while (member (native-kind each) '(:option :tree-item))))

(defun set-prop (native name value)
  (let ((cell (assoc name (native-props native))))
    (if cell
        (setf (cdr cell) value)
        (setf (native-props native) (append (native-props native) (list (cons name value)))))
    (touch native)
    value))

;;; ---- the tree ----

(defun ancestor (native kinds)
  "The nearest native of KINDS above NATIVE, or NIL."
  (loop for each = (native-parent native) then (native-parent each)
        while each
        when (member (native-kind each) kinds) return each))

(defun native-visible-p (native)
  (prop native :visible t))

(defun native-enabled-p (native)
  "True when NATIVE and all above it are enabled."
  (loop for each = native then (native-parent each)
        while each always (prop each :enabled t)))

(defun hears-p (native event)
  "True when the program gave NATIVE a handler for EVENT."
  (and (native-node native) (ui:node-handler (native-node native) event) t))

(defun walk (function native)
  "Call FUNCTION on NATIVE and all below it, a parent before its children."
  (funcall function native)
  (dolist (child (native-children native))
    (walk function child)))

;;; ---- rows ----

(defstruct (row-table (:copier nil))
  "The rows of a list, a tree or a combobox. A row has the number it has among all rows, also
of those the program did not mount."
  (natives '() :read-only t)            ; the mounted ones, in their order
  (indices '() :read-only t)            ; the number of each
  (total 0 :read-only t)                ; of all rows
  (off '() :read-only t)                ; the numbers of those that are not enabled
  (gaps '() :read-only t))              ; (NUMBER COUNT PARENT INDEX): rows not mounted, the
; first being at INDEX in PARENT

(defun ranged-p (native)
  "True when the children of NATIVE are some of the rows it has."
  (or (prop native :on-range) (prop native :indices)
      (plusp (or (prop native :offset) 0))
      (> (or (prop native :total) 0) (length (native-children native)))))

(defun numbered-children (native)
  "((INDEX CHILD)...) and the number of all rows, two values. When the children are some of
more rows a hidden one is among them: it is mounted, so it is not missing."
  (let ((children (native-children native)))
    (if (ranged-p native)
        (let ((indices (or (prop native :indices)
                           (loop for nil in children
                                 for index from (or (prop native :offset) 0)
                                 collect index))))
          (values (mapcar #'list indices children)
                  (max (or (prop native :total) 0)
                       (if indices (1+ (first (last indices))) 0))))
        (let ((shown (remove-if-not #'native-visible-p children)))
          (values (loop for child in shown for index from 0 collect (list index child))
                  (length shown))))))

(defun placed-children (native)
  "NUMBERED-CHILDREN by their place: a hidden one has none, and those after it close up."
  (let ((hidden 0))
    (multiple-value-bind (rows total) (numbered-children native)
      (let ((placed (loop for (index child) in rows
                          if (native-visible-p child)
                            collect (list (- index hidden) child)
                          else
                            do (incf hidden))))
        (values placed (- total hidden))))))

(defun opens-p (item)
  "True when an item of a tree has rows, or the program may give it some."
  (or (native-children item) (prop item :on-toggle)
      (and (prop item :on-range) (not (eql (prop item :total) 0)))))

(defun make-rows (native)
  "The ROW-TABLE of NATIVE: its options, or the items of a tree that are in no closed one."
  (let ((natives '()) (indices '()) (off '()) (gaps '()) (number 0))
    (labels ((add (parent enabled)
               (multiple-value-bind (rows count) (numbered-children parent)
                 (let ((next 0))
                   (flet ((skip-to (index)
                            (when (< next index)
                              (push (list number (- index next) parent next) gaps)
                              (incf number (- index next)))))
                     (loop for (index child) in rows
                           for child-enabled = (and enabled (prop child :enabled t))
                           do (skip-to index)
                              (setf next (1+ index))
                           when (native-visible-p child)
                             do (push child natives)
                                (push number indices)
                                (unless child-enabled (push number off))
                                (incf number)
                                (when (and (eq (native-kind child) :tree-item)
                                           (prop child :expanded))
                                  (add child child-enabled)))
                     (skip-to count))))))
      (when (member (native-kind native) '(:listbox :combobox :tree))
        (add native t)))
    (make-row-table :natives (nreverse natives) :indices (nreverse indices) :total number
                    :off (nreverse off) :gaps (nreverse gaps))))

(defun rows-of (native)
  (or (native-table native) (setf (native-table native) (make-rows native))))

(defun row-native (native index)
  "The native of the row at INDEX, or NIL when it is not mounted."
  (let* ((table (rows-of native)) (indices (row-table-indices table)))
    (if (= (length indices) (row-table-total table))
        (nth index (row-table-natives table))
        (let ((at (position index indices)))
          (and at (nth at (row-table-natives table)))))))

(defun row-widget (native)
  "The widget that draws NATIVE when it is a row, else NATIVE."
  (if (member (native-kind native) '(:option :tree-item))
      (ancestor native '(:listbox :tree :combobox))
      native))

(defun row-path (run native)
  "The keys from the tree NATIVE is an item of down to NATIVE."
  (let ((keys '()))
    (loop for each = native then (native-parent each)
          while (eq (native-kind each) :tree-item)
          do (push (ui:ui-handle-key run (native-handle each)) keys))
    keys))

(defun shown-prop (native name)
  "The prop NAME of NATIVE as a text that shows. The options of a secret combobox are what the
person chooses from, as those of a select."
  (let ((secret (case (native-secrecy native)
                  (:own t)
                  (:inside (not (and (eq name :label) (eq (native-kind native) :option)
                                     (eq (native-kind (row-widget native)) :combobox)))))))
    (shown-of (when secret '(:a11y (:secret t))) (prop native name))))

(defun row-props (run native)
  "The rows of NATIVE as data. The numbers are said when not all rows are mounted; what the
program says of its own children is not what a widget needs."
  (let* ((table (rows-of native)) (natives (row-table-natives table))
         (some-p (/= (length natives) (row-table-total table))))
    (list* :indices (and some-p (row-table-indices table))
           :total (and some-p (row-table-total table))
           :offset nil
           :off-rows (row-table-off table)
           (if (eq (native-kind native) :tree)
               (list :items
                     (loop for row in natives
                           for path = (row-path run row)
                           collect (list (shown-prop row :label) (length path) (prop row :expanded)
                                         :key path
                                         :leaf (not (opens-p row)))))
               (list :options
                     (loop for row in natives
                           collect (cons (ui:ui-handle-key run (native-handle row))
                                         (shown-prop row :label))))))))

(defun host-chord (host chord)
  "The chord of a key press that CHORD, as a program writes it, stands for on HOST, or NIL."
  (let ((chord (and chord (canvas:key-chord-p chord))))
    (and chord (canvas:resolve-key-chord chord (host-platform host)))))

(defstruct (composition (:copier nil))
  "What an input method shows in a field."
  native text start length
  (shown nil))                          ; (TEXT LOW HIGH . COMPOSED): made once, measured once

(defmethod print-object ((composition composition) stream)
  ;; without its text, which may be a secret
  (print-unreadable-object (composition stream :type t :identity t)))

(defun widget-props (run native)
  "The props of NATIVE as a widget takes them: a plist, with its rows as data. What is secret
by a node above it says so itself."
  (or (native-plist native)
      (setf (native-plist native)
            (append
             (when (native-secrecy native) (list :a11y '(:secret t)))
             (when (member (native-kind native) '(:listbox :combobox :tree))
               (row-props run native))
             (loop with host = (rendered-backend-host (ui:ui-run-backend run))
                   for (name . value) in (native-props native)
                   collect name
                   collect (if (and value (eq name :shortcut)) (or (host-chord host value) value) value))))))

(defun key-path (run native)
  "The keys from the root down to NATIVE."
  (let ((keys '()))
    (loop for each = native then (native-parent each)
          while each
          do (push (ui:ui-handle-key run (native-handle each)) keys))
    keys))
