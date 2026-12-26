(in-package #:ui-backend-rendered)

;;; The native tree: what the ops of ui-protocol build. A native holds what the program
;;; gave (props), what the user did to it (view) and where it stands.

(defstruct (native (:copier nil))
  "A mounted node."
  (handle 0 :read-only t)
  (class nil :read-only t)              ; the node class's name
  (kind nil :read-only t)
  (props '())                           ; an alist, in the order of the ops
  (parent nil)
  (children '())
  (tick 0)                              ; counts the changes of what it shows
  (plist nil)                           ; WIDGET-PROPS, NIL when it must be made again
  ;; view state: a plist of :SCROLL (X Y), :ROW, :ROW-ANCHOR, :COLUMN, :OPTION, :ANCHOR,
  ;; :CARET, :BUTTON, :PATH. It lives as long as the node.
  (view '())
  ;; set by the layout
  (given '())                           ; states its container gives: :LABEL-WIDTH :TOOLBAR
  (path nil)                            ; of its box; NIL when it has none
  (viewport-path nil)                   ; of the box that scrolls its children, or NIL
  (rectangle nil)                       ; in the window, scrolled, not clipped
  (viewport nil)
  (extent nil)                          ; (WIDTH HEIGHT) of what is in the viewport
  (list nil)                            ; the rectangle of an open menu's list
  (picture nil))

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
           (setf (native-plist each) nil)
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

(defun walk (function native)
  "Call FUNCTION on NATIVE and all below it, a parent before its children."
  (funcall function native)
  (dolist (child (native-children native))
    (walk function child)))

;;; ---- rows ----

(defun row-natives (native)
  "The natives that are NATIVE's rows, in the order they stand: options, or the items of a
tree that are not in a closed one."
  (let ((rows '()))
    (labels ((add (children)
               (dolist (child children)
                 (when (native-visible-p child)
                   (push child rows)
                   (when (and (eq (native-kind child) :tree-item) (prop child :expanded))
                     (add (native-children child)))))))
      (when (member (native-kind native) '(:listbox :combobox :tree))
        (add (native-children native))))
    (nreverse rows)))

(defun row-path (run native)
  "The keys from the tree NATIVE is an item of down to NATIVE."
  (let ((keys '()))
    (loop for each = native then (native-parent each)
          while (eq (native-kind each) :tree-item)
          do (push (ui:ui-handle-key run (native-handle each)) keys))
    keys))

(defun widget-props (run native)
  "The props of NATIVE as a widget takes them: a plist, with its rows as data."
  (or (native-plist native)
      (setf (native-plist native)
            (append
             (case (native-kind native)
               ((:listbox :combobox)
                (list :options
                      (loop for row in (row-natives native)
                            collect (cons (ui:ui-handle-key run (native-handle row))
                                          (prop row :label)))))
               (:tree
                (list :items
                      (loop for row in (row-natives native)
                            for path = (row-path run row)
                            collect (list (prop row :label) (length path) (prop row :expanded)
                                          :key path
                                          :leaf (not (or (native-children row)
                                                         (prop row :on-toggle))))))))
             (loop for (name . value) in (native-props native)
                   collect name collect value)))))

(defun key-path (run native)
  "The keys from the root down to NATIVE."
  (let ((keys '()))
    (loop for each = native then (native-parent each)
          while each
          do (push (ui:ui-handle-key run (native-handle each)) keys))
    keys))
