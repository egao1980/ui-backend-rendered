(in-package #:ui-backend-rendered)

;;; One widget, with no run, no tree and no window. A kind says two things (DEFINE-WIDGET):
;;; its natural size, and its items for a rectangle. The picture, the parts and so the hit
;;; test all read the items, so what is drawn and what is hit cannot differ.

(defgeneric widget-size (kind props states context &optional width)
  (:documentation "The natural width and height of a widget, two values on CONTEXT's grid.
WIDTH is the room a text may wrap in, NIL for no bound. A container answers for its frame
alone: its children are not known here."))

(defgeneric arrange (kind props states rectangle context)
  (:documentation "The items of a widget in RECTANGLE, back to front."))

(defgeneric widget-parts (kind props states rectangle context)
  (:documentation "The parts of a widget in RECTANGLE, rows (PART INDEX RECTANGLE) back to
front, INDEX NIL for a part there is one of. Hit testing uses it."))

(defgeneric draw-widget (kind props states rectangle context)
  (:documentation "The draw list of one widget. KIND is a keyword of RENDERED-WIDGETS, PROPS
a plist as UI:UI-NODE-PROPS gives it, STATES a plist: :HOVER :PRESSED :FOCUSED (T or
(PART INDEX)) :DISABLED :BUSY :CARET N :SELECTION (START . END) :SCROLL (X Y) :OPEN
:OPTION N :LABEL-WIDTH N :TOOLBAR :PRIMARY. A host that places children itself gives also
:EXTENT (W H) and :VIEWPORT RECTANGLE for a scroll bar, :LIST RECTANGLE for the frame of an
open menu, :CHILDREN (RECTANGLE ...) for the markers of a list, and :LAYER to have only
what is :UNDER or :OVER the children, or what is to :FLOAT over the window."))

(defgeneric content-insets (kind props states context)
  (:documentation "(TOP RIGHT BOTTOM LEFT): what a container keeps for its frame, title and
padding. The layout puts the children inside.")
  (:method (kind props states context)
    (declare (ignore kind props states context))
    (even-insets 0)))

(defgeneric widget-baseline (kind props states context)
  (:documentation "How far below the top of a widget of its natural size the baseline of its
line of text is, not rounded; NIL for one that has no such line. In a row of widgets these
lines are one.")
  (:method (kind props states context)
    (declare (ignore kind props states context))
    nil))

(defgeneric viewport (kind props states rectangle context)
  (:documentation "For a widget that scrolls its own rows or lines in RECTANGLE: the
rectangle they show in, and the width and height of all of them, three values. NIL for the
others.")
  (:method (kind props states rectangle context)
    (declare (ignore kind props states rectangle context))
    nil))

(defmacro define-widget (kinds (kind props states context) &body clauses)
  "What widgets of KINDS are:
  (:SIZE (WIDTH) FORM...)      width and height, rounded up to the grid here
  (:LINE () FORM...)           the style of its line of text, and the top and the height of the
                               room in whose middle that stands; see WIDGET-BASELINE
  (:INSETS () FORM...)         the room round the children, see CONTENT-INSETS
  (:VIEWPORT (RECTANGLE) FORM...)  see VIEWPORT
  (:ITEMS (RECTANGLE) FORM...) a list of items, NILs left out."
  (flet ((method (name clause)
           (destructuring-bind (what (&optional (argument (gensym))) . body) clause
             (ecase what
               (:size `(defmethod widget-size ((,kind (eql ,name)) ,props ,states ,context
                                               &optional ,argument)
                         (declare (ignorable ,props ,states ,argument))
                         (multiple-value-bind (width height) (progn ,@body)
                           (values (snap-up ,context width) (snap-up ,context height)))))
               (:line `(defmethod widget-baseline ((,kind (eql ,name)) ,props ,states ,context)
                         (declare (ignorable ,props ,states))
                         (multiple-value-call #'line-baseline ,context (progn ,@body))))
               (:insets `(defmethod content-insets ((,kind (eql ,name)) ,props ,states
                                                    ,context)
                           (declare (ignorable ,props ,states))
                           ,@body))
               (:viewport `(defmethod viewport ((,kind (eql ,name)) ,props ,states ,argument
                                                ,context)
                             (declare (ignorable ,props ,states))
                             ,@body))
               (:items `(defmethod arrange ((,kind (eql ,name)) ,props ,states ,argument
                                            ,context)
                          (declare (ignorable ,props ,states ,argument ,context))
                          (remove nil (progn ,@body))))))))
    `(progn ,@(loop for name in kinds
                    append (loop for clause in clauses collect (method name clause))))))

(defun refuse-kind (kind)
  (error 'type-error
         :datum kind
         :expected-type `(member ,@(loop for (name support) in +widgets+
                                         unless (eq support :refused) collect name))))

(defmethod widget-size (kind props states context &optional width)
  (declare (ignore props states context width))
  (refuse-kind kind))

(defmethod arrange (kind props states rectangle context)
  (declare (ignore props states rectangle context))
  (refuse-kind kind))

(defmethod widget-parts (kind props states rectangle context)
  (loop for item in (arrange kind props states rectangle context)
        unless (eq (item-part item) :self)
          collect (list (item-part item) (item-index item) (item-rectangle item))))

(defmethod draw-widget (kind props states rectangle context)
  (let* ((layer (getf states :layer))
         (items (arrange kind props states rectangle context))
         (off-p (or (disabled-p props states) (getf states :busy) (getf props :busy))))
    (when (and (getf props :off-rows) (not off-p))
      (dolist (item items)
        (when (row-off-p props (item-part item) (item-index item))
          (setf (item-opacity item) (token context :disabled-opacity)))))
    (let ((operations (paint-items context
                                   (if layer
                                       (remove layer items :key #'item-layer :test-not #'eq)
                                       items))))
      (if (and operations off-p)
          (faded (token context :disabled-opacity) operations)
          operations))))

;;; ---- shared by the widgets ----

(defun shown (value)
  "VALUE as the text a widget shows: NIL is none."
  (cond ((null value) "")
        ((stringp value) value)
        (t (princ-to-string value))))

(defparameter +marks+ "••••••••"
  "What stands for a secret where its length must not be told either.")

(defun secret-p (props)
  (getf (getf props :a11y) :secret))

(defun shown-of (props value)
  "VALUE as the text a widget with PROPS shows. A secret is always the same marks, also when it
is empty."
  (if (secret-p props) +marks+ (shown value)))

(defun blank-p (value)
  (string= (shown value) ""))

(defun widest (context look data &optional (text 'shown))
  "The widest of the strings that the function named TEXT makes of DATA's elements, or 0."
  (kept (context data :widest text (text-font context look))
        (loop for element in data
              maximize (text-width context look (funcall text element)) into widest
              finally (return (or widest 0)))))

(defun option-text (option)
  (shown (option-label option)))

(defun frame-insets (context look)
  "What LOOK's border and padding take on each side."
  (add-insets (even-insets (metric context :line-width)) (look-padding context look)))

(defun text-item (part index rectangle string look &rest keys)
  "A part that is one text; KEYS as :TEXT of an item's content takes them."
  (make-item part index rectangle :look look
                                  :content (list (list* :text rectangle string look keys))))

(defun whole-line (kind props states context part)
  "The :LINE of a widget that is as high as its one line, a text of PART, has room."
  (values (part-look context kind props states part)
          0 (nth-value 1 (widget-size kind props states context))))
