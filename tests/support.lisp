(in-package #:ui-backend-rendered/tests)

;;; Shared by the test files. Only exported names of every system are used.

(defclass fn-program ()
  ((init :initarg :init :initform nil)
   (view :initarg :view)
   (update :initarg :update :initform nil)
   (subscriptions :initarg :subscriptions :initform nil)
   (log :initform '()))
  (:documentation "A ui program from functions. VIEW: model -> nodes. UPDATE:
(model message) -> model, or (values model command); NIL keeps the model.
SUBSCRIPTIONS: model -> subscriptions. Every message UI-UPDATE gets is logged."))

(defun program-log (program)
  "The messages PROGRAM's UI-UPDATE got, oldest first."
  (reverse (slot-value program 'log)))

(defmethod ui:ui-init ((p fn-program))
  (values (slot-value p 'init) nil))

(defmethod ui:ui-update ((p fn-program) model message)
  (with-slots (log update) p
    (push message log)
    (if update (funcall update model message) (values model nil))))

(defmethod ui:ui-view ((p fn-program) model)
  (funcall (slot-value p 'view) model))

(defmethod ui:ui-subscriptions ((p fn-program) model)
  (with-slots (subscriptions) p
    (when subscriptions (funcall subscriptions model))))

(defun program (view &key init update subscriptions)
  (make-instance 'fn-program :view view :init init :update update
                             :subscriptions subscriptions))

(defun set-update (model message)
  "UPDATE for a plist model: (:set KEY VALUE) stores VALUE under KEY."
  (if (and (consp message) (eq (first message) :set))
      (let ((new (copy-list model)))
        (setf (getf new (second message)) (third message))
        (values new nil))
      (values model nil)))

(defun window-of (&rest children)
  "A program of one window, key \"main\", title \"T\", with CHILDREN."
  (program (lambda (model)
             (declare (ignore model))
             (ui:window children :key "main" :title "T"))))

(defun make-backend (&rest options)
  "A 400 by 300 backend with a virtual clock, unless OPTIONS say otherwise."
  (apply #'core:make-rendered-backend
         (append options '(:width 400 :height 300 :clock :virtual))))

(defun start-on (backend program &rest options)
  "A started run of PROGRAM on BACKEND, the first batch and what it queued run."
  (let ((run (apply #'ui:make-ui-run program backend options)))
    (ui:ui-run-start run)
    (ui:ui-run-step run)
    run))

(defun start (program &rest options)
  (start-on (apply #'make-backend options) program))

(defun input (run &rest event)
  "EVENT as user input, then the batch -> what RENDERED-INPUT returned."
  (prog1 (core:rendered-input run event)
    (ui:ui-run-step run)))

(defun press (run &rest chords)
  "Each chord as a key press -> the events of all of them."
  (loop for chord in chords append (input run :key :chord chord)))

(defun centre (run key-path &optional (part :self) index)
  (let ((rectangle (core:rendered-rectangle run key-path part index)))
    (assert rectangle () "~S has no ~S ~@[~S ~]on screen" key-path part index)
    (destructuring-bind (x y width height) rectangle
      (values (+ x (/ width 2)) (+ y (/ height 2))))))

(defun click-at (run x y &key (button :left) (clicks 1))
  (append (input run :pointer-move :x x :y y)
          (input run :pointer-down :x x :y y :button button :clicks clicks)
          (input run :pointer-up :x x :y y :button button :clicks clicks)))

(defun click (run key-path &key (part :self) index (button :left) (clicks 1))
  (multiple-value-bind (x y) (centre run key-path part index)
    (click-at run x y :button button :clicks clicks)))

(defun advance (run seconds)
  "Let SECONDS pass on RUN's virtual clock, each due timer and its batch in order."
  (let* ((backend (ui:ui-run-backend run))
         (target (+ (ui:backend-clock backend) seconds)))
    (loop while (ui:backend-wait backend run (- target (ui:backend-clock backend)))
          do (ui:ui-run-step run))
    (ui:ui-run-step run)))

;;; draw lists

(defun ops (operator draw-list)
  (remove operator draw-list :key #'first :test-not #'eq))

(defun texts (draw-list)
  (mapcar #'second (ops :text draw-list)))

(defun picture (run)
  (core:rendered-draw-list run))

(defun shows-p (run string)
  "True when STRING is inside one of the texts of RUN's picture."
  (some (lambda (text) (search string text)) (texts (picture run))))

(defun token (name &key (scheme :light) (theme canvas:*default-theme*))
  (canvas:theme-value theme name :scheme scheme))

(defun color (designator scheme)
  "A token's colour, or (:bright TOKEN): the colour brightened by :PRIMARY-HOVER."
  (if (consp designator)
      (destructuring-bind (r g b a) (rest (color (second designator) scheme))
        (flet ((brighter (channel)
                 (min 255 (floor (+ (* channel (token :primary-hover)) 1/2)))))
          (list :rgba (brighter r) (brighter g) (brighter b) a)))
      (canvas:ensure-draw-color (token designator :scheme scheme))))

(defun paint (paint scheme)
  (destructuring-bind (kind token &optional width) paint
    (let ((color (color token scheme)))
      (ecase kind
        (:fill (canvas:make-fill-paint color))
        (:stroke (canvas:make-stroke-paint color :width width))
        (:mark (canvas:make-stroke-paint color :width width :cap :round :join :round))))))

(defun expand (golden scheme)
  "GOLDEN, operations in shorthand with token names for colours, as a draw list."
  (canvas:validate-draw-list
   (loop for op in golden
         collect
         (ecase (first op)
           (:rect (destructuring-bind (x y w h paint) (rest op)
                    (canvas:draw-rect x y w h (paint paint scheme))))
           (:rounded-rect (destructuring-bind (x y w h radius paint) (rest op)
                            (canvas:draw-rounded-rect x y w h radius (paint paint scheme))))
           (:path (destructuring-bind (points paint) (rest op)
                    (canvas:draw-path
                     (loop for (x y) in points
                           for segment = #'canvas:path-move then #'canvas:path-line
                           collect (funcall segment x y))
                     (paint paint scheme))))
           (:text (destructuring-bind (string x y size weight color) (rest op)
                    (canvas:draw-text
                     string x y
                     (canvas:make-text-style :families (token :font) :size size
                                             :weight weight :color (color color scheme)
                                             :line-height (token :leading)))))
           (:layer (canvas:draw-layer (second op)))
           (:restore (canvas:draw-restore))))))

(defun draw (kind props states rectangle &rest context)
  "One widget with no run: the fixed measurer, scale 1, light, unless CONTEXT differs."
  (core:draw-widget kind props states rectangle
                    (apply #'core:make-draw-context context)))
