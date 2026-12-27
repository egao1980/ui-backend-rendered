(in-package #:ui-backend-rendered/tests)

;;; For the tests of slice UI6: a host with trays and windows, and a drawing.

(defclass platform-host (core:recording-host)
  ((abilities :initarg :abilities :reader abilities)
   (run :initform nil :accessor host-run :documentation "Set when the run is started.")
   (notes :initform '() :accessor newest-notes :documentation "Newest first."))
  (:documentation "A recording host that also writes down what UI6 tells a host."))

(defun platform-host (&rest abilities)
  (make-instance 'platform-host :scale 1 :appearance :light :theme canvas:*default-theme*
                                :abilities abilities))

(defmethod core:host-capabilities ((host platform-host))
  (append (abilities host) (call-next-method)))

(defmethod core:host-trays-changed ((host platform-host))
  (push :trays (newest-notes host)))

(defmethod core:host-activate-window ((host platform-host) key-path)
  (push (list :activate key-path) (newest-notes host)))

(defmethod core:host-request-redraw :after ((host platform-host) x y width height)
  "The window the call is about."
  (declare (ignore x y width height))
  (when (host-run host)
    (pushnew (list :redraw (core:rendered-window (host-run host))) (newest-notes host)
             :test #'equal)))

(defun notes (host)
  "What HOST was told since the last call, oldest first."
  (prog1 (reverse (newest-notes host))
    (setf (newest-notes host) '())))

(defun start-with (host program &rest options)
  "PROGRAM started on a 400 by 300 backend of HOST; what it was told until now is forgotten."
  (let ((run (apply #'start-on (make-backend :host host) program options)))
    (setf (host-run host) run)
    (notes host)
    run))

(defun sketch (key props &rest handlers)
  "A drawing view with PROPS, its arguments; HANDLERS, a plist of an event and its message."
  (apply #'ui:drawing-view :key key :on-pointer (getf handlers :pointer)
                           :on-key (getf handlers :key) props))

(defun square (&optional (x 5) (y 5) (size 10))
  "A draw list of one square."
  (list (canvas:draw-rect x y size size (token :line))))
