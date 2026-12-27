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

;;; A drawing view with the props ui-protocol is to give it, by its public generics only.

(defclass sketch (ui:drawing-view)
  ((props :initform '() :accessor sketch-props)
   (handlers :initform '() :accessor sketch-handlers)))

(defmethod ui:node-props ((node sketch))
  (append (loop for (name value) on (sketch-props node) by #'cddr collect (cons name value))
          (call-next-method)))

(defmethod ui:node-handler ((node sketch) event)
  (or (getf (sketch-handlers node) event) (call-next-method)))

(defun sketch (key props &rest handlers)
  "A drawing view with PROPS; HANDLERS, a plist of an event and its message. :ENABLED is the
node's own."
  (let ((node (change-class (ui:drawing-view :key key :enabled (getf props :enabled t)) 'sketch)))
    (setf (sketch-props node) (loop for (name value) on props by #'cddr
                                    unless (eq name :enabled) collect name and collect value)
          (sketch-handlers node) handlers)
    node))

(defun square (&optional (x 5) (y 5) (size 10))
  "A draw list of one square."
  (list (canvas:draw-rect x y size size (token :line))))
