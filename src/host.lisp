(in-package #:ui-backend-rendered)

;;; What the core asks of the window system. A host states only what it has: every generic
;;; function has a default.

(defgeneric host-clipboard-text (host)
  (:documentation "The clipboard's text, or NIL. SETF puts a text there."))

(defgeneric (setf host-clipboard-text) (text host)
  (:documentation "Put TEXT on the clipboard."))

(defclass rendered-host ()
  ((clipboard :initform nil :accessor host-clipboard-text
              :documentation "The text a host with no clipboard of its own keeps, or NIL."))
  (:documentation "The window system under the core. This class is a host with none of the
optional abilities; a real one specialises what it has."))

(defgeneric host-capabilities (host)
  (:documentation "What HOST does itself, a list of :REDRAW :CURSOR :CLIPBOARD :INPUT-METHOD
:APPEARANCE, :WINDOWS (it shows every window of the program at a time) and :TRAY.")
  (:method ((host rendered-host)) nil))

(defgeneric host-request-redraw (host x y width height)
  (:documentation "Something in this rectangle of the window changed.")
  (:method ((host rendered-host) x y width height)
    (declare (ignore x y width height))
    nil))

(defgeneric host-set-cursor (host shape)
  (:documentation "The pointer's shape changed to SHAPE, as RENDERED-CURSOR gives it.")
  (:method ((host rendered-host) shape)
    (declare (ignore shape))
    nil))

(defgeneric host-scale-factor (host)
  (:documentation "Pixels a unit, a real greater than 0.")
  (:method ((host rendered-host)) 1))

(defgeneric host-appearance (host)
  (:documentation "The system's :LIGHT or :DARK.")
  (:method ((host rendered-host)) :light))

(defgeneric host-platform (host)
  (:documentation "The platform whose command key Mod in a chord means, as CANVAS:RESOLVE-KEY-CHORD
takes it: :APPLE (Command) or :OTHER (Ctrl).")
  (:method ((host rendered-host)) :other))

(defgeneric host-theme (host)
  (:documentation "The CANVAS:THEME to draw with when the backend was given none.")
  (:method ((host rendered-host)) canvas:*default-theme*))

(defgeneric host-measurer (host)
  (:documentation "The CANVAS:TEXT-MEASURER of the fonts HOST draws with, for a backend that was
given none, or NIL.")
  (:method ((host rendered-host)) nil))

(defgeneric host-place-input-method (host x y width height)
  (:documentation "The caret of the focused field stands in this rectangle: the place for an
input method's window.")
  (:method ((host rendered-host) x y width height)
    (declare (ignore x y width height))
    nil))

(defgeneric host-set-text-input (host type &key multiline)
  (:documentation "Text input is wanted from now on: TYPE is :TEXT, :NUMBER or :PASSWORD, or NIL when
no field takes text. MULTILINE is true for a field of several lines.")
  (:method ((host rendered-host) type &key multiline)
    (declare (ignore type multiline))
    nil))

(defgeneric host-cancel-composition (host)
  (:documentation "The core ended a composition by itself: the input method is to forget it.")
  (:method ((host rendered-host)) nil))

(defgeneric host-accessibility-changed (host)
  (:documentation "What RENDERED-ACCESSIBILITY-TREE or RENDERED-ACCESSIBILITY-UPDATE answered last
may not be so any more. It is called once until one of them is called again, and never before the
first call.")
  (:method ((host rendered-host)) nil))

(defgeneric host-activate-window (host key-path)
  (:documentation "The person asked with F6 for the window at KEY-PATH: bring it to the front. Only a
host with :WINDOWS in HOST-CAPABILITIES is asked. The core goes on when the host answers with
:WINDOW-FOCUS, and does nothing when it does not.")
  (:method ((host rendered-host) key-path) (declare (ignore key-path)) nil))

(defgeneric host-trays-changed (host)
  (:documentation "What RENDERED-TRAYS answers is another than before. It is called after a commit,
once, and never when the data are EQUAL to those before.")
  (:method ((host rendered-host)) nil))

;;; ---- a host that writes down what it is told ----

(defclass recording-host (rendered-host)
  ((scale :initarg :scale :reader host-scale-factor)
   (appearance :initarg :appearance :reader host-appearance)
   (theme :initarg :theme :reader host-theme)
   (calls :initform '() :accessor recorded-calls
          :documentation "Newest first."))
  (:documentation "A host with every ability that keeps the calls it got, for tests and for
a host that draws later."))

(defun make-recording-host (&key (scale 1) (appearance :light) (theme canvas:*default-theme*))
  "A RECORDING-HOST. A wrong argument is a TYPE-ERROR."
  (check-type scale (real (0)))
  (check-type appearance (member :light :dark))
  (check-type theme canvas:theme)
  (make-instance 'recording-host :scale scale :appearance appearance :theme theme))

(defun recording-host-calls (host)
  "What HOST was told, oldest first: (:REDRAW X Y W H) (:CURSOR SHAPE) (:CLIPBOARD TEXT)
(:INPUT-METHOD X Y W H) (:TEXT-INPUT TYPE MULTILINE) (:CANCEL-COMPOSITION) (:ACCESSIBILITY)."
  (reverse (recorded-calls host)))

(defun reset-recording-host (host)
  "Forget the calls."
  (setf (recorded-calls host) '())
  host)

(defmethod host-capabilities ((host recording-host))
  (list :redraw :cursor :clipboard :input-method :appearance))

(defmethod host-request-redraw ((host recording-host) x y width height)
  (push (list :redraw x y width height) (recorded-calls host)))

(defmethod host-set-cursor ((host recording-host) shape)
  (push (list :cursor shape) (recorded-calls host)))

(defmethod (setf host-clipboard-text) :after (text (host recording-host))
  (push (list :clipboard text) (recorded-calls host)))

(defmethod host-place-input-method ((host recording-host) x y width height)
  (push (list :input-method x y width height) (recorded-calls host)))

(defmethod host-set-text-input ((host recording-host) type &key multiline)
  (push (list :text-input type (and multiline t)) (recorded-calls host)))

(defmethod host-cancel-composition ((host recording-host))
  (push (list :cancel-composition) (recorded-calls host)))

(defmethod host-accessibility-changed ((host recording-host))
  (push (list :accessibility) (recorded-calls host)))
