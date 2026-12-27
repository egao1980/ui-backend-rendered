(in-package #:ui-backend-rendered)

;;; Stubs of slice UI6 (contract-ui6.md). The file goes when its functions are built.

(defun not-implemented (name)
  (error "~A is not implemented yet." name))

(defun rendered-windows (run)
  "The key paths of the program's visible windows, in the order of the tree. With a host without
:WINDOWS only one of them is shown, RENDERED-WINDOW."
  (declare (ignore run))
  (not-implemented 'rendered-windows))

(defun call-with-rendered-window (run key-path function)
  "Call FUNCTION with no argument -> its values. In it RENDERED-INPUT and every function that
reads a run mean the window at KEY-PATH. When that window is not shown FUNCTION is not called and
the value is NIL: an event of a window that has just gone is no error."
  (declare (ignore run key-path function))
  (not-implemented 'call-with-rendered-window))

(defmacro with-rendered-window ((run key-path) &body body)
  "BODY by CALL-WITH-RENDERED-WINDOW."
  `(call-with-rendered-window ,run ,key-path (lambda () ,@body)))
