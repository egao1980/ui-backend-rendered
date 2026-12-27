(in-package #:ui-backend-rendered)

;;; Which window a host, a test or an agent means.

(defun rendered-windows (run)
  "The key paths of the program's visible windows, in the order of the tree. With a host without
:WINDOWS only one of them is shown, RENDERED-WINDOW."
  (ui:check-ui-thread run 'rendered-windows)
  (loop for window in (shown-windows (backend-stage (run-backend run)))
        collect (key-path run window)))

(defun showing-stage (backend window)
  "The stage the native WINDOW shows on, or NIL when it does not show."
  (when window
    (find window (all-stages (backend-stage backend)) :key #'stage-window)))

(defun call-with-rendered-window (run key-path function)
  "Call FUNCTION with no argument -> its values. In it RENDERED-INPUT and every function that
reads a run mean the window at KEY-PATH. When that window is not shown FUNCTION is not called and
the value is NIL: an event of a window that has just gone is no error."
  (ui:check-ui-thread run 'with-rendered-window)
  (let* ((backend (run-backend run))
         (stage (showing-stage backend (mounted-at run key-path))))
    (when stage
      (call-in-stage backend stage function))))

(defmacro with-rendered-window ((run key-path) &body body)
  "BODY by CALL-WITH-RENDERED-WINDOW."
  `(call-with-rendered-window ,run ,key-path (lambda () ,@body)))
