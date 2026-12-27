(in-package #:ui-backend-rendered/tests)

;;; A second host, that is no window: it says what it can do, gives the measurer of its renderer
;;; and hands the pictures to that renderer. Only exported names, as any host outside has them.

(defclass paper-host (core:rendered-host)
  ((renderer :initarg :renderer :reader paper-host-renderer)
   (redraws :initform '() :accessor paper-host-redraws
            :documentation "The rectangles (X Y WIDTH HEIGHT) it was asked to draw again."))
  (:documentation "Draws a run's window with a canvas-protocol renderer and has no cursor, no
clipboard and no input method."))

(defmethod core:host-capabilities ((host paper-host))
  '(:redraw))

(defmethod core:host-measurer ((host paper-host))
  (canvas:renderer-measurer (paper-host-renderer host)))

(defmethod core:host-request-redraw ((host paper-host) x y width height)
  (push (list x y width height) (paper-host-redraws host)))

(defun print-window (host run)
  "The window of RUN on HOST's renderer -> the operations it drew."
  (canvas:render-draw-list (paper-host-renderer host) (core:rendered-draw-list run) :paper))

(defun paper-session (name)
  "A run of the gallery program NAME on a new PAPER-HOST -> the run and the host."
  (let ((host (make-instance 'paper-host :renderer (canvas:make-recording-renderer))))
    (values (start-on (core:make-rendered-backend :host host :clock :virtual :width 800 :height 600)
                      (gallery:gallery-program name) :agent-access :act)
            host)))

(deftest a-second-host-draws-a-gallery-program
  (multiple-value-bind (run host) (paper-session :vocabulary)
    (let ((drawn (print-window host run)))
      (ok (eq (core:rendered-backend-measurer (ui:ui-run-backend run))
              (canvas:renderer-measurer (paper-host-renderer host)))
          "text is measured by the host's renderer")
      (ok (canvas:validate-draw-list drawn))
      (ok (equal drawn (core:rendered-draw-list run)) "the renderer refused nothing")
      (ok (texts drawn) "there are texts in it")
      ;; the same program where the host is another one and the renderer unknown
      (ok (equal drawn (picture (start-on (make-backend :width 800 :height 600)
                                          (gallery:gallery-program :vocabulary)
                                          :agent-access :act)))
          "the picture does not depend on the host"))))

(deftest a-second-host-works-a-gallery-program
  (multiple-value-bind (run host) (paper-session :counter)
    (let ((pictures (list (print-window host run))))
      (setf (paper-host-redraws host) '())
      (dolist (step (gallery:gallery-agent-script :counter))
        (when (ui:ui-run-live-p run)
          (script-step run step nil)
          (when (core:rendered-window run)
            (push (print-window host run) pictures))))
      (ok (> (length (remove-duplicates pictures :test #'equal)) 1) "its pictures change")
      (ok (paper-host-redraws host) "it is asked to draw again")
      (ok (= (length pictures)
             (length (canvas:recording-renderer-calls (paper-host-renderer host))))))))

(deftest what-a-second-host-lacks
  (let* ((host (make-instance 'paper-host :renderer (canvas:make-recording-renderer)))
         (backend (core:make-rendered-backend :host host :clock :virtual))
         (run (start-on backend (window-of (ui:text-input "name" :key "name" :label "Name" :value "Ada")
                                           (ui:button "Go" :key "go")))))
    (ok (not (getf (ui:backend-capabilities backend) :tray)) "no tray is promised")
    ;; a pointer over a button and a caret in a field call what this host does not have
    (click run '("main" "name"))
    (multiple-value-bind (x y) (centre run '("main" "go"))
      (input run :pointer-move :x x :y y))
    (ok (eq (core:rendered-cursor run) :pointer) "the core knows the cursor all the same")
    (ok (equal (core:rendered-focus run) '("main" "name")))
    ;; the clipboard of a host without one is the core's own
    (press run "Ctrl+A" "Ctrl+C")
    (ok (equal (core:host-clipboard-text host) "Ada"))))

;;; The same host with canvas-backend-svg in place of a renderer: a program as text for a page.

(defun svg-window (run)
  "The window of RUN as the text of an <svg>."
  (canvas:to-html (canvas:drawing-node (core:rendered-draw-list run)
                                       :width 800 :height 600 :id "window"
                                       :backend canvas-backend-svg:*svg-drawing-backend*)))

(deftest-parametrize a-gallery-program-as-svg
    ((name)
     (:counter)
     (:form)
     (:catalog)
     (:vocabulary))
  ;; an operation that SVG cannot draw is an UNSUPPORTED-DRAW-OPERATION and fails the case
  (let ((svg (svg-window (paper-session name))))
    (ok (search "<svg" svg))
    (ok (search "</text>" svg) "its texts are texts")
    (ok (null (canvas:csp-violations svg)) "a page may show it")
    (ok (equal svg (svg-window (paper-session name))) "the same program gives the same text")))
