(in-package #:ui-backend-rendered)

;;; What opens over the window and what closes it, the focus and the windows by keys, and
;;; the chords the program asked for.

;;; ---- menus ----

(defun set-open-menu (backend menu &optional anchor)
  "MENU, or NIL, is the innermost open one. ANCHOR is the node a context menu was opened on;
it stays while a menu of the same tree is open."
  (let* ((stage (backend-stage backend)) (open (open-menus stage)))
    (when (and menu (not (member menu open))) (setf (view menu :scroll) nil))
    (setf (stage-open-menu stage) menu
          (stage-menu-anchor stage)
          (or anchor
              (and open (eq (first open) (first (open-menus stage)))
                   (stage-menu-anchor stage)))
          (stage-stale-p stage) t)))

(defun close-menus (backend)
  (when (stage-open-menu (backend-stage backend))
    (set-open-menu backend nil)))

(defun bar-menus (native)
  "The menus one can open in the bar NATIVE, a menu or the window's bar, is in or is."
  (let ((bar (if (eq (native-kind native) :menu-bar) native (ancestor native '(:menu-bar)))))
    (when bar
      (remove-if-not (lambda (child)
                       (and (eq (native-kind child) :menu) (native-enabled-p child)
                            (native-visible-p child)))
                     (native-children bar)))))

(define-action (:open-menu) (backend native hit)
  (set-open-menu backend native))

(define-action (:close-menu) (backend native hit)
  ;; a press outside closes all of them, Escape the innermost
  (set-open-menu backend (if hit nil (ancestor native '(:menu)))))

(define-action (:menu-bar) (backend native hit)
  (let* ((window (stage-window (backend-stage backend)))
         (bar (and window (find :menu-bar (flow-children window) :key #'native-kind)))
         (menu (and bar (first (bar-menus bar)))))
    (when menu (set-open-menu backend menu))))

(define-action (:menu-next :menu-previous) (backend native hit)
  (let* ((menus (bar-menus native))
         (outermost (first (open-menus (backend-stage backend))))
         (at (position outermost menus)))
    (when at
      (set-open-menu backend (nth (mod (+ at (if (eq action :menu-next) 1 -1)) (length menus))
                                  menus)))))

(define-action (:context-menu) (backend native hit)
  (let ((menu (menu-of backend native)))
    (when (and menu (native-enabled-p menu))
      (set-open-menu backend menu native)
      (send backend menu :open (key-path (backend-run backend) native)))))

;;; ---- dialogs, alerts, choosers ----

(define-action (:close :cancel) (backend native hit)
  (send backend native action))

(define-action (:dismiss) (backend native hit)
  (let ((index (if hit
                   (hit-index hit)
                   (alert-button (props-of backend native) (view native :button)))))
    (if (prop native :buttons)
        (send backend native :button (car (nth index (prop native :buttons))))
        (send backend native :close))))

(define-action (:choose) (backend native hit)
  (let ((path (field-value (native-kind native) (props-of backend native) (native-view native))))
    (cond ((and (null hit) (eq (view native :button) :cancel))
           (send backend native :cancel))
          ((not (blank-p path))
           (when (send backend native :choose (list path))
             ;; it shows until the program sets another directory
             (setf (view native :chosen) t))))))

(define-action (:button-next :button-previous) (backend native hit)
  (let ((step (if (eq action :button-next) 1 -1)))
    (setf (view native :button)
          (if (eq (native-kind native) :alert)
              (let ((props (props-of backend native)))
                (mod (+ (alert-button props (view native :button)) step)
                     (length (alert-buttons props))))
              ;; the path, then the buttons
              (let ((places '(nil :cancel :choose)))
                (nth (mod (+ (position (view native :button) places) step) (length places))
                     places))))))

;;; ---- the focus and the windows ----

(define-action (:focus-next) (backend native hit) (move-focus backend 1))
(define-action (:focus-previous) (backend native hit) (move-focus backend -1))

(define-action (:window-next :window-previous) (backend native hit)
  (let* ((stage (backend-stage backend)) (windows (shown-windows stage))
         ;; NIL for a window that went while its events were on their way
         (here (position (stage-window stage) windows)))
    (when (and here (rest windows))
      (let ((next (nth (mod (+ here (if (eq action :window-next) 1 -1)) (length windows))
                       windows)))
        (if (stage-many-p stage)
            ;; the host says when it has the focus
            (host-activate-window (rendered-backend-host backend)
                                  (key-path (backend-run backend) next))
            (setf (stage-window stage) next
                  (stage-stale-p stage) t))))))

;;; ---- chords the program asked for ----

(defvar *chord* nil
  "The chord of the key event being handled.")

(define-action (:shortcut) (backend native hit)
  (loop with host = (rendered-backend-host backend)
        for (kind chord message) in (stage-subscriptions (backend-stage backend))
        when (and (eq kind :shortcut) (equal (host-chord host chord) *chord*))
          do (ui:ui-send message (backend-run backend))))
