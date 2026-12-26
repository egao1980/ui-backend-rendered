(in-package #:ui-backend-rendered)

;;; After a commit and after an event everything that follows from the tree and from what
;;; the user did is brought up to date here, in this order, and nowhere else.

(defun drop-the-gone (backend)
  "Let go of natives that are no longer mounted."
  (let ((stage (backend-stage backend)))
    (flet ((gone (native) (and native (not (mounted-p backend native)))))
      (macrolet ((clear (&rest places)
                   `(progn ,@(loop for (place native) in places
                                   collect `(when (and ,place (gone ,native))
                                              (setf ,place nil))))))
        (clear ((stage-focus stage) (stage-focus stage))
               ((stage-hover stage) (hit-native (stage-hover stage)))
               ((stage-pressed stage) (hit-native (stage-pressed stage)))
               ((stage-grab stage) (grab-native (stage-grab stage)))
               ((stage-dragging stage) (stage-dragging stage))
               ((stage-open-menu stage) (stage-open-menu stage))
               ((stage-menu-anchor stage) (stage-menu-anchor stage))
               ((stage-open-list stage) (stage-open-list stage))
               ((stage-tooltip stage) (stage-tooltip stage))))
      (setf (stage-returns stage)
            (loop for (surface . focus) in (stage-returns stage)
                  unless (gone surface)
                    collect (cons surface (if (gone focus) nil focus)))))))

(defun close-refused-list (backend)
  "A list does not stay open that could no longer choose anything."
  (let* ((stage (backend-stage backend)) (native (stage-open-list stage)))
    (when (and native (or (prop native :read-only) (not (prop native :enabled t))))
      (setf (stage-open-list stage) nil))))

(defun let-go-below (backend)
  "A surface opened or closed: what the pointer holds and cannot reach now is let go, and no
tooltip stays or comes."
  (let ((stage (backend-stage backend)))
    (flet ((below-p (native)
             (null (ask stage (list :reachable (native-handle native))))))
      (hide-tooltip backend)
      (when (and (stage-pressed stage) (below-p (hit-native (stage-pressed stage))))
        (setf (stage-pressed stage) nil (stage-clicking-p stage) nil))
      (when (and (stage-grab stage) (below-p (grab-native (stage-grab stage))))
        (setf (stage-grab stage) nil))
      (when (and (stage-dragging stage) (below-p (stage-dragging stage)))
        (setf (stage-dragging stage) nil)))))

(defun follow-pointer (backend)
  "What stands under a resting pointer may be another thing now. True when it is."
  (let ((stage (backend-stage backend)))
    (when (and (stage-pointer stage) (null (stage-grab stage)))
      (let ((hit (apply #'find-hit backend (stage-pointer stage))))
        (unless (same-hit-p hit (stage-hover stage))
          (setf (stage-hover stage) hit)
          (show-cursor backend hit)
          t)))))

(defun settle (backend)
  "Layout, rules, focus, picture, and what the host is told."
  (drop-the-gone backend)
  (close-refused-list backend)
  (arrange-window backend)
  (let ((top (stage-top (backend-stage backend))))
    (judge-tree backend)
    (unless (eq top (stage-top (backend-stage backend)))
      (let-go-below backend)))
  (keep-focus backend)
  (repaint backend)
  (when (follow-pointer backend) (repaint backend))
  (report-caret backend)
  (watch-ranges backend))
