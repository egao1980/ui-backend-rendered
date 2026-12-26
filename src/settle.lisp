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
  (arrange-window backend)
  (judge-tree backend)
  (keep-focus backend)
  (repaint backend)
  (when (follow-pointer backend) (repaint backend))
  (report-caret backend))
