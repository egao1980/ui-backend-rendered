(in-package #:ui-backend-rendered)

;;; After a commit and after an event everything that follows from the tree and from what
;;; the user did is brought up to date here, in this order, and nowhere else.

(defun drop-the-gone (backend)
  "Let go of natives that are no longer mounted."
  (let ((stage (backend-stage backend)))
    (flet ((gone (native) (and native (not (mounted-p backend native)))))
      ;; a context menu has no place without its node
      (when (gone (stage-menu-anchor stage)) (setf (stage-open-menu stage) nil))
      (when (and (stage-track stage) (gone (track-native (stage-track stage))))
        (drop-track backend))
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

(defun let-go (backend)
  "End a press, a grab and a drag of what cannot take it now. What a grab moved is right then:
the run puts back a value the program did not take, but not one it was refused to send."
  (let* ((stage (backend-stage backend)) (pressed (stage-pressed stage))
         (dragging (stage-dragging stage)))
    (when (and pressed
               (null (ask stage (list :live (native-handle (hit-native pressed))))))
      (setf (stage-pressed stage) nil (stage-clicking-p stage) nil))
    (when (or (and (or (stage-grab stage) dragging)
                   (ask stage '(:let-go ?h) (standing-facts backend)))
              ;; the rules know no rows
              (and dragging (not (native-enabled-p dragging))))
      (release backend))))

(defun follow-pointer (backend)
  "What stands under a resting pointer may be another thing now. True when it is."
  (let ((stage (backend-stage backend)))
    (when (and (stage-pointer stage) (null (stage-grab stage)))
      (let ((hit (apply #'find-hit backend (stage-pointer stage))))
        (unless (same-hit-p hit (stage-hover stage))
          (setf (stage-hover stage) hit)
          (show-cursor backend hit)
          t)))))

(defun put-away (backend)
  "Nothing of the window shows, or there is none: end what the user was at in it. Its focus comes
back with it, and the host may show it as another window then, so nothing counts as told."
  (let ((stage (backend-stage backend)))
    (drop-lost-composition backend)
    (drop-the-gone backend)
    (release backend)
    (drop-track backend)
    (hide-tooltip backend)
    (forget-ranges backend)
    (setf (stage-open-menu stage) nil (stage-menu-anchor stage) nil (stage-open-list stage) nil)
    (arrange-window backend)
    (judge-tree backend)
    (keep-focus backend)
    (setf (stage-entries stage) '() (stage-damage stage) '()
          (stage-pointer stage) nil (stage-hover stage) nil (stage-cursor stage) :default
          (stage-text-input stage) nil (stage-caret-place stage) nil
          (stage-stale-p stage) nil)))

(defun settle-shown (backend)
  (let ((stage (backend-stage backend)))
    (drop-lost-composition backend)
    (drop-the-gone backend)
    (close-refused-list backend)
    (arrange-window backend)
    (let ((top (stage-top stage)))
      (judge-tree backend)
      ;; a surface opened or closed: no tooltip stays or comes
      (unless (eq top (stage-top stage))
        (hide-tooltip backend)))
    (let-go backend)
    (keep-focus backend)
    ;; the focus went and what was composed is a text now; once, as nothing is composed any more
    (when (stage-stale-p stage)
      (arrange-window backend)
      (judge-tree backend))
    (show-caret backend)
    (repaint backend)
    (when (follow-pointer backend) (repaint backend))
    (report-text-input backend)
    (report-caret backend)
    (watch-ranges backend)
    (forget-texts backend)
    (tell-clients backend)))

(defun settle (backend)
  "Layout, rules, focus, picture, and what the host is told, for the window that is meant."
  (let ((stage (backend-stage backend)))
    (cond ((stage-gone-p stage) nil)
          ((and (stage-many-p stage) (null (shown-window stage))) (put-away backend))
          (t (settle-shown backend)))))

;;; ---- all windows ----

(defun close-stage (backend stage)
  "The window of STAGE went, and what waits for a time in it with it."
  (with-stage (backend stage)
    (hide-tooltip backend)
    (forget-ranges backend)
    (drop-track backend)
    (release backend))
  (setf (stage-gone-p stage) t
        (stage-window stage) nil
        (stage-entries stage) '() (stage-damage stage) '()
        (stage-focus stage) nil (stage-hover stage) nil
        (stage-composition stage) nil))

(defun follow-windows (backend)
  "Where several windows show, each that was shown once has a stage as long as it is in the tree."
  (let ((shared (stage-shared (backend-stage backend))))
    (when (shared-many-p shared)
      (let* ((before (shared-stages shared))
             (now (loop for root in (shared-roots shared)
                        for known = (find root before :key #'stage-root)
                        when (or known (and (eq (native-kind root) :window)
                                            (native-visible-p root)))
                          collect (or known (make-stage backend shared root)))))
        (setf (shared-stages shared) now)
        (dolist (stage (set-difference before now))
          (close-stage backend stage))
        (when (and (shared-active shared) (null (shown-window (shared-active shared))))
          (setf (shared-active shared) nil))
        (return-to-active backend)))))

(defun settle-windows (backend)
  "Settle every window something was changed in. One that does not show can wait, once it is put
away."
  (let* ((stage (backend-stage backend)) (shared (stage-shared stage)))
    (if (shared-many-p shared)
        (dolist (each (all-stages stage))
          (when (and (stage-stale-p each)
                     (or (stage-window each) (shown-window each)
                         (eq each (active-stage shared))))
            (with-stage (backend each) (settle backend))))
        (settle backend))))

(defun judge-windows (backend)
  "Every window hears of what all of them know."
  (dolist (stage (all-stages (backend-stage backend)))
    (with-stage (backend stage) (judge-tree backend))))
