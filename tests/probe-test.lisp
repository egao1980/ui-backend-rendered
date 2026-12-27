(in-package #:ui-backend-rendered/tests)

;;; The gallery: each program's agent script on this backend and on the headless one, the
;;; same tree after every step, in a normal and in a very small window.

(defparameter +refused+ '())

(defun call-with-placeholders (thunk)
  (handler-bind ((ui:ui-unsupported-node
                   (lambda (c) (invoke-restart (find-restart 'ui:use-placeholder c)))))
    (funcall thunk)))

(defun script-step (run step headless-p)
  "One step of a gallery agent script on RUN."
  (destructuring-bind (op &rest arguments) step
    (ecase op
      (:act
       (destructuring-bind (key-path action &optional (value nil value-p)) arguments
         ;; a script may act on a node that is disabled just then: skipped on both
         (handler-bind ((ui:ui-not-actionable
                          (lambda (c) (invoke-restart (find-restart 'ui:skip-action c)))))
           (if value-p
               (ui:ui-act key-path action :value value :run run)
               (ui:ui-act key-path action :run run)))))
      (:fire
       (destructuring-bind (key-path event &rest payload) arguments
         (apply #'ui:ui-dispatch run (if key-path (ui:ui-handle run key-path) 0) event payload)
         (ui:ui-run-step run)))
      (:advance
       (if headless-p
           (headless:ui-advance run (first arguments))
           (advance run (first arguments)))))))

(defun same-state-p (run reference)
  (and (equal (core:rendered-snapshot run) (headless:ui-snapshot reference))
       (eql (ui:ui-run-commit run) (ui:ui-run-commit reference))
       (equal (ui:ui-tree-text (ui:ui-tree :run run))
              (ui:ui-tree-text (ui:ui-tree :run reference)))))

(defun find-in (snapshot key-path)
  (let ((node (find (first key-path) snapshot :key #'second :test #'equal)))
    (if (and node (rest key-path)) (find-in (fourth node) (rest key-path)) node)))

(defun gallery-check-p (snapshot live-p check)
  "CHECK of GALLERY-CHECKS against SNAPSHOT, the tree of a run that is live or not."
  (destructuring-bind (kind &rest arguments) check
    (let ((node (and (consp (first arguments)) (find-in snapshot (first arguments)))))
      (ecase kind
        (:prop (and node (equal (cdr (assoc (second arguments) (third node)))
                                (third arguments))))
        (:children (and node (equal (mapcar #'second (fourth node)) (second arguments))))
        (:absent (null node))
        (:quit-p (eq (not live-p) (first arguments)))))))

(defun probe-names ()
  (append (gallery:gallery-names :all t) '(:vocabulary :selection)))

(defun probe (width height)
  "-> programs, programs that were equal throughout, commits compared, commits equal."
  (let ((programs 0) (programs-ok 0) (commits 0) (commits-ok 0))
    (dolist (name (probe-names))
      (testing (format nil "~(~A~), ~D by ~D" name width height)
        (call-with-placeholders
         (lambda ()
           (let ((run (start-on (make-backend :width width :height height)
                                (gallery:gallery-program name) :agent-access :act))
                 (reference (headless:make-headless-ui
                             (gallery:gallery-program name) :agent-access :act
                             :backend (make-instance 'headless:headless-backend
                                                     :refuse +refused+)))
                 (all-same t))
             (incf programs)
             (flet ((compare (what)
                      (incf commits)
                      (let ((same (same-state-p run reference)))
                        (if same (incf commits-ok) (setf all-same nil))
                        (ok same what)
                        (ok (canvas:validate-draw-list (picture run)) "it draws"))))
               (compare "after the first batch")
               (loop for step in (gallery:gallery-agent-script name)
                     for i from 1
                     do (script-step run step nil)
                        (script-step reference step t)
                        (compare (format nil "after step ~D ~S" i step))))
             (dolist (check (gallery:gallery-checks name))
               (ok (gallery-check-p (core:rendered-snapshot run) (ui:ui-run-live-p run) check)
                   (format nil "the gallery's own check holds: ~S" check)))
             (when all-same (incf programs-ok)))))))
    (values programs programs-ok commits commits-ok)))

(deftest-parametrize gallery-probes
    ((width height)
     (800 600)
     (120 60))
  (multiple-value-bind (programs programs-ok commits commits-ok) (probe width height)
    (format t "~&gallery probes, ~D by ~D: ~D of ~D programs, ~D of ~D commits equal the ~
               headless snapshot~%"
            width height programs-ok programs commits-ok commits)
    (ok (= programs 10))
    (ok (= programs-ok programs))
    (ok (= commits-ok commits))))
