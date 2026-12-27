(in-package #:ui-backend-rendered/tests)

;;; What changed since the last answer: tokens, updates applied to the old tree, how many nodes one
;;; has, the call that tells the host, and the work of a key with a client there.

;;; ---- updates and trees ----

(defun same-as-asked-p (client)
  "True when what CLIENT keeps by updates is the tree as it is; CLIENT has that one then."
  (let ((kept (client-tree client)) (whole (tree (client-run client))))
    (setf (client-tree client) whole)
    (and (equal (nodes-of kept) (nodes-of whole))
         (eql (getf kept :root) (getf whole :root))
         (eql (getf kept :focus) (getf whole :focus)))))

(deftest-parametrize updates-make-the-new-tree
    ((name) (:counter) (:form) (:todo) (:browser) (:windows) (:clock) (:unlabelled) (:catalog)
     (:vocabulary) (:selection))
  (call-with-placeholders
   (lambda ()
     (let* ((run (start-on (make-backend :width 640 :height 480) (gallery:gallery-program name)
                           :agent-access :act))
            (client (make-client run)) (wrong '()) (kept t))
       (dolist (step (gallery:gallery-agent-script name))
         (script-step run step nil)
         (follow client)
         (when (tree-problems (client-tree client)) (setf kept nil))
         (unless (same-as-asked-p client) (push step wrong)))
       (ok (null wrong))
       (ok kept "each keeps the rules")))))

(deftest updates-one-after-the-other
  ;; with no whole tree between them
  (let* ((run (start-text :textarea (format nil "one~%two~%three|"))) (client (make-client run)))
    (dolist (step '((:type "x") "Enter" "Enter" (:type "y z") "ArrowUp" "Backspace" "Backspace"
                    "Ctrl+Home" "Delete" "Shift+ArrowDown" "Ctrl+x" "Ctrl+z" "Ctrl+a" (:type "q")
                    (:compose "wv") (:compose "")))
      (play run step)
      (follow client)
      (ok (null (tree-problems (client-tree client)))))
    (ok (same-as-asked-p client))))

;;; ---- tokens ----

(deftest nothing-new-is-nothing
  (let* ((run (start (gallery:gallery-program :counter))) (token (getf (tree run) :token)))
    (ok (null (core:rendered-accessibility-update run token)))
    (ok (null (core:rendered-accessibility-update run token)) "the token stays good")
    (press run "Space")
    (let ((update (core:rendered-accessibility-update run token)))
      (ok (nodes-of update))
      (ok (not (equal (getf update :token) token)))
      (ok (null (core:rendered-accessibility-update run (getf update :token)))))))

(deftest-parametrize a-token-that-is-not-the-last-gives-all ((title) ("old") ("none") ("unknown"))
  (testing title
    (let* ((run (start (gallery:gallery-program :counter))) (old (getf (tree run) :token)))
      (press run "Space")
      (core:rendered-accessibility-update run old)
      (press run "Space")
      (let ((update (core:rendered-accessibility-update
                     run (cond ((string= title "old") old) ((string= title "none") nil) (t :mine)))))
        (ok (= (length (nodes-of update)) 4))
        (ok (null (tree-problems update)))
        (ok (null (core:rendered-accessibility-update run (getf update :token))))))))

;;; ---- how much an update has ----

(defun changed (client) (mapcar #'role-of (follow client)))

(deftest a-text-that-changes-is-one-node
  (let* ((run (start-model (lambda (model)
                             (ui:stack (list (ui:text (getf model :text) :key "a")
                                             (ui:text "still" :key "b"))))
                           '(:text "One")))
         (client (make-client run)))
    (set-model run :text "Two")
    (ok (equal (changed client) '(:label)))))

(deftest a-child-that-comes-and-goes
  (let* ((run (start-model (lambda (model)
                             (ui:stack (list* (ui:text "a" :key "a")
                                              (and (getf model :more) (list (ui:text "b" :key "b"))))
                                       :key "s"))
                           '()))
         (client (make-client run)))
    (set-model run :more t)
    (ok (equal (changed client) '(:generic-container :label)) "the parent first")
    (set-model run :more nil)
    (ok (equal (changed client) '(:generic-container)) "gone from its parent")
    (ok (same-as-asked-p client))))

(deftest a-focus-that-moves
  (let* ((run (start (window-of (ui:button "A" :key "a") (ui:button "B" :key "b"))))
         (client (make-client run)))
    (press run "Tab")
    (ok (null (follow client)) "no node changed")
    (ok (client-update client) "and there is an update")
    (ok (equal (name-of (focused-node (client-tree client))) "B"))))

(deftest a-window-that-closes
  (let* ((run (start (program (lambda (model)
                                (if (getf model :gone)
                                    '()
                                    (ui:window (list (ui:text "a")) :key "main" :title "T")))
                              :init '() :update #'set-update)))
         (tree (tree run)))
    (set-model run :gone t)
    (let ((update (core:rendered-accessibility-update run (getf tree :token))))
      (ok update)
      (ok (null (getf update :root)))
      (ok (null (getf update :focus)))
      (ok (null (nodes-of update))))
    (ok (null (getf (tree run) :root)))
    (ok (equal (ask-for run :click (getf tree :root)) '(:refused :gone)))))

(deftest-parametrize what-a-key-changes-in-a-field
    ((title step roles)
     ("a letter" '(:type "x") '(:multiline-text-input :text-run))
     ("the caret" "ArrowLeft" '(:multiline-text-input))
     ("a composition" '(:compose "xy") '(:multiline-text-input :text-run)))
  (testing title
    (let* ((run (start-text :textarea (format nil "one~%two~%three|"))) (client (make-client run)))
      (play run step)
      (ok (equal (changed client) roles)))))

(deftest a-line-more-keeps-the-other-lines
  (let* ((run (start-text :textarea (format nil "one~%two|~%three"))) (client (make-client run))
         (before (runs-of (client-tree client))))
    (press run "Enter")
    (follow client)
    (let ((after (runs-of (client-tree client))))
      (ok (= (length after) 4))
      (ok (eql (first (first after)) (first (first before))))
      (ok (eql (first (second after)) (first (second before))))
      (ok (eql (first (fourth after)) (first (third before))) "the line below is the same node"))))

;;; ---- the host is told ----

(deftest-parametrize what-the-host-is-told-of
    ((title node act)
     ("a focus" (ui:stack (list (ui:button "A") (ui:button "B")) :key "x")
                (lambda (run) (press run "Tab")))
     ("a caret" (ui:text-input "t" :initial-value "abc" :key "x") (lambda (run) (press run "End")))
     ("a selection" (ui:text-input "t" :initial-value "abc" :key "x")
                    (lambda (run) (press run "Ctrl+a")))
     ("what is typed" (ui:text-input "t" :key "x") (lambda (run) (type-in run "x")))
     ("a composition" (ui:text-input "t" :key "x") (lambda (run) (compose run "x")))
     ("a scroll" (ui:listbox (numbered-options 100) :key "x")
                 (lambda (run) (input run :wheel :x 200 :y 150 :dx 0 :dy 100)))
     ("a list that opens" (select-colour) (lambda (run) (click run '("main" "e") :part :control)))
     ("a check" (ui:checkbox "c" :label "C" :key "x") (lambda (run) (press run "Space"))))
  (testing title
    (let* ((host (core:make-recording-host)) (run (start (window-of node) :host host)))
      (funcall act run)
      (ok (null (calls-of host :accessibility)) "not with no client")
      (tree run))
    (let* ((host (core:make-recording-host)) (run (start (window-of node) :host host)))
      (tree run)
      (ok (null (calls-of host :accessibility)) "not by asking")
      (funcall act run)
      (ok (equal (calls-of host :accessibility) '((:accessibility))) "once"))))

(deftest the-host-is-told-once-until-it-asks
  (let* ((host (core:make-recording-host))
         (run (start (gallery:gallery-program :counter) :host host)) (client (make-client run)))
    (dotimes (i 3) (press run "Space"))
    (ok (= (length (calls-of host :accessibility)) 1))
    (follow client)
    (press run "Space")
    (press run "Space")
    (ok (= (length (calls-of host :accessibility)) 2))
    (follow client)
    (follow client)
    (press run "Space")
    (ok (= (length (calls-of host :accessibility)) 3) "an update that was nothing asks too")))

(deftest a-plain-host-is-told-nothing-it-must-answer
  (ok (null (core:host-accessibility-changed (make-instance 'core:rendered-host)))))

;;; ---- work ----

(deftest-parametrize the-work-of-a-key-with-a-client
    ((title first step)
     ("typing at the end" "Ctrl+End" '(:type "x"))
     ("typing at the start" "Ctrl+Home" '(:type "x"))
     ("a line more" "Ctrl+Home" "Enter")
     ("left" "Ctrl+End" "ArrowLeft")
     ("composing" "Ctrl+End" '(:compose "xy")))
  (testing title
    ;; 2000 lines of 30 characters, 5 of them shown: as THE-WORK-OF-A-KEY, and a client that follows
    (let* ((measurer (make-instance 'weighing-measurer))
           (run (start-model (lambda (model) (text-node :textarea model :rows 5))
                             (list :v (format nil "~{~29,'0D~^~%~}"
                                              (loop for i below 2000 collect i)))
                             :measurer measurer))
           (*segmented* 0))
      (focus run +field+)
      (press run first)
      (let ((client (make-client run)))
        (play run '(:type "y"))
        (follow client)
        (setf (weight measurer) 0 *segmented* 0)
        (let ((made (made run)))
          (play run step)
          (ok (<= (length (follow client)) 12) "nodes in the update")
          ;; the field, what it is in, and a screen of lines, twice over
          (ok (< (- (made run) made) 40) "nodes made"))
        (ok (< (weight measurer) 3000) "characters laid out")
        (ok (< *segmented* 3000) "characters segmented")))))

(deftest a-commit-makes-what-changed
  ;; 60 texts, two of them change
  (let* ((run (start-model (lambda (model)
                             (ui:stack (loop for i below 60
                                             collect (ui:text (if (eql i (getf model :at)) "here" "there")
                                                              :key i))))
                           '(:at 1)))
         (client (make-client run)) (made (made run)))
    (ok (= made 62) "the window, the stack and the texts")
    (set-model run :at 2)
    (ok (= (length (follow client)) 2))
    (ok (<= (- (made run) made) 8) "those, and what they are in")
    (setf made (made run))
    (ok (null (follow client)))
    (ok (= (made run) made) "nothing changed, nothing made")))
