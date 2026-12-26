(in-package #:ui-backend-rendered/tests)

;;; A secret field: it is typed into as any other, and what it holds, or is being composed for it, is
;;; nowhere to be read. The words looked for are "hunter2", "swordfish" and "geheim".

(defun start-secret (kind text &rest options)
  "A secret field of KIND with TEXT, the caret at its start, the focus on it."
  (let ((run (apply #'start-model (lambda (model) (text-node kind model :a11y '(:secret t)))
                    (list :v text) options)))
    (focus run +field+)
    (press run "Ctrl+Home")
    run))

(defun tells-p (object &rest words)
  "True when one of WORDS is in the printed OBJECT."
  (let ((text (let ((*print-length* nil) (*print-level* nil) (*print-circle* t))
                (prin1-to-string object))))
    (find-if (lambda (word) (search word text)) words)))

(defun marks (count) (make-string count :initial-element (code-char 8226)))

(deftest-parametrize typing-into-a-secret
    ((kind) (:text-input) (:textarea) (:number-input) (:combobox))
  (let* ((host (core:make-recording-host)) (run (start-secret kind "swordfish" :host host)))
    (setf (core:host-clipboard-text host) "hunter2")
    (press run "Ctrl+a" "Ctrl+v")
    (ok (equal (shown-text run) "hunter2") "pasting into it works")
    (play run '(:type "!") "Backspace" "Backspace")
    (ok (equal (shown-text run) "hunter"))
    (ok (member (marks 6) (texts (picture run)) :test #'equal) "a mark a character")
    (ok (equal (core:rendered-text-selection run +field+) '(6 . 6)))
    (press run "Ctrl+z" "Ctrl+y")
    (ok (equal (shown-text run) "hunter") "nothing is undone")
    (ok (equal (undo-counts run) '(0 . 0)))))

(deftest-parametrize words-in-a-secret
    ((chord start state)
     ("Ctrl+ArrowRight" 0 '(10 . 10)) ("Ctrl+ArrowLeft" 5 '(0 . 0))
     ("Ctrl+Shift+ArrowRight" 2 '(2 . 10)) ("Ctrl+Shift+ArrowLeft" 5 '(5 . 0)))
  (let ((run (start-secret :text-input "one two 3.")))
    (loop repeat start do (press run "ArrowRight"))
    (press run chord)
    (ok (equal (core:rendered-text-selection run +field+) state) "the text is one word")))

(deftest-parametrize deleting-words-of-a-secret
    ((chord left) ("Ctrl+Backspace" "wo") ("Ctrl+Delete" "one t"))
  (let ((run (start-secret :text-input "one two")))
    (loop repeat 5 do (press run "ArrowRight"))
    (press run chord)
    (ok (equal (shown-text run) left))))

(deftest a-double-click-in-a-secret
  (let ((run (start-secret :text-input "one two")))
    (press-at run 40 34 :clicks 2)
    (ok (equal (core:rendered-text-selection run +field+) '(0 . 7)))
    ;; seven marks: 45 units and a half
    (ok (equal (selection-boxes run) '((30 24 46 20))))))

(deftest a-secret-goes-from-left-to-right
  (let ((run (start-secret :text-input (string-of 1488 1489)
                           :measurer (make-instance 'bidi-measurer))))
    (ok (equal (caret-box run) '(30 24 1 20)) "the script is not told either")
    (press run "ArrowRight")
    (ok (= (caret-of run) 1))))

(deftest-parametrize a-secret-is-told-nowhere
    ((kind) (:text-input) (:textarea) (:number-input) (:combobox) (:file-chooser))
  (let* ((host (core:make-recording-host)) (run (start-secret kind "hunter2" :host host)))
    (flet ((check (when &rest more)
             (testing when
               (flet ((quiet (what object)
                        (ok (not (tells-p object "hunter" "swordfish" "geheim")) what)))
                 (quiet "the picture" (picture run))
                 (quiet "a capture" (core:rendered-draw-list run nil t))
                 (quiet "the tree" (ui:ui-tree :run run))
                 (quiet "the tree as text" (ui:ui-tree-text (ui:ui-tree :run run)))
                 (quiet "the layout" (core:rendered-layout-report run))
                 (quiet "the composition" (core:rendered-composition run))
                 (quiet "the restoration record" (ui:ui-restoration run :display))
                 (quiet "the host's calls" (core:recording-host-calls host))
                 (quiet "the run and its backend"
                        (list run (ui:ui-run-backend run) host))
                 (dolist (event '((:key :chord "Backspace") (:key :chord "Ctrl+v")
                                  (:key :chord "Ctrl+z") (:key :chord "q")
                                  (:pointer-down :x 60 :y 34 :button :left :clicks 2)))
                   (quiet event (core:rendered-explain run event)))
                 (dolist (object more) (quiet "more" object))))))
      (press run "Ctrl+End")
      (play run '(:type " swordfish"))
      (check "typed")
      (press run "Ctrl+a" "Ctrl+c" "Ctrl+x" "Ctrl+Insert" "Shift+Delete")
      (check "copied and cut" (core:host-clipboard-text host))
      (compose run "geheim" 2 3)
      (check "composed")
      (ok (eq (composed run) :redacted))
      ;; the snapshot has the props, the value too, as the headless backend's; no more than that
      (ok (not (tells-p (core:rendered-snapshot run) "geheim")))
      (press-at run 60 34)
      (check "ended by a press")
      (input run :window-focus :focused nil)
      (check "left")
      (ok (null (core:host-clipboard-text host))))))

(deftest a-capture-knows-of-no-typing
  (let* ((run (start-secret :text-input "")) (capture (core:rendered-draw-list run nil t)))
    (flet ((same (when) (ok (equal capture (core:rendered-draw-list run nil t)) when)))
      (play run '(:type "hunter2"))
      (same "typed")
      (press run "Shift+Home")
      (same "selected")
      (compose run "geheim" 1 2)
      (same "composed")
      (compose run (make-string 100 :initial-element #\a))
      (same "longer than the field"))))

(deftest a-composed-secret-shows-as-marks
  (let ((run (start-secret :text-input "ab")))
    (press run "ArrowRight")
    (compose run "xyz" 1)
    (ok (member (marks 5) (texts (picture run)) :test #'equal))
    (let ((composition (core:rendered-composition run)))
      (ok (equal (getf composition :key-path) +field+))
      (ok (eq (getf composition :text) :redacted))
      (ok (null (getf composition :start)) "no length either")
      (ok (null (getf composition :length))))
    (ok (equal (caret-box run) '(43 24 1 20)) "the person's own host places its list there")
    (ok (equal (changes (play run '(:enter "Q"))) '("aQb")))
    (ok (equal (undo-counts run) '(0 . 0)))))

(deftest a-condition-has-no-secret
  (dolist (event (list (list :text :text #\q) (list :composition :text "geheim" :start "geheim")
                       (list :text :string "geheim")))
    (let ((run (start-secret :text-input "hunter2")))
      (ok (handler-case (progn (core:rendered-input run event) nil)
            (type-error (condition)
              (not (search "hunter2" (princ-to-string condition)))))))))

(deftest a-secret-becomes-one-later
  (let ((run (start-model (lambda (model)
                            (if (getf model :secret)
                                (text-node :text-input model :a11y '(:secret t))
                                (text-node :text-input model)))
                          '(:v ""))))
    (focus run +field+)
    (play run '(:type "hunter2"))
    (ok (equal (undo-counts run) '(1 . 0)))
    (set-model run :secret t)
    (ok (equal (undo-counts run) '(0 . 0)) "its records are forgotten")
    (set-model run :secret nil)
    (ok (equal (undo-counts run) '(0 . 0)))
    (ok (null (press run "Ctrl+z")))))
