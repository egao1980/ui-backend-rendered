(in-package #:ui-backend-rendered/tests)

;;; Undo and redo, and what the program answers to a typed text.

(deftest-parametrize what-is-undone
    ((title kind start steps state counts)
     ("nothing" :text-input "one|" '("Ctrl+z" "Ctrl+y") "one|" '(0 . 0))
     ("a word is one" :text-input "|" '((:type "one")) "one|" '(1 . 0))
     ("two words are two" :text-input "|" '((:type "one two")) "one two|" '(2 . 0))
     ("the last word" :text-input "|" '((:type "one two") "Ctrl+z") "one |" '(1 . 1))
     ("both" :text-input "|" '((:type "one two") "Ctrl+z" "Ctrl+z") "|" '(0 . 2))
     ("more than there is" :text-input "|" '((:type "a") "Ctrl+z" "Ctrl+z") "|" '(0 . 1))
     ("and again" :text-input "|" '((:type "one two") "Ctrl+z" "Ctrl+z" "Ctrl+y") "one |" '(1 . 1))
     ("again, the other key" :text-input "|"
                             '((:type "one two") "Ctrl+z" "Ctrl+z" "Ctrl+Shift+z" "Ctrl+Shift+z")
                             "one two|" '(2 . 0))
     ("a line of its own" :textarea "|" '((:type "a") "Enter" (:type "b") "Ctrl+z")
                          (string-of "a" 10 "|") '(1 . 1))
     ("deleting in a row is one" :text-input "one two|" '("Backspace" "Backspace" "Backspace")
                                 "one |" '(1 . 0))
     ("and comes back whole" :text-input "one two|"
                             '("Backspace" "Backspace" "Backspace" "Ctrl+z") "one two|" '(0 . 1))
     ("forward is another" :text-input "ab|cd" '("Backspace" "Delete" "Delete") "a|" '(2 . 0))
     ("typing and deleting are two" :text-input "|" '((:type "ab") "Backspace") "a|" '(2 . 0))
     ("the caret moved between" :text-input "|" '((:type "a") "ArrowLeft" "ArrowRight" (:type "b"))
                                "ab|" '(2 . 0))
     ("the selection comes back" :text-input "o^ne| two" '((:type "x") "Ctrl+z") "o^ne| two"
                                 '(0 . 1))
     ("one that goes back too" :text-input "o|ne^ two" '("Delete" "Ctrl+z") "o|ne^ two" '(0 . 1))
     ("typing over a selection goes on" :text-input "o^ne| two" '((:type "xyz")) "oxyz| two"
                                        '(1 . 0))
     ("a new edit forgets the redos" :text-input "|" '((:type "a b") "Ctrl+z" (:type "c"))
                                     "a c|" '(2 . 0))
     ("undo ends a run" :text-input "|" '((:type "a b") "Ctrl+z" "Ctrl+y" (:type "c")) "a bc|"
                        '(3 . 0))
     ("a number" :number-input "4|" '((:type "2") "Ctrl+z") "4|" '(0 . 1))
     ("a combobox" :combobox "a|" '((:type "p") "Ctrl+z") "a|" '(0 . 1)))
  (testing title
    (let ((run (start-text kind start)))
      (apply #'play run steps)
      (ok (equal (state-of run) state))
      (ok (equal (undo-counts run) counts)))))

(deftest an-undo-is-one-change
  (let ((run (start-text :text-input "|")))
    (play run '(:type "one two"))
    (ok (equal (press run "Ctrl+z") (list (list +field+ :change "one "))))
    (ok (equal (press run "Ctrl+y") (list (list +field+ :change "one two"))))
    (ok (null (press run "Ctrl+y")))))

(deftest a-path-is-undone
  (let ((run (start-text :file-chooser "/a|")))
    (play run '(:type "bc") "Ctrl+z")
    (ok (equal (undo-counts run) '(0 . 1)))
    (ok (equal (mapcar #'rest (press run "Enter")) '((:choose ("/a")))))))

(deftest cut-and-paste-are-one-each
  (let* ((host (core:make-recording-host)) (run (start-text :text-input "a^b|" :host host)))
    (press run "Ctrl+x" "Ctrl+v" "Ctrl+v")
    (play run '(:type "c"))
    (ok (equal (state-of run) "abbc|"))
    (ok (equal (undo-counts run) '(4 . 0)))
    (press run "Ctrl+z" "Ctrl+z" "Ctrl+z" "Ctrl+z")
    (ok (equal (state-of run) "a^b|"))
    (ok (equal (core:host-clipboard-text host) "b") "the clipboard is not undone")))

(deftest leaving-the-field-ends-a-run
  (let ((run (start-nodes (lambda (model)
                            (list (text-node :text-input model)
                                  (ui:button "B" :key "b" :on-click :b)))
                          '(:v ""))))
    (focus run +field+)
    (play run '(:type "a"))
    (focus run '("main" "b"))
    (ok (equal (undo-counts run) '(1 . 0)) "kept while another has the focus")
    (focus run +field+)
    (play run '(:type "b"))
    (ok (equal (state-of run) "ab|"))
    (ok (equal (undo-counts run) '(2 . 0)))
    (ok (null (core:rendered-undo-counts run '("main" "b"))) "a button has none")
    (ok (null (core:rendered-undo-counts run '("main" "nothing"))))))

(deftest the-program-sets-another-text
  (let ((run (start-text :text-input "one|")))
    (set-model run :v "one")
    (ok (equal (undo-counts run) '(0 . 0)) "the same is nothing")
    (set-model run :v "three")
    (ok (equal (undo-counts run) '(1 . 0)))
    (ok (equal (press run "Ctrl+z") (list (list +field+ :change "one"))) "the user goes back")
    (ok (equal (state-of run) "one|"))))

(deftest the-history-is-bounded
  (testing "a hundred records"
    (let ((run (start-text :text-input "|")))
      (loop repeat 105 do (play run '(:type "a") "ArrowLeft" "ArrowRight"))
      (ok (equal (undo-counts run) '(100 . 0)))
      (loop repeat 105 do (press run "Ctrl+z"))
      (ok (equal (state-of run) "aaaaa|") "the oldest are forgotten")))
  (testing "a million characters, taken out and put in"
    (let* ((host (core:make-recording-host)) (run (start-text :textarea "|" :host host)))
      (flet ((put (character count)
               ;; short lines: a line of its own for each hundred characters
               (setf (core:host-clipboard-text host)
                     (format nil "~V@{~A~:*~}" (floor count 100)
                             (string-of (make-string 99 :initial-element character) 10)))
               (press run "Ctrl+a" "Ctrl+v")))
        ;; 200000 in, then three times 200000 out and 200000 in: the newest two are 800000
        (loop for character across "abcd" do (put character 200000))
        (ok (equal (undo-counts run) '(2 . 0)))
        ;; 200000 out and 900000 in: more than there may be, but the newest always stays
        (put #\e 900000)
        (ok (equal (undo-counts run) '(1 . 0)))))))

;;; ---- the echo ----

(defun start-answering (answer marked)
  "A text input whose program stores what ANSWER makes of the typed text and the one before."
  (multiple-value-bind (text anchor caret) (unmarked marked)
    (let ((run (start (program (lambda (model)
                                 (ui:window (list (text-node :text-input model))
                                            :key "main" :title "T"))
                               :init (list :v text)
                               :update (lambda (model message)
                                         (if (eq (first message) :set)
                                             (list :v (funcall answer (third message)
                                                               (getf model :v)))
                                             model))))))
      (focus run +field+)
      (loop repeat anchor do (press run "ArrowRight"))
      (loop repeat (- caret anchor) do (press run "Shift+ArrowRight"))
      run)))

(defun grouped (text)
  "TEXT with a comma before each group of three digits."
  (let ((digits (remove #\, text)))
    (with-output-to-string (out)
      (loop for digit across digits
            for left from (length digits) downto 1
            do (when (and (< left (length digits)) (zerop (mod left 3))) (write-char #\, out))
               (write-char digit out)))))

(deftest-parametrize the-program-answers
    ((title answer start typed state)
     ("with the same" (lambda (new old) (declare (ignore old)) new) "o|ne" "x" "ox|ne")
     ("in capitals" (lambda (new old) (declare (ignore old)) (string-upcase new)) "O|NE" "x"
                    "OX|NE")
     ("with a no" (lambda (new old) (declare (ignore new)) old) "o|ne" "x" "o|ne")
     ("with a no at the end" (lambda (new old) (declare (ignore new)) old) "one|" "x" "one|")
     ("digits only" (lambda (new old) (declare (ignore old)) (remove-if-not #'digit-char-p new))
                    "1|2" "a" "1|2")
     ("three at most" (lambda (new old) (declare (ignore old)) (subseq new 0 (min 3 (length new))))
                      "a|bc" "x" "ax|b")
     ("three at most, at the end"
      (lambda (new old) (declare (ignore old)) (subseq new 0 (min 3 (length new))))
      "abc|" "x" "abc|")
     ("a dash for a space" (lambda (new old) (declare (ignore old)) (substitute #\- #\Space new))
                           "a|b" " " "a-|b")
     ("in groups" (lambda (new old) (declare (ignore old)) (grouped new)) "123|" "4" "1,234|")
     ("in groups, in the middle" (lambda (new old) (declare (ignore old)) (grouped new))
                                 "1,2|34" "5" "12,5|34"))
  (testing title
    (let ((run (start-answering answer start)))
      (ok (= 1 (length (changes (play run (list :type typed))))) "one change")
      (ok (equal (state-of run) state)))))

(deftest-parametrize the-program-sets-while-one-types
    ((title start new state)
     ("before the caret" "one two|" "zero one two" "zero one two|")
     ("behind the caret" "one| two" "one three" "one| three")
     ("at the caret, longer" "a1|2b" "aXYZb" "aXYZ|b")
     ("at the caret, as long" "a1|2b" "aXYb" "aX|Yb")
     ("a selection" "^one| two" "one three" "^one| three")
     ("nothing left" "o^ne|" "" "|")
     ("into a cluster: behind it" "ae|b" (string-of "ae" #x301 "b") (string-of "ae" #x301 "|b")))
  (testing title
    (let ((run (start-text :text-input start)))
      (set-model run :v new)
      (ok (equal (state-of run) state)))))

(deftest several-texts-before-one-answer
  (let ((run (start-text :text-input "|")))
    (dolist (text '("a" "b" "c"))
      (ok (= 1 (length (core:rendered-input run (list :text :text text))))))
    (ui:ui-run-step run)
    (ok (equal (state-of run) "abc|"))
    (ok (equal (undo-counts run) '(1 . 0)))))

(deftest-parametrize an-answer-belongs-to-its-edit
    ((title answer start typed counts back)
     ("in capitals" (lambda (new old) (declare (ignore old)) (string-upcase new)) "|" "ab"
                    '(1 . 0) "|")
     ("with a no" (lambda (new old) (declare (ignore new)) old) "one|" "x" '(0 . 0) "one|"))
  (testing title
    (let ((run (start-answering answer start)))
      (play run (list :type typed))
      (ok (equal (undo-counts run) counts))
      (press run "Ctrl+z")
      (ok (equal (state-of run) back) "undo goes behind the answer")
      (ok (equal (car (undo-counts run)) 0) "and is not answered with a new record"))))

(deftest an-agent-sets-the-value
  (let ((run (start-on (make-backend)
                       (program (lambda (model)
                                  (ui:window (list (text-node :text-input model))
                                             :key "main" :title "T"))
                                :init '(:v "one") :update #'set-update)
                       :agent-access :act)))
    (focus run +field+)
    (press run "End")
    (ui:ui-act +field+ :change :value "two" :run run)
    (ui:ui-run-step run)
    (ok (equal (state-of run) "two|"))
    (ok (equal (undo-counts run) '(1 . 0)) "one record")
    (press run "Ctrl+z")
    (ok (equal (state-of run) "one|"))))
