(in-package #:ui-backend-rendered/tests)

;;; What an input method composes, given to the core as events. Places are as in TEXT-MOVE-TEST: the
;;; text starts at 30 and a character is 13/2 wide.

(defun composed (run) (getf (core:rendered-composition run) :text))

(deftest a-composition-shows-and-is-no-value
  (let ((run (start-text :text-input "o^ne| two")))
    (ok (null (core:rendered-composition run)))
    (ok (null (compose run "xyz" 1 2)) "the program is not told")
    (ok (equal (core:rendered-composition run)
               (list :key-path +field+ :text "xyz" :start 1 :length 2)))
    (ok (shows-p run "oxyz two") "in place of the selection")
    (ok (equal (caret-box run) '(43 24 1 20)) "the caret where the input method has it")
    (ok (null (selection-boxes run)))
    (ok (equal (state-of run) "o^ne| two") "text and selection stay")
    (ok (equal (undo-counts run) '(0 . 0)))
    (compose run "xy")
    (ok (shows-p run "oxy two"))
    (ok (equal (caret-box run) '(50 24 1 20)))
    (testing "and is given up"
      (ok (null (compose run "")))
      (ok (null (core:rendered-composition run)))
      (ok (shows-p run "one two"))
      (ok (equal (selection-boxes run) '((37 24 13 20))))
      (ok (null (compose run "")) "twice, as SDL may do")
      (ok (equal (state-of run) "o^ne| two")))))

(deftest-parametrize the-ends-of-a-composition
    ((title start length expected x)
     ("unknown: the end" nil nil '(2 0) 50) ("no clause" 1 nil '(1 0) 43)
     ("at its start" 0 0 '(0 0) 37) ("behind it" 9 9 '(2 0) 50)
     ("a clause that is too long" 1 9 '(1 1) 43))
  (testing title
    (let ((run (start-text :text-input "o|ne")))
      (compose run "xy" start length)
      (let ((composition (core:rendered-composition run)))
        (ok (equal (list (getf composition :start) (getf composition :length)) expected))
        (ok (= (first (caret-box run)) x))))))

(deftest a-composition-is-underlined
  (let ((run (start-text :text-input "o|ne")) (ink (canvas:ensure-draw-color (token :fg))))
    (flet ((lines ()
             (sort (loop for (nil x y width height paint) in (ops :rect (picture run))
                         when (and (equal (second paint) ink) (< height 20))
                           collect (list x y width height))
                   #'< :key #'first)))
      (compose run "xyz")
      (ok (equal (lines) '((37 43 19 1))) "a line at the bottom of the text's line")
      (compose run "xyz" 1 2)
      (ok (equal (lines) '((37 43 19 1) (43 42 13 2))) "the clause twice as thick")
      (compose run "")
      (ok (null (lines))))))

(deftest-parametrize a-composition-is-committed
    ((title kind start steps state changes counts)
     ("as SDL does: an empty one, then the text" :text-input "o^ne| two"
      '((:compose "ni") (:compose "") (:enter "你")) "o你| two" '("o你 two") '(1 . 0))
     ("the text at once" :text-input "o^ne| two" '((:compose "ni") (:enter "你")) "o你| two"
                         '("o你 two") '(1 . 0))
     ("in an area" :textarea "|" '((:compose "ni hao" 6 0) (:compose "") (:enter "你好")) "你好|"
                   '("你好") '(1 . 0))
     ("in a combobox" :combobox "|" '((:compose "n") (:enter "你")) "你|" '("你") '(1 . 0))
     ("two are two records" :text-input "|"
                            '((:compose "a") (:enter "あ") (:compose "i") (:enter "い")) "あい|"
                            '("あ" "あい") '(2 . 0))
     ("between typed letters" :text-input "|"
                              '((:type "a") (:compose "i") (:compose "") (:enter "い") (:type "b"))
                              "aいb|" '("a" "aい" "aいb") '(3 . 0))
     ("and undone" :text-input "o^ne| two" '((:compose "ni") (:enter "你") "Ctrl+z") "o^ne| two"
                   '("o你 two" "one two") '(0 . 1)))
  (testing title
    (let* ((run (start-text kind start)) (events (apply #'play run steps)))
      (ok (equal (loop for (nil event value) in events
                       when (member event '(:change :search)) collect value)
                 changes))
      (ok (null (core:rendered-composition run)))
      (ok (equal (state-of run) state))
      (ok (equal (undo-counts run) counts)))))

(deftest-parametrize a-key-belongs-to-the-input-method
    ((chord) "a" "Enter" "Escape" "Tab" "Backspace" "ArrowLeft" "Ctrl+a" "Ctrl+z" "Home")
  (let ((run (start-nodes (lambda (model)
                            (list (text-node :text-input model) (ui:button "B" :key "b")))
                          '(:v "one"))))
    (focus run +field+)
    (compose run "xy")
    (ok (null (press run chord)))
    (ok (equal (composed run) "xy"))
    (ok (equal (core:rendered-focus run) +field+))
    (ok (equal (state-of run) "|one"))
    (ok (equal (second (getf (core:rendered-explain run (list :key :chord chord)) :intent))
               :input-method))
    (testing "and the text it makes is entered"
      (ok (equal (changes (play run (list :enter chord))) (list (format nil "~Aone" chord)))))))

(deftest-parametrize the-core-ends-a-composition
    ((title end)
     ("a press in the field" (lambda (run) (press-at run 31 34)))
     ("a press elsewhere" (lambda (run) (press-at run 390 290)))
     ("another focus" (lambda (run) (focus run '("main" "b"))))
     ("the window loses the focus" (lambda (run) (input run :window-focus :focused nil))))
  (testing title
    (let* ((host (core:make-recording-host))
           (run (start-nodes (lambda (model)
                               (list (text-node :text-input model) (ui:button "B" :key "b")))
                             '(:v "one") :host host)))
      (focus run +field+)
      (compose run "xy")
      (core:reset-recording-host host)
      (funcall end run)
      (ok (null (core:rendered-composition run)))
      (ok (equal (shown-text run) "xyone") "it stands as it was")
      (ok (equal (undo-counts run) '(1 . 0)))
      (ok (equal (calls-of host :cancel-composition) '((:cancel-composition))) "told once")
      (ok (null (compose run "")) "what the input method answers is nothing")
      (ok (equal (shown-text run) "xyone")))))

(deftest-parametrize a-composition-is-dropped
    ((title options) ("the field goes" nil) ("it is disabled" '(:enabled nil))
     ("it is read-only" '(:read-only t)))
  (testing title
    (let* ((host (core:make-recording-host))
           (run (start-nodes (lambda (model)
                               (cons (ui:button "B" :key "b")
                                     (cond ((not (getf model :off))
                                            (list (text-node :text-input model)))
                                           (options
                                            (list (apply #'text-node :text-input model
                                                         options))))))
                             '(:v "one") :host host)))
      (focus run +field+)
      (compose run "xy")
      (core:reset-recording-host host)
      (set-model run :off t)
      (ok (null (core:rendered-composition run)))
      (ok (equal (shown-text run) "one"))
      (ok (equal (calls-of host :cancel-composition) '((:cancel-composition))))
      (ok (equal (calls-of host :text-input) '((:text-input nil nil)))))))

(deftest the-program-sets-the-text-under-a-composition
  (let ((run (start-text :text-input "one|")))
    (compose run "xy")
    (set-model run :v "three")
    (ok (equal (composed run) "xy"))
    (ok (shows-p run "threexy"))
    (ok (equal (changes (play run '(:enter "Z"))) '("threeZ")))))

(deftest a-composition-nobody-can-take
  (let ((run (start (window-of (ui:button "B" :key "b") (ui:date-input "d" :key "d")))))
    (dolist (key '("b" "d"))
      (focus run (list "main" key))
      (ok (null (compose run "xy")))
      (ok (null (core:rendered-composition run)) key))))

(deftest a-composition-wraps-and-scrolls
  (testing "in an area"
    (let ((run (start-text :textarea (format nil "0~%1~%2~%|3"))))
      (compose run "xy")
      ;; the fourth line, two show: its top is 27 + 60 - 40
      (ok (equal (core:rendered-scroll run +field+) '(0 40)))
      (ok (equal (caret-box run) '(43 47 1 20)))))
  (testing "in a line"
    (let ((run (start-text :text-input (string-of "|" (make-string 100 :initial-element #\a)))))
      (press run "End")
      (compose run "xy")
      (ok (equal (caret-box run) '(369 24 1 20))))))

(deftest a-composition-from-right-to-left
  (let ((run (start-bidi :text-input '(1488 1489))))
    (press run "End")
    (compose run (string-of 1490 1491))
    ;; four cells to the left of 369
    (ok (equal (caret-box run) '(329 24 1 20)))
    (compose run (string-of 1490 1491) 1)
    (ok (equal (caret-box run) '(339 24 1 20)))))
