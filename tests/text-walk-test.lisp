(in-package #:ui-backend-rendered/tests)

;;; What holds for every text and every place in it: a step and its way back, a press on the caret,
;;; the caret in its room. And who hears of a text that no input event entered.

(defun stand (run) (list (caret-of run) (caret-box run)))

(defun walk (run chord count)
  "Where the caret is before and after each of COUNT presses of CHORD."
  (cons (stand run) (loop repeat count do (press run chord) collect (stand run))))

(deftest-parametrize a-walk-and-its-way-back
    ((title kind parts width)
     ("a line" :text-input '("one two") 400)
     ("a line that scrolls" :text-input '("one two three four five") 100)
     ("spaces where it wraps" :textarea '("one   two") 100)
     ("spaces past the room" :textarea '("one two          ") 100)
     ("words that wrap" :textarea '("one two three") 100)
     ("a word cut twice" :textarea '("abcdefghijklmnop") 100)
     ("empty lines" :textarea '("one" 10 10 "two" 10) 400)
     ("Hebrew in Latin" :text-input '("ab " #x5D0 #x5D1 #x5D2 " cd") 400)
     ("Latin in Hebrew" :textarea '(#x5D0 #x5D1 " ab " #x5D2) 400)
     ("Hebrew that wraps" :textarea '(#x5D0 #x5D1 #x5D2 " " #x5D0 #x5D1 #x5D2 " " #x5D0) 100)
     ("Hebrew that scrolls" :text-input '(#x5D0 #x5D1 #x5D2 " " #x5D0 #x5D1 #x5D2 " " #x5D0) 100))
  (testing title
    (let* ((text (apply #'string-of parts))
           (run (start-model (lambda (model) (text-node kind model)) (list :v text)
                             :measurer (make-instance 'bidi-measurer) :width width)))
      (focus run +field+)
      ;; as far left as it goes, there and back
      (walk run "ArrowLeft" 40)
      (let* ((there (remove-duplicates (walk run "ArrowRight" 40) :test #'equal))
             (back (remove-duplicates (walk run "ArrowLeft" 40) :test #'equal)))
        ;; where the direction changes one place has two indices, one for each way
        (ok (and (= (length back) (length there))
                 ;; the same index, but scrolled another way; or the same place
                 (every (lambda (one other)
                          (or (eql (first one) (first other)) (equal (second one) (second other))))
                        (reverse back) there))
            "the way back is the way there")
        (ok (null (set-difference (loop for i to (length text) collect i)
                                  (mapcar #'first (append there back))))
            "through every place")
        (ok (every #'second there) "and it always shows"))
      ;; a press on the caret leaves it where it is
      (loop for (x y nil height) = (caret-box run)
            repeat 40
            do (press-at run x (+ y (floor height 2)))
            unless (equal (caret-box run) (list x y 1 height))
              collect (list (caret-of run) (caret-box run) x y) into moved
            do (press run "ArrowRight")
            finally (ok (null moved) "a press on its place")))))

(deftest two-areas-typed-in-by-turns
  ;; both have the same font and hundreds of lines: neither takes the other's lines away
  (let* ((measurer (make-instance 'weighing-measurer))
         (text (format nil "~{~29,'0D~^~%~}" (loop for i below 300 collect i)))
         (run (start-nodes (lambda (model)
                             (list (ui:textarea "a" :value (getf model :a) :rows 3 :key "a"
                                                    :on-change '(:set :a))
                                   (ui:textarea "b" :value (getf model :b) :rows 3 :key "b"
                                                    :on-change '(:set :b))))
                           (list :a text :b text) :measurer measurer)))
    (flet ((turn ()
             (dolist (key '("a" "b"))
               (focus run (list "main" key))
               (press run "Ctrl+End")
               (play run '(:type "x"))
               (picture run))))
      (turn)
      (setf (weight measurer) 0)
      (turn)
      (ok (< (weight measurer) 3000) "characters laid out"))))

(deftest what-an-agent-ends-is-told-once
  ;; the focus went by an agent's hand, no input event: what was composed is told all the same
  (let* ((told '())
         (run (start-on (make-backend)
                        (program (lambda (model)
                                   (ui:window (list (text-node :text-input model)
                                                    (ui:text-input "t" :value "" :key "b"))
                                              :key "main" :title "T"))
                                 :init '(:v "one")
                                 :update (lambda (model message)
                                           (push message told)
                                           (set-update model message)))
                        :agent-access :act)))
    (focus run +field+)
    (compose run "xy")
    (setf told '())
    (ui:ui-act '("main" "b") :focus :run run)
    (ui:ui-run-step run)
    (ui:ui-run-step run)
    (ok (equal told '((:set :v "xyone"))))
    (ok (equal (shown-text run) "xyone"))
    (ok (equal (undo-counts run) '(1 . 0)))))

(deftest a-chosen-option-is-an-edit
  ;; typed, chosen, taken back in two steps: the field shows the label of what was chosen
  (let ((run (start-nodes (lambda (model)
                            (list (ui:combobox "t" (list (ui:option "Apple" :key "apple")
                                                         (ui:option "Pear" :key "pear"))
                                               :value (getf model :v) :on-change '(:set :v)
                                               :key "x")))
                          '(:v nil))))
    (focus run +field+)
    (play run '(:type "p"))
    (ok (equal (press run "ArrowDown" "ArrowDown" "Enter") '((("main" "x") :change "pear"))))
    (ok (equal (texts (picture run)) '("Pear")))
    (ok (equal (caret-of run) 4) "behind it")
    (press run "Ctrl+z")
    (ok (equal (texts (picture run)) '("p")))
    (press run "Ctrl+z")
    (ok (equal (undo-counts run) '(0 . 2)))))
