(in-package #:ui-backend-rendered/tests)

;;; Moving, selecting and what shows of it, from left to right. With the fixed measurer a character is
;;; 13/2 wide and a place is rounded to the grid of 1, half up; the text of a field without a label
;;; starts at 30, that of a line at 24 and that of an area at 27, and a line is 20 high.

(deftest-parametrize a-key-moves-the-caret
    ((title kind start chords state)
     ("right" :text-input "o|ne" '("ArrowRight") "on|e")
     ("left" :text-input "o|ne" '("ArrowLeft") "|one")
     ("right at the end" :text-input "one|" '("ArrowRight") "one|")
     ("left at the start" :text-input "|one" '("ArrowLeft") "|one")
     ("right with a selection" :text-input "o^ne| two" '("ArrowRight") "one| two")
     ("left with a selection" :text-input "o^ne| two" '("ArrowLeft") "o|ne two")
     ("right with one that goes back" :text-input "o|ne^ two" '("ArrowRight") "one| two")
     ("left with one that goes back" :text-input "o|ne^ two" '("ArrowLeft") "o|ne two")
     ("selecting" :text-input "o|ne" '("Shift+ArrowRight" "Shift+ArrowRight") "o^ne|")
     ("selecting back over the start" :text-input "o^n|e" '("Shift+ArrowLeft" "Shift+ArrowLeft")
                                      "|o^ne")
     ;; ---- words ----
     ("to the next word" :text-input "|one two" '("Ctrl+ArrowRight") "one |two")
     ("to the end" :text-input "|one two" '("Ctrl+ArrowRight" "Ctrl+ArrowRight") "one two|")
     ("over spaces" :text-input "one|   two" '("Ctrl+ArrowRight") "one   |two")
     ("a comma is a word" :text-input "|one, two" '("Ctrl+ArrowRight") "one|, two")
     ("behind the comma" :text-input "|one, two" '("Ctrl+ArrowRight" "Ctrl+ArrowRight")
                         "one, |two")
     ("an apostrophe is in the word" :text-input "|don't do" '("Ctrl+ArrowRight") "don't |do")
     ("a number is one" :text-input "|3.14 m" '("Ctrl+ArrowRight") "3.14 |m")
     ("to the start of the word" :text-input "one tw|o" '("Ctrl+ArrowLeft") "one |two")
     ("to the word before" :text-input "one |two" '("Ctrl+ArrowLeft") "|one two")
     ("selecting a word" :text-input "o|ne two" '("Ctrl+Shift+ArrowRight") "o^ne |two")
     ("selecting a word back" :text-input "one tw|o" '("Ctrl+Shift+ArrowLeft") "one |tw^o")
     ("a word on the next line" :textarea (string-of "one|" 10 "two") '("Ctrl+ArrowRight")
                                (string-of "one" 10 "|two"))
     ;; ---- lines ----
     ("Home" :text-input "on|e" '("Home") "|one")
     ("End" :text-input "on|e" '("End") "one|")
     ("Shift+Home" :text-input "on|e" '("Shift+Home") "|on^e")
     ("Shift+End" :text-input "o|ne" '("Shift+End") "o^ne|")
     ("Home of a line" :textarea (string-of "ab" 10 "cd|e") '("Home") (string-of "ab" 10 "|cde"))
     ("End of a line" :textarea (string-of "a|b" 10 "cde") '("End") (string-of "ab|" 10 "cde"))
     ("Ctrl+Home" :textarea (string-of "ab" 10 "cd|e") '("Ctrl+Home") (string-of "|ab" 10 "cde"))
     ("Ctrl+End" :textarea (string-of "a|b" 10 "cde") '("Ctrl+End") (string-of "ab" 10 "cde|"))
     ("Ctrl+Shift+Home" :textarea (string-of "ab" 10 "cd|e") '("Ctrl+Shift+Home")
                        (string-of "|ab" 10 "cd^e"))
     ("Ctrl+Shift+End" :textarea (string-of "a|b" 10 "cde") '("Ctrl+Shift+End")
                       (string-of "a^b" 10 "cde|"))
     ("right into the next line" :textarea (string-of "ab|" 10 "cd") '("ArrowRight")
                                 (string-of "ab" 10 "|cd"))
     ("left into the line before" :textarea (string-of "ab" 10 "|cd") '("ArrowLeft")
                                  (string-of "ab|" 10 "cd"))
     ("over an empty line" :textarea (string-of "a|" 10 10 "b") '("ArrowRight" "ArrowRight")
                           (string-of "a" 10 10 "|b"))
     ("down" :textarea (string-of "abc|d" 10 "efgh") '("ArrowDown") (string-of "abcd" 10 "efg|h"))
     ("up" :textarea (string-of "abcd" 10 "efg|h") '("ArrowUp") (string-of "abc|d" 10 "efgh"))
     ("down on the last line" :textarea "a|b" '("ArrowDown") "a|b")
     ("up on the first line" :textarea "a|b" '("ArrowUp") "a|b")
     ("down over a short line" :textarea (string-of "abcd|e" 10 "f" 10 "ghijk")
                               '("ArrowDown" "ArrowDown") (string-of "abcde" 10 "f" 10 "ghij|k"))
     ("the short line itself" :textarea (string-of "abcd|e" 10 "f" 10 "ghijk") '("ArrowDown")
                              (string-of "abcde" 10 "f|" 10 "ghijk"))
     ("another key forgets the x" :textarea (string-of "abcd|e" 10 "f" 10 "ghijk")
                                  '("ArrowDown" "End" "ArrowDown")
                                  (string-of "abcde" 10 "f" 10 "g|hijk"))
     ("selecting down" :textarea (string-of "a|b" 10 "cd") '("Shift+ArrowDown")
                       (string-of "a^b" 10 "c|d"))
     ("selecting up" :textarea (string-of "ab" 10 "c|d") '("Shift+ArrowUp")
                     (string-of "a|b" 10 "c^d")))
  (testing title
    (let ((run (start-text kind start)))
      (ok (null (apply #'press run chords)) "no event")
      (ok (equal (state-of run) state)))))

(deftest-parametrize a-cluster-is-one-step
    ((title cluster)
     ("an accent" '(#x65 #x301)) ("a vowel sign" '(#x915 #x93F)) ("a flag" '(#x1F1EB #x1F1F7))
     ("a family" '(#x1F468 #x200D #x1F469 #x200D #x1F467)) ("a skin colour" '(#x1F44D #x1F3FD)))
  (testing title
    (let ((run (start-text :text-input "|")) (length (length cluster)))
      (set-model run :v (apply #'string-of (append '("a") cluster '("b"))))
      (flet ((places (first chord)
               (press run first)
               (loop repeat 4 collect (caret-of run) do (press run chord))))
        (ok (equal (places "Home" "ArrowRight") (list 0 1 (+ 1 length) (+ 2 length))))
        (ok (equal (places "End" "ArrowLeft") (list (+ 2 length) (+ 1 length) 1 0)))
        (press run "Home" "ArrowRight" "Shift+ArrowRight")
        (ok (equal (selection-boxes run) '((37 24 6 20))) "it is as wide as one")))))

;;; ---- wrapped lines ----

;; a window of 100: the text has 40 units, that is six characters
(deftest-parametrize a-wrapped-line
    ((title start chords state row)
     ("End: before the space it wraps at" "o|ne two three" '("End") "one| two three" 0)
     ("right from there" "o|ne two three" '("End" "ArrowRight") "one |two three" 1)
     ("and back" "o|ne two three" '("End" "ArrowRight" "ArrowLeft") "one| two three" 0)
     ("Home" "one tw|o three" '("Home") "one |two three" 1)
     ("down" "o|ne two three" '("ArrowDown") "one t|wo three" 1)
     ("down twice" "o|ne two three" '("ArrowDown" "ArrowDown") "one two t|hree" 2)
     ("End of a word cut in two" "ab|cdefghij" '("End") "abcdef|ghij" 0)
     ("right from there: the same gap, a line below" "ab|cdefghij" '("End" "ArrowRight")
                                                     "abcdef|ghij" 1)
     ("right again" "ab|cdefghij" '("End" "ArrowRight" "ArrowRight") "abcdefg|hij" 1)
     ("Home of its second half" "abcdefgh|ij" '("Home") "abcdef|ghij" 1))
  (testing title
    (let ((run (start-node (lambda (model) (text-node :textarea model :rows 5)) start :width 100)))
      (apply #'press run chords)
      (ok (equal (state-of run) state))
      (ok (equal (second (caret-box run)) (+ 27 (* 20 row))) "the line it stands in"))))

(deftest pages
  (let ((run (start-node (lambda (model) (text-node :textarea model :rows 5))
                         (format nil "|~{~D~^~%~}" (loop for i below 10 collect (* 11 (1+ i)))))))
    (flet ((line-and-offset (chord)
             (press run chord)
             (list (count #\Newline (shown-text run) :end (caret-of run))
                   (second (core:rendered-scroll run +field+)))))
      ;; five lines show, a page is one less; the offset is the smallest that shows the caret
      (ok (equal (line-and-offset "PageDown") '(4 0)))
      (ok (equal (line-and-offset "PageDown") '(8 80)))
      (ok (equal (line-and-offset "PageDown") '(9 100)))
      (ok (equal (line-and-offset "PageUp") '(5 100)))
      (ok (equal (line-and-offset "PageUp") '(1 20)))
      (press run "Ctrl+Home")
      (ok (equal (line-and-offset "Shift+PageDown") '(4 0)))
      (ok (equal (car (core:rendered-text-selection run +field+)) 0) "selecting"))))

;;; ---- the pointer ----

(defun point (run name x y &rest more)
  (apply #'input run name :x x :y y more))

(defun press-at (run x y &rest more)
  (apply #'point run :pointer-down x y :button :left more))

(deftest the-pointer-selects
  (let ((run (start-text :text-input "|one two three")) (y 34))
    (press-at run 50 y)
    (point run :pointer-up 50 y :button :left)
    (ok (equal (state-of run) "one| two three"))
    (testing "with Shift it goes on from there"
      (press-at run 76 y :modifiers '(:shift))
      (point run :pointer-up 76 y :button :left)
      (ok (equal (state-of run) "one^ two| three"))
      (press-at run 31 y :modifiers '(:shift))
      (point run :pointer-up 31 y :button :left)
      (ok (equal (state-of run) "|one^ two three")))
    (testing "a double click takes a word, a drag from it more of them"
      (press-at run 60 y :clicks 2)
      (ok (equal (state-of run) "one ^two| three"))
      (point run :pointer-move 92 y)
      (ok (equal (state-of run) "one ^two three|"))
      (point run :pointer-move 40 y)
      (ok (equal (state-of run) "|one two^ three") "back over the first word")
      (point run :pointer-up 40 y :button :left))
    (testing "a triple click takes it all"
      (press-at run 60 y :clicks 3)
      (ok (equal (state-of run) "^one two three|")))))

(deftest a-triple-click-takes-a-line
  (let ((run (start-text :textarea (string-of "|ab cd" 10 "ef"))))
    (press-at run 40 37 :clicks 3)
    (ok (equal (state-of run) (string-of "^ab cd|" 10 "ef")))))

(deftest a-drag-out-of-the-field-scrolls
  (testing "a line"
    (let ((run (start-text :text-input (string-of "|" (make-string 100 :initial-element #\a)))))
      (press-at run 35 34)
      ;; 470 units from the start of the text: gap 72; there it is 468 + 1 - 340 scrolled
      (point run :pointer-move 500 34)
      (ok (equal (core:rendered-text-selection run +field+) '(1 . 72)))
      (ok (equal (caret-box run) '(369 24 1 20)))
      (point run :pointer-up 500 34 :button :left)))
  (testing "an area"
    (let ((run (start-text :textarea (format nil "|~{~D~^~%~}" (loop for i below 10 collect i)))))
      (press-at run 31 30)
      (point run :pointer-move 31 137)
      (ok (equal (core:rendered-text-selection run +field+) '(0 . 10)) "the sixth line")
      (ok (equal (core:rendered-scroll run +field+) '(0 80))))))

;;; ---- what shows ----

(deftest-parametrize the-place-of-the-caret
    ((start box)
     ("|one" '(30 24 1 20)) ("o|ne" '(37 24 1 20)) ("on|e" '(43 24 1 20)) ("one|" '(50 24 1 20))
     ("|" '(30 24 1 20)))
  (ok (equal (caret-box (start-text :text-input start)) box)))

(deftest the-caret-of-one-field
  (let ((run (start-nodes (lambda (model)
                            (list (text-node :text-input model) (ui:button "B" :key "b")))
                          '(:v "one"))))
    (focus run +field+)
    (ok (equal (caret-box run) '(30 24 1 20)))
    (press run "Ctrl+a")
    (ok (equal (selection-boxes run) '((30 24 20 20))))
    (focus run '("main" "b"))
    (ok (null (caret-box run)) "it has not the focus")
    (ok (null (selection-boxes run)))
    (ok (null (core:rendered-caret-rectangle run '("main" "b"))) "a button has none")
    (ok (null (core:rendered-selection-rectangles run '("main" "b"))))
    (ok (null (core:rendered-caret-rectangle run '("main" "nothing"))))))

(deftest-parametrize the-place-of-a-selection
    ((title kind start boxes)
     ("none" :text-input "o|ne" '())
     ("some of a line" :text-input "o^ne| two" '((37 24 13 20)))
     ("one that goes back" :text-input "o|ne^ two" '((37 24 13 20)))
     ("lines, one of them empty" :textarea (string-of "a^b" 10 10 "cd|e")
                                 '((37 27 6 20) (30 67 13 20))))
  (testing title
    (let ((run (start-node (lambda (model)
                             (apply #'text-node kind model
                                    (when (eq kind :textarea) '(:rows 5))))
                           start)))
      (ok (equal (selection-boxes run) boxes)))))

(deftest a-long-line-scrolls-by-the-least
  (let ((run (start-text :text-input (string-of "|" (make-string 100 :initial-element #\a)))))
    ;; the text is 650 wide, its room goes from 30 to 370
    (press run "End")
    (ok (equal (caret-box run) '(369 24 1 20)))
    (press run "ArrowLeft" "ArrowLeft")
    (ok (equal (caret-box run) '(356 24 1 20)) "the caret moves, not the text")
    (press run "End" "Backspace" "Backspace")
    (ok (equal (caret-box run) '(369 24 1 20)) "no room is left empty")
    (press run "Home")
    (ok (equal (caret-box run) '(30 24 1 20)))
    (press run "Ctrl+a")
    (ok (equal (selection-boxes run) '((30 24 339 20)))
        "what shows of it: the text ends at the caret")))

(deftest an-area-scrolls-to-the-caret
  (let ((run (start-text :textarea (format nil "|~{~D~^~%~}" (loop for i below 10 collect i)))))
    ;; two lines show, from 27 to 67
    (press run "Ctrl+End")
    (ok (equal (core:rendered-scroll run +field+) '(0 160)))
    (ok (equal (caret-box run) '(37 47 1 20)))
    (input run :wheel :x 60 :y 40 :dy -160)
    (ok (equal (core:rendered-scroll run +field+) '(0 0)))
    (ok (null (caret-box run)) "scrolled away, and it stays so")
    (play run '(:type "x"))
    (ok (equal (core:rendered-scroll run +field+) '(0 160)) "until something is typed")
    (ok (equal (caret-box run) '(43 47 1 20)))))
