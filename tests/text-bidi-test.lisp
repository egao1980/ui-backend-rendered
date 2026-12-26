(in-package #:ui-backend-rendered/tests)

;;; Texts of both directions, with the measurer double of TEXT-MEASURER: a cluster is 10 wide. The room
;;; of a text goes from 30 to 370; a line from right to left ends at 369, so that the caret at its
;;; beginning still shows. Hebrew is written with code points: 1488 is alef, 1489 bet and so on; in
;;; the comments it is A B G.

(defun start-bidi (kind text &rest options)
  "A field of KIND with the parts TEXT, the caret before them, with the measurer double."
  (let ((run (apply #'start-model (lambda (model) (apply #'text-node kind model options))
                    (list :v (apply #'string-of text)) (list :measurer (make-instance 'bidi-measurer)))))
    (focus run +field+)
    (press run "Home")
    run))

(defun place-of (run) (list (caret-of run) (first (caret-box run))))

(defun places (run chord count)
  "Where the caret is before and after each of COUNT presses of CHORD: (INDEX X) each."
  (cons (place-of run) (loop repeat count do (press run chord) collect (place-of run))))

;;; ---- the double itself ----

(deftest-parametrize the-double-orders-a-line
    ((title base text order)
     ("left to right only" :ltr '("ab c") '("ab c"))
     ("ab ABG cd" :ltr '("ab" 1488 1489 1490 "cd") '("ab" 1490 1489 1488 "cd"))
     ("the same from right to left" :rtl '("ab" 1488 1489 1490 "cd") '("cd" 1490 1489 1488 "ab"))
     ("a number between" :rtl '(1488 1489 " 12 " 1490) '(1490 " 12 " 1489 1488))
     ("a number behind, left to right" :ltr '("a " 1488 1489 " 12") '("a 12 " 1489 1488)))
  (testing title
    (let ((text (apply #'string-of text)))
      (canvas:with-text-layout (layout (make-instance 'bidi-measurer) text
                                       (canvas:make-text-style :size 13 :direction base))
        (let ((cells (loop for index below (length text)
                           collect (cons (first (canvas:text-index-box layout index)) index))))
          (ok (equal (loop for (nil . index) in (sort cells #'< :key #'car)
                           collect (char text index))
                     (coerce (apply #'string-of order) 'list))))))))

;;; ---- moving ----

(deftest-parametrize the-arrows-go-where-they-point
    ((title text there back)
     ;; on screen: a b G B A c d, from 30
     ("ab ABG cd" '("ab" 1488 1489 1490 "cd")
                  '(("ArrowRight" (0 30) (1 40) (2 50) (4 60) (3 70) (2 80) (6 90) (7 100) (7 100)))
                  '(("ArrowLeft" (7 100) (6 90) (5 80) (3 70) (4 60) (5 50) (1 40) (0 30) (0 30))))
     ;; on screen: D a b G B A, up to 369
     ("ABG ab D" '(1488 1489 1490 "ab" 1491)
                 '(("ArrowLeft" (0 369) (1 359) (2 349) (3 339) (4 329) (3 319) (6 309) (6 309)))
                 '(("ArrowRight" (6 309) (5 319) (4 329) (5 339) (2 349) (1 359) (0 369) (0 369))))
     ;; on screen: B 1 2 A; the number goes from left to right in its place
     ("A 12 B" '(1488 "12" 1489)
               '(("ArrowLeft" (0 369) (1 359) (2 349) (1 339) (4 329)))
               '(("ArrowRight" (4 329) (3 339) (2 349) (3 359) (0 369)))))
  (testing title
    (let ((run (start-bidi :text-input text)))
      (dolist (part (append there back))
        (destructuring-bind (chord &rest expected) part
          (ok (equal (places run chord (1- (length expected))) expected) chord))))))

(deftest-parametrize the-direction-of-a-paragraph
    ((title text home end)
     ("Latin" '("ab" 1488) 30 50)
     ("Hebrew" '(1488 1489) 369 349)
     ;; on screen A, a space, 1, 2: the number begins at its own left
     ("digits first, then Hebrew" '("12 " 1488) 349 329)
     ("digits first, then Latin" '("12 a") 30 70)
     ("digits only" '("12") 30 50)
     ("nothing" '() 30 30))
  (testing title
    (let ((run (start-bidi :text-input text)))
      (ok (= (first (caret-box run)) home))
      (press run "End")
      (ok (= (first (caret-box run)) end)))))

(deftest-parametrize words-in-both-directions
    ((title text there back)
     ("Hebrew: left is forward" '(1488 1489 1490 " " 1491 1492)
                                '("Ctrl+ArrowLeft" 0 4 6 6) '("Ctrl+ArrowRight" 6 4 0 0))
     ("Hebrew in Latin: right is" '("ab " 1488 1489 " cd")
                                  '("Ctrl+ArrowRight" 0 3 6 8) '("Ctrl+ArrowLeft" 8 6 3 0)))
  (testing title
    (let ((run (start-bidi :text-input text)))
      (dolist (part (list there back))
        (destructuring-bind (chord &rest expected) part
          (ok (equal (mapcar #'first (places run chord (1- (length expected)))) expected)
              chord))))))

(deftest paragraphs-have-their-own-direction
  (let ((run (start-bidi :textarea '("ab" 10 1488 1489 10 "cd") :rows 5)))
    (ok (equal (caret-box run) '(30 27 1 20)))
    ;; nearest to x 30 in the second line is its end, at 349; then x 30 again
    (press run "ArrowDown")
    (ok (equal (caret-of run) 5))
    (ok (equal (caret-box run) '(349 47 1 20)))
    (press run "ArrowDown")
    (ok (equal (caret-of run) 6))
    (ok (equal (caret-box run) '(30 67 1 20)))
    (press run "ArrowUp" "Home")
    (ok (equal (caret-box run) '(369 47 1 20)) "it begins at the right")))

(deftest lines-from-right-to-left-follow-each-other
  (let ((run (start-bidi :textarea '(1488 10 1489) :rows 5)))
    ;; to the left: over alef, into the next line, over bet
    (ok (equal (mapcar #'first (places run "ArrowLeft" 3)) '(0 1 2 3)))
    (ok (equal (mapcar #'first (places run "ArrowRight" 3)) '(3 2 1 0)))))

;;; ---- selecting ----

(deftest a-selection-over-a-change-of-direction
  (let ((run (start-bidi :text-input '("ab" 1488 1489 1490 "cd"))))
    ;; b, alef and bet are in it; on screen a [b] G [B A] c d
    (press run "ArrowRight" "Shift+ArrowRight" "Shift+ArrowRight")
    (ok (equal (core:rendered-text-selection run +field+) '(1 . 4)))
    (ok (equal (selection-boxes run) '((40 24 10 20) (60 24 20 20))))
    (testing "an arrow goes to its edge on screen"
      (press run "ArrowRight")
      (ok (equal (place-of run) '(2 80)))
      (press run "Home" "ArrowRight" "Shift+ArrowRight" "Shift+ArrowRight" "ArrowLeft")
      (ok (equal (place-of run) '(1 40))))))

(deftest a-selection-from-right-to-left
  (let ((run (start-bidi :text-input '(1488 1489 1490))))
    (press run "Shift+ArrowLeft" "Shift+ArrowLeft")
    (ok (equal (core:rendered-text-selection run +field+) '(0 . 2)))
    (ok (equal (selection-boxes run) '((349 24 20 20))))
    (press run "ArrowRight")
    (ok (equal (place-of run) '(0 369)))
    (press run "Shift+End" "ArrowLeft")
    (ok (equal (place-of run) '(3 339)))))

(deftest-parametrize a-point-in-both-directions
    ((x index place) (33 0 30) (37 1 40) (52 5 50) (57 4 60) (63 4 60) (67 3 70) (72 3 70)
     (78 2 80) (82 5 80) (88 6 90) (200 7 100))
  (let ((run (start-bidi :text-input '("ab" 1488 1489 1490 "cd"))))
    (click-at run x 34)
    (ok (equal (place-of run) (list index place)))))

(deftest a-double-click-on-hebrew
  (let ((run (start-bidi :text-input '("ab " 1488 1489 1490))))
    (press-at run 75 34 :clicks 2)
    (ok (equal (core:rendered-text-selection run +field+) '(3 . 6)))
    (ok (equal (selection-boxes run) '((60 24 30 20))))))

;;; ---- editing ----

(deftest-parametrize editing-is-logical
    ((title text chords after index)
     ;; the caret stands between G and B on screen, behind bet in the text
     ("Backspace" '("ab" 1488 1489 1490 "cd")
                  '("ArrowRight" "ArrowRight" "ArrowRight" "Backspace") '("ab" 1488 1490 "cd") 3)
     ("Delete" '("ab" 1488 1489 1490 "cd")
               '("ArrowRight" "ArrowRight" "ArrowRight" "Delete") '("ab" 1488 1489 "cd") 4)
     ("Backspace at the end of Hebrew" '(1488 1489) '("End" "Backspace") '(1488) 1)
     ("Ctrl+Backspace" '(1488 1489 " " 1490) '("End" "Ctrl+Backspace") '(1488 1489 " ") 3))
  (testing title
    (let ((run (start-bidi :text-input text)))
      (apply #'press run chords)
      (ok (equal (shown-text run) (apply #'string-of after)))
      (ok (= (caret-of run) index)))))

(deftest typing-from-right-to-left
  (let ((run (start-bidi :text-input '())))
    (ok (equal (loop for letter in '(1488 1489 1490)
                     do (play run (list :enter (string-of letter)))
                     collect (place-of run))
               '((1 359) (2 349) (3 339)))
        "the text grows to the left from the first letter on")))

;;; ---- what shows ----

(deftest a-long-line-from-right-to-left
  (let ((run (start-bidi :text-input (loop repeat 50 collect 1488))))
    (ok (equal (place-of run) '(0 369)))
    (press run "End")
    (ok (equal (place-of run) '(50 30)))
    (press run "ArrowRight")
    (ok (equal (place-of run) '(49 40)) "the caret moves, not the text")
    (press run "Home")
    (ok (equal (place-of run) '(0 369)))))

(defun drawn-texts (run)
  "(TEXT LEFT Y DIRECTION) of each :TEXT in RUN's picture. LEFT is where its first cell from the left
is: a text from right to left that has a width stands at the right end of it."
  (loop for (nil text x y style width) in (ops :text (picture run))
        for direction = (getf style :direction)
        collect (list text
                      (if (and width (eq direction :rtl)) (- (+ x width) (* 10 (length text))) x)
                      y direction)))

(deftest a-line-is-drawn-in-its-direction
  (testing "Hebrew: where its caret places are, with its direction"
    (ok (equal (drawn-texts (start-bidi :text-input '(1488 1489)))
               (list (list (string-of 1488 1489) 349 24 :rtl)))))
  (testing "an area: each paragraph by itself"
    (ok (equal (drawn-texts (start-bidi :textarea '("ab" 10 1488 1489) :rows 5))
               (list '("ab" 30 27 :ltr) (list (string-of 1488 1489) 349 47 :rtl)))))
  (testing "a label stays as it was"
    (ok (equal (drawn-texts (start (window-of (ui:text (string-of 1488) :key "x"))
                                   :measurer (make-instance 'bidi-measurer)))
               (drawn-texts (start (window-of (ui:text (string-of 1488) :key "x"))))))))

(deftest a-measurer-of-one-direction
  (let ((run (start-text :text-input "|")))
    (set-model run :v (string-of 1488 1489))
    (press run "Home")
    (ok (equal (caret-box run) '(30 24 1 20)))
    (press run "ArrowRight")
    (ok (= (caret-of run) 1))
    (ok (equal (caret-box run) '(37 24 1 20)))))
