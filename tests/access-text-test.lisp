(in-package #:ui-backend-rendered/tests)

;;; Text for a client: runs and their characters, the indices of Lisp against theirs, the
;;; selection, lines, a composition, and the reader RENDERED-TEXT-LINES.

(defparameter +family+ (string-of #x1F468 #x200D #x1F469 #x200D #x1F467) "Five characters, one shown.")
(defparameter +flag+ (string-of #x1F1EB #x1F1F7) "Two characters, one shown.")
(defparameter +accented+ (string-of #\e #x301) "Two characters, one shown.")

(defun start-field (kind text &rest options)
  "A run with a field of KIND, key \"x\", that has TEXT and the focus."
  (let ((run (apply #'start-model (lambda (model) (text-node kind model)) (list :v text) options)))
    (focus run +field+)
    run))

(defun field-node (tree) (find-if (lambda (node) (says-p node :text-selection)) (nodes-of tree)))
(defun runs-of (tree) (remove :text-run (children-of tree (field-node tree)) :key #'role-of
                                                                              :test-not #'eq))
(defun run-values (tree) (mapcar (lambda (node) (said node :value)) (runs-of tree)))

(defun client-place (tree end)
  "The caret (:CARET) or the anchor (:ANCHOR) of the field as (NUMBER-OF-RUN . INDEX)."
  (destructuring-bind (anchor caret) (said (field-node tree) :text-selection)
    (let ((place (if (eq end :caret) caret anchor)))
      (cons (position (car place) (runs-of tree) :key #'first) (cdr place)))))

;;; ---- characters ----

(deftest-parametrize characters-have-their-bytes
    ((title text lengths starts)
     ("nothing" "" '() '())
     ("ascii" "one two" '(1 1 1 1 1 1 1) '(0 4))
     ("cyrillic" (string-of #x43F #x440 #x438) '(2 2 2) '(0))
     ("a combining mark" (string-of "a" +accented+ "b") '(1 3 1) '(0))
     ("beyond the first plane" (string-of "a" #x1F600 "b") '(1 4 1) '(0 1 2))
     ("a family" (string-of "a" +family+ "b") '(1 18 1) '(0 1 2))
     ("flags" (string-of +flag+ +flag+) '(8 8) '(0 1))
     ("words and marks" "a, b" '(1 1 1 1) '(0 1 3)))
  (testing title
    (let* ((tree (tree (start-field :text-input text))) (runs (runs-of tree)))
      (ok (= (length runs) 1))
      (ok (equal (said (first runs) :value) text))
      (ok (equal (said (first runs) :character-lengths) lengths))
      (ok (equal (said (first runs) :word-starts) starts))
      (ok (eq (said (first runs) :text-direction) :left-to-right))
      (ok (null (said (field-node tree) :value)) "the text is in the run alone")
      (ok (null (tree-problems tree))))))

(deftest-parametrize a-caret-is-a-count-of-characters
    ((title text keys place)
     ("ascii" "abcd" '("Home" "ArrowRight") '(0 . 1))
     ("at the end" "abcd" '("End") '(0 . 4))
     ("after a family" (string-of "a" +family+ "b") '("Home" "ArrowRight" "ArrowRight") '(0 . 2))
     ("after an accent" (string-of +accented+ "b") '("Home" "ArrowRight") '(0 . 1))
     ("after a flag" (string-of +flag+ +flag+) '("End" "ArrowLeft") '(0 . 1))
     ("in nothing" "" '("End") '(0 . 0)))
  (testing title
    (let ((run (start-field :text-input text)))
      (apply #'press run keys)
      (ok (equal (client-place (tree run) :caret) place))
      (ok (equal (client-place (tree run) :anchor) place)))))

(deftest a-selection-has-its-direction
  (let ((run (start-field :text-input "abcd")))
    (press run "Home" "ArrowRight" "Shift+ArrowRight" "Shift+ArrowRight")
    (ok (equal (client-place (tree run) :anchor) '(0 . 1)))
    (ok (equal (client-place (tree run) :caret) '(0 . 3)))
    (press run "End" "Shift+ArrowLeft")
    (ok (equal (client-place (tree run) :anchor) '(0 . 4)))
    (ok (equal (client-place (tree run) :caret) '(0 . 3)))))

(deftest where-the-characters-are
  ;; the fixed measurer: 7, 6, 7 and so on, from the left edge of the text
  (let* ((run (start-field :text-input "abc")) (node (first (runs-of (tree run)))))
    (ok (equal (said node :character-positions) '(0 7 13)))
    (ok (equal (said node :character-widths) '(7 6 7)))
    (ok (= (third (said node :bounds)) 20))
    (press run "End")
    (ok (= (first (core:rendered-caret-rectangle run +field+))
           (+ (first (said node :bounds)) 20)))))

(deftest where-they-are-at-another-scale
  ;; 6 1/2 units a character, on whole pixels: 13 each
  (let ((node (first (runs-of (tree (start-field :text-input "abc" :scale 2))))))
    (ok (equal (said node :character-positions) '(0 13 26)))
    (ok (equal (said node :character-widths) '(13 13 13)))))

;;; ---- lines ----

(deftest-parametrize a-break-belongs-to-the-line-it-ends
    ((title text values lengths)
     ("two lines" (format nil "ab~%c") (list (format nil "ab~%") "c") '((1 1 1) (1)))
     ("an empty line" (format nil "a~%~%c") (list (format nil "a~%") (format nil "~%") "c")
      '((1 1) (1) (1)))
     ("an empty last line" (format nil "a~%") (list (format nil "a~%") "") '((1 1) ())))
  (testing title
    (let* ((tree (tree (start-field :textarea text))) (runs (runs-of tree)))
      (ok (equal (run-values tree) values))
      (ok (equal (mapcar (lambda (node) (said node :character-lengths)) runs) lengths))
      (ok (notany (lambda (node) (says-p node :next-on-line)) runs))
      (ok (null (tree-problems tree))))))

(deftest a-caret-before-a-break
  (let ((run (start-field :textarea (format nil "ab~%c"))))
    (press run "Ctrl+Home" "End")
    (ok (equal (client-place (tree run) :caret) '(0 . 2)) "before the break, not after it")
    (press run "ArrowRight")
    (ok (equal (client-place (tree run) :caret) '(1 . 0)))
    (press run "Ctrl+End")
    (ok (equal (client-place (tree run) :caret) '(1 . 1)))))

(deftest a-caret-at-a-soft-wrap
  ;; a word wider than the field: one index is the end of a line and the start of the next
  (let ((run (start-field :textarea (make-string 100 :initial-element #\w))))
    (ok (> (length (runs-of (tree run))) 1))
    (press run "Ctrl+Home" "End")
    (let ((count (length (said (first (runs-of (tree run))) :character-lengths))))
      (ok (equal (client-place (tree run) :caret) (cons 0 count)))
      (press run "ArrowDown" "Home")
      (ok (equal (client-place (tree run) :caret) '(1 . 0))))
    (ok (equal (apply #'concatenate 'string (run-values (tree run))) (shown-text run)))
    (ok (null (tree-problems (tree run))))))

(deftest the-space-a-line-breaks-at
  ;; 50 characters fit, the last a space; End stops before it
  (let ((run (start-field :textarea (format nil "~{~A~^ ~}" (loop repeat 20 collect "wwww")))))
    (press run "Ctrl+Home" "End")
    (ok (equal (mapcar #'length (run-values (tree run))) '(50 49)) "the space is of the line it ends")
    (ok (equal (client-place (tree run) :caret) '(0 . 49)))
    (press run "ArrowRight")
    (ok (equal (client-place (tree run) :caret) '(1 . 0)))))

(deftest a-line-longer-than-a-run
  (let* ((text (make-string 600 :initial-element #\a))
         (run (start-field :text-input text)) (tree (tree run)) (runs (runs-of tree)))
    (ok (equal (mapcar (lambda (node) (length (said node :character-lengths))) runs) '(255 255 90)))
    (ok (equal (apply #'concatenate 'string (run-values tree)) text))
    (ok (eql (said (first runs) :next-on-line) (first (second runs))))
    (ok (eql (said (third runs) :previous-on-line) (first (second runs))))
    (press run "End")
    (ok (equal (client-place (tree run) :caret) '(2 . 90)))
    (ok (null (tree-problems (tree run))))))

(deftest two-directions-on-a-line
  (let* ((run (start-field :text-input (string-of "ab" #x5D0 #x5D1 "cd") :measurer (make-instance 'bidi-measurer)))
         (tree (tree run)) (runs (runs-of tree)))
    (ok (equal (mapcar (lambda (node) (said node :text-direction)) runs)
               '(:left-to-right :right-to-left :left-to-right)))
    (ok (equal (run-values tree) (list "ab" (string-of #x5D0 #x5D1) "cd")) "in the order of the text")
    (ok (equal (first (said (second runs) :character-positions)) 0) "from the right edge")
    (ok (eql (said (first runs) :next-on-line) (first (second runs))))
    (ok (null (tree-problems tree)))))

(deftest lines-out-of-view-have-their-text
  (let* ((text (format nil "~{~A~^~%~}" (loop for i below 100 collect i)))
         (runs (runs-of (tree (start-field :textarea text)))))
    (ok (= (length runs) 100))
    (ok (= (count-if (lambda (node) (says-p node :bounds)) runs)
           (count-if (lambda (node) (says-p node :character-positions)) runs)))
    (ok (< 0 (count-if (lambda (node) (says-p node :bounds)) runs) 20) "places for what is in view")
    (ok (every (lambda (node) (says-p node :character-lengths)) runs))))

;;; ---- composing ----

(deftest a-composition-is-read-as-it-shows
  (let ((run (start-field :text-input "ab")))
    (press run "End")
    (compose run "xy")
    (ok (equal (run-values (tree run)) '("abxy")))
    (ok (equal (client-place (tree run) :caret) '(0 . 4)))
    (compose run "")
    (ok (equal (run-values (tree run)) '("ab")))))

;;; ---- the reader ----

(deftest the-lines-of-a-field
  (let ((run (start-field :text-input "abc")))
    (destructuring-bind (x y width height) (said (first (runs-of (tree run))) :bounds)
      (ok (equal (core:rendered-text-lines run +field+)
                 `((:start 0 :end 3 :rectangle (,x ,y ,width ,height)
                    :clusters ((0 1 ,x 7 :left-to-right) (1 2 ,(+ x 7) 6 :left-to-right)
                               (2 3 ,(+ x 13) 7 :left-to-right)))))))))

(deftest some-of-the-lines
  (let* ((run (start-field :textarea (format nil "ab~%~%c"))) (lines (core:rendered-text-lines run +field+)))
    (ok (equal (mapcar (lambda (line) (list (getf line :start) (getf line :end))) lines)
               '((0 2) (3 3) (4 5))))
    (ok (null (getf (second lines) :clusters)))
    (ok (equal (core:rendered-text-lines run +field+ 1 1) (list (second lines))))
    (ok (equal (core:rendered-text-lines run +field+ 1) (rest lines)))
    (ok (null (core:rendered-text-lines run +field+ 3)))))

(deftest-parametrize there-are-no-lines-of
    ((title node)
     ("no field" (ui:button "b" :key "x")) ("a secret field" (ui:text-input "t" :value "hunter2" :key "x" :a11y '(:secret t)))
     ("nothing" (ui:text "t" :key "other")) ("what is hidden" (ui:text-input "t" :value "a" :key "x" :visible nil)))
  (testing title
    (ok (null (core:rendered-text-lines (start (window-of node)) +field+)))))
