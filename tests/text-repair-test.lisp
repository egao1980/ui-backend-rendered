(in-package #:ui-backend-rendered/tests)

;;; What an independent review of text input found, one after the other.

(defun start-updating (nodes init update &rest options)
  "START-NODES with an UPDATE of its own."
  (apply #'start (program (lambda (model)
                            (ui:window (funcall nodes model) :key "main" :title "T"))
                          :init init :update update)
         options))

(defun numbered-lines (count)
  "COUNT lines of 30 characters, their breaks included."
  (format nil "~{~29,'0D~%~}" (loop for i below count collect i)))

(defun weights (measurer steps)
  "The characters MEASURER lays out in each of STEPS, functions."
  (loop for step in steps
        do (setf (weight measurer) 0)
           (funcall step)
        collect (weight measurer)))

(defun shown-in (run)
  "The one text of RUN's picture."
  (format nil "~{~A~}" (texts (picture run))))

;;; ---- the paragraphs that are kept ----

(deftest a-small-text-beside-a-large-one
  ;; the small one changes with every key
  (let* ((measurer (make-instance 'weighing-measurer))
         (run (start-nodes (lambda (model)
                             (list (text-node :textarea model :rows 3)
                                   (ui:textarea "u" :key "u" :rows 3 :read-only t
                                                    :value (format nil "~D characters"
                                                                   (length (getf model :v))))))
                           (list :v (numbered-lines 2000)) :measurer measurer)))
    (focus run +field+)
    (press run "Ctrl+Home")
    (play run '(:type "y"))
    (picture run)
    (let ((weights (weights measurer (loop repeat 300
                                           collect (lambda ()
                                                     (play run '(:enter "z"))
                                                     (picture run))))))
      (ok (< (reduce #'max weights) 3000) "characters laid out for a key"))))

(deftest areas-of-many-widths
  ;; one inside the frame of the other, so that each is narrower: more widths than are kept for one
  ;; value
  (let* ((measurer (make-instance 'weighing-measurer))
         (names '(:a :b :c :d :e :f))
         (run (start-nodes (lambda (model)
                             (labels ((nest (names)
                                        (when names
                                          (list (ui:textarea "t" :value (getf model (first names))
                                                                 :rows 2 :key "area"
                                                                 :on-change `(:set ,(first names)))
                                                (ui:card (nest (rest names)) :key "card")))))
                               (nest names)))
                           (loop for name in names append (list name (numbered-lines 300)))
                           :measurer measurer :width 600 :height 2000)))
    (flet ((turn ()
             (loop for nil in names
                   for cards = '() then (cons "card" cards)
                   do (focus run `("main" ,@cards "area"))
                      (press run "Ctrl+Home")
                      (play run '(:type "x"))
                      (picture run))))
      (turn)
      (ok (< (reduce #'max (weights measurer (list #'turn #'turn))) 6000)
          "characters laid out for six keys"))))

(deftest the-paragraphs-of-a-gone-field-are-forgotten
  (let* ((measurer (make-instance 'weighing-measurer))
         (text (numbered-lines 500))
         (run (start-nodes (lambda (model)
                             (list* (text-node :text-input model)
                                    (when (getf model :big)
                                      (list (ui:textarea "u" :key "u" :rows 3 :value text)))))
                           (list :v "" :big t) :measurer measurer)))
    (flet ((show (shown-p) (lambda () (set-model run :big shown-p) (picture run))))
      (destructuring-bind (gone again) (weights measurer (list (show nil) (show t)))
        (ok (< gone 3000))
        ;; the only sign from outside: it has to be laid out again
        (ok (>= again (count #\Newline text :test-not #'eql)))))))

;;; ---- choosing ----

(defun start-combobox (&rest options)
  "A combobox whose text is :V and whose value is :VAL."
  (start-nodes (lambda (model)
                 (list (apply #'ui:combobox "t" (list (ui:option "Apple" :key "apple")
                                                      (ui:option "Pear" :key "pear"))
                              :key "x" :value (getf model :val) :text (getf model :v)
                              :on-search '(:set :v) :on-change '(:set :val) options)))
               '(:v "" :val nil)))

(deftest-parametrize a-choice-is-a-record-with-its-key
    ((title options back over)
     ("an option" ()
      '((("main" "x") :search "pe"))
      '((("main" "x") :search "Pear")))
     ("with free text" '(:free t)
      '((("main" "x") :search "pe") (("main" "x") :change "pe"))
      '((("main" "x") :search "Pear") (("main" "x") :change "pear"))))
  (testing title
    (let ((run (apply #'start-combobox options)) (chosen '((("main" "x") :change "pear"))))
      (focus run +field+)
      (play run '(:type "pe"))
      (ok (equal (press run "ArrowDown" "ArrowDown" "Enter") chosen))
      (ok (equal (undo-counts run) '(2 . 0)))
      (ok (equal (caret-of run) 4) "the caret is behind it")
      (loop repeat 2
            do (ok (equal (press run "Ctrl+z") back) "a typed text again")
               (ok (equal (shown-in run) "pe"))
               (ok (equal (undo-counts run) '(1 . 1)))
               (ok (equal (press run "Ctrl+y") chosen) "the key and not the label")
               (ok (equal (shown-in run) "Pear"))
               (ok (equal (undo-counts run) '(2 . 0))))
      ;; back to it from what was typed behind it: the text is the option's again
      (play run '(:type "s"))
      (ok (equal (undo-counts run) '(3 . 0)))
      (ok (equal (press run "Ctrl+z") over))
      (ok (equal (shown-in run) "Pear")))))

(deftest the-label-that-was-typed-is-chosen
  ;; the text stays and the value is another: a record all the same
  (let ((run (start-combobox)))
    (focus run +field+)
    (play run '(:type "Pear"))
    (press run "ArrowDown" "ArrowDown" "Enter")
    (ok (equal (undo-counts run) '(2 . 0)))
    (ok (equal (press run "Ctrl+z" "Ctrl+y")
               '((("main" "x") :search "Pear") (("main" "x") :change "pear"))))
    (ok (equal (shown-in run) "Pear"))
    ;; the same option again is nothing
    (press run "ArrowDown" "ArrowDown" "Enter")
    (ok (equal (undo-counts run) '(2 . 0)))))

(deftest an-agent-chooses
  (let ((run (start-on (make-backend)
                       (program (lambda (model)
                                  (ui:window
                                   (list (ui:combobox "t" (list (ui:option "Pear" :key "pear"))
                                                      :key "x" :value (getf model :val)
                                                      :on-search '(:set :v)
                                                      :on-change '(:set :val)))
                                   :key "main" :title "T"))
                                :init '(:val nil) :update #'set-update)
                       :agent-access :act)))
    (focus run +field+)
    (play run '(:type "pe"))
    (ui:ui-act +field+ :change :value "pear" :run run)
    (ui:ui-run-step run)
    (ok (equal (shown-in run) "Pear"))
    (ok (equal (undo-counts run) '(2 . 0)))
    (ok (equal (press run "Ctrl+z") '((("main" "x") :search "pe"))))
    (ok (equal (shown-in run) "pe"))
    (ok (equal (press run "Ctrl+y") '((("main" "x") :change "pear"))))
    (ok (equal (shown-in run) "Pear"))))

(deftest two-choices-are-two-records
  (let ((run (start-combobox)))
    (focus run +field+)
    (press run "ArrowDown" "ArrowDown" "Enter")
    (press run "ArrowDown" "ArrowUp" "ArrowUp" "Enter")
    (ok (equal (shown-in run) "Apple"))
    (ok (equal (undo-counts run) '(2 . 0)))
    (press run "Ctrl+z")
    (ok (equal (shown-in run) "Pear"))
    (press run "Ctrl+z")
    (ok (equal (undo-counts run) '(0 . 2)))
    (ok (equal (press run "Ctrl+y" "Ctrl+y")
               '((("main" "x") :change "pear") (("main" "x") :change "apple"))))
    (ok (equal (shown-in run) "Apple"))))

(deftest the-choice-before-shows-without-a-text-of-the-program
  (let ((run (start-uncontrolled :on-search '(:set :q) :on-change '(:set :val))))
    (focus run +field+)
    (press run "ArrowDown" "ArrowDown" "Enter")
    (press run "ArrowDown" "ArrowUp" "ArrowUp" "Enter")
    (ok (member "Oslo" (texts (picture run)) :test #'equal))
    (press run "Ctrl+z")
    (ok (member "Rome" (texts (picture run)) :test #'equal))))

(defun start-uncontrolled (&rest options)
  "A combobox beside a text, whose program gives it neither :TEXT nor, without OPTIONS, :VALUE."
  (start-nodes (lambda (model)
                 (list (ui:text (format nil "<~A>" (getf model :q)) :key "z")
                       (apply #'ui:combobox "t" (list (ui:option "Oslo" :key "oslo")
                                                      (ui:option "Rome" :key "rome"))
                              :key "x" :value (getf model :val) options)))
               '(:q "" :val nil)))

(deftest-parametrize what-is-typed-shows-without-a-text-of-the-program
    ((title options)
     ("the search is ignored" '(:on-search :ignored))
     ("the model changes" '(:on-search (:set :q)))
     ("nobody searches" ())
     ("free text" '(:free t :on-search (:set :q) :on-change (:set :val)))
     ("free text, changes alone" '(:free t :on-change (:set :q))))
  (testing title
    (let ((run (apply #'start-uncontrolled options)))
      (focus run +field+)
      (input run :text :text "o")
      (ok (member "o" (texts (picture run)) :test #'equal))
      (input run :text :text "x")
      (ok (member "ox" (texts (picture run)) :test #'equal))
      (ok (equal (undo-counts run) '(1 . 0)))
      (press run "Ctrl+z")
      (ok (not (member "ox" (texts (picture run)) :test #'equal)))
      (press run "Ctrl+y")
      (ok (member "ox" (texts (picture run)) :test #'equal)))))

(deftest what-an-agent-searches-shows
  (let ((run (start-on (make-backend)
                       (program (lambda (model)
                                  (declare (ignore model))
                                  (ui:window
                                   (list (ui:combobox "t" (list (ui:option "Oslo" :key "oslo"))
                                                      :key "x" :on-search :ignored))
                                   :key "main" :title "T")))
                       :agent-access :act)))
    (ui:ui-act +field+ :search :value "os" :run run)
    (ui:ui-run-step run)
    (ok (equal (shown-in run) "os"))))

(deftest a-program-that-took-the-text-takes-it-away
  (let ((run (start-nodes (lambda (model)
                            (list (ui:combobox "t" (list (ui:option "Oslo" :key "oslo"))
                                               :key "x" :text (getf model :v)
                                               :on-search '(:set :v))))
                          '(:v nil))))
    (focus run +field+)
    (play run '(:type "os"))
    (ok (equal (shown-in run) "os"))
    (set-model run :v nil)
    (ok (null (texts (picture run))))))

;;; ---- the answer ----

(defun upcase-update (model message)
  (destructuring-bind (what name value) message
    (if (eq what :up)
        (list* name (string-upcase value) model)
        (set-update model message))))

(deftest an-answer-to-the-search-alone
  ;; free text, and nobody takes :CHANGE
  (let ((run (start-updating (lambda (model)
                               (list (ui:combobox "t" (list (ui:option "Apple" :key "apple"))
                                                  :key "x" :free t :text (getf model :v)
                                                  :on-search '(:up :v))))
                             '(:v "") #'upcase-update)))
    (focus run +field+)
    (play run '(:type "ab"))
    (ok (equal (undo-counts run) '(1 . 0)))
    (press run "Ctrl+z")
    (ok (equal (shown-in run) ""))))

(deftest two-fields-before-one-answer
  (let ((run (start-updating (lambda (model)
                               (list (ui:text-input "x" :key "x" :value (getf model :x)
                                                        :on-change '(:up :x))
                                     (ui:text-input "u" :key "u" :value (getf model :u)
                                                        :on-change '(:up :u))))
                             '(:x "" :u "") #'upcase-update)))
    (focus run +field+)
    (dolist (event '((:text :text "a") (:key :chord "Tab") (:text :text "b")))
      (core:rendered-input run event))
    (ui:ui-run-step run)
    (ok (equal (texts (picture run)) '("A" "B")))
    (ok (equal (undo-counts run) '(1 . 0)))
    (ok (equal (core:rendered-undo-counts run '("main" "u")) '(1 . 0)))
    (press run "Shift+Tab" "Ctrl+z")
    (ok (equal (texts (picture run)) '("B")))))

;;; ---- half of a surrogate pair ----

(defparameter +half+ (string-of #xD800))
(defparameter +replacement+ (string-of #xFFFD))

(deftest-parametrize a-lone-surrogate-is-not-entered
    ((title kind)
     ("a line" :text-input)
     ("an area" :textarea)
     ("a combobox" :combobox))
  (testing title
    (let* ((host (core:make-recording-host))
           (run (start-text kind "ab|" :host host)))
      (ok (null (input run :text :text +half+)))
      (ok (equal (undo-counts run) '(0 . 0)))
      (input run :text :text (string-of "c" #xDFFF "d"))
      (ok (equal (state-of run) "abcd|"))
      (setf (core:host-clipboard-text host) (string-of #xDC00 "p" #xD800))
      (press run "Ctrl+v")
      (ok (equal (state-of run) "abcdp|")))))

(deftest a-lone-surrogate-is-not-composed
  (let ((run (start-text :text-input "ab|")))
    (compose run (string-of #xD800 "x" #xDC00 "yz") 4 1)
    (destructuring-bind (&key text start length &allow-other-keys) (core:rendered-composition run)
      (ok (equal (list text start length) '("xyz" 2 1)) "the clause is still on the z"))
    (input run :text :text (string-of "xyz" #xD800))
    (ok (equal (state-of run) "abxyz|"))
    (ok (null (core:rendered-composition run)))
    (compose run "q")
    (compose run +half+)
    (ok (null (core:rendered-composition run)) "nothing is left of it")))

(deftest-parametrize a-lone-surrogate-that-was-set
    ((title measurer kind)
     ("one direction" 'canvas:fixed-measurer :text-input)
     ("both" 'bidi-measurer :text-input)
     ("an area" 'wrapping-measurer :textarea))
  (testing title
    (let* ((text (string-of "ab" #xD800 " cd"))
           (host (core:make-recording-host))
           (run (start-model (lambda (model) (text-node kind model)) (list :v text)
                             :host host
                             :measurer (if (eq measurer 'canvas:fixed-measurer)
                                           (canvas:make-fixed-measurer)
                                           (make-instance measurer)))))
      (focus run +field+)
      (ok (find (string-of "ab" #xFFFD " cd") (texts (picture run)) :test #'equal))
      (press run "Ctrl+Home")
      (ok (equal (loop repeat 6 do (press run "ArrowRight") collect (caret-of run))
                 '(1 2 3 4 5 6)))
      (press run "Ctrl+ArrowLeft" "Ctrl+ArrowLeft")
      (press run "Ctrl+Home" "Ctrl+Shift+End")
      (ok (selection-boxes run))
      (press run "Ctrl+c")
      (ok (equal (core:host-clipboard-text host) (string-of "ab" #xFFFD " cd"))
          "the system gets characters only")
      (press run "Ctrl+End")
      (ok (equal (changes (play run '(:type "e")))
                 (list (concatenate 'string text "e")))
          "the program's own string stays as it is")
      (press run "Ctrl+z")
      (press run "Ctrl+Home" "ArrowRight" "ArrowRight" "Delete")
      (ok (equal (shown-text run) "ab cd")))))

(deftest a-mark-behind-a-lone-surrogate
  (let ((run (start-model (lambda (model) (text-node :text-input model))
                          (list :v (string-of #xD800 #x301)))))
    (focus run +field+)
    (press run "End")
    (press run "Backspace")
    (ok (equal (shown-text run) +half+) "one cluster, as with U+FFFD")))

;;; ---- lines of both directions that wrap ----

(defun start-wrapping (text clusters)
  "An area with TEXT and room for CLUSTERS."
  (let ((run (start-model (lambda (model) (text-node :textarea model :rows 12)) (list :v text)
                          :measurer (make-instance 'wrapping-measurer)
                          :width (+ 60 (* 10 clusters)) :height 400)))
    (focus run +field+)
    (press run "Ctrl+Home")
    run))

(defun walk-to-the-end (run chord)
  "Where the caret is, first and after each press of CHORD, until it stays."
  (loop with here = (stand run)
        for before = here
        collect here
        do (press run chord)
           (setf here (stand run))
        until (equal here before)
        repeat 200))

(deftest a-mixed-text-that-wraps
  ;; "abc def " and "GBA xy" on screen, the capitals for Hebrew
  (let ((run (start-wrapping (string-of "abc def " #x5D0 #x5D1 #x5D2 " xy") 8)))
    (loop repeat 7 do (press run "ArrowRight"))
    (ok (equal (stand run) '(7 (100 27 1 20))))
    ;; into the next row at its left edge, and through the three letters
    (ok (equal (loop repeat 6 do (press run "ArrowRight") collect (stand run))
               '((11 (30 47 1 20)) (10 (40 47 1 20)) (9 (50 47 1 20)) (8 (60 47 1 20))
                 (12 (70 47 1 20)) (13 (80 47 1 20)))))
    (ok (equal (loop repeat 6 do (press run "ArrowLeft") collect (second (stand run)))
               '((70 47 1 20) (60 47 1 20) (50 47 1 20) (40 47 1 20) (30 47 1 20)
                 (100 27 1 20)))
        "and back")))

(deftest hebrew-that-wraps
  ;; "CBA FED" fills the first line from the right, "IHG" the second; one direction: all in turn
  (let ((run (start-wrapping (string-of #x5D0 #x5D1 #x5D2 " " #x5D3 #x5D4 #x5D5 " "
                                        #x5D6 #x5D7 #x5D8)
                             8)))
    (let ((there (walk-to-the-end run "ArrowLeft")))
      (ok (equal (mapcar #'first there) '(0 1 2 3 4 5 6 7 8 9 10 11)))
      (ok (equal (remove-duplicates (mapcar (lambda (place) (second (second place))) there))
                 '(27 47)))
      (ok (equal (reverse (walk-to-the-end run "ArrowRight")) there) "the same way back"))))

(deftest latin-in-hebrew-that-wraps
  ;; the second line begins with Latin words: the arrow to the left enters it at its right edge
  (let ((run (start-wrapping (string-of #x5D0 #x5D1 #x5D2 #x5D3 " ab " #x5D4) 5)))
    (loop repeat 4 do (press run "ArrowLeft"))
    (let ((row (second (second (stand run)))))
      (press run "ArrowLeft")
      (ok (equal (stand run) (list 7 (list (- (+ 30 50) 1) (+ row 20) 1 20)))))))

(defun random-texts (count length)
  "COUNT texts of LENGTH characters of both directions, the same in every run."
  (let ((state 20261226))
    (flet ((next (limit)
             (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31)))
             (mod (floor state 65536) limit)))
      (loop repeat count
            collect (coerce (loop repeat length
                                  collect (char (string-of "abcdef   1" #x5D0 #x5D1 #x5D2 #x5D3
                                                           #x5D4 #x5D5)
                                                (next 16)))
                            'string)))))

(defun passed-places (run length)
  "The indices neither arrow comes to on the way through a text of LENGTH and back."
  (let ((all (append (walk-to-the-end run "ArrowRight") (walk-to-the-end run "ArrowLeft")
                     (walk-to-the-end run "ArrowRight"))))
    (values (loop for index to length unless (find index all :key #'first) collect index)
            (length all))))

(deftest walks-through-wrapped-text
  (let ((texts (random-texts 200 26)))
    (loop for text in texts
          for (passed steps) = (multiple-value-list (passed-places (start-wrapping text 8) 26))
          when passed collect (list text passed) into all
          maximize steps into most
          finally (ok (< most 120) "an arrow always comes to an end")
                  (ok (null all) "places neither arrow comes to"))))

(deftest as-many-steps-back-in-a-row
  (loop for text in (random-texts 60 26)
        for run = (start-wrapping text 8)
        append (loop with places = (progn (walk-to-the-end run "ArrowLeft")
                                     (walk-to-the-end run "ArrowRight"))
                       initially (walk-to-the-end run "ArrowLeft")
                     for (here next) on places
                     while next
                     when (= (second (second here)) (second (second next)))
                       do (press run "ArrowRight" "ArrowLeft")
                       and unless (equal (second (stand run)) (second here))
                             collect (list text here (stand run))
                     do (press run "ArrowRight"))
          into wrong
        finally (ok (null wrong) "a step and its way back")))

;;; ---- the smaller ones ----

(deftest a-chooser-shows-the-program-s-directory-again
  (let ((run (start-text :file-chooser "/tmp|")))
    (play run '(:type "/a"))
    (set-model run :v "/early")
    (ok (shows-p run "/tmp/a") "the path is the person's until it is chosen")
    (ok (equal (mapcar #'rest (press run "Enter")) '((:choose ("/tmp/a")))))
    (ok (shows-p run "/tmp/a") "and until the program says another")
    (set-model run :v "/other")
    (ok (shows-p run "/other"))
    (ok (not (shows-p run "/tmp/a")))
    (ok (equal (undo-counts run) '(0 . 0)))
    (press run "End")
    (play run '(:type "/b"))
    (ok (equal (mapcar #'rest (press run "Enter")) '((:choose ("/other/b")))))))

(deftest-parametrize no-text-in-a-refused-event
    ((title event)
     ("a name" '(:compositon :text "hunter2"))
     ("another key" '(:key :text "hunter2"))
     ("a start" '(:composition :text "x" :start "hunter2"))
     ("a start in a list" '(:composition :text "x" :start ("hunter2")))
     ("no text" '(:text :text ("hunter2")))
     ("a chord" '(:key :chord "hunter2"))
     ("a name that is a text" '("hunter2" :text "x"))
     ("an odd one" '(:text "hunter2"))
     ("no list" "hunter2"))
  (testing title
    (let* ((run (start-text :text-input "|"))
           (condition (handler-case (progn (core:rendered-input run event) nil)
                        (type-error (condition) condition))))
      (ok condition)
      (ok (not (search "hunter2" (format nil "~S ~S ~A" (type-error-datum condition)
                                         (type-error-expected-type condition) condition)))))))

(deftest-parametrize a-number-at-its-bound
    ((title value chord events)
     ("a number" 5 "ArrowUp" '())
     ("a float" 5.0 "ArrowUp" '())
     ("a text" "5" "ArrowUp" '())
     ("at the other" 1 "ArrowDown" '())
     ("past it" 7 "ArrowUp" '("5"))
     ("inside" 4 "ArrowUp" '("5")))
  (testing title
    (let ((run (start-model (lambda (model) (text-node :number-input model :min 1 :max 5))
                            (list :v value))))
      (focus run +field+)
      (ok (equal (changes (press run chord)) events)))))

(deftest a-long-line-is-measured-once
  ;; for a letter at its end: the whole line is what is before the caret
  (let* ((measurer (make-instance 'weighing-measurer))
         (run (start-model (lambda (model) (text-node :text-input model))
                           (list :v (make-string 8000 :initial-element #\a)) :measurer measurer)))
    (focus run +field+)
    (press run "End")
    (picture run)
    (ok (< (first (weights measurer (list (lambda () (input run :text :text "b"))))) 9000))))

(deftest a-line-break-in-a-field-of-one-line
  ;; a program can set one; it shows as a space, and the caret stands where the text is drawn
  (let ((run (start-text :text-input (string-of "ab" 10 "cd|"))))
    (ok (equal (texts (picture run)) '("ab cd")))
    (ok (equal (caret-of run) 5))
    (ok (equal (first (caret-box run)) (+ 30 33)))
    (press run "ArrowLeft" "ArrowLeft")
    (ok (equal (first (caret-box run)) (+ 30 20)))
    (ok (equal (shown-text run) (string-of "ab" 10 "cd")))))

(deftest a-composition-given-up-is-nothing
  (let ((run (start-text :text-input "|")))
    (play run '(:type "a") '(:compose "x") '(:compose "") '(:type "b"))
    (ok (equal (state-of run) "ab|"))
    (ok (equal (undo-counts run) '(1 . 0)) "one word, one record")))
