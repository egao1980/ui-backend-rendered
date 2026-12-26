(in-package #:ui-backend-rendered/tests)

;;; Scripts of keys and texts to the value, the caret, the selection and the events. In the texts |
;;; is the caret and ^ the other end of the selection. Every expectation is written down by hand.

(deftest-parametrize typing-into-each-class
    ((kind event) :ids ("text-input" "textarea" "number-input" "combobox" "file-chooser")
     (:text-input :change) (:textarea :change) (:number-input :change) (:combobox :search)
     ;; the path is the chooser's own until it is chosen
     (:file-chooser nil))
  (let* ((run (start-text kind "1|2")) (events (play run '(:type "3 4"))))
    (ok (equal (mapcar #'rest events)
               (when event (list (list event "132") (list event "13 2") (list event "13 42")))))
    (ok (equal (core:rendered-text-selection run +field+) '(4 . 4)))
    (ok (shows-p run "13 42"))))

(deftest-parametrize a-script-of-keys
    ((title kind start steps state changes)
     ("a letter" :text-input "one| two" '((:type "x")) "onex| two" '("onex two"))
     ("in place of the selection" :text-input "o^ne| two" '((:type "x")) "ox| two" '("ox two"))
     ("of one that goes back" :text-input "o|ne^ two" '((:type "x")) "ox| two" '("ox two"))
     ("a key without its text" :text-input "one|" '("x" "Shift+a" "Space") "one|" '())
     ("a text without a key" :text-input "one|" '((:enter "€")) "one€|" '("one€"))
     ("several characters at once" :text-input "o|e" '((:enter "nn")) "onn|e" '("onne"))
     ("what is there already" :text-input "^one|" '((:enter "one")) "one|" '())
     ("a capital and a plus" :text-input "|" '((:type "A+")) "A+|" '("A" "A+"))
     ("Enter" :textarea "ab|cd" '("Enter") (string-of "ab" 10 "|cd") (list (string-of "ab" 10 "cd")))
     ("Shift+Enter" :textarea "ab|cd" '("Shift+Enter") (string-of "ab" 10 "|cd")
                    (list (string-of "ab" 10 "cd")))
     ("Enter over a selection" :textarea "a^b|cd" '("Enter") (string-of "a" 10 "|cd")
                               (list (string-of "a" 10 "cd")))
     ;; ---- deleting ----
     ("Backspace" :text-input "one| two" '("Backspace") "on| two" '("on two"))
     ("Shift+Backspace" :text-input "one| two" '("Shift+Backspace") "on| two" '("on two"))
     ("Backspace, a selection" :text-input "o^ne| two" '("Backspace") "o| two" '("o two"))
     ("Backspace at the start" :text-input "|one" '("Backspace") "|one" '())
     ("Backspace over a line break" :textarea (string-of "ab" 10 "|cd") '("Backspace") "ab|cd"
                                    '("abcd"))
     ("Delete" :text-input "o|ne" '("Delete") "o|e" '("oe"))
     ("Delete, a selection" :text-input "o|ne^ two" '("Delete") "o| two" '("o two"))
     ("Delete at the end" :text-input "one|" '("Delete") "one|" '())
     ("Delete over a line break" :textarea (string-of "ab|" 10 "cd") '("Delete") "ab|cd"
                                 '("abcd"))
     ("Ctrl+Backspace" :text-input "one two|" '("Ctrl+Backspace") "one |" '("one "))
     ("Ctrl+Backspace in a word" :text-input "one tw|o" '("Ctrl+Backspace") "one |o" '("one o"))
     ("Ctrl+Backspace after spaces" :text-input "one  |two" '("Ctrl+Backspace") "|two" '("two"))
     ("Ctrl+Backspace after a comma" :text-input "one, |two" '("Ctrl+Backspace") "one|two"
                                     '("onetwo"))
     ("Ctrl+Backspace, a selection" :text-input "one t^w|o" '("Ctrl+Backspace") "one t|o"
                                    '("one to"))
     ("Ctrl+Backspace at the start" :text-input "|one" '("Ctrl+Backspace") "|one" '())
     ("Ctrl+Delete" :text-input "|one two" '("Ctrl+Delete") "|two" '("two"))
     ("Ctrl+Delete in a word" :text-input "o|ne two" '("Ctrl+Delete") "o|two" '("otwo"))
     ("Ctrl+Delete before a space" :text-input "one| two" '("Ctrl+Delete") "one|two" '("onetwo"))
     ("Ctrl+Delete in the last word" :text-input "one t|wo" '("Ctrl+Delete") "one t|" '("one t"))
     ("Ctrl+Delete at the end" :text-input "one|" '("Ctrl+Delete") "one|" '())
     ;; ---- what is not entered ----
     ("control characters" :text-input "|" (list (list :enter (string-of "a" 7 0 "b" 127 27 "c")))
                           "abc|" '("abc"))
     ("nothing but control characters" :text-input "o^ne|" (list (list :enter (string-of 7 27)))
                                       "o^ne|" '())
     ("a tab" :text-input "|" (list (list :enter (string-of "a" 9 "b"))) (string-of "a" 9 "b|")
              (list (string-of "a" 9 "b")))
     ("line breaks in one line" :text-input "|"
                                (list (list :enter (string-of "a" 13 10 13 10 "b" 10 "c" 13 "d")))
                                "a b c d|" '("a b c d"))
     ("line breaks in lines" :textarea "|"
                             (list (list :enter (string-of "a" 13 10 13 10 "b" 10 "c" 13 "d")))
                             (string-of "a" 10 10 "b" 10 "c" 10 "d|")
                             (list (string-of "a" 10 10 "b" 10 "c" 10 "d"))))
  (testing title
    (let* ((run (start-text kind start)) (events (apply #'play run steps)))
      (ok (equal (state-of run) state))
      (ok (equal (changes events) changes))
      (ok (= (length events) (length changes)) "nothing but the changes"))))

(deftest-parametrize a-cluster-is-deleted
    ((title cluster backspace)
     ("a letter with an accent of its own" '(#x65 #x301) '(#x65))
     ("two accents: the last" '(#x6F #x302 #x301) '(#x6F #x302))
     ("a vowel sign" '(#x915 #x93F) '(#x915))
     ("a family" '(#x1F468 #x200D #x1F469 #x200D #x1F467) '())
     ("a flag" '(#x1F1EB #x1F1F7) '())
     ("a skin colour" '(#x1F44D #x1F3FD) '())
     ("a heart in colour" '(#x2764 #xFE0F) '()))
  (testing title
    (let ((text (apply #'string-of (append '("a") cluster '("b")))))
      (flet ((after (&rest chords)
               (let ((run (start-text :text-input "|")))
                 (set-model run :v text)
                 (apply #'press run chords)
                 (list (shown-text run) (caret-of run)))))
        (ok (equal (after "End" "ArrowLeft" "Backspace")
                   (list (apply #'string-of (append '("a") backspace '("b")))
                         (1+ (length backspace))))
            "Backspace: the last mark, or the cluster")
        (ok (equal (after "Home" "ArrowRight" "Delete") '("ab" 1)) "Delete: the cluster")))))

(deftest a-line-break-of-two-characters
  (let ((run (start-text :textarea "|")))
    (set-model run :v (string-of "a" 13 10 "b"))
    (press run "Ctrl+Home" "ArrowRight" "ArrowRight")
    (ok (= (caret-of run) 3) "one step")
    (press run "Backspace")
    (ok (equal (state-of run) "a|b") "and one deletion")))

;;; ---- the clipboard ----

(deftest-parametrize the-clipboard-keys
    ((title kind clipboard start chord state after)
     ("copy" :text-input nil "o^ne| two" "Ctrl+c" "o^ne| two" "ne")
     ("copy, the other key" :text-input nil "o^ne| two" "Ctrl+Insert" "o^ne| two" "ne")
     ("copy nothing" :text-input "old" "on|e" "Ctrl+c" "on|e" "old")
     ("cut" :text-input nil "o^ne| two" "Ctrl+x" "o| two" "ne")
     ("cut, the other key" :text-input nil "o|ne^ two" "Shift+Delete" "o| two" "ne")
     ("cut nothing" :text-input "old" "on|e" "Ctrl+x" "on|e" "old")
     ("paste" :text-input "XY" "on|e" "Ctrl+v" "onXY|e" "XY")
     ("paste, the other key" :text-input "XY" "on|e" "Shift+Insert" "onXY|e" "XY")
     ("paste over a selection" :text-input "XY" "^on|e" "Ctrl+v" "XY|e" "XY")
     ("paste nothing" :text-input nil "^on|e" "Ctrl+v" "^on|e" nil)
     ("paste lines into one" :text-input (string-of "X" 13 10 "Y") "on|e" "Ctrl+v" "onX Y|e"
                             (string-of "X" 13 10 "Y"))
     ("paste lines" :textarea (string-of "X" 13 10 "Y") "on|e" "Ctrl+v" (string-of "onX" 10 "Y|e")
                    (string-of "X" 13 10 "Y"))
     ("a number" :number-input "7" "4|2" "Ctrl+v" "47|2" "7")
     ("a combobox" :combobox nil "^ap|p" "Ctrl+x" "|p" "ap"))
  (testing title
    (let* ((host (core:make-recording-host)) (run (start-text kind start :host host))
           (before (shown-text run)))
      (when clipboard (setf (core:host-clipboard-text host) clipboard))
      (let ((events (press run chord)))
        (ok (equal (state-of run) state))
        (ok (equal (core:host-clipboard-text host) after))
        (ok (= (length events) (if (equal before (shown-text run)) 0 1)) "one event a change")))))

;;; ---- each class ----

(deftest enter-in-a-line-submits
  (let ((run (start-text :text-input "one|")))
    (ok (equal (mapcar #'rest (play run '(:type "s") "Enter"))
               '((:change "ones") (:submit "ones"))))))

(deftest a-number-is-typed-as-text
  (let ((run (start-text :number-input "4|")))
    (ok (equal (changes (play run '(:type "1."))) '("41" "41.")) "as it is typed")
    (ok (equal (changes (press run "Backspace" "ArrowUp" "ArrowDown" "ArrowDown"))
               '("41" "42" "41" "40"))
        "the arrows step from it")
    (ok (equal (changes (play run '(:type "x"))) '("40x")) "what is no number too")))

(deftest-parametrize what-a-combobox-reports
    ((title options expected)
     ("what is typed to search" '(:on-search (:set :v)) '((:search "a") (:search "ap")))
     ("free: a value" '(:free t :on-change (:set :w)) '((:change "a") (:change "ap")))
     ("both" '(:free t :on-change (:set :w) :on-search (:set :v))
      '((:search "a") (:change "a") (:search "ap") (:change "ap")))
     ("neither: an option has to be chosen" '(:on-change (:set :w)) '()))
  (testing title
    (let ((run (start-model (lambda (model)
                              (apply #'ui:combobox "c"
                                     (list (ui:option "Apple" :key "apple")
                                           (ui:option "Pear" :key "pear"))
                                     :key "x" :text (getf model :v) :value (getf model :w)
                                     options))
                            '())))
      (press run "Tab")
      (ok (equal (mapcar #'rest (play run '(:type "ap"))) expected))
      (ok (shows-p run "ap") "it shows"))))

(deftest a-combobox-emptied-and-chosen
  (let ((run (start-model (lambda (model)
                            (ui:combobox "c" (list (ui:option "Apple" :key "apple")
                                                   (ui:option "Pear" :key "pear"))
                                         :value (getf model :v) :on-change '(:set :v) :key "x"))
                          '(:v "apple"))))
    (press run "Tab")
    (ok (shows-p run "Apple"))
    (press run "Ctrl+a" "Backspace")
    (ok (not (shows-p run "Apple")) "what is deleted does not come back")
    (play run '(:type "zz"))
    (ok (shows-p run "zz"))
    (ok (equal (shown-text run) "apple") "nothing is chosen yet")
    (press run "ArrowDown" "ArrowDown" "Enter")
    (ok (equal (shown-text run) "pear"))
    (ok (shows-p run "Pear") "the choice takes the place of the text")
    (ok (not (shows-p run "zz")))))

(deftest a-typed-path-is-chosen
  (let ((run (start-text :file-chooser "/tmp|")))
    (ok (equal (play run '(:type "/x")) '()))
    (ok (equal (mapcar #'rest (press run "Enter")) '((:choose ("/tmp/x")))))))

(deftest a-date-is-not-typed
  (let* ((host (core:make-recording-host)) (run (start-text :date-input "|2026-01-31" :host host)))
    (setf (core:host-clipboard-text host) "9")
    (ok (null (play run '(:type "9") "Backspace" "Delete" "Ctrl+v" "Ctrl+x" "Ctrl+z")))
    (ok (equal (state-of run) "|2026-01-31"))
    (press run "End" "Ctrl+ArrowLeft" "Ctrl+Shift+End" "Ctrl+Insert")
    (ok (equal (core:host-clipboard-text host) "31") "it is read and copied")
    (ok (equal (changes (press run "ArrowUp")) '("2026-02-01")) "and steps")))

(deftest-parametrize a-field-the-program-does-not-follow
    ((title options)
     ("with a first value" '(:initial-value "ab"))
     ("with no value" '())
     ("with a value and no handler" '(:value "ab")))
  (testing title
    (let ((run (start (window-of (apply #'ui:text-input "t" :key "x" options)))))
      (press run "Tab" "End")
      (ok (null (play run '(:type "xy"))) "nobody asked")
      (ok (shows-p run (if options "abxy" "xy")))
      (press run "Ctrl+z")
      (ok (not (shows-p run "xy"))))))

;;; ---- what a key did already ----

(deftest a-character-is-entered-once
  (let ((run (start (program
                     (lambda (model)
                       (ui:window
                        (list* (ui:button "Open" :key "b" :on-click '(:set :open t))
                               (when (getf model :open)
                                 (list (ui:dialog (list (ui:text-input "t" :value (getf model :v)
                                                                           :on-change '(:set :v) :key "x"))
                                                  :title "D" :modal t :key "d"))))
                        :key "main" :title "T"))
                     :init '(:open nil :v "") :update #'set-update))))
    (press run "Tab" "Space")
    (ok (equal (core:rendered-focus run) '("main" "d" "x")) "the dialog's field has the focus")
    (ok (null (input run :text :text " ")) "the space pressed the button")
    (ok (equal (changes (input run :text :text " ")) '(" ")) "the next one is typed")
    (ok (equal (changes (play run '(:type " a"))) '("  " "  a")))))

(deftest a-read-only-text
  (let* ((host (core:make-recording-host))
         (run (start-node (lambda (model) (text-node :text-input model :read-only t)) "o^ne| two"
                          :host host)))
    (press run "Ctrl+Insert")
    (ok (equal (core:host-clipboard-text host) "ne") "it is copied")
    (dolist (chord '("Ctrl+x" "Ctrl+v" "Ctrl+z" "Ctrl+y" "Shift+Delete" "Shift+Insert" "Backspace"
                     "Ctrl+Backspace" "Delete" "Ctrl+Delete"))
      (ok (null (press run chord)) chord)
      (let ((explained (core:rendered-explain run (list :key :chord chord))))
        (ok (null (getf explained :intent)) chord)
        (ok (assoc :read-only (getf explained :blocked)) chord)))
    (ok (null (play run '(:type "x") '(:enter "y") '(:compose "z"))))
    (ok (null (core:rendered-composition run)))
    (ok (equal (state-of run) "o^ne| two"))
    (press run "Ctrl+ArrowRight")
    (ok (equal (state-of run) "one |two") "the caret goes on")))
