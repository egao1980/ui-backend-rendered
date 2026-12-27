(in-package #:ui-backend-rendered/tests)

;;; What ui-protocol 0.23.0 added to drops: a program's rules see where a drop comes from, and a
;;; window can take a text.

;;; ---- the source of a drop ----

(defparameter +no-drop-of-locked+
  '(logic:rule (:refused ?e 45 :locked)
    :- (:drop ?e ?source ?position) (:handler ?source :drop))
  "A program's rule: what takes drops itself is not dropped anywhere.")

(defun drop-board ()
  "Three things to drag, \"from\", \"locked\" and the row \"r1\", and a card that takes them. The
model's :GONE is the key of one that is there no more."
  (program (lambda (model)
             (flet ((but-gone (nodes)
                      (remove (getf model :gone) nodes :key #'ui:node-key :test #'equal)))
               (ui:window (but-gone
                           (list (ui:button "From" :key "from" :drag :it)
                                 (ui:button "Locked" :key "locked" :drag :lock :on-drop :never)
                                 (ui:listbox (but-gone (list (ui:option "Row 0" :key "r0")
                                                             (ui:option "Row 1" :key "r1" :drag :row)))
                                             :key "x")
                                 (ui:card (list (ui:text "To" :key "t")) :key "to" :on-drop :got)))
                          :key "main" :title "T")))
           :update #'set-update))

(defun start-board (&rest rules)
  (start-on (make-backend) (drop-board) :event-rules (append (ui:ui-event-rules) rules)))

(defun dropped-in-card (run)
  "What the program was told of drops in its card."
  (loop for message in (program-log (ui:ui-run-program run))
        when (and (consp message) (eq (first message) :got)) collect (second message)))

(deftest a-rule-sees-what-is-dropped
  (let ((run (start-board +no-drop-of-locked+)))
    (testing "one that it allows"
      (start-drag run '("main" "from") '("main" "to"))
      (ok (equal (release-at run '("main" "to")) '((("main" "to") :drop :it :on "t")))))
    (testing "a row of a list is its own source"
      (start-drag run '("main" "x") '("main" "to") :row 1)
      (ok (equal (release-at run '("main" "to")) '((("main" "to") :drop :row :on "t")))))
    (testing "one that it refuses"
      (start-drag run '("main" "locked") '("main" "to"))
      (ok (null (release-at run '("main" "to")))))
    (ok (equal (dropped-in-card run) '(:it :row)))
    (testing "and the one after it"
      (start-drag run '("main" "from") '("main" "to"))
      (ok (release-at run '("main" "to"))))))

(deftest a-program-with-no-rule-about-drops
  (let ((run (start-board)))
    (start-drag run '("main" "locked") '("main" "to"))
    (ok (equal (release-at run '("main" "to")) '((("main" "to") :drop :lock :on "t"))))))

(deftest-parametrize a-source-that-is-gone
    ((rules from index gone)
     ('() '("main" "from") nil "from")
     ((list +no-drop-of-locked+) '("main" "from") nil "from")
     ('() '("main" "x") 1 "r1")
     ((list +no-drop-of-locked+) '("main" "x") 1 "r1"))
  (let ((run (apply #'start-board rules)))
    (start-drag run from '("main" "to") (if index :row :self) index)
    (ui:ui-send (list :set :gone gone) run)
    (ui:ui-run-step run)
    (ok (null (release-at run '("main" "to"))))
    (ok (null (dropped-in-card run)) "the program hears of none")
    (start-drag run '("main" "locked") '("main" "locked"))
    (release-at run '("main" "locked"))
    (ok (ui:ui-run-live-p run))))

(deftest files-are-not-judged
  (let ((run (start-on (make-backend) (drop-program)
                       :event-rules (append (ui:ui-event-rules) (list +no-drop-of-locked+)))))
    (ok (equal (input run :drop-files :x 5 :y 5 :paths '("a")) '((("main") :drop ("a")))))))

;;; ---- a text for the window ----

(defun text-program (&key dialog)
  "DROP-PROGRAM's nodes in a window that takes a text."
  (program (lambda (model)
             (ui:window (list* (ui:text-input "f" :key "f" :value (getf model :v "abc")
                                                  :on-change '(:set :v))
                               (ui:text-input "r" :key "r" :value "fixed" :read-only t)
                               (ui:text-input "o" :key "o" :value "off" :enabled nil)
                               (ui:button "B" :key "b" :on-click :b)
                               (when dialog
                                 (list (ui:dialog (list (ui:text "d")) :key "d" :title "D"))))
                        :key "main" :title "T" :on-drop :dropped :on-drop-text :text))
           :update #'set-update))

(deftest a-text-for-the-window
  (let ((run (start (text-program))))
    (dolist (key '("r" "o" "b"))
      (ok (equal (drop-text run (list "main" key) "xy") '((("main") :drop-text "xy"))) key))
    (ok (equal (input run :drop-text :x 399 :y 299 :text (format nil "a~%b"))
               `((("main") :drop-text ,(format nil "a~%b"))))
        "on nothing; and as it is")
    (ok (equal (core:rendered-focus run) '("main" "f")) "the focus stays where it was")
    (ok (equal (program-log (ui:ui-run-program run))
               `((:text "xy") (:text "xy") (:text "xy") (:text ,(format nil "a~%b"))))
        "and no click")))

(deftest a-field-is-before-the-window
  (let ((run (start (text-program))))
    (drop-text run '("main" "f") "xy")
    (let ((messages (program-log (ui:ui-run-program run))))
      (ok (equal (mapcar #'first messages) '(:set)) "typed in the field, and not told again"))))

(deftest a-text-the-window-does-not-get
  (ok (null (drop-text (start (text-program :dialog t)) '("main" "b") "xy")) "under a dialog")
  (ok (null (drop-text (start (text-program)) '("main" "b") "")) "no text, no message"))

(deftest a-text-in-its-window
  (let ((run (start-with (platform-host :windows)
                         (program (lambda (model)
                                    (declare (ignore model))
                                    (loop for key in '("one" "two")
                                          collect (ui:window (list (ui:text "t" :key "t"))
                                                             :key key :on-drop-text key)))))))
    (core:with-rendered-window (run '("two"))
      (ok (equal (input run :drop-text :x 5 :y 5 :text "xy") '((("two") :drop-text "xy")))))))

(deftest a-text-that-is-too-long
  (let ((run (start (text-program))) (warnings '())
        (most (make-string ui:+ui-dropped-text-limit+ :initial-element #\q)))
    (handler-bind ((ui:ui-backend-warning (lambda (c) (push c warnings) (muffle-warning c))))
      (ok (= 1 (length (drop-text run '("main" "b") most))))
      (ok (null warnings))
      (ok (null (drop-text run '("main" "b") (concatenate 'string most "q")))))
    (ok (= 1 (length warnings)) "the program's owner is told")
    (ok (notany (lambda (c) (search "qq" (princ-to-string c))) warnings) "and not of what")
    (ok (= 1 (length (program-log (ui:ui-run-program run)))) "it is refused whole")))

(deftest a-dropped-text-is-told-to-nobody
  (let ((run (start (text-program))) (event '(:drop-text :x 399 :y 299 :text "hunter2")))
    (ok (equal (third (getf (core:rendered-explain run event) :intent)) '("main")))
    (ok (not (search "hunter2" (prin1-to-string (core:rendered-explain run event)))))
    (core:rendered-input run event)
    (ui:ui-run-step run)
    (ok (equal (program-log (ui:ui-run-program run)) '((:text "hunter2"))))
    (ok (not (search "hunter2" (prin1-to-string (list (ui:ui-tree :run run) (ui:ui-act-log :run run)
                                                      (core:rendered-snapshot run))))))))
