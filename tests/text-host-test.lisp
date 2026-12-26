(in-package #:ui-backend-rendered/tests)

;;; Text input and what is around it: the host, the rules, menus, the restoration record, agents, and
;;; the work a key makes.

(defun fields-and-a-button (first second)
  "What START-NODES shows: a field of kind FIRST, key \"x\", one of kind SECOND, key \"y\", and a
button, key \"b\". Each of the two is a list, the kind and its options."
  (lambda (model)
    (list (apply #'text-node (first first) model (rest first))
          (apply #'text-node (first second) model :key "y" (rest second))
          (ui:button "B" :key "b"))))

;;; ---- the host ----

(deftest a-plain-host-needs-no-method
  (let ((host (make-instance 'core:rendered-host)))
    (core:host-set-text-input host :text)
    (core:host-set-text-input host nil)
    (core:host-set-text-input host :password :multiline t)
    (core:host-cancel-composition host)
    (ok (null (core:host-capabilities host)))))

(deftest a-host-that-records-text-input
  (let ((host (core:make-recording-host)))
    (core:host-set-text-input host :text :multiline t)
    (core:host-cancel-composition host)
    (core:host-set-text-input host nil)
    (ok (equal (core:recording-host-calls host)
               '((:text-input :text t) (:cancel-composition) (:text-input nil nil))))))

(deftest-parametrize what-the-host-is-asked-for
    ((title kind options calls)
     ("text-input" :text-input '() '((:text-input :text nil)))
     ("textarea" :textarea '() '((:text-input :text t)))
     ("number-input" :number-input '() '((:text-input :number nil)))
     ("combobox" :combobox '() '((:text-input :text nil)))
     ("date-input" :date-input '() '())
     ("a secret" :text-input '(:a11y (:secret t)) '((:text-input :password nil)))
     ("a secret area" :textarea '(:a11y (:secret t)) '((:text-input :password t)))
     ("a secret number" :number-input '(:a11y (:secret t)) '((:text-input :password nil)))
     ("read-only" :text-input '(:read-only t) '()))
  (testing title
    (let* ((host (core:make-recording-host))
           (run (start-nodes (lambda (model)
                               (list (ui:button "B" :key "b")
                                     (apply #'text-node kind model options)))
                             '(:v "") :host host)))
      (ok (null (remove '(:text-input nil nil) (calls-of host :text-input) :test #'equal))
          "nothing before a field has the focus")
      (core:reset-recording-host host)
      (focus run +field+)
      (ok (equal (calls-of host :text-input) calls))
      (core:reset-recording-host host)
      (focus run '("main" "b"))
      (ok (equal (calls-of host :text-input) (when calls '((:text-input nil nil))))))))

(deftest a-chooser-asks-for-text
  (let* ((host (core:make-recording-host)) (run (start-text :file-chooser "/|" :host host)))
    (ok (equal (calls-of host :text-input) '((:text-input :text nil))) "for its path")
    (ok (equal (core:rendered-focus run) +field+))))

(deftest the-host-is-told-only-what-changes
  (let* ((host (core:make-recording-host))
         (run (start-nodes (fields-and-a-button '(:text-input) '(:text-input)) '(:v "") :host host)))
    (focus run +field+)
    (core:reset-recording-host host)
    (play run '(:type "ab") "ArrowLeft" "Ctrl+z")
    (focus run '("main" "y"))
    (ok (null (calls-of host :text-input)) "another field of the same type")
    (input run :window-focus :focused nil)
    (input run :window-focus :focused nil)
    (ok (equal (calls-of host :text-input) '((:text-input nil nil))))
    (core:reset-recording-host host)
    (input run :window-focus :focused t)
    (ok (equal (calls-of host :text-input) '((:text-input :text nil))) "the window is back")
    (core:reset-recording-host host)
    (press run "Tab")
    (ok (equal (calls-of host :text-input) '((:text-input nil nil))) "a button")))

(deftest the-host-follows-the-field
  (let* ((host (core:make-recording-host))
         (run (start-nodes (lambda (model)
                             (list (if (getf model :off)
                                       (text-node :text-input model :read-only t)
                                       (text-node :text-input model))))
                           '(:v "") :host host)))
    (focus run +field+)
    (core:reset-recording-host host)
    (set-model run :off t)
    (ok (equal (calls-of host :text-input) '((:text-input nil nil))) "it became read-only")
    (core:reset-recording-host host)
    (set-model run :off nil)
    (ok (equal (calls-of host :text-input) '((:text-input :text nil))))))

(deftest the-host-has-the-place-of-the-caret
  (let* ((host (core:make-recording-host)) (run (start-text :text-input "o|ne" :host host)))
    (flet ((places (&rest steps)
             (core:reset-recording-host host)
             (apply #'play run steps)
             (calls-of host :input-method)))
      (ok (equal (places '(:type "x")) '((:input-method 43 24 1 20))))
      (ok (equal (places '(:compose "ab" 1 0)) '((:input-method 50 24 1 20))))
      (ok (equal (places '(:compose "ab" 2 0)) '((:input-method 56 24 1 20))))
      (ok (null (places '(:compose "cd" 2 0))) "the same place is not told again")
      (ok (equal (places '(:compose "")) '((:input-method 43 24 1 20)))))))

;;; ---- the rules ----

(deftest-parametrize a-unicode-chord
    ((title chord rule start state)
     ("cut" "Ctrl+ж" '(logic:rule (:intent 12 :cut ?h) :- (:key "Ctrl+ж") (:focus ?h)
                                                    (:node ?h :text-input))
            "o^ne|" "o|")
     ("undo" "Ctrl+語" '(logic:rule (:intent 12 :undo ?h) :- (:key "Ctrl+語") (:focus ?h)
                                                     (:node ?h :text-input))
             "one|" "one|"))
  (testing title
    (let ((run (start-text :text-input start
                           :rules (append (core:rendered-rules) (list rule)))))
      (press run chord)
      (ok (equal (state-of run) state)))
    (let ((run (start-text :text-input start)))
      (ok (null (press run chord)) "without the rule it is nothing")
      (ok (equal (state-of run) start)))))

(deftest a-chord-more-for-an-edit
  (let ((run (start-text :text-input "one two|"
                         :rules (append (core:rendered-rules)
                                        '((logic:rule (:edit-binding :text-input "Ctrl+ж"
                                                       :delete-word-back)))))))
    (ok (equal (changes (press run "Ctrl+ж")) '("one ")))))

(deftest an-unknown-edit-is-refused-at-once
  (ok (signals (make-backend :rules (append (core:rendered-rules)
                                            '((logic:rule (:edit-binding :text-input "F2" :no-such-edit)))))
               'type-error)))

(deftest-parametrize why-a-key-edits
    ((chord intent)
     ("q" :edit) ("Backspace" :edit) ("Ctrl+Delete" :edit) ("Ctrl+z" :undo) ("Ctrl+y" :redo)
     ("Ctrl+Shift+z" :redo) ("Ctrl+v" :paste) ("Ctrl+x" :cut) ("Ctrl+c" :copy)
     ("Ctrl+ArrowRight" :word-right) ("Ctrl+Home" :text-first))
  (let ((answer (core:rendered-explain (start-text :text-input "o^ne|") (list :key :chord chord))))
    (ok (equal (rest (getf answer :intent)) (list intent +field+)))
    (ok (getf answer :proof) "with its proof")))

(defun with-shortcuts (field)
  "A program with FIELD or a button, a menu item on Ctrl+z and one on Ctrl+o, and Ctrl+v and Ctrl+k
subscribed."
  (program (lambda (model)
             (ui:window (list (ui:menu-bar
                               (list (ui:menu "Edit"
                                              (list (ui:menu-item "Undo" :key "undo" :on-click :undo
                                                                         :shortcut "Ctrl+z")
                                                    (ui:menu-item "Open" :key "open" :on-click :open
                                                                         :shortcut "Ctrl+o"))
                                              :key "edit"))
                               :key "bar")
                              (if field
                                  (text-node :text-input model)
                                  (ui:button "X" :key "x")))
                        :key "main" :title "T"))
           :init '(:v "one") :update #'set-update
           :subscriptions (constantly (list (ui:shortcut "Ctrl+v" :pasted)
                                            (ui:shortcut "Ctrl+k" :palette)))))

(deftest the-field-comes-before-the-menu
  (flet ((log-of (field)
           (let* ((program (with-shortcuts field)) (run (start program)))
             (focus run +field+)
             (press run "Ctrl+z" "Ctrl+v" "Ctrl+o" "Ctrl+k")
             (program-log program))))
    (ok (equal (log-of t) '(:open :palette)) "undo and paste are the field's, even with nothing to do")
    (ok (equal (log-of nil) '(:undo :pasted :open :palette)) "without a field they are the program's")))

;;; ---- the restoration record ----

(deftest a-caret-is-remembered
  (let ((run (start-nodes (fields-and-a-button '(:text-input) '(:textarea)) '(:v "one two"))))
    (flet ((entry () (rest (assoc +field+ (ui:ui-restoration run :display) :test #'equal)))
           (leave () (focus run '("main" "b"))))
      (focus run +field+)
      (press run "Ctrl+ArrowRight")
      (leave)
      (ok (equal (entry) '(:caret 4)))
      (focus run +field+)
      (press run "Shift+End")
      (leave)
      (ok (equal (entry) '(:caret 7 :selection (4 7)))))
    (testing "and set by another view"
      (let ((again (start-on (make-backend)
                             (program (lambda (model)
                                        (ui:window (funcall (fields-and-a-button '(:text-input) '(:textarea))
                                                            model)
                                                   :key "main" :title "T"))
                                      :init '(:v "one two") :update #'set-update)
                             :restoration (list (cons :display (ui:ui-restoration run :display))))))
        (ok (equal (core:rendered-text-selection again +field+) '(4 . 7)))
        (focus again +field+)
        (ok (equal (core:rendered-text-selection again +field+) '(4 . 7)))))))

(deftest a-remembered-caret-of-a-shorter-text
  (let ((run (start-on (make-backend) (window-of (ui:text-input "t" :key "x" :value "ab"))
                       :restoration '((:display (("main" "x") :caret 9 :selection (1 9)))))))
    (ok (equal (core:rendered-text-selection run +field+) '(1 . 2)))))

(deftest a-secret-caret-is-not-remembered
  (let ((run (start-nodes (fields-and-a-button '(:text-input :a11y (:secret t)) '(:textarea))
                          '(:v "hunter2"))))
    (focus run +field+)
    (press run "End")
    (focus run '("main" "b"))
    (ok (null (assoc +field+ (ui:ui-restoration run :display) :test #'equal)))))

;;; ---- the work of a key ----

(defclass weighing-measurer (canvas:fixed-measurer) ((weight :initform 0 :accessor weight))
  (:default-initargs :advance 1/2 :line-height 3/2 :ascent 1)
  (:documentation "WEIGHT: the characters laid out."))

(defmethod canvas:layout-text :before ((measurer weighing-measurer) string style width)
  (declare (ignore style width))
  (incf (weight measurer) (length string)))

(defvar *segmented* nil "The characters given to a break iterator, counted when it is a number.")

(defmethod unicode-protocol:backend-break-set-text :before
    ((backend unicode-protocol:unicode-backend) iterator text)
  (declare (ignore iterator))
  (when *segmented* (incf *segmented* (length text))))

(deftest-parametrize the-work-of-a-key
    ((title first steps)
     ("typing at the end" "Ctrl+End" '((:type "x")))
     ("typing at the start" "Ctrl+Home" '((:type "x")))
     ("deleting" "Ctrl+End" '("Backspace"))
     ("left" "Ctrl+End" '("ArrowLeft"))
     ("a word" "Ctrl+End" '("Ctrl+ArrowLeft"))
     ("up" "Ctrl+End" '("ArrowUp"))
     ("composing" "Ctrl+End" '((:compose "xy")))
     ("undoing" "Ctrl+End" '((:type "x") "Ctrl+z")))
  (testing title
    ;; 2000 lines of 30 characters, 5 of them shown
    (let* ((measurer (make-instance 'weighing-measurer))
           (run (start-model (lambda (model) (text-node :textarea model :rows 5))
                             (list :v (format nil "~{~29,'0D~^~%~}"
                                              (loop for i below 2000 collect i)))
                             :measurer measurer))
           (*segmented* 0))
      (focus run +field+)
      (press run first)
      (play run '(:type "y"))
      (picture run)
      (ok (and (plusp (weight measurer)) (plusp *segmented*)) "the counters count")
      (setf (weight measurer) 0 *segmented* 0)
      (apply #'play run steps)
      (picture run)
      ;; a screen of lines, a few times over; the text is 60000
      (ok (< (weight measurer) 3000) "characters laid out")
      (ok (< *segmented* 3000) "characters segmented"))))
