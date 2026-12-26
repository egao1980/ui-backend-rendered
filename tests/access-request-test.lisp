(in-package #:ui-backend-rendered/tests)

;;; What an assistive client asks: what each control does, why not, and what a request leaves alone.

(defun role-and-name (run role name)
  (or (access-node (tree run) role name) (error "No ~S ~S in the tree" role name)))

(defun menu-below (key)
  (ui:menu "Info" (list (ui:menu-item "Copy" :key "c" :on-click :copy)) :key key))

;;; ---- what each does ----

(deftest-parametrize a-request-does-what-a-person-does
    ((node role name action data events)
     ((ui:button "B" :key "x" :on-click :go) :button "B" :click nil '((:click)))
     ((ui:link "L" :href "#a" :key "x" :on-click :go) :link "L" :click nil '((:click)))
     ((ui:checkbox "c" :label "C" :key "x" :on-change :c) :check-box "C" :click nil '((:change t)))
     ((ui:switch "c" :label "C" :checked t :key "x" :on-change :c) :switch "C" :click nil
      '((:change nil)))
     ((ui:radio-group "g" '("a" "b") :legend "G" :value "a" :key "x" :on-change :c)
      :radio-button "b" :click nil '((:change "b")))
     ((ui:tabs '(("1" . "One") ("2" . "Two")) :key "x" :on-select :s) :tab "Two" :click nil
      '((:select "2")))
     ((ui:slider "s" :label "S" :value 4 :max 10 :step 2 :key "x" :on-change :c)
      :slider "S" :increment nil '((:change 6)))
     ((ui:slider "s" :label "S" :value 4 :max 10 :step 2 :key "x" :on-change :c)
      :slider "S" :decrement nil '((:change 2)))
     ((ui:slider "s" :label "S" :value 4 :max 10 :step 2 :key "x" :on-change :c)
      :slider "S" :set-value 7.25 '((:change 8)))
     ((ui:slider "s" :label "S" :value 4 :max 10 :step 2 :key "x" :on-change :c)
      :slider "S" :set-value 99 '((:change 10)))
     ((ui:number-input "n" :label "N" :value 5 :max 9 :key "x" :on-change :c)
      :spin-button "N" :increment nil '((:change "6")))
     ((ui:number-input "n" :label "N" :value 5 :max 9 :key "x" :on-change :c)
      :spin-button "N" :set-value 7 '((:change "7")))
     ((ui:number-input "n" :label "N" :value 5 :max 9 :key "x" :on-change :c)
      :spin-button "N" :set-value "3" '((:change "3")))
     ((ui:date-input "d" :label "D" :value "2026-02-28" :key "x" :on-change :c)
      :date-input "D" :increment nil '((:change "2026-03-01")))
     ((ui:text-input "t" :label "T" :value "abc" :key "x" :on-change :c)
      :text-input "T" :set-value "new" '((:change "new")))
     ((ui:text-input "t" :label "T" :value "abc" :key "x" :on-change :c)
      :text-input "T" :set-value "" '((:change "")))
     ((ui:textarea "t" :label "T" :value "abc" :key "x" :on-change :c)
      :multiline-text-input "T" :set-value (format nil "1~%2") `((:change ,(format nil "1~%2"))))
     ((ui:details "More" (list (ui:text "i")) :key "x" :on-toggle :o) :group "More" :expand nil
      '((:toggle t)))
     ((ui:details "More" (list (ui:text "i")) :initial-open t :key "x" :on-toggle :o)
      :group "More" :collapse nil '((:toggle nil)))
     ((table-of-people :selection-mode :single :on-select :s) :column-header "Name" :click nil '()))
  (let* ((run (start (window-of node))) (target (access-node (tree run) role name)))
    (ok target)
    (if (and (eq role :column-header) (null (said target :actions)))
        (ok (equal (ask-for run action target) '(:refused :unsupported)))
        (ok (equal (if data (ask-for run action target data) (ask-for run action target))
                   (cons :done (loop for event in events
                                     collect (cons '("main" "x") event))))))))

(deftest a-click-is-the-same-as-the-pointers
  (flet ((make () (start (window-of (table-of-people :selection-mode :multiple :page 1 :page-size 2 :on-select :s
                                            :sort '("n" :asc) :on-sort :sorted :on-page :paged)))))
    (let ((run (make)) (other (make)))
      (ok (equal (rest (ask-for run :click (find 2 (nodes-of (tree run))
                                                 :key (lambda (node) (and (eq (role-of node) :row)
                                                                          (said node :row-index))))))
                 (click other '("main" "t") :part :row :index 1))))
    (let ((run (make)) (other (make)))
      (ok (equal (rest (ask-node run :click :column-header "Name"))
                 (click other '("main" "t") :part :header :index 0))))
    (let ((run (make)) (other (make)))
      (ok (equal (rest (ask-node run :click :button "Next"))
                 (click other '("main" "t") :part :next))))))

(deftest a-list-that-opens-and-closes
  (let ((run (start (window-of (select-colour :value "r" :on-change :c)))))
    (ok (equal (ask-node run :expand :combo-box "E") '(:done)))
    (ok (said (access-node (tree run) :combo-box) :expanded))
    (ok (equal (ask-node run :expand :combo-box "E") '(:refused :unsupported)) "it is open")
    (ok (equal (ask-node run :collapse :combo-box "E") '(:done)))
    (ok (not (said (access-node (tree run) :combo-box) :expanded)))
    (ask-node run :click :combo-box "E")
    (ok (equal (ask-node run :click :list-box-option "Green")
               '(:done (("main" "e") :change "g"))))
    (ok (null (access-node (tree run) :list-box)) "a choice closes it")))

(deftest a-menu-by-requests
  (let ((run (start (window-of (file-menu)))))
    (ok (equal (ask-node run :expand :menu-item "File") '(:done)))
    (ok (equal (ask-node run :click :menu-item "Open") '(:done (("main" "m" "f" "o") :click))))
    (ok (null (access-node (tree run) :menu)))
    (ask-node run :click :menu-item "File")
    (ok (equal (ask-node run :collapse :menu-item "File") '(:done)))
    (ok (null (access-node (tree run) :menu)))))

(deftest a-context-menu-by-a-request
  (let ((run (start (window-of (ui:button "Info" :key "b" :context-menu "cm") (menu-below "cm")))))
    (ok (equal (ask-node run :show-context-menu :button "Info") '(:done)))
    (ok (equal (ask-node run :click :menu-item "Copy") '(:done (("main" "cm" "c") :click))))))

(deftest items-of-a-tree-by-requests
  (let ((run (start (window-of (letters-tree :on-select :s)))))
    (ok (equal (first (ask-node run :expand :tree-item "D")) :done))
    (ok (equal (ask-node run :expand :tree-item "B") '(:refused :unsupported)) "nothing below it")
    (ok (equal (ask-node run :click :tree-item "B")
               '(:done (("main" "l") :select (("a" "b"))))))
    (ok (equal (first (ask-node run :collapse :tree-item "A")) :done))))

(deftest buttons-of-a-surface
  (let ((run (start (window-of (ui:alert "Sure?" :title "T" :key "x" :on-close :closed
                                                 :buttons '(("Yes" . 1) ("No" . 0)))))))
    (ok (equal (ask-node run :click :button "No") '(:done (("main" "x") :button "No")))))
  (let ((run (start (window-of (ui:file-chooser :title "Open" :directory "C:/x" :key "x"
                                                :on-choose :c :on-cancel :no)))))
    (ok (eq (first (ask-node run :set-value :text-input "Open" "C:/y")) :done))
    (ok (equal (run-values (tree run)) '("C:/y")))
    (ok (search "C:/y" (prin1-to-string (ask-node run :click :button "Choose"))))))

(deftest a-divider-by-requests
  (let ((run (start (window-of (ui:split (list (ui:text "l") (ui:text "r")) :key "x"
                                         :initial-position 40 :on-change :c)))))
    (ok (equal (ask-node run :set-value :splitter nil 25) '(:done (("main" "x") :change 25))))
    (ok (eql (said (access-node (tree run) :splitter) :numeric-value) 25))
    (ok (eq (first (ask-node run :increment :splitter nil)) :done))
    (ok (> (said (access-node (tree run) :splitter) :numeric-value) 25))))

;;; ---- refusals ----

(deftest-parametrize why-a-request-is-refused
    ((title node role name action reason)
     ("disabled" (ui:button "B" :enabled nil :key "x") :button "B" :click :disabled)
     ("in what is disabled" (ui:stack (list (ui:button "B")) :enabled nil :key "x")
                            :button "B" :click :disabled)
     ("read-only" (ui:text-input "t" :label "T" :read-only t :key "x") :text-input "T" :set-value
                  :read-only)
     ("a check that is read-only" (ui:checkbox "c" :label "C" :read-only t :key "x")
                                  :check-box "C" :click :read-only)
     ("disabled before read-only" (ui:text-input "t" :label "T" :read-only t :enabled nil :key "x")
                                  :text-input "T" :set-value :disabled)
     ("what it does not take" (ui:button "B" :key "x") :button "B" :expand :unsupported)
     ("a label" (ui:text "B" :key "x") :label "B" :click :unsupported)
     ("no place to scroll" (ui:text "B" :key "x") :label "B" :scroll-into-view :unsupported))
  (testing title
    (let ((run (start (window-of node))))
      (ok (equal (if (eq action :set-value)
                     (ask-node run action role name "new")
                     (ask-node run action role name))
                 (list :refused reason))))))

(deftest what-is-gone
  (let* ((run (start-nodes (lambda (model)
                             (append (unless (getf model :gone) (list (ui:button "B" :key "b" :on-click :b)))
                                     (when (getf model :open)
                                       (list (ui:dialog (list (ui:text "d")) :key "d" :title "D")))))
                           '()))
         (button (first (role-and-name run :button "B"))))
    (set-model run :open t)
    (ok (equal (ask-for run :click button) '(:refused :gone)) "below a modal surface")
    (set-model run :open nil)
    (ok (eq (first (ask-for run :click button)) :done))
    (set-model run :gone t)
    (ok (equal (ask-for run :click button) '(:refused :gone)))
    (ok (equal (ask-for run :click 123456789) '(:refused :gone)) "never there")))

(deftest a-rule-refuses-a-client-too
  (let ((run (start (window-of (ui:button "B" :key "b" :on-click :go))
                    :rules (append (core:rendered-rules)
                                   (list '(logic:rule (:refused :click ?h) :- (:node ?h :button)))))))
    (ok (null (click run '("main" "b"))))
    (ok (equal (ask-node run :click :button "B") '(:refused :not-now)))))

(deftest-parametrize a-request-that-is-none
    ((request)
     (nil) (:click) ("click") ('(:action :click)) ('(:target 2)) ('(:action :dance :target 2))
     ('(:action :click :target 0)) ('(:action :click :target -1)) ('(:action :click :target "2"))
     ('(:action :set-value :target 2)) ('(:action :set-value :target 2 :data (1)))
     ('(:action :replace-selected-text :target 2 :data 1))
     ('(:action :set-text-selection :target 2 :data (3 . 4)))
     ('(:action :scroll-down :target 1 :data :far))
     ('(:action :set-scroll-offset :target 1 :data (1)))
     ('(:action :click :target 2 :mine 1)) ('(:action :click :target)) ('(:action :click . 2)))
  (let ((run (start (window-of (ui:text-input "t" :key "t")))))
    (tree run)
    (ok (signals (core:rendered-accessibility-act run request) 'type-error))))

(deftest an-action-that-takes-no-data-does-not-look-at-it
  (let ((run (start (window-of (ui:button "B" :key "b" :on-click :go)))))
    (ok (equal (ask-node run :click :button "B" '(:any "thing")) '(:done (("main" "b") :click))))))

;;; ---- text ----

(defun start-to-edit (marked) (start-text :text-input marked))

(defun ask-field (run action &rest data)
  (apply #'ask-for run action (field-node (tree run)) data))

(deftest setting-a-field-is-one-edit
  (let ((run (start-to-edit "on|e")))
    (ok (equal (changes (rest (ask-field run :set-value "new text"))) '("new text")))
    (ok (equal (undo-counts run) '(1 . 0)))
    (ok (equal (state-of run) "new text|"))
    (press run "Ctrl+z")
    (ok (equal (shown-text run) "one"))))

(deftest a-line-break-set-in-one-line
  ;; as a paste has it
  (let ((run (start-to-edit "|")) (other (start-to-edit "|")) (text (format nil "a~%b")))
    (ask-field run :set-value text)
    (play other (list :enter text))
    (ok (not (find #\Newline (shown-text run))))
    (ok (equal (shown-text run) (shown-text other)))))

(deftest-parametrize replacing-the-selection
    ((before text after) ("o^n|e" "X" "oX|e") ("on|e" "X" "onX|e") ("o^n|e" "" "o|e"))
  (let ((run (start-to-edit before)))
    (ok (eq (first (ask-field run :replace-selected-text text)) :done))
    (ok (equal (state-of run) after))
    (ok (equal (undo-counts run) '(1 . 0)))))

(deftest-parametrize a-selection-by-a-client
    ((anchor caret selection)
     ('(0 . 1) '(0 . 3) '(1 . 3)) ('(0 . 3) '(0 . 1) '(3 . 1)) ('(0 . 2) '(0 . 2) '(2 . 2))
     ('(1 . 0) '(1 . 1) '(5 . 6)) ('(0 . 4) '(0 . 4) '(4 . 4)) ('(0 . 0) '(1 . 99) '(0 . 7)))
  (let ((run (start-field :textarea (format nil "abcd~%ef"))))
    (flet ((place (place) (cons (first (nth (car place) (runs-of (tree run)))) (cdr place))))
      (ok (equal (ask-field run :set-text-selection (list (place anchor) (place caret))) '(:done)))
      (ok (equal (core:rendered-text-selection run +field+) selection)))))

(deftest a-selection-in-characters-one-sees
  (let ((run (start-field :text-input (string-of "a" +family+ "b"))))
    (let ((id (first (first (runs-of (tree run))))))
      (ask-field run :set-text-selection (list (cons id 1) (cons id 2)))
      (ok (equal (core:rendered-text-selection run +field+) '(1 . 6)))
      (ok (equal (client-place (tree run) :caret) '(0 . 2))))))

(deftest a-selection-in-a-line-that-is-gone
  (let ((run (start-field :textarea (format nil "a~%b"))) (last nil))
    (setf last (first (second (runs-of (tree run)))))
    (press run "Ctrl+End" "Backspace" "Backspace")
    (ok (equal (ask-field run :set-text-selection (list (cons last 0) (cons last 0)))
               '(:refused :gone)))))

(deftest a-request-ends-a-composition
  (let ((run (start-to-edit "ab|")))
    (compose run "xy")
    (ok (eq (first (ask-field run :set-value "new")) :done))
    (ok (equal (shown-text run) "new"))
    (ok (null (core:rendered-composition run)))))

;;; ---- scrolling ----

(defun start-long ()
  (start (window-of (ui:stack (loop for i below 60 collect (ui:text (format nil "~D" i) :key i))
                              :key "s"))))

(defun scroll-now (run) (said (access-node (tree run) :window) :scroll-y))

(deftest scrolling-by-requests
  (let ((run (start-long)))
    (flet ((ask (action &rest data) (apply #'ask-for run action (access-node (tree run) :window) data)))
      (ok (equal (ask :scroll-down :item) '(:done)))
      (ok (eql (scroll-now run) 20) "a line")
      (ask :scroll-down :page)
      (ok (eql (scroll-now run) 300) "and what Page Down does: the window less a line")
      (ask :scroll-up :page)
      (ok (eql (scroll-now run) 20))
      (ask :set-scroll-offset '(0 100))
      (ok (eql (scroll-now run) 100))
      (ask :set-scroll-offset '(0 1000000))
      (ok (eql (scroll-now run) (said (access-node (tree run) :window) :scroll-y-max)) "held")
      (ok (equal (ask :scroll-left :item) '(:refused :unsupported)) "not that way"))))

(deftest an-offset-is-in-pixels
  (let ((run (start (window-of (ui:stack (loop for i below 60 collect (ui:text (format nil "~D" i)))))
                    :scale 2)))
    (ask-for run :set-scroll-offset (access-node (tree run) :window) '(0 100))
    (ok (eql (scroll-now run) 100))
    (ok (equal (core:rendered-scroll run '("main")) '(0 50)))))

(deftest a-node-into-view
  (let ((run (start-long)))
    (flet ((top () (second (said (access-node (tree run) :label "50") :bounds))))
      (ok (> (top) 300))
      (ok (equal (ask-node run :scroll-into-view :label "50") '(:done)))
      (ok (<= 0 (top) 280)))))

(deftest the-row-beyond-comes-into-view
  (let ((run (start (window-of (ui:listbox (numbered-options 100) :key "x" :label "L")))))
    (ok (equal (ask-node run :scroll-into-view :list-box-option "o10") '(:done)))
    (ok (access-node (tree run) :list-box-option "o11") "and there is a next one")
    (ok (equal (focus-name run) '(:list-box-option "o0")))))

;;; ---- what a request leaves alone ----

(deftest only-a-focus-moves-the-focus
  (let ((run (start (window-of (ui:button "A" :key "a" :on-click :a)
                               (ui:text-input "t" :label "T" :key "t")
                               (ui:checkbox "c" :label "C" :key "c")))))
    (ask-node run :set-value :text-input "T" "x")
    (ask-node run :click :check-box "C")
    (ok (equal (core:rendered-focus run) '("main" "a")))
    (ok (equal (ask-node run :focus :check-box "C") '(:done)))
    (ok (equal (core:rendered-focus run) '("main" "c")))))

(deftest a-request-does-not-spend-the-token
  (let* ((run (start (gallery:gallery-program :counter))) (client (make-client run)))
    (core:rendered-accessibility-act
     run (list :action :click :target (first (access-node (client-tree client) :button "+"))))
    (ui:ui-run-step run)
    (ok (< (length (follow client)) 4) "an update, not a tree")
    (ok (access-node (client-tree client) :label "Count: 1"))))

(deftest an-event-of-a-client-is-the-users
  ;; what ui-protocol says of a native event: a client works for the person at the screen
  (let* ((origins '())
         (run (start (program (lambda (model)
                                (declare (ignore model))
                                (ui:window (list (ui:button "B" :key "b" :on-click :go))
                                           :key "main" :title "T"))
                              :update (lambda (model message)
                                        (declare (ignore message))
                                        (push ui:*ui-event-origin* origins)
                                        model)))))
    (ask-node run :click :button "B")
    (ok (equal origins '(:user)))))
