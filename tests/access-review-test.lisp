(in-package #:ui-backend-rendered/tests)

;;; What the review of the accessibility core found, with the number each finding has there.

;;; ---- what is on top is told, and does what it lists (H1, H2) ----

(defun data-for (tree node action)
  "Data that ACTION takes on NODE of TREE."
  (case action
    (:set-value "1")
    (:replace-selected-text "x")
    ((:scroll-up :scroll-down :scroll-left :scroll-right) :item)
    (:set-scroll-offset '(0 0))
    (:set-text-selection
     (let ((run (first (find :text-run (children-of tree node) :key #'role-of))))
       (list (cons run 0) (cons run 0))))))

(defun refusals (start role name)
  "What the tree lists on the node with ROLE called NAME and on those below it, and does not do:
each action is asked of a run of its own, that START makes and that has the same ids."
  (let* ((tree (tree (funcall start))) (top (access-node tree role name)))
    (assert top)
    (loop for node in (below tree top)
          append (loop for action in (said node :actions)
                       for run = (funcall start)
                       for answer = (progn
                                      (tree run)
                                      (ask-for run action node (data-for tree node action)))
                       unless (eq (first answer) :done)
                         collect (list (role-of node) (name-of node) action answer)))))

(defun popover-on (key)
  (ui:popover (list (ui:text-input "t" :label "InPop" :value "v" :key "p")
                    (ui:button "Go" :key "go" :on-click :go))
              :key "pop" :anchor key))

(defun start-popover-in-a-dialog (&optional (open t))
  (start-nodes (lambda (model)
                 (list (ui:button "Under" :key "u")
                       (ui:dialog (list* (ui:button "Anchor" :key "a")
                                         (when (getf model :open) (list (popover-on "a"))))
                                  :key "d" :title "D")))
               (list :open open)))

(deftest a-popover-in-a-dialog
  (let ((run (start-popover-in-a-dialog)))
    (press run "Tab")
    (let ((tree (tree run)))
      (ok (equal (shape tree)
                 '(:window "T" (:dialog "D" (:button "Anchor")
                                        (:dialog nil (:text-input "InPop" (:text-run "v")) (:button "Go"))))))
      (ok (null (tree-problems tree)))
      (ok (equal (core:rendered-focus run) '("main" "d" "pop" "p")))
      (ok (equal (name-of (focused-node tree)) "InPop") "a client is told where the focus is")))
  (ok (null (refusals #'start-popover-in-a-dialog :dialog "D")))
  (ok (equal (ask-node (start-popover-in-a-dialog) :click :button "Go")
             (cons :done (click (start-popover-in-a-dialog) '("main" "d" "pop" "go"))))
      "as the pointer does it"))

(deftest a-popover-that-opens-in-a-dialog
  (let* ((run (start-popover-in-a-dialog nil)) (client (make-client run)))
    (dolist (open '(t nil t))
      (set-model run :open open)
      (follow client)
      (ok (null (tree-problems (client-tree client))))
      (ok (eq (null (access-node (client-tree client) :button "Go")) (not open)))
      (ok (same-as-asked-p client)))))

(defun start-menu-below (surface)
  "A run with the menu File of its bar open and SURFACE, a node, that came after that."
  (let ((run (start-nodes
              (lambda (model)
                (list* (ui:menu-bar
                        (list (ui:menu "File"
                                       (list (ui:menu-item "Open" :key "o" :on-click :open)
                                             (ui:menu "Sub" (list (ui:menu-item "Deep" :key "d"))
                                                      :key "s"))
                                       :key "f")
                              (ui:menu "Edit" (list (ui:menu-item "Cut" :key "c")) :key "e"))
                        :key "m")
                       (ui:button "Under" :key "u" :on-click :under)
                       (when (getf model :open) (list surface))))
              '())))
    (tree run)
    (ask-node run :expand :menu-item "File")
    (set-model run :open t)
    run))

(defun surfaces-over-all ()
  "(NODE ROLE NAME BUTTON): each modal surface and a button of it."
  (list (list (ui:alert "Sure?" :title "A" :key "x" :buttons '(("Yes" . :yes) ("No" . :no)))
              :alert-dialog "A" "Yes")
        (list (ui:dialog (list (ui:button "In" :key "i" :on-click :in)) :key "x" :title "D")
              :dialog "D" "In")
        (list (ui:file-chooser :title "F" :directory "/a" :on-choose :chosen :key "x")
              :dialog "F" "Choose")))

(deftest-parametrize a-surface-over-an-open-menu
    ((surface role name button) :rows (surfaces-over-all))
  (flet ((start-it () (start-menu-below surface)))
    (let* ((run (start-it)) (tree (tree run)) (window (node-with tree (getf tree :root))))
      (ok (null (tree-problems tree)))
      (ok (equal (mapcar #'name-of (children-of tree window)) (list name "File"))
          "in the order they are drawn; the bar and what is below the surface are not there")
      (ok (access-node tree :menu-item "Open"))
      (ok (null (refusals #'start-it :menu-item "File")) "what is on top does what it lists")
      ;; the client closes the menu, and the surface answers
      (ok (eq (first (ask-node run :collapse :menu-item "File")) :done))
      (let ((tree (tree run)))
        (ok (equal (mapcar #'name-of (children-of tree (node-with tree (getf tree :root))))
                   (list name)))
        (ok (eql (getf tree :focus) (first (find-if (lambda (node) (eql (first node) (getf tree :focus)))
                                                   (below tree (access-node tree role name)))))
            "the focus is in the surface"))
      (let ((answer (ask-node run :click :button button)))
        (ok (eq (first answer) :done))
        (ok (rest answer) "the program hears of it")))))

(deftest a-menu-in-a-menu-below-an-alert
  (let* ((run (start-menu-below (first (first (surfaces-over-all))))) (client (make-client run)))
    (loop for (action name) in '((:expand "Sub") (:collapse "Sub") (:expand "Sub") (:click "Deep"))
          do (ok (eq (first (ask-node run action :menu-item name)) :done))
             (setf (client-tree client) (tree run))
             (ok (null (tree-problems (client-tree client)))))
    (ok (null (access-node (tree run) :menu-item "File")) "a click on an item closes the menu")
    (ok (eq (first (ask-node run :click :button "No")) :done))))

(deftest a-menu-over-a-surface-in-updates
  (let* ((run (start-menu-below (first (first (surfaces-over-all))))) (client (make-client run)))
    (flet ((follow-it (what)
             (follow client)
             (testing what
               (ok (null (tree-problems (client-tree client))))
               (ok (same-as-asked-p client)))))
      (set-model run :open nil)
      (follow-it "the alert goes and the menu is back in its bar")
      (set-model run :open t)
      (follow-it "the alert comes again")
      (press run "Escape")
      (follow-it "the menu closes"))))

;;; ---- the name of a table's row (H3) ----

(defun table-of (rows &rest options)
  (apply #'ui:table rows (list (canvas:column "Name" #'first :name "n")
                               (canvas:column "Age" #'second :name "a"))
         :key "t" options))

(deftest-parametrize the-name-of-a-row
    ((row name)
     ('("Ada" 36) "Ada, 36")
     ;; a cell with no text gives nothing, and no comma
     ('("" 36) "36") ('("Ada" "") "Ada") ('("Ada" nil) "Ada") ('("" "") nil))
  (let ((tree (tree (start (window-of (table-of (list row)))))))
    (ok (null (tree-problems tree)))
    (ok (equal (names-of tree :row) (list nil name)) "the row of headers has none")))

(deftest a-cell-that-changes-names-its-row
  (let* ((run (start-nodes (lambda (model) (list (table-of (getf model :rows))))
                           '(:rows (("Ada" 36) ("Bob" 41)))))
         (client (make-client run))
         (row (access-node (client-tree client) :row "Bob, 41"))
         (cell (access-node (client-tree client) :cell "41")))
    (set-model run :rows '(("Ada" 36) ("Bob" 42)))
    (let ((news (follow client)))
      (ok (equal (mapcar #'first news) (list (first row) (first cell))) "the two in one update")
      (ok (equal (mapcar #'name-of news) '("Bob, 42" "42"))))
    (ok (same-as-asked-p client))))

(deftest-parametrize the-rows-of-a-secret-table
    ;; ui-protocol 0.16.0 can mark a table or what it is in, and no row, column or cell alone
    ((program)
     ((window-of (table-of '(("Ada" 987654)) :caption "People" :a11y '(:secret t))))
     ((window-of (table-of '(("Ada" 987654)) :caption "People" :a11y '(:secret t :label "Staff"))))
     ((inside-secret (table-of '(("Ada" 987654)) :caption "People")))
     ((inside-secret (table-of '(("Ada" 987654)) :caption "People" :a11y '(:secret t)))))
  (let* ((run (start program)) (tree (tree run)) (table (access-node tree :table)))
    (ok (null (tree-problems tree)))
    (ok (member (name-of table) (list +marks+ "Staff") :test #'equal))
    (ok (null (children-of tree table)) "no row, so none has a name")
    (ok (notany (lambda (text) (printed-p text tree)) '("Ada" "987654" "People")))
    (ok (eq (ui:ui-told-prop run (ui:ui-handle run (core:rendered-focus run)) :rows '(1)) :redacted))))

;;; ---- a request that names no run (M1) ----

(deftest-parametrize a-text-selection-where-there-is-no-text
    ((node role name)
     ((ui:button "B" :key "x") :window "T")
     ((ui:stack (list (ui:button "B")) :key "x" :a11y '(:label "S")) :group "S")
     ((ui:dialog (list (ui:button "B")) :key "x" :title "D") :dialog "D")
     ((ui:tabs '(("one" . "One")) :key "x" :content (ui:button "B")) :tab-panel "One")
     ((file-menu) :menu-bar nil)
     ((ui:select-input "s" '("a" "b") :label "S" :key "x") :combo-box "S")
     ((table-of-people) :table "People")
     ((ui:button "B" :key "x") :button "B"))
  (let ((run (start (window-of node))))
    (ok (access-node (tree run) role name))
    (dolist (data '(((1 . 0) (1 . 0)) ((99999 . 3) (99999 . 0))))
      (ok (equal (ask-node run :set-text-selection role name data) '(:refused :unsupported))))))

(deftest a-text-selection-in-an-open-menu
  (let ((run (start (window-of (file-menu)))))
    (ask-node run :expand :menu-item "File")
    (ok (equal (ask-node run :set-text-selection :menu "File" '((1 . 0) (1 . 0)))
               '(:refused :unsupported)))))

(deftest a-text-selection-in-a-list-of-options
  (let ((run (start (window-of (ui:combobox "c" (list (ui:option "Apple" :key "a")) :text "ap"
                                                                                    :label "C" :key "x")))))
    (ask-node run :expand :editable-combo-box "C")
    (let* ((tree (tree run)) (run-id (first (access-node tree :text-run))))
      (dolist (other (list (access-node tree :list-box) (access-node tree :list-box-option)
                           (access-node tree :editable-combo-box)))
        (ok other)
        (dolist (data (list (list (cons (first other) 0) (cons run-id 0))
                            (list (cons run-id 0) (cons (first other) 0))))
          (ok (equal (ask-node run :set-text-selection :editable-combo-box "C" data)
                     '(:refused :gone))))))))

(deftest a-text-selection-in-a-disabled-field
  (let ((run (start (window-of (ui:text-input "t" :label "T" :value "v" :enabled nil :key "x")))))
    (ok (equal (ask-node run :set-text-selection :text-input "T" '((99999 . 0) (99999 . 0)))
               '(:refused :disabled)))))

;;; ---- a request that never ends (L4) ----

(deftest a-request-that-is-a-circle
  ;; the run belongs to the thread that starts it, so all of it is in the one that is
  ;; waited for
  (let ((circle (list :action :click)))
    (setf (cddr circle) circle)
    (let ((thread (threads:make-thread
                   (lambda ()
                     (let ((run (start (window-of (ui:button "B" :key "x")))))
                       (tree run)
                       (handler-case (core:rendered-accessibility-act run circle)
                         (type-error () :refused))))
                   :name "a request that is a circle")))
      (ok (eq (handler-case (threads:join-thread thread :timeout 20)
                (threads:join-timeout ()
                  (threads:destroy-thread thread)
                  :never))
              :refused)))))

;;; ---- numbers no double holds (M5) ----

(defparameter +far+ (expt 10 400))

(defun numbers-of (node)
  (loop for name in '(:numeric-value :min-numeric-value :max-numeric-value :numeric-value-step)
        when (says-p node name) collect name))

(deftest a-long-number-in-a-field
  (let* ((text (make-string 400 :initial-element #\9))
         (run (start-nodes (lambda (model) (list (text-node :number-input model :label "N"))) '(:v "1"))))
    (ok (equal (said (access-node (tree run) :spin-button "N") :numeric-value) 1))
    (ok (eq (first (ask-node run :set-value :spin-button "N" text)) :done))
    (let ((node (access-node (tree run) :spin-button "N")))
      (ok (equal (shown-text run) text) "the field has it")
      (ok (equal (numbers-of node) '(:numeric-value-step))))
    (ask-node run :set-value :spin-button "N" "2")
    (ok (equal (said (access-node (tree run) :spin-button "N") :numeric-value) 2) "and back")))

(deftest-parametrize numbers-of-a-program
    ((node role left)
     ((ui:number-input "n" :value 1 :min (- +far+) :max +far+ :step +far+ :key "x")
      :spin-button '(:numeric-value))
     ((ui:slider "s" :value 1 :min 0 :max +far+ :key "x")
      :slider '(:numeric-value :min-numeric-value :numeric-value-step))
     ((ui:progress :value 1 :max +far+ :key "x")
      :progress-indicator '(:numeric-value :min-numeric-value)))
  (let* ((tree (tree (start (window-of node)))) (node (access-node tree role)))
    (ok (null (tree-problems tree)))
    (ok (equal (numbers-of node) left))))

(defparameter +no-doubles+
  (list +far+ (- +far+)
        #+sbcl sb-ext:double-float-positive-infinity #+sbcl sb-ext:double-float-negative-infinity
        #+sbcl sb-ext:single-float-positive-infinity))

(deftest-parametrize a-number-no-double-holds-in-a-request
    ((node role)
     ((ui:number-input "n" :label "N" :value 1 :on-change :c :key "x") :spin-button)
     ((ui:slider "n" :label "N" :value 1 :on-change :c :key "x") :slider)
     ((ui:split (list (ui:text "l") (ui:text "r")) :key "x" :on-change :c :initial-position 40) :splitter)
     ((ui:text-input "n" :label "N" :on-change :c :key "x") :text-input))
  (dolist (number +no-doubles+)
    (let* ((run (start (window-of node))) (before (nodes-of (tree run))))
      (ok (equal (ask-node run :set-value role nil number) '(:refused :unsupported)))
      (ok (equal (nodes-of (tree run)) before)))))

(deftest an-offset-no-double-holds
  (let ((run (start-long)))
    (dolist (number +no-doubles+)
      (dolist (data (list (list 0 number) (list number 0)))
        (ok (equal (ask-node run :set-scroll-offset :window "T" data) '(:refused :unsupported)))))))

;;; ---- secrets with no text and secrets in secrets (M2, M3) ----

(defun hiding (kind text public &rest options)
  "A node of KIND, key \"s\", with TEXT in every place that is hidden when it is marked itself, and
PUBLIC in those that are told then: the caption of a field, the buttons of an alert."
  (flet ((make (function &rest arguments) (apply function (append arguments '(:key "s") options)))
         (field (function &rest arguments)
           (apply function "n" (append arguments (list :label public :description text :error text :key "s")
                                       options))))
    (ecase kind
      (:text (make #'ui:text text))
      (:heading (make #'ui:heading text))
      (:link (make #'ui:link text :href "#x"))
      (:badge (make #'ui:badge text))
      (:code-block (make #'ui:code-block text))
      (:button (make #'ui:button text :tooltip text))
      (:submit-button (make #'ui:submit-button text))
      (:progress (make #'ui:progress :label text))
      (:icon (make #'ui:icon "no-such-icon" :label text))
      (:image (make #'ui:image "no-such-image" :alt text))
      (:kv-list (make #'ui:kv-list (list (cons text text))))
      (:table (make #'ui:table (list (list text)) (list (canvas:column text #'first :name "c"))
                    :caption text))
      (:chart (make #'ui:chart :line :width 120 :height 80 :title text
                    :series (list (canvas:make-series text '((1 . 1) (2 . 3))))))
      (:listbox (make #'ui:listbox (list (ui:option text :key "a")) :label text))
      (:tree (make #'ui:tree (list (ui:tree-item text (list (ui:tree-item text '() :key "b"))
                                                 :key "a" :expanded t))
                   :label text))
      (:card (make #'ui:card (list (ui:text text :key "t")) :title text :footer text))
      (:fieldset (make #'ui:fieldset (list (ui:button text :key "t")) :legend text))
      (:details (make #'ui:details text (list (ui:text text :key "t")) :initial-open t))
      (:tabs (make #'ui:tabs (list (cons "a" text)) :content (ui:text text :key "t")))
      (:toolbar (make #'ui:toolbar (list (ui:button text :key "t"))))
      (:popover (make #'ui:popover (list (ui:text text :key "t"))))
      (:menu-bar (make #'ui:menu-bar (list (ui:menu text (list (ui:menu-item text :key "i") (ui:menu-separator))
                                                    :key "m"))))
      (:alert (make #'ui:alert text :title text :buttons (list (cons public :value))))
      (:dialog (make #'ui:dialog (list (ui:text text :key "t")) :title text))
      (:file-chooser (make #'ui:file-chooser :title text :directory text :on-choose :chosen))
      (:text-input (field #'ui:text-input :value text :placeholder text))
      (:textarea (field #'ui:textarea :value text :rows 3))
      (:number-input (field #'ui:number-input :value text))
      (:date-input (field #'ui:date-input :value (and (string/= text "") "2020-01-01")))
      (:slider (field #'ui:slider :value (length text)))
      (:checkbox (field #'ui:checkbox :checked (string/= text "")))
      (:switch (field #'ui:switch :checked (string/= text "")))
      (:select-input (field #'ui:select-input (list (cons "a" text)) :value "a"))
      (:radio-group (make #'ui:radio-group "n" (list (cons "a" text)) :legend public :value "a" :error text))
      (:combobox (field #'ui:combobox (list (ui:option text :key "a")) :text text)))))

(defparameter +hiding-kinds+
  '(:text :heading :link :badge :code-block :button :submit-button :progress :icon :image :kv-list
    :table :chart :listbox :tree :card :fieldset :details :tabs :toolbar :popover :menu-bar :alert
    :dialog :file-chooser :text-input :textarea :number-input :date-input :slider :checkbox :switch
    :select-input :radio-group :combobox))

(defun told-of (program)
  "What a client is told of PROGRAM, without places."
  (without '(:bounds) (nested (tree (start program)))))

(deftest-parametrize a-secret-does-not-tell-that-it-is-empty
    ((kind) :rows +hiding-kinds+)
  (testing "marked itself"
    (flet ((told (text) (told-of (window-of (hiding kind text "Public" :a11y '(:secret t))))))
      (ok (equal (told "") (told "hunter2")))))
  (testing "in a secret container"
    (flet ((told (text) (told-of (inside-secret (hiding kind text text)))))
      (ok (equal (told "") (told "hunter2")))))
  (testing "marked in a marked container"
    (flet ((told (text) (told-of (inside-secret (hiding kind text text :a11y '(:secret t))))))
      (ok (equal (told "") (told "hunter2"))))))

(deftest-parametrize a-secret-in-a-secret-has-marks
    ((kind) :rows +hiding-kinds+)
  ;; the agents' tree says :REDACTED of each
  (dolist (options '(() (:a11y (:secret t))))
    (let* ((node (apply #'hiding kind "hunter2" "hunter2" options))
           (tree (tree (start (inside-secret node)))))
      (ok (null (tree-problems tree)))
      (ok (every (lambda (node) (equal (name-of node) +marks+))
                 (if (placed-p node) (nodes-of tree) (below tree (third (nodes-of tree)))))))))

(deftest a-secret-with-a-public-label
  (flet ((names (a11y)
           (mapcar #'name-of
                   (rest (nodes-of (tree (start (window-of (ui:stack (list (ui:button "Pay" :key "b" :a11y a11y))
                                                                     :a11y '(:secret t))))))))))
    (ok (equal (names '(:label "Go")) (list +marks+ "Go")))
    (ok (equal (names '(:label "Go" :secret t)) (list +marks+ "Go")))
    (ok (equal (names '(:label "")) (list +marks+ +marks+)))))

(deftest a-menu-of-secrets-in-secrets
  (flet ((told (text)
           (let ((run (start (inside-secret
                              (ui:menu-bar
                               (list (ui:menu text (list (ui:menu-item text :key "i" :a11y '(:secret t))
                                                         (ui:menu text (list (ui:menu-item text :key "j"))
                                                                  :key "n" :a11y '(:secret t)))
                                              :key "m"))
                               :key "s")))))
             (ask-node run :expand :menu-item +marks+)
             (nested (tree run)))))
    (let ((told (told "hunter2")))
      (ok (equal (without '(:bounds) told) (without '(:bounds) (told ""))))
      (ok (not (printed-p "hunter" told)))
      (ok (not (printed-p "(:MENU-ITEM (:BOUNDS" told)) "every item has a name"))))

;;; ---- an option of a radio group comes into view (M4) ----

(deftest a-radio-option-into-view
  (let ((run (start (window-of (ui:stack (append (loop for i below 25
                                                       collect (ui:button (format nil "~D" i) :key i))
                                                 (list (ui:radio-group "g" '("A" "B") :legend "G" :key "g")))
                                         :key "s")))))
    (flet ((top () (second (said (access-node (tree run) :radio-button "B") :bounds))))
      (ok (< 300 (top)))
      (ok (equal (ask-node run :scroll-into-view :radio-button "B") '(:done)))
      (ok (<= 0 (top) 280)))))

;;; ---- a request and what is being composed (M6) ----

(defun start-composing (&rest nodes)
  "A run that composes xy behind ab in the field T; NODES are beside it."
  (let ((run (start-nodes (lambda (model) (cons (text-node :text-input model :label "T") nodes)) '(:v "ab"))))
    (press run "End")
    (compose run "xy")
    (tree run)
    run))

(deftest a-click-enters-what-is-composed
  (flet ((begin () (start-composing (ui:button "Send" :key "b" :on-click :sent))))
    (let ((run (begin)) (other (begin)))
      (ok (equal (rest (ask-node run :click :button "Send")) (click other '("main" "b")))
          "the events of the pointer")
      (ok (equal (shown-text run) "abxy"))
      (ok (null (core:rendered-composition run))))))

(deftest-parametrize requests-and-a-composition
    ((action role name data ends)
     (:focus :button "Send" nil t)
     (:focus :text-input "T" nil t)
     (:click :check-box "C" nil t)
     (:set-value :slider "S" 3 t)
     (:increment :slider "S" nil t)
     (:replace-selected-text :text-input "T" "" t)
     ;; a refusal does nothing
     (:expand :button "Send" nil nil)
     (:click :button "Off" nil nil))
  (let ((run (start-composing (ui:button "Send" :key "b" :on-click :sent) (ui:checkbox "c" :label "C" :key "c")
                              (ui:slider "s" :label "S" :key "s") (ui:button "Off" :enabled nil :key "o"))))
    (ask-node run action role name data)
    (ok (eq (null (core:rendered-composition run)) ends))
    (ok (equal (shown-text run) (if ends "abxy" "ab")))))

(deftest scrolling-to-the-field-that-is-composed-in
  ;; a client follows the caret with it
  (let ((run (start-nodes (lambda (model)
                            (list (ui:stack (cons (text-node :text-input model :label "T")
                                                  (loop for i below 30 collect (ui:button (format nil "~D" i) :key i)))
                                            :key "s")))
                          '(:v "ab"))))
    (press run "End")
    (compose run "xy")
    (ok (equal (ask-node run :scroll-into-view :text-input "T") '(:done)))
    (ok (core:rendered-composition run))
    (ok (eq (first (ask-node run :scroll-into-view :button "29")) :done) "another node")
    (ok (null (core:rendered-composition run)))
    (ok (equal (shown-text run) "abxy"))))

(deftest a-click-on-the-list-of-the-field-that-is-composed-in
  (let ((run (start-nodes (lambda (model) (list (text-node :combobox model :label "T"))) '(:v "ab"))))
    (press run "End")
    (compose run "xy")
    (ok (eq (first (ask-node run :click :editable-combo-box "T")) :done))
    (ok (null (core:rendered-composition run)))
    (ok (equal (shown-text run) "abxy"))))

;;; ---- what a window in the back lists (L1) ----

(defun window-scrolling (run)
  (intersection '(:scroll-up :scroll-down :set-scroll-offset)
                (said (access-node (tree run) :window) :actions)))

(deftest a-window-in-the-back-does-not-scroll
  (let* ((run (start-nodes (lambda (model)
                             (list* (file-menu)
                                    (ui:stack (loop for i below 60 collect (ui:text (format nil "~D" i) :key i))
                                              :key "s")
                                    (when (getf model :open)
                                      (list (ui:dialog (list (ui:button "In" :key "i")) :key "d" :title "D")))))
                           '()))
         (client (make-client run)))
    (flet ((check (expected what)
             (follow client)
             (testing what
               (ok (same-as-asked-p client))
               (ok (eq (null (window-scrolling run)) (not expected)))
               (ok (equal (ask-node run :scroll-down :window "T" :item)
                          (if expected '(:done) '(:refused :unsupported)))))
             (follow client)))
      (check t "alone")
      (set-model run :open t)
      (check nil "below a dialog")
      (set-model run :open nil)
      (check t "alone again")
      (ask-node run :expand :menu-item "File")
      (check nil "behind an open menu")
      (press run "Escape")
      (check t "after the menu"))))

;;; ---- options with one key (L3) ----

(deftest options-with-the-same-key
  (let* ((run (start (window-of (ui:select-input "s" '(("a" . "1") ("b" . "2") ("a" . "3") ("a" . "4"))
                                                 :label "S" :key "x"))))
         (client (make-client run)))
    (ask-node run :expand :combo-box "S")
    (let ((ids (ids-of (tree run) :list-box-option)))
      (ok (= (length (remove-duplicates (mapcar #'cdr ids))) 4))
      (ask-node run :collapse :combo-box "S")
      (ask-node run :expand :combo-box "S")
      (ok (equal (ids-of (tree run) :list-box-option) ids)))
    (setf (client-tree client) (tree run))
    (press run "ArrowDown")
    (follow client)
    (ok (same-as-asked-p client))))

;;; ---- a second run of the same history (L7) ----

;;; What a client keeps by updates is compared with the tree of a run that nobody asked before. A
;;; node of the first run that was not renewed is wrong in its whole tree too; the second run has
;;; no old node.

(defun dice (seed)
  "A function of N that gives the same numbers from 0 below N for the same SEED on every Lisp."
  (lambda (n)
    (setf seed (mod (+ (* seed 1103515245) 12345) (expt 2 31)))
    (mod (ash seed -8) n)))

(defun one-of (dice &rest choices)
  (nth (funcall dice (length choices)) choices))

(defun changing-view (model)
  "The nodes of a window in which every part depends on MODEL, a plist."
  (destructuring-bind (&key (text "one") (rows 3) (off nil) (secret nil) (over nil) (pop nil) (v "ab")
                         (on nil) (picked "a") &allow-other-keys)
      model
    (flet ((mark () (and secret '(:secret t))))
      (list*
       (ui:menu-bar (list (ui:menu "File" (list (ui:menu-item text :key "i" :checked on :kind :check)
                                                (ui:menu "Sub" (list (ui:menu-item "Deep" :key "d")) :key "n"))
                                   :key "f"))
                    :key "m")
       (ui:stack
        (list* (ui:text text :key "text" :tooltip text)
               (text-node :textarea (list :v v) :label "T" :enabled (not off) :rows 2)
               (ui:stack (list (ui:button text :key "b" :on-click '(:set :on t)) (ui:badge text :key "g"))
                         :key "box" :a11y (mark))
               (ui:select-input "e" (loop for i below rows collect (cons (format nil "~D" i) (format nil "~A ~D" text i)))
                                :key "e" :label "E" :enabled (not off))
               (ui:radio-group "r" '("a" "b" "c") :legend "R" :key "r" :value picked :on-change '(:set :picked))
               (table-of (loop for i below rows collect (list text i)) :selection-mode :single :sort "n")
               (ui:listbox (loop for i from (if on 1 0) below rows
                                 collect (ui:option (format nil "~A~D" text i) :key i))
                           :label "L" :key "l" :a11y (mark))
               (ui:details text (list (ui:checkbox "c" :label "C" :key "c" :checked on :on-change '(:set :on)))
                           :key "h" :open on :on-toggle '(:set :on))
               (when pop (list (popover-on "b"))))
        :key "s")
       (ecase over
         ((nil) '())
         (:alert (list (ui:alert text :title "A" :key "o" :buttons '(("Yes" . (:set :over nil))))))
         (:dialog (list (ui:dialog (list* (ui:button text :key "a") (when pop (list (popover-on "a"))))
                                   :key "o" :title text))))))))

(defun random-step (dice)
  "A list of a function and what it takes after the run."
  (flet ((roll (n) (funcall dice n)))
    (case (roll 10)
      ((0 1 2) (list #'set-model (one-of dice :text) (one-of dice "one" "two words" "")))
      (3 (apply #'list #'set-model
                (one-of dice '(:rows 0) '(:rows 4) '(:rows 30) '(:off t) '(:off nil) '(:secret t)
                        '(:secret nil) '(:on t) '(:on nil) '(:pop t) '(:pop nil))))
      (4 (list #'set-model :over (one-of dice nil :alert :dialog)))
      (5 (list #'play (one-of dice '(:type "x") '(:compose "wv") '(:compose "") '(:enter "q"))))
      ((6 7) (list #'press (one-of dice "Tab" "Tab" "Tab" "Shift+Tab" "ArrowDown" "ArrowDown" "ArrowUp"
                                   "Enter" "Space" "Escape" "End" "PageDown" "F10" "Backspace")))
      (8 (list #'click-at (roll 400) (roll 300)))
      (9 (one-of dice (list #'input :wheel :x (roll 400) :y (roll 300) :dy (one-of dice 1 3 -2))
                 (list #'input :resize :width (+ 200 (roll 300)) :height (+ 150 (roll 300)))
                 (list #'input :scale :scale (one-of dice 1 3/2 2)))))))

(deftest-parametrize a-second-run-of-the-same-history
    ((seed) :rows (loop for seed from 1 to 8 collect seed))
  (let* ((dice (dice seed)) (steps (loop repeat 14 collect (random-step dice)))
         (run (start-nodes #'changing-view '())) (client (make-client run)))
    (ok (loop for (function . arguments) in steps
              do (apply function run arguments)
                 (follow client)
              always (null (tree-problems (client-tree client))))
        "a good tree after each step")
    (let ((other (start-nodes #'changing-view '())))
      (loop for (function . arguments) in steps do (apply function other arguments))
      (ok (equal (core:rendered-focus run) (core:rendered-focus other)))
      (ok (equal (nested (client-tree client)) (nested (tree other)))))))
