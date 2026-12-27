(in-package #:ui-backend-rendered/tests)

;;; The accessibility tree of a run: trees written by hand, the rules every tree keeps, names,
;;; states, bounds, focus, what is not in it, and ids.

(defun table-of-people (&rest options)
  (apply #'ui:table '(("Ada" 36) ("Bob" 41) ("Cy" 7))
         (list (canvas:column "Name" #'first :name "n" :sortable t)
               (canvas:column "Age" #'second :name "a"))
         :caption "People" :key "t" options))

(defun file-menu ()
  (ui:menu-bar (list (ui:menu "File"
                              (list (ui:menu-item "Open" :key "o" :shortcut "Mod+o" :on-click :open)
                                    (ui:menu-separator :key "s")
                                    (ui:menu-item "Wrap" :key "w" :kind :check :checked t))
                              :key "f"))
               :key "m"))

(defun select-colour (&rest options)
  (apply #'ui:select-input "e" '(("r" . "Red") ("g" . "Green")) :label "E" :key "e" options))

(defun letters-tree (&rest options)
  (apply #'ui:tree
         (list (ui:tree-item "A" (list (ui:tree-item "B" '() :key "b") (ui:tree-item "C" '() :key "c"))
                             :key "a" :expanded t)
               (ui:tree-item "D" (list (ui:tree-item "E" '() :key "e")) :key "d"))
         :label "Tree" :key "l" options))

;;; ---- trees by hand ----

(deftest the-counter
  (ok (equal (nested (tree (start (gallery:gallery-program :counter))))
             '(:window (:label "Counter" :bounds (0 0 400 300))
               (:label (:value "Count: 0" :bounds (20 20 360 20)))
               (:button (:label "+" :bounds (20 52 33 28) :actions (:click :focus)))
               (:button (:label "-" :bounds (20 92 33 28) :disabled t))))))

(deftest a-window-with-tabs
  (ok (equal (nested (tree (start (window-of (ui:tabs '(("one" . "One") ("two" . "Two")) :key "tb"
                                                      :active "one"
                                                      :content (ui:text "inner" :key "t"))))))
             '(:window (:label "T" :bounds (0 0 400 300))
               (:tab-list (:bounds (20 20 360 75) :size-of-set 2 :active-descendant 3
                           :actions (:focus))
                (:tab (:label "One" :bounds (20 20 40 30) :selected t :position-in-set 0
                       :actions (:click)))
                (:tab (:label "Two" :bounds (62 20 40 30) :selected nil :position-in-set 1
                       :actions (:click)))
                (:tab-panel (:label "One" :bounds (20 63 360 20))
                 (:label (:value "inner" :bounds (20 63 360 20)))))))))

(deftest a-window-with-a-table
  (ok (equal (nested (tree (start (window-of (table-of-people :page 1 :page-size 2 :sort "n"
                                                     :on-sort :s :on-page :p
                                                     :selection-mode :single
                                                     :initial-selected '(0))))))
             '(:window (:label "T" :bounds (0 0 400 300))
               (:table (:label "People" :bounds (20 20 360 260) :size-of-set 2 :row-count 3
                        :column-count 2 :active-descendant 6 :actions (:focus))
                (:row (:bounds (21 44 358 30) :row-index 0)
                 (:column-header (:label "Name" :bounds (21 44 182 30) :sort-direction :ascending
                                  :row-index 0 :column-index 0 :actions (:click)))
                 (:column-header (:label "Age" :bounds (203 44 176 30) :row-index 0
                                  :column-index 1)))
                (:row (:label "Ada, 36" :bounds (21 74 358 33) :selected t :position-in-set 0 :row-index 1
                       :actions (:click))
                 (:cell (:label "Ada" :bounds (21 74 182 32) :row-index 1 :column-index 0))
                 (:cell (:label "36" :bounds (203 74 176 32) :row-index 1 :column-index 1)))
                (:row (:label "Bob, 41" :bounds (21 107 358 33) :selected nil :position-in-set 1 :row-index 2
                       :actions (:click))
                 (:cell (:label "Bob" :bounds (21 107 182 32) :row-index 2 :column-index 0))
                 (:cell (:label "41" :bounds (203 107 176 32) :row-index 2 :column-index 1)))
                (:button (:label "Previous" :bounds (20 248 78 28) :disabled t))
                (:label (:value "1 / 2" :bounds (106 248 33 28)))
                (:button (:label "Next" :bounds (147 248 52 28) :actions (:click))))))))

(deftest an-open-menu
  (let ((run (start (window-of (file-menu) (ui:button "B" :key "b")))))
    (click run '("main" "m" "f"))
    (ok (equal (nested (tree run))
               `(:window (:label "T" :bounds (0 0 400 300))
                 (:menu-bar (:bounds (0 0 400 33))
                  (:menu-item (:label "File" :bounds (2 2 50 28) :expanded t :has-popup :menu
                               :actions (:click :collapse))
                   (:menu (:label "File" :bounds (2 30 123 77))
                    (:menu-item (:label "Open"
                                 :keyboard-shortcut ,(find-if (lambda (text) (search "+" text))
                                                              (texts (picture run)))
                                 :bounds (7 35 113 28) :actions (:click :focus)))
                    (:splitter (:bounds (7 64 113 9)))
                    (:menu-item-check-box (:label "Wrap" :bounds (7 74 113 28) :toggled :true
                                           :actions (:click :focus))))))
                 (:button (:label "B" :bounds (20 53 33 28) :actions (:click))))))))

(deftest an-open-select
  (let ((run (start (window-of (select-colour :value "r" :required t)))))
    (click run '("main" "e") :part :control)
    (ok (equal (nested (tree run))
               '(:window (:label "T" :bounds (0 0 400 300))
                 (:combo-box (:label "E" :value "Red" :bounds (20 20 360 50) :required t
                              :expanded t :has-popup :listbox :active-descendant 4
                              :actions (:click :focus :collapse))
                  (:list-box (:label "E" :bounds (20 70 360 67) :clips-children t :size-of-set 2)
                   (:list-box-option (:label "Red" :bounds (25 75 350 28) :selected t
                                      :position-in-set 0 :actions (:click :scroll-into-view)))
                   (:list-box-option (:label "Green" :bounds (25 104 350 28) :selected nil
                                      :position-in-set 1
                                      :actions (:click :scroll-into-view))))))))))

(deftest a-tree-of-items
  (ok (equal (nested (tree (start (window-of (letters-tree)))))
             '(:window (:label "T" :bounds (0 0 400 300))
               (:tree (:label "Tree" :bounds (20 20 360 260) :size-of-set 2 :active-descendant 3
                       :actions (:focus))
                      (:tree-item (:label "A" :bounds (20 42 360 24) :expanded t :selected nil :level 0
                                   :position-in-set 0 :size-of-set 2 :actions (:click :collapse))
                                  (:tree-item (:label "B" :bounds (20 66 360 24) :selected nil :level 1
                                               :position-in-set 0 :actions (:click)))
                                  (:tree-item (:label "C" :bounds (20 90 360 24) :selected nil :level 1
                                               :position-in-set 1 :actions (:click))))
                      (:tree-item (:label "D" :bounds (20 114 360 24) :expanded nil :selected nil
                                   :level 0 :position-in-set 1 :actions (:click :expand))))))))

(deftest a-window-with-an-alert
  (ok (equal (nested (tree (start (window-of (ui:button "Below" :key "b")
                                             (ui:alert "Sure?" :title "Delete" :key "a"
                                                       :buttons '(("Yes" . 1) ("No" . 0)))))))
             '(:window (:label "T" :bounds (0 0 400 300))
               (:alert-dialog (:label "Delete" :bounds (100 88 200 124) :modal t
                               :active-descendant 4 :actions (:focus))
                (:label (:value "Sure?" :bounds (117 133 166 20)))
                (:button (:label "Yes" :bounds (190 167 46 28) :actions (:click)))
                (:button (:label "No" :bounds (244 167 39 28) :actions (:click))))))))

(deftest a-window-of-lines-and-pairs
  (ok (equal (nested (tree (start (window-of (ui:kv-list '(("Name" . "Ada") ("Age" . "36")) :key "k")
                                             (ui:code-block (format nil "a~%~%c") :key "c")
                                             (ui:card (list (ui:text "x" :key "x")) :title "Card"
                                                                                    :footer "Foot" :key "cd")))))
             '(:window (:label "T" :bounds (0 0 400 300))
               (:description-list (:bounds (20 20 360 44))
                                  (:term (:label "Name" :bounds (20 20 26 20)))
                                  (:definition (:label "Ada" :bounds (62 20 318 20)))
                                  (:term (:label "Age" :bounds (20 44 26 20)))
                                  (:definition (:label "36" :bounds (62 44 318 20))))
               (:code (:bounds (20 76 360 79))
                      (:label (:value "a" :bounds (33 87 334 19)))
                      (:label (:value "c" :bounds (33 125 334 19))))
               (:group (:label "Card" :bounds (20 167 360 103))
                       (:label (:value "x" :bounds (35 207 330 20)))
                       (:label (:value "Foot" :bounds (35 237 330 18))))))))

(deftest-parametrize the-trees-of-the-gallery
    ((name scale)
     (:counter 1) (:counter 2) (:form 1) (:form 2) (:todo 1) (:todo 2) (:browser 1) (:browser 2)
     (:windows 1) (:windows 2) (:clock 1) (:clock 2) (:unlabelled 1) (:unlabelled 2) (:catalog 1)
     (:catalog 2) (:vocabulary 1) (:vocabulary 2) (:selection 1) (:selection 2))
  (call-with-placeholders
   (lambda ()
     (let ((run (start-on (make-backend :width 640 :height 480 :scale scale)
                          (gallery:gallery-program name) :agent-access :act))
           (problems '()))
       (flet ((check (step)
                (let ((found (tree-problems (tree run)))) (when found (push (cons step found) problems)))))
         (check nil)
         (dolist (step (gallery:gallery-agent-script name))
           (script-step run step nil)
           (check step))
         (ok (null problems) (format nil "~A at ~A keeps the rules" name scale)))))))

(deftest every-program-of-the-gallery-is-tried
  (ok (null (set-difference (gallery:gallery-names :all t) (probe-names)))))

(deftest-parametrize a-node-says-what-it-is
    ((node role expected)
     ((ui:button "B" :enabled nil :key "x") :button '(:disabled t :actions nil))
     ((ui:button "B" :busy t :key "x") :button '(:busy t :actions (:click :focus)))
     ((ui:submit-button "B" :key "x") :default-button '(:label "B"))
     ((ui:button "B" :tooltip "Tip" :key "x") :button '(:tooltip "Tip" :description "Tip"))
     ((ui:button "B" :tooltip "B" :key "x") :button '(:tooltip "B" :description nil))
     ((ui:button "B" :a11y '(:label "Named") :key "x") :button '(:label "Named"))
     ((ui:link "L" :href "#a" :key "x") :link '(:label "L" :url "#a" :actions (:click :focus)))
     ((ui:checkbox "c" :label "C" :checked t :key "x") :check-box '(:toggled :true))
     ((ui:checkbox "c" :label "C" :key "x") :check-box '(:toggled :false))
     ((ui:checkbox "c" :label "C" :read-only t :key "x") :check-box
      '(:read-only t :actions (:focus)))
     ((ui:switch "c" :label "C" :checked t :key "x") :switch '(:toggled :true))
     ((ui:slider "s" :label "S" :value 4 :min 2 :max 10 :step 2 :key "x") :slider
      '(:numeric-value 4 :min-numeric-value 2 :max-numeric-value 10 :numeric-value-step 2
        :actions (:focus :increment :decrement :set-value)))
     ((ui:progress :label "P" :value 1/2 :key "x") :progress-indicator
      '(:numeric-value 1/2 :min-numeric-value 0 :max-numeric-value 1 :actions nil))
     ((ui:progress :label "P" :key "x") :progress-indicator '(:numeric-value nil))
     ((ui:heading "H" :level 2 :key "x") :heading '(:label "H" :level 1))
     ((ui:text "note" :a11y '(:live :assertive) :key "x") :label
      '(:value "note" :label nil :live :assertive))
     ((ui:badge "New" :key "x") :status '(:label "New" :live :polite))
     ((ui:text-input "t" :label "T" :required t :placeholder "Here" :key "x") :text-input
      '(:required t :placeholder "Here" :value nil
        :actions (:focus :set-value :replace-selected-text :set-text-selection)))
     ((ui:text-input "t" :label "T" :read-only t :key "x") :text-input
      '(:read-only t :actions (:focus :set-text-selection)))
     ((ui:text-input "t" :label "T" :error "Too short" :description "Your name" :key "x") :text-input
      `(:invalid :true :description ,(format nil "Too short~%Your name")))
     ((ui:textarea "t" :label "T" :key "x") :multiline-text-input '(:label "T"))
     ((ui:date-input "t" :label "T" :value "2026-01-02" :key "x") :date-input
      '(:actions (:focus :increment :decrement :set-text-selection)))
     ((ui:number-input "t" :label "T" :value 5 :min 0 :max 9 :step 3 :key "x") :spin-button
      '(:numeric-value 5 :min-numeric-value 0 :max-numeric-value 9 :numeric-value-step 3))
     ((ui:combobox "c" (list (ui:option "One" :key "1")) :label "C" :key "x") :editable-combo-box
      '(:expanded nil :has-popup :listbox
        :actions (:click :focus :expand :set-value :replace-selected-text :set-text-selection)))
     ((ui:details "More" (list (ui:text "inner")) :key "x") :group
      '(:label "More" :expanded nil :actions (:click :focus :expand)))
     ((ui:toolbar (list (ui:button "B")) :label "Tools" :key "x") :toolbar
      '(:label "Tools" :orientation :horizontal))
     ((ui:item-list (list (ui:text "a") (ui:text "b")) :key "x") :list '(:size-of-set 2))
     ((ui:listbox (list (ui:option "o" :key "o")) :label "L" :selection-mode :multiple :key "x")
      :list-box '(:multiselectable t :size-of-set 1))
     ((ui:stack (list (ui:text "a")) :key "x") :generic-container '(:label nil))
     ((ui:stack (list (ui:text "a")) :a11y '(:label "Box") :key "x") :group '(:label "Box")))
  (let* ((node (second (nodes-of (tree (start (window-of node)))))))
    (ok (eq (role-of node) role))
    (loop for (name value) on expected by #'cddr
          do (ok (equal (said node name) value) (format nil "~A ~S" role name)))))

(deftest-parametrize names-and-roles-are-ui-protocols
    ((name closed)
     (:counter '()) (:form '()) (:todo '()) (:windows '((:button "Gallery") (:menu "Tray"))) (:clock '())
     ;; what a closed details, a closed context menu and a closed list have
     (:browser '((:text "Hidden text"))) (:vocabulary '((:menu "Info")))
     (:selection '((:option "Apple") (:option "Apricot") (:option "Banana") (:option "Cherry"))))
  ;; the agents' tree, where it may be read, has the same nodes with the same names
  (call-with-placeholders
   (lambda ()
     (let* ((run (start-on (make-backend :width 640 :height 2000) (gallery:gallery-program name)
                           :agent-access :read))
            (nodes (nodes-of (tree run))) (roles (words :roles)) (missing '()) (count 0))
       (labels ((there-p (role label)
                  (find-if (lambda (node)
                             (and (equal (name-of node) label)
                                  (or (eq (role-of node) (second (assoc role roles)))
                                      (find (role-of node) (words :classes) :key #'second))))
                           nodes))
                (check (told)
                  (let ((role (getf told :role)) (label (getf told :name)))
                    (when label
                      (incf count)
                      (unless (there-p role label) (push (list role label) missing)))
                    ;; what is in a closed menu is not there for a client
                    (unless (eq role :menu) (mapc #'check (getf told :children))))))
         (mapc #'check (ui:ui-tree :run run)))
       (ok (plusp count))
       (ok (equal (reverse missing) closed))))))

(deftest a-screen-reader-is-not-an-agent
  (flet ((told (access)
           (nested (tree (start-on (make-backend) (gallery:gallery-program :form)
                                   :agent-access access)))))
    (ok (equal (told :none) (told :act)))))

(deftest a-merged-name
  ;; the rule is ui-protocol's own: the names below, joined by a space
  (let* ((node (ui:stack (list (ui:text "Two") (ui:text "words")) :key "x" :a11y '(:merge t)))
         (run (start-on (make-backend) (window-of node) :agent-access :read))
         (told (second (nodes-of (tree run)))))
    (ok (equal (name-of told) "Two words"))
    (ok (equal (name-of told)
               (getf (first (getf (first (ui:ui-tree :run run)) :children)) :name)))
    (ok (null (fourth told)) "what is merged is no node")))

;;; ---- bounds ----
