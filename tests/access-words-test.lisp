(in-package #:ui-backend-rendered/tests)

;;; The tables of the accessibility tree: total against ui-protocol's vocabulary and this core's.

(defun words (name) (getf (core:rendered-accessibility-words) name))

(defparameter +told-roles+
  '(:window :dialog :alert :button :menubar :menu :menuitem :menuitemradio :menuitemcheckbox
    :separator :textbox :spinbutton :checkbox :combobox :tablist :table :form :list :status :code
    :text :image :heading :progressbar :link :toolbar :slider :switch :radiogroup :option :listbox
    :tree :treeitem :group)
  "The roles UI:NODE-ROLE answers, by hand.")

(defun role-samples ()
  "One node at least of every class that draws, and a menu item of every kind."
  (append
   (loop for kind in '(:text :heading :link :badge :code-block :button :progress :icon :image
                       :kv-list :table :chart :listbox :tree :card :fieldset :details :tabs
                       :menu-bar :alert :dialog :file-chooser :text-input :textarea :number-input
                       :slider :checkbox :switch :select-input :radio-group :combobox)
         collect (telling kind "x"))
   (list (ui:window '()) (ui:stack '()) (ui:grid '()) (ui:form '()) (ui:collection '())
         (ui:scroll '()) (ui:split (list (ui:text "a") (ui:text "b"))) (ui:toolbar '())
         (ui:status-bar '()) (ui:popover '()) (ui:item-list '()) (ui:separator)
         (ui:menu-separator) (ui:submit-button "x") (ui:date-input "d") (ui:option "x")
         (ui:tree-item "x" '()) (ui:menu "x" '()) (ui:menu-item "x")
         (ui:menu-item "x" :kind :check) (ui:menu-item "x" :kind :radio))))

(deftest every-class-has-a-sample
  (ok (null (set-difference (set-difference +node-classes+ '(ui:tray ui:drawing-view))
                            (mapcar (lambda (node) (class-name (class-of node)))
                                    (role-samples))))))

(deftest every-role-has-a-word
  (let ((roles (words :roles)))
    (ok (null (set-exclusive-or +told-roles+ (mapcar #'first roles))) "the table is total")
    (ok (= (length roles) (length (remove-duplicates roles :key #'first))) "each role once")
    (ok (null (set-exclusive-or +told-roles+
                                (remove-duplicates (mapcar #'ui:node-role (role-samples)))))
        "and these are the roles of the vocabulary")))

(deftest classes-and-parts-are-of-this-core
  (let ((kinds (mapcar #'first (core:rendered-widgets))))
    (ok (every (lambda (row) (member (first row) kinds)) (words :classes)))
    (ok (every (lambda (row) (member (first row) kinds)) (words :parts)))
    (ok (= (length (words :parts))
           (length (remove-duplicates (words :parts) :key (lambda (row) (subseq row 0 2))
                                                     :test #'equal))))))

(deftest every-word-is-a-keyword
  (ok (every #'keywordp (append (mapcar #'second (words :roles)) (mapcar #'second (words :classes))
                                (mapcar #'third (words :parts)) (mapcar #'first (words :properties))
                                (mapcar #'first (words :actions)) (words :refusals)))))

(deftest the-tables-are-a-copy
  (let ((mine (core:rendered-accessibility-words)))
    (setf (second (first (getf mine :roles))) :mine)
    (ok (eq (second (first (words :roles))) :window))))
