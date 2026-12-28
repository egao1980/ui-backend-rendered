(in-package #:ui-backend-rendered)

;;; Every node class of ui-protocol, how far it is drawn, its parts and the theme
;;; component of each part (contract: "The widgets"). The parts and components are
;;; theme-protocol's table, which every backend reads (cl-stack docs/capabilities/theme.md).
;;; How far a widget is drawn is said here.

(defparameter +support+
  '((:drawn :window :text :heading :button :submit-button :link :checkbox :switch :radio-group
     :slider :progress :text-input :textarea :number-input :select-input :combobox :option
     :listbox :tree :tree-item :table :stack :collection :grid :form :card :fieldset :details
     :tabs :scroll :split :toolbar :status-bar :item-list :kv-list :badge :separator :code-block
     :menu-bar :menu :menu-item :menu-separator :popover :dialog :alert :file-chooser
     :drawing-view :tray)
    ;; the contract says what is missing
    (:partial :date-input :image :icon :chart))
  "SUPPORT and the kinds that have it; a kind of the shared table that is not here is
:REFUSED.")

(defparameter +widgets+
  (loop for (kind . parts) in (theme:theme-widgets)
        for support = (first (find-if (lambda (row) (member kind (rest row))) +support+))
        collect (list* kind (or support :refused) parts))
  "Rows (KIND SUPPORT (PART COMPONENT [VARIANT])...).")

(defun rendered-widgets ()
  "A fresh copy of the table: a row (KIND SUPPORT (PART COMPONENT [VARIANT])...) per class."
  (copy-tree +widgets+))
