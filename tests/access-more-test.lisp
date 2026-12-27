(in-package #:ui-backend-rendered/tests)

;;; Accessibility: cases found while it was built. The contract's are in the files before.

(defun start-nested-menus ()
  (start (window-of
          (ui:menu-bar
           (list (ui:menu "File" (list (ui:menu "Sub" (list (ui:menu-item "Deep" :key "d")) :key "s")
                                       (ui:menu-item "Open" :key "o"))
                          :key "f"))
           :key "m")
          (ui:button "B" :key "b" :on-click :go)
          (ui:text-input "t" :label "T" :key "t" :on-change :c))))

(deftest a-menu-in-a-menu
  (let ((run (start-nested-menus)))
    (ask-node run :expand :menu-item "File")
    (ok (equal (ask-node run :expand :menu-item "Sub") '(:done)))
    (ok (access-node (tree run) :menu-item "Deep"))
    (ok (null (tree-problems (tree run))))
    (ok (equal (ask-node run :collapse :menu-item "Sub") '(:done)))
    (ok (null (access-node (tree run) :menu-item "Deep")))
    (ok (access-node (tree run) :menu-item "Open") "the outer one stays open")))

(deftest below-an-open-menu
  ;; as for the pointer, which can only close the menu there
  (let ((run (start-nested-menus)))
    (ask-node run :expand :menu-item "File")
    (ok (equal (ask-node run :click :button "B") '(:refused :not-now)))
    (ok (equal (ask-node run :set-value :text-input "T" "x") '(:refused :not-now)))))

(deftest the-open-list-of-a-combobox
  (let ((run (start (window-of (ui:combobox "e" (list (ui:option "Red" :key "r")
                                                      (ui:option "Green" :key "g"))
                                            :label "E" :key "e" :on-change :c)))))
    (ask-node run :expand :editable-combo-box "E")
    (ok (null (tree-problems (tree run))))
    (ok (equal (names-of (tree run) :list-box-option) '("Red" "Green")))
    (ok (equal (ask-node run :click :list-box-option "Green") '(:done (("main" "e") :change "g"))))))

(deftest a-line-into-view
  (let ((run (start-model (lambda (model) (text-node :textarea model :rows 3))
                          (list :v (format nil "~{~D~^~%~}" (loop for i below 50 collect i))))))
    (flet ((line () (nth 30 (runs-of (tree run)))))
      (ok (not (says-p (line) :bounds)) "out of view")
      (ok (equal (ask-for run :scroll-into-view (line)) '(:done)))
      (ok (says-p (line) :bounds)))))

(deftest the-context-menu-of-a-row
  (let ((run (start (window-of (ui:listbox (list (ui:option "A" :key "a" :context-menu "cm")
                                                 (ui:option "B" :key "b"))
                                           :key "l" :label "L")
                               (menu-below "cm")))))
    (ok (equal (ask-node run :show-context-menu :list-box-option "B") '(:refused :unsupported)))
    (ok (equal (ask-node run :show-context-menu :list-box-option "A") '(:done)))
    (ok (access-node (tree run) :menu "Info"))))

(deftest a-request-before-any-tree
  (let ((run (start-nested-menus)))
    (ok (equal (core:rendered-accessibility-act run '(:action :click :target 1)) '(:refused :gone)))
    (ok (zerop (made run)) "and no node is made for it")))

(deftest a-slider-without-a-range
  (let ((run (start (window-of (ui:slider "s" :label "S" :min 5 :max 5 :value 5 :key "x")))))
    (ok (equal (ask-node run :set-value :slider "S" 7) '(:done)))))
