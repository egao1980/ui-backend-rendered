(in-package #:ui-backend-rendered/tests)

;;; What is drawn over the window: menus, dialogs, alerts, the file chooser, popovers,
;;; context menus, tooltips; the switch between windows; the classes the core refuses.

(defun surfaces (&optional show)
  "A window with a menu bar. The model's :SHOW opens a dialog, an alert, a file chooser
or a popover; the menu items set it."
  (program
   (lambda (model)
     (ui:window
      (append
       (list (ui:menu-bar
              (list (ui:menu "File"
                             (list (ui:menu-item "Open" :key "open" :shortcut "Ctrl+o"
                                                        :on-click '(:set :show :chooser))
                                   (ui:menu-item "About" :key "about"
                                                         :on-click '(:set :show :dialog))
                                   (ui:menu-separator :key "sep")
                                   (ui:menu-item "Ask" :key "ask"
                                                       :on-click '(:set :show :alert))
                                   (ui:menu-item "Gone" :key "gone" :on-click :gone
                                                        :enabled nil))
                             :key "file")
                    (ui:menu "Edit"
                             (list (ui:menu-item "Wrap" :key "wrap" :checked t
                                                        :on-click :wrap))
                             :key "edit"))
              :key "bar")
             (ui:button "Go" :key "go" :on-click :go)
             (ui:text-input "q" :key "q" :label "Q" :value (getf model :q)
                                :on-change '(:set :q)))
       (case (getf model :show)
         (:dialog
          (list (ui:dialog (list (ui:text "About this" :key "text")
                                 (ui:button "Close" :key "close" :on-click '(:set :show nil)))
                           :key "about-dialog" :title "About" :on-close '(:set :show nil))))
         (:alert
          (list (ui:alert "Really?" :key "confirm" :title "Confirm"
                                    :buttons '(("Yes" . (:set :show :yes))
                                               ("No" . (:set :show :no)))
                                    :on-close '(:set :show :closed))))
         (:chooser
          (list (ui:file-chooser :key "chooser" :title "Open file" :directory "/home/ada"
                                 :on-choose '(:chosen) :on-cancel '(:set :show nil))))
         (:popover
          (list (ui:popover (list (ui:text "Hint" :key "text")) :anchor "go" :key "pop"
                                                                :on-close '(:set :show nil))))))
      :key "main" :title "Surfaces"))
   :init (list :show show)
   :update #'set-update))

(deftest menus-by-keys
  (let* ((program (surfaces))
         (run (start program)))
    (testing "F10 opens the first menu"
      (ok (null (press run "F10")))
      (ok (equal (core:rendered-surface run) '("main" "bar" "file")))
      (ok (equal (core:rendered-focus-order run)
                 '(("main" "bar" "file" "open") ("main" "bar" "file" "about")
                   ("main" "bar" "file" "ask")))
          "its enabled items")
      (ok (equal (core:rendered-focus run) '("main" "bar" "file" "open")))
      (ok (shows-p run "Ctrl+o")))
    (testing "the arrows move in it and wrap"
      (press run "ArrowDown")
      (ok (equal (core:rendered-focus run) '("main" "bar" "file" "about"))))
    (testing "ArrowRight opens the next menu"
      (press run "ArrowRight")
      (ok (equal (core:rendered-surface run) '("main" "bar" "edit")))
      (ok (equal (core:rendered-focus run) '("main" "bar" "edit" "wrap")))
      (ok (not (shows-p run "About")) "one menu at a time")
      (press run "ArrowRight")
      (ok (equal (core:rendered-surface run) '("main" "bar" "file")) "and wraps"))
    (testing "Escape closes it, the focus is where it was"
      (press run "Escape")
      (ok (equal (core:rendered-surface run) '("main")))
      (ok (equal (core:rendered-focus run) '("main" "go"))))
    (testing "Enter clicks the item and closes the menu"
      (press run "F10" "ArrowRight")
      (ok (equal (press run "Enter") '((("main" "bar" "edit" "wrap") :click))))
      (ok (equal (core:rendered-surface run) '("main")))
      (ok (equal (program-log program) '(:wrap))))
    (testing "a shortcut needs no open menu"
      (ok (equal (press run "Ctrl+o") '((("main" "bar" "file" "open") :click))))
      (ok (equal (core:rendered-surface run) '("main" "chooser"))))))

(deftest menus-by-pointer
  (let ((run (start (surfaces))))
    (click run '("main" "bar" "file"))
    (ok (equal (core:rendered-surface run) '("main" "bar" "file")))
    (multiple-value-bind (x y) (centre run '("main" "bar" "edit"))
      (input run :pointer-move :x x :y y))
    (ok (equal (core:rendered-surface run) '("main" "bar" "edit")) "along the bar")
    (ok (equal (click run '("main" "bar" "edit" "wrap"))
               '((("main" "bar" "edit" "wrap") :click))))
    (ok (equal (core:rendered-surface run) '("main")))
    (click run '("main" "bar" "file"))
    (ok (null (click run '("main" "bar" "file" "gone"))) "a disabled item")
    (ok (equal (core:rendered-surface run) '("main" "bar" "file")) "leaves it open")
    (ok (null (click-at run 390 290)) "a press outside")
    (ok (equal (core:rendered-surface run) '("main")) "closes it")))

(deftest a-dialog
  (let* ((program (surfaces))
         (run (start program)))
    (press run "Tab")
    (ok (equal (core:rendered-focus run) '("main" "q")))
    (click run '("main" "bar" "file"))
    (click run '("main" "bar" "file" "about"))
    (ok (equal (core:rendered-surface run) '("main" "about-dialog")))
    (ok (equal (core:rendered-focus-order run) '(("main" "about-dialog" "close")))
        "it traps the focus")
    (ok (null (click run '("main" "go"))) "nothing below it takes a press")
    (ok (null (press run "F10")))
    (ok (find (canvas:ensure-draw-color (token :shade)) (ops :rect (picture run))
              :test (lambda (shade op) (member shade (colors-in op) :test #'equal)))
        "the window is shaded")
    (ok (equal (press run "Escape") '((("main" "about-dialog") :close))))
    (ok (equal (core:rendered-surface run) '("main")))
    (ok (equal (core:rendered-focus run) '("main" "q")) "the focus comes back")))

(deftest an-alert
  (flet ((alert () (start (surfaces :alert))))
    (let ((run (alert)))
      (ok (equal (core:rendered-surface run) '("main" "confirm")))
      (ok (equal (core:rendered-focus run) '("main" "confirm")))
      (ok (equal (press run "Enter") '((("main" "confirm") :button "Yes")))))
    (ok (equal (press (alert) "ArrowRight" "Space") '((("main" "confirm") :button "No"))))
    (ok (equal (press (alert) "Tab" "Shift+Tab" "Enter") '((("main" "confirm") :button "Yes"))))
    (ok (equal (press (alert) "Escape") '((("main" "confirm") :close))))
    (ok (equal (click (alert) '("main" "confirm") :part :button :index 1)
               '((("main" "confirm") :button "No"))))
    (ok (null (press (alert) "F10" "F6" "x")) "it is modal")))

(deftest a-file-chooser
  (flet ((chooser () (start (surfaces :chooser))))
    (let ((run (chooser)))
      (ok (shows-p run "/home/ada") "the path starts as :DIRECTORY")
      (ok (equal (press run "Enter") '((("main" "chooser") :choose ("/home/ada"))))))
    (ok (equal (press (chooser) "Escape") '((("main" "chooser") :cancel))))
    (ok (equal (click (chooser) '("main" "chooser") :part :cancel)
               '((("main" "chooser") :cancel))))
    (ok (equal (click (chooser) '("main" "chooser") :part :choose)
               '((("main" "chooser") :choose ("/home/ada")))))))

(deftest a-popover
  (let ((run (start (surfaces :popover))))
    (ok (shows-p run "Hint"))
    (ok (equal (core:rendered-surface run) '("main")) "it floats: the window stays on top")
    (destructuring-bind (x y width height) (core:rendered-rectangle run '("main" "go"))
      (declare (ignore width))
      (let ((popover (core:rendered-rectangle run '("main" "pop"))))
        (ok (equal (list (first popover) (second popover)) (list x (+ y height 4)))
            "under its anchor")))
    (ok (null (click run '("main" "pop" "text"))) "a press inside")
    (ok (equal (click run '("main" "go")) '((("main" "pop") :close)))
        "a press outside closes it, and does nothing else")))

(defun with-context-menu ()
  (program (lambda (model)
             (declare (ignore model))
             (ui:window (list (ui:button "Go" :key "go" :context-menu "ctx" :tooltip "Do it")
                              (ui:menu "Row" (list (ui:menu-item "Copy" :key "copy" :on-click :copy))
                                       :key "ctx" :on-open :opened))
                        :key "main" :title "T"))))

(deftest a-context-menu
  (dolist (open (list (lambda (run) (click run '("main" "go") :button :right))
                      (lambda (run) (press run "Shift+F10"))))
    (let* ((program (with-context-menu))
           (run (start program)))
      (ok (not (shows-p run "Copy")) "out of flow while it is closed")
      (ok (equal (funcall open run) '((("main" "ctx") :open ("main" "go")))))
      (ok (equal (program-log program) '((:opened ("main" "go")))))
      (ok (equal (core:rendered-surface run) '("main" "ctx")))
      (ok (equal (click run '("main" "ctx" "copy")) '((("main" "ctx" "copy") :click))))
      (ok (equal (core:rendered-surface run) '("main"))))))

(deftest a-tooltip
  (let ((run (start (with-context-menu))))
    (multiple-value-bind (x y) (centre run '("main" "go"))
      (input run :pointer-move :x x :y y)
      (ok (not (shows-p run "Do it")) "not at once")
      (advance run 1)
      (ok (shows-p run "Do it") "after the delay, on the backend's clock")
      (input run :pointer-down :x x :y y :button :left :clicks 1)
      (ok (not (shows-p run "Do it")) "a press hides it"))))

(defun two-windows ()
  (program (lambda (model)
             (declare (ignore model))
             (list (ui:window (list (ui:button "One" :key "b")) :key "one" :title "One")
                   (ui:window (list (ui:button "Two" :key "b")) :key "two" :title "Two")))))

(deftest one-window-at-a-time
  (let ((run (start (two-windows))))
    (ok (equal (core:rendered-window run) '("one")))
    (ok (null (core:rendered-rectangle run '("two" "b"))))
    (press run "F6")
    (ok (equal (core:rendered-window run) '("two")))
    (ok (equal (texts (picture run)) '("Two")))
    (ok (equal (core:rendered-focus run) '("two" "b")))
    (press run "F6")
    (ok (equal (core:rendered-window run) '("one")) "it wraps")
    (press run "Shift+F6")
    (ok (equal (core:rendered-window run) '("two")))))

(deftest-parametrize a-class-is-supported
    ((class) :rows (mapcar #'list +node-classes+))
  (let ((row (assoc (intern (symbol-name class) :keyword) (core:rendered-widgets))))
    (ok (eq (and (ui:backend-supports-p (make-backend) class) t)
            (not (eq (second row) :refused))))))

(defun with-a-drawing ()
  (window-of (ui:text "before" :key "a") (ui:drawing-view :key "drawing")
             (ui:text "after" :key "b")))

(deftest a-node-the-core-refuses
  (ok (signals (start (with-a-drawing)) 'ui:ui-unsupported-node))
  (flet ((with-restart (name)
           (handler-bind ((ui:ui-unsupported-node
                            (lambda (c) (invoke-restart (find-restart name c)))))
             (start (with-a-drawing)))))
    (ok (equal (texts (picture (with-restart 'ui:use-placeholder)))
               '("before" "drawing-view" "after")))
    (ok (equal (texts (picture (with-restart 'ui:skip-node))) '("before" "after")))))
