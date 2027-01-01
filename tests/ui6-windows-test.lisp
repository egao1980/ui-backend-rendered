(in-package #:ui-backend-rendered/tests)

;;; Several windows at a time, for a host with :WINDOWS. The measure of what is right: a window
;;; among others is what a backend that shows only that window has.

(defun window-node (key model)
  "The window KEY: a text, a field, a list that scrolls and two buttons, their names with KEY."
  (flet ((named (name) (format nil "~A ~A" name key)))
    (ui:window (list* (ui:text (getf model (intern (string-upcase key) :keyword) (named "text"))
                               :key "t")
                      (ui:text-input "f" :key "f" :value "abc")
                      (ui:button (named "press") :key "b" :on-click (list :pressed key))
                      (ui:button (named "other") :key "o" :tooltip (named "tip"))
                      (ui:listbox (loop for i below 40
                                        collect (ui:option (format nil "~A ~D" key i) :key i))
                                  :key "l")
                      (when (equal (getf model :dialog) key)
                        (list (ui:dialog (list (ui:button "Yes" :key "yes" :on-click :yes))
                                         :key "d" :title "Sure?"))))
               :key key :title (named "title") :on-close (list :closed key)
               :visible (not (equal (getf model :hidden) key)))))

(defun windows-program (&rest keys)
  (program (lambda (model)
             (loop for key in keys
                   unless (equal key (getf model :gone)) collect (window-node key model)))
           :update #'set-update))

(defun start-many (&optional (host (platform-host :windows)))
  "The windows \"one\" and \"two\", both shown."
  (start-with host (windows-program "one" "two")))

(defun change (run &rest message)
  (ui:ui-send message run)
  (ui:ui-run-step run))

(defun window-state (run)
  "All that can be seen, heard or asked of the window RUN shows."
  (list :picture (picture run) :focus (core:rendered-focus run)
        :order (core:rendered-focus-order run) :hover (core:rendered-hover run)
        :cursor (core:rendered-cursor run) :surface (core:rendered-surface run)
        :window (core:rendered-window run) :tree (nested (tree run))
        :caret (core:rendered-caret-rectangle run
                                              (append (core:rendered-window run) '("f")))
        :scroll (core:rendered-scroll run (append (core:rendered-window run) '("l")))
        :report (core:rendered-layout-report run)))

(defun different (state other)
  "The names of what is not equal in two states."
  (loop for (name value) on state by #'cddr
        unless (equal value (getf other name)) collect name))

;;; ---- which windows there are ----

(deftest the-windows-of-a-run
  (dolist (host (list (platform-host) (platform-host :windows)))
    (let ((run (start-many host)))
      (ok (equal (core:rendered-windows run) '(("one") ("two"))))
      (ok (equal (core:rendered-window run) '("one")) "the first is the active one")
      (change run :set :hidden "one")
      (ok (equal (core:rendered-windows run) '(("two"))))
      (ok (equal (core:rendered-window run) '("two")))
      (change run :set :hidden "two")
      (change run :set :gone "one")
      (ok (null (core:rendered-windows run)))
      (ok (null (core:rendered-window run))))))

(deftest inside-a-window
  (let ((run (start-many)))
    (ok (equal '(1 2) (multiple-value-list
                       (core:call-with-rendered-window run '("two") (lambda () (values 1 2))))))
    (ok (equal (core:with-rendered-window (run '("two")) (core:rendered-window run)) '("two")))
    (ok (equal (core:rendered-window run) '("one")) "and outside it is as before")
    (ok (equal (core:with-rendered-window (run '("two"))
                 (core:with-rendered-window (run '("one")) (core:rendered-window run)))
               '("one")))
    (ok (equal (handler-case (core:with-rendered-window (run '("two")) (error "out"))
                 (simple-error () (core:rendered-window run)))
               '("one"))
        "however it is left")))

(deftest a-window-that-is-not-shown
  (let ((called nil) (run (start-many)))
    (ok (null (core:with-rendered-window (run '("three")) (setf called t))))
    (ok (null (core:with-rendered-window (run '("one" "b")) (setf called t))))
    (change run :set :gone "two")
    (ok (null (core:with-rendered-window (run '("two")) (setf called t))))
    (ok (not called)))
  (let ((run (start-many (platform-host))))
    (ok (null (core:with-rendered-window (run '("two")) t)) "a host that shows one shows one")
    (ok (core:with-rendered-window (run '("one")) t))))

;;; ---- each window is as if it were alone ----

(defparameter +histories+
  '((:nothing)
    (:keys (:key :chord "Tab") (:key :chord "Enter") (:key :chord "Tab"))
    (:typing (:pointer-down :x 60 :y 60 :button :left) (:pointer-up :x 60 :y 60 :button :left)
     (:text :text "xy") (:key :chord "ArrowLeft"))
    (:pointer (:pointer-move :x 30 :y 100))
    (:wheel (:wheel :x 40 :y 230 :dy 3))
    (:size (:resize :width 300 :height 240) (:scale :scale 3/2))
    (:blur (:window-focus :focused nil)))
  "A name and events of the host.")

(deftest a-window-among-others-is-as-if-alone
  (dolist (history +histories+)
    (destructuring-bind (name &rest events) history
      (dolist (key '("one" "two"))
        (let* ((run (start-many))
               (alone (start-with (platform-host) (windows-program key)))
               (other (if (equal key "one") '("two") '("one")))
               (before (core:with-rendered-window (run other) (window-state run))))
          (dolist (event events)
            (let ((answer (core:with-rendered-window (run (list key))
                            (core:rendered-input run event)))
                  (expected (core:rendered-input alone event)))
              (ui:ui-run-step run)
              (ui:ui-run-step alone)
              (ok (equal answer expected) (format nil "~A ~A ~S" name key event))))
          (ok (null (different (core:with-rendered-window (run (list key)) (window-state run))
                               (window-state alone)))
              (format nil "~A: ~A is as if alone" name key))
          (ok (null (different (core:with-rendered-window (run other) (window-state run)) before))
              (format nil "~A: the other window does not change" name)))))))

(deftest a-tooltip-is-in-its-window
  (let ((run (start-many)))
    (core:with-rendered-window (run '("two"))
      (multiple-value-bind (x y) (centre run '("two" "o"))
        (input run :pointer-move :x x :y y)))
    (ok (eql (core:rendered-next-timer run) 1/2) "over all windows")
    (advance run 1/2)
    (ok (core:with-rendered-window (run '("two")) (shows-p run "tip two")))
    (ok (not (core:with-rendered-window (run '("one")) (shows-p run "tip"))))))

;;; ---- the active window ----

(deftest the-active-window
  (let ((run (start-many)))
    (flet ((focus (key focused)
             (core:with-rendered-window (run (list key))
               (input run :window-focus :focused focused))))
      (focus "one" nil)
      (ok (equal (core:rendered-window run) '("one")) "no other took it")
      (focus "two" t)
      (ok (equal (core:rendered-window run) '("two")))
      (ok (equal (press run "Tab" "Enter") '((( "two" "b") :click)))
          "an input with no window named is the active one's")
      (focus "two" nil)
      (ok (equal (core:rendered-window run) '("two")))
      (change run :set :gone "two")
      (ok (equal (core:rendered-window run) '("one"))))))

(deftest f6-asks-the-host
  (let* ((host (platform-host :windows)) (run (start-many host)))
    (flet ((asked () (remove :redraw (notes host) :key (lambda (note) (if (consp note) (first note) note)))))
      (press run "F6")
      (ok (equal (asked) '((:activate ("two")))))
      (ok (equal (core:rendered-window run) '("one")) "until the host says so")
      (core:with-rendered-window (run '("two")) (input run :window-focus :focused t))
      (press run "F6")
      (ok (equal (asked) '((:activate ("one")))) "round")
      (press run "Shift+F6")
      (ok (equal (asked) '((:activate ("one")))))
      (change run :set :gone "one")
      (asked)
      (press run "F6")
      (ok (null (asked)) "there is no other")))
  (let* ((host (platform-host)) (run (start-many host)))
    (press run "F6")
    (ok (equal (core:rendered-window run) '("two")) "one window at a time goes on as it was")
    (ok (null (remove :redraw (notes host) :key #'first)))))

(deftest a-focus-by-an-agent-raises-nothing
  (let* ((host (platform-host :windows))
         (run (start-on (make-backend :host host) (windows-program "one" "two")
                        :agent-access :act)))
    (ui:ui-act '("two" "b") :focus :run run)
    (ui:ui-run-step run)
    (ok (equal (core:with-rendered-window (run '("two")) (core:rendered-focus run)) '("two" "b")))
    (ok (equal (core:rendered-window run) '("one")))
    (ok (notany #'consp (notes host)) "the host is not asked for a window")))

;;; ---- what belongs to one window and what to all ----

(deftest a-change-touches-its-window
  (let* ((host (platform-host :windows)) (run (start-many host))
         (alone (start-with (platform-host) (windows-program "two"))))
    (flet ((damage (key) (core:with-rendered-window (run (list key)) (core:rendered-damage run)))
           (counts (run) (loop for (name value) on (core:rendered-counts run) by #'cddr
                               when (member name '(:pictures :layouts)) collect value)))
      (damage "one")
      (damage "two")
      (picture alone)
      (core:rendered-damage alone)
      (dolist (key '("one" "two")) (core:with-rendered-window (run (list key)) (picture run)))
      (notes host)
      (let ((before (counts run)) (before-alone (counts alone)))
        (change run :set :two "new")
        (change alone :set :two "new")
        (ok (equal (remove :redraw (notes host) :key #'first :test-not #'eq)
                   '((:redraw ("two"))))
            "in a call of the host RENDERED-WINDOW says which window it is about")
        (ok (null (damage "one")))
        (ok (equal (damage "two") (core:rendered-damage alone)))
        (core:with-rendered-window (run '("one")) (picture run))
        (core:with-rendered-window (run '("two")) (picture run))
        (picture alone)
        (ok (equal (mapcar #'- (counts run) before) (mapcar #'- (counts alone) before-alone))
            "no work for the other window")))))

(deftest a-dialog-is-over-its-window
  (let ((run (start-many)))
    (change run :set :dialog "one")
    (flet ((clicked (key)
             (core:with-rendered-window (run (list key)) (click run (list key "b")))))
      (ok (null (clicked "one")))
      (ok (equal (clicked "two") '((("two" "b") :click)))))
    (ok (equal (core:with-rendered-window (run '("one")) (core:rendered-focus run))
               '("one" "d" "yes")))
    (ok (equal (core:with-rendered-window (run '("two")) (core:rendered-surface run)) '("two")))))

(deftest a-close-is-one-window-s
  (let ((run (start-many)))
    (ok (equal (core:with-rendered-window (run '("two")) (input run :close)) '((("two") :close))))
    (ok (equal (program-log (ui:ui-run-program run)) '((:closed "two"))))
    (ok (ui:ui-run-live-p run))))

(deftest the-appearance-is-everybody-s
  (let ((run (start-many)))
    (flet ((ground (key)
             (first (core:with-rendered-window (run (list key)) (picture run)))))
      (let ((light (ground "two")))
        (ok (equal light (ground "one")))
        (core:with-rendered-window (run '("one")) (input run :appearance :appearance :dark))
        (ok (not (equal light (ground "two"))))
        (ok (equal (ground "one") (ground "two")))))))

(deftest a-window-that-comes-later
  (let ((run (start-many)))
    (change run :set :gone "two")
    (core:with-rendered-window (run '("one")) (input run :resize :width 300 :height 200))
    (change run :set :gone nil)
    (ok (equal (core:rendered-windows run) '(("one") ("two"))))
    (ok (equal (core:with-rendered-window (run '("two")) (core:rendered-rectangle run '("two")))
               '(0 0 400 300))
        "it starts with the size and scale the backend was made with")))

;;; ---- assistive clients ----

(deftest each-window-has-a-tree
  (let ((run (start-many)))
    (flet ((in (key function)
             (core:with-rendered-window (run (list key)) (funcall function))))
      (let ((one (in "one" (lambda () (make-client run))))
            (two (in "two" (lambda () (make-client run)))))
        (ok (null (in "one" (lambda () (tree-problems (client-tree one))))))
        (ok (equal (names-of (client-tree two) :button) '("press two" "other two")))
        (in "two" (lambda () (ask-for run :click (access-node (client-tree two) :button "press two"))))
        (ok (equal (program-log (ui:ui-run-program run)) '((:pressed "two"))))
        (in "one" (lambda () (follow one)))
        (in "two" (lambda () (follow two)))
        (change run :set :one "new")
        (ok (null (in "two" (lambda () (follow two)))) "nothing new in the other window")
        (ok (= 1 (length (in "one" (lambda () (follow one))))))))))

(deftest a-window-only-on-its-thread
  (let ((run (start-many)) (conditions '()))
    (threads:join-thread
     (threads:make-thread
      (lambda ()
        (dolist (function (list #'core:rendered-windows #'core:rendered-trays
                                (lambda (run)
                                  (core:with-rendered-window (run '("one")) t))))
          (handler-case (funcall function run)
            (ui:ui-wrong-thread () (push :refused conditions))
            (error () (push :other conditions)))))))
    (ok (equal conditions '(:refused :refused :refused)))))
