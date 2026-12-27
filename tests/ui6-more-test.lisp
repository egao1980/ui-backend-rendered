(in-package #:ui-backend-rendered/tests)

;;; What slice UI6 added and no sealed case holds.

;;; ---- constrained ----

(defclass plain-group (ui-layout:constrained) ())

(deftest a-class-of-its-own
  (ok (eq :stack (core:widget-kind 'plain-group)) "what its nearest known superclass is")
  (ok (ui:backend-supports-p (make-backend) 'plain-group))
  (ok (null (core:widget-kind 'ui:ui-node)) "above every class with a row there is none")
  (ok (null (core:widget-kind 'no-class-at-all))))

(defun constrained-in (container constraints &rest options)
  "A run with a constrained \"c\" of two buttons as the only child CONTAINER takes."
  (apply #'start
         (window-of (funcall container
                             (ui-layout:constrained
                              (list (ui:button "A" :key "a") (ui:button "B" :key "b"))
                              :key "c" :constraints constraints)))
         options))

(deftest a-constrained-container-in-a-pane
  (let ((run (constrained-in (lambda (child) (ui:scroll (list child) :key "s"))
                             '((= (bottom "b") (height :self))))))
    (ok (equal (core:rendered-rectangle run '("main" "s" "c")) '(20 20 360 260))
        "as high as the pane")
    (ok (equal (core:rendered-rectangle run '("main" "s" "c" "b")) '(20 252 33 28)))
    (input run :resize :width 400 :height 200)
    (ok (equal (core:rendered-rectangle run '("main" "s" "c")) '(20 20 360 160)))
    (input run :resize :width 400 :height 400)
    (ok (equal (core:rendered-rectangle run '("main" "s" "c")) '(20 20 360 360))))
  (let ((run (constrained-in (lambda (child)
                               (ui:split (list child (ui:text "x" :key "t")) :key "s"))
                             '((= (bottom "b") (height :self))))))
    (destructuring-bind (x y width height) (core:rendered-rectangle run '("main" "s" "c"))
      (declare (ignore x y width))
      (ok (> height 200) "and as high as a pane of a split"))))

(deftest a-constraint-may-name-what-does-not-show
  (let ((run (start (program (lambda (model)
                               (ui:window
                                (list (ui-layout:constrained
                                       (list (ui:button "A" :key "a" :visible (not (getf model :off)))
                                             (ui:button "B" :key "b"))
                                       :key "c"
                                       :constraints '((= (left "a") 0)
                                                      (= (left "b") (+ (right "a") 8)))))
                                :key "main" :title "T"))
                             :update #'set-update))))
    (ok (equal (first (core:rendered-rectangle run '("main" "c" "b"))) 61))
    (ui:ui-send '(:set :off t) run)
    (ui:ui-run-step run)
    (ok (null (core:rendered-layout-report run)))
    (ok (equal (first (core:rendered-rectangle run '("main" "c" "b"))) 28))))
