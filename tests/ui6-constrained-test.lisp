(in-package #:ui-backend-rendered/tests)

;;; ui-layout:constrained: a stack whose children stand where its constraints put them.

(defun constrained-program (constraints)
  "A window of a container \"c\" with the buttons \"a\" and \"b\"."
  (program (lambda (model)
             (ui:window (list (ui-layout:constrained
                               (list (ui:button "A" :key "a" :on-click :a)
                                     (ui:button "B" :key "b" :on-click :b))
                               :key "c" :constraints (getf model :constraints constraints)))
                        :key "main" :title "T"))
           :update #'set-update))

(defun places-of (run)
  "The rectangles of the container and its two buttons."
  (loop for path in '(("main" "c") ("main" "c" "a") ("main" "c" "b"))
        collect (core:rendered-rectangle run path)))

(defparameter +row-of-two+
  '((= (left "a") 30) (= (top "a") 10) (= (left "b") (+ (right "a") 8)) (= (top "b") (top "a"))
    (= (right "b") (- (width :self) 12))))

(defparameter +hundred-high+
  '((= (left "a") 30) (= (top "a") 0) (= (height :self) 100) (= (bottom "b") (height :self))
    (= (width "b") (/ (width :self) 2)) (= (left "b") 0)))

(deftest constrained-is-accepted
  (ok (ui:backend-supports-p (make-backend) 'ui-layout:constrained))
  (ok (eq :stack (core:widget-kind 'ui-layout:constrained)))
  (ok (null (core:widget-kind 'standard-object))))

(deftest constraints-place-the-children
  (ok (equal (places-of (start (constrained-program +row-of-two+)))
             '((20 20 360 260) (50 30 277 28) (335 30 33 28)))
      "alone in the window it fills it")
  (ok (equal (places-of (start (constrained-program +hundred-high+)))
             '((20 20 360 100) (50 20 33 28) (20 92 180 28)))
      "unless it has a height of its own"))

(deftest no-constraints-are-a-stack
  (ok (equal (places-of (start (constrained-program '())))
             '((20 20 360 68) (20 20 33 28) (20 60 33 28)))))

(deftest a-container-holds-its-children
  ;; in a stack nothing says how high it is
  (let ((run (start (window-of
                     (ui:stack (list (ui-layout:constrained
                                      (list (ui:button "A" :key "a") (ui:button "B" :key "b"))
                                      :key "c" :constraints '((= (left "a") 30)
                                                              (= (top "b") (+ (bottom "a") 4))))
                                     (ui:text "after" :key "after"))
                               :key "s")))))
    (ok (equal (core:rendered-rectangle run '("main" "s" "c")) '(20 20 360 60)))
    (ok (equal (core:rendered-rectangle run '("main" "s" "c" "b")) '(20 52 33 28)))
    (ok (equal (subseq (core:rendered-rectangle run '("main" "s" "after")) 0 2) '(20 92)))))

(deftest constraints-follow-the-window-and-the-program
  (let ((run (start (constrained-program +hundred-high+))))
    (input run :resize :width 300 :height 300)
    (ok (equal (places-of run) '((20 20 260 100) (50 20 33 28) (20 92 130 28))))
    (ui:ui-send (list :set :constraints +row-of-two+) run)
    (ui:ui-run-step run)
    (ok (equal (places-of run) '((20 20 260 260) (50 30 177 28) (235 30 33 28))))))

(deftest constraints-with-no-solution
  (let* ((run (start (constrained-program +hundred-high+))) (before (places-of run)))
    (ok (null (core:rendered-layout-report run)))
    (ui:ui-send '(:set :constraints ((= (width "a") 100) (= (width "a") 200))) run)
    (ui:ui-run-step run)
    (ok (equal (places-of run) before) "the places it had")
    (ok (typep (core:rendered-layout-report run) 'ui-layout:layout-report))
    (ui:ui-send (list :set :constraints +row-of-two+) run)
    (ui:ui-run-step run)
    (ok (null (core:rendered-layout-report run)))
    (ok (equal (second (places-of run)) '(50 30 277 28)))))

(deftest a-constrained-child-is-used-as-any
  (let ((run (start (constrained-program +row-of-two+))))
    (ok (equal (core:rendered-focus-order run) '(("main" "c" "a") ("main" "c" "b"))))
    (ok (equal (click run '("main" "c" "b")) '((("main" "c" "b") :click))))
    (ok (equal (names-of (tree run) :button) '("A" "B")))
    (ok (null (tree-problems (tree run))))))

(deftest the-gallery-of-ui-layout
  ;; its own programs: two panes of fixed width beside one that takes the rest
  (let ((run (start (ui-layout/gallery:layout-gallery-program :workbench)
                    :width 1000 :height 600)))
    (ok (null (core:rendered-layout-report run)))
    (ok (equal (loop for name in '("nav" "editor" "side")
                     collect (core:rendered-rectangle run (list "main" "work" name)))
               '((20 68 240 512) (268 68 464 512) (740 68 240 512)))))
  (let ((run (start (ui-layout/gallery:layout-gallery-program :dialog))))
    (ok (null (core:rendered-layout-report run)))
    (ok (canvas:validate-draw-list (picture run)))))
