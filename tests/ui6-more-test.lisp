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

;;; ---- drawings ----

(defun give (run &rest props)
  "The program gives PROPS to the sketch of START-SKETCH."
  (ui:ui-send (list :set :props props) run)
  (ui:ui-run-step run))

(deftest how-high-a-drawing-is
  (flet ((height (&rest draw-list)
           (fourth (core:rendered-rectangle (start-sketch (list :draw-list draw-list :width 40))
                                            +drawing+)))
         (box (x y width height)
           (canvas:draw-rect x y width height (canvas:make-draw-color 0 0 0))))
    (ok (= 30 (height (canvas:draw-translate 3 20) (box 0 0 5 10))))
    (ok (= 40 (height (canvas:draw-scale 1 2) (box 0 10 5 10))))
    (ok (= 25 (height (canvas:draw-rotate 90) (box 5 0 20 10))) "a quarter turn is exact")
    (ok (= 12 (height (canvas:draw-transform 1 0 0 1 0 2) (box 0 0 5 10))))
    (ok (= 10 (height (canvas:draw-save) (canvas:draw-translate 0 90) (canvas:draw-restore)
                      (box 0 0 5 10)))
        "a transform ends with its restore")
    (ok (= 8 (height (canvas:draw-clip-rect 0 0 40 8) (box 0 0 5 100)))
        "what is clipped away does not count")
    (ok (= 0 (height (box 0 -30 5 10))) "never less than none")))

(deftest a-drawing-goes-while-it-has-the-pointer
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :pointer :p)))
    (input run :pointer-down :x 25 :y 25 :button :left)
    (input run :pointer-move :x 30 :y 25)
    (input run :pointer-move :x 31 :y 25)
    (give run :enabled nil)
    (let ((said (length (program-log (ui:ui-run-program run)))))
      (advance run 1)
      (ok (null (input run :pointer-up :x 31 :y 25 :button :left)))
      (ok (null (input run :pointer-move :x 32 :y 25)))
      (ok (= said (length (program-log (ui:ui-run-program run)))) "no move is owed any more"))
    (ok (equal (input run :pointer-down :x 40 :y 60 :button :left) '()))
    (ok (equal (click run '("main" "b")) '((("main" "b") :click))) "the pointer is free")))

(deftest two-buttons-on-a-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :pointer :p)))
    (input run :pointer-down :x 25 :y 25 :button :left)
    (ok (equal (input run :pointer-down :x 25 :y 25 :button :middle)
               '((("main" "d") :pointer :down 5 5 :middle nil))))
    (ok (equal (input run :pointer-up :x 25 :y 25 :button :left)
               '((("main" "d") :pointer :up 5 5 :left nil))))
    (ok (equal (input run :pointer-move :x 200 :y 200)
               '((("main" "d") :pointer :move 180 180 nil nil)))
        "until the last is up")
    (input run :pointer-up :x 200 :y 200 :button :middle)
    (ok (equal (input run :pointer-move :x 201 :y 200)
               '((("main" "d") :pointer :leave 181 180 nil nil))))))

(deftest the-ways-out-of-a-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :key :k :pointer :p)))
    (click run +drawing+)
    (ok (null (press run "F6" "Shift+F6")))
    (ok (equal (press run "Escape" "F10")
               '((("main" "d") :key :press "Escape") (("main" "d") :key :press "F10"))))
    (input run :pointer-down :x 25 :y 25 :button :left)
    (press run "Escape")
    (ok (equal (input run :pointer-up :x 26 :y 25 :button :left)
               '((("main" "d") :pointer :up 6 5 :left nil)))
        "Escape takes no pointer from it")))

(deftest a-secret-drawing
  (let* ((list (square 5))
         (run (start-sketch (list :draw-list list :width 40 :height 30 :a11y '(:secret t)))))
    (ok (member (first list) (picture run) :test #'equal))
    (let ((told (core:rendered-draw-list run nil t)))
      (ok (canvas:validate-draw-list told))
      (ok (null (member (first list) told :test #'equal)) "a capture does not have it"))))

;;; ---- trays ----

(defun tray-in (container &rest options)
  "A run whose tray with one item stands in what CONTAINER makes of it."
  (start (program (lambda (model)
                    (declare (ignore model))
                    (funcall container
                             (apply #'ui:tray
                                    :key "tray"
                                    :menu (ui:menu "M" (list (ui:menu-item "Quit" :key "q"
                                                                                  :shortcut "Ctrl+q"
                                                                                  :on-click :quit))
                                                   :key "m")
                                    options))))))

(deftest a-tray-that-is-secret
  (let* ((run (tray-in #'list :tooltip "Balance 7" :a11y '(:secret t)))
         (tray (first (core:rendered-trays run))) (marks "••••••••"))
    (ok (equal (getf tray :tooltip) marks))
    (ok (equal (getf (first (getf tray :entries)) :label) marks))
    (ok (equal (input run :tray :key-path '("tray" "m" "q")) '((("tray" "m" "q") :click))))))

(deftest a-shortcut-in-a-tray
  (flet ((beside (tray) (list (ui:window (list (ui:text "t")) :key "main") tray)))
    (ok (equal (press (tray-in #'beside) "Ctrl+q") '((("tray" "m" "q") :click))))
    (ok (null (press (tray-in #'beside :enabled nil) "Ctrl+q")))
    (ok (equal (getf (core:rendered-explain (tray-in #'beside)
                                            '(:tray :key-path ("tray" "m" "q")))
                     :intent)
               '(20 :click ("tray" "m" "q"))))))

;;; ---- drops ----

(deftest a-text-dropped-in-another-field
  (let* ((run (start (program (lambda (model)
                                (declare (ignore model))
                                (ui:window (list (ui:text-input "a" :key "a" :value "one")
                                                 (ui:textarea "b" :key "b" :value "two"))
                                           :key "main" :title "T")))))
         (field '("main" "b")))
    (press run "Ctrl+a")
    (drop-text run field (format nil "x~%y"))
    (ok (equal (core:rendered-focus run) field))
    (ok (equal (core:rendered-text-selection run '("main" "a")) '(0 . 3)) "the other keeps its own")
    (ok (equal (first (core:rendered-undo-counts run field)) 1))
    (input run :text :text "z")
    (ok (equal (core:rendered-undo-counts run field) '(2 . 0)) "what is typed next is another edit")
    (ok (null (input run :pointer-move :x 1 :y 1)) "no button is down")))

(deftest what-a-drop-would-do
  (let ((run (start (drop-program))))
    (ok (equal (getf (core:rendered-explain run '(:drop-files :x 1 :y 1 :paths ("a"))) :intent)
               '(20 :drop-files ("main"))))
    (multiple-value-bind (x y) (centre run '("main" "f"))
      (ok (equal (getf (core:rendered-explain run (list :drop-text :x x :y y :text "a")) :intent)
                 '(20 :drop-text ("main" "f")))))
    (ok (null (program-log (ui:ui-run-program run))))))

;;; ---- a Mac's keys ----

(deftest a-program-s-chords-on-a-mac
  (flet ((on (shortcut &rest chords)
           (let ((run (start-on
                       (make-backend :host (make-instance 'mac-host
                                                          :scale 1 :appearance :light :abilities '()
                                                          :theme canvas:*default-theme*))
                       (window-of (ui:menu-bar
                                   (list (ui:menu "M" (list (ui:menu-item "I" :key "i" :on-click :i
                                                                              :shortcut shortcut))
                                                  :key "m"))
                                   :key "bar")))))
             (mapcar #'second (apply #'press run chords)))))
    (ok (equal (on "Mod+c" "Meta+c") '(:click)))
    (ok (equal (on "Ctrl+c" "Ctrl+c") '(:click)))
    (ok (null (on "Ctrl+c" "Meta+c")) "Command is not Ctrl for the program")
    (ok (null (on "Mod+c" "Ctrl+c")))))
