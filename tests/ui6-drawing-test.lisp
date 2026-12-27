(in-package #:ui-backend-rendered/tests)

;;; ui:drawing-view: a node whose draw list the program gives.

(defparameter +drawing+ '("main" "d"))

(defun start-sketch (props &rest handlers)
  "A window with a sketch at 20, 20 and a button below it."
  (start (program (lambda (model)
                    (ui:window (list (apply #'sketch "d" (append (getf model :props) props) handlers)
                                     (ui:button "B" :key "b" :on-click :b))
                               :key "main" :title "T"))
                  :update #'set-update)))

(defun drawn-inside (run)
  "The operations between the first save and the last restore of the picture."
  (let ((picture (picture run)))
    (subseq picture (or (position :save picture :key #'first) (length picture))
            (let ((end (position :restore picture :key #'first :from-end t)))
              (if end (1+ end) (length picture))))))

(deftest a-drawing-view-is-accepted
  (ok (ui:backend-supports-p (make-backend) 'ui:drawing-view))
  (let ((run (start (window-of (ui:drawing-view :key "d")))))
    (ok (equal (core:rendered-rectangle run +drawing+) '(20 20 360 0)) "as the protocol has it now")))

(deftest a-drawing-is-in-its-rectangle
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30))))
    (ok (equal (core:rendered-rectangle run +drawing+) '(20 20 40 30)))
    (ok (search (list (canvas:draw-save) (canvas:draw-clip-rect 20 20 40 30)
                      (canvas:draw-translate 20 20) (first (square)) (canvas:draw-restore))
                (drawn-inside run) :test #'equal)
        "clipped to its rectangle, from its corner")
    (ok (canvas:validate-draw-list (picture run)))))

(deftest the-size-of-a-drawing
  (flet ((size (&rest props)
           (cddr (core:rendered-rectangle (start-sketch props) +drawing+))))
    (ok (equal (size :draw-list (square)) '(360 15)) "to the lower end of what is drawn")
    (ok (equal (size :draw-list (square) :width 40) '(40 15)))
    (ok (equal (size :draw-list (square) :height 50) '(360 50)))
    (ok (equal (size :draw-list '() :width 40) '(40 0)))
    (ok (equal (size :draw-list (square 5 5 100) :width 40 :height 30) '(40 30)))))

(deftest a-new-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30))))
    (core:rendered-damage run)
    (let ((layouts (getf (core:rendered-counts run) :layouts)))
      (ui:ui-send (list :set :props (list :draw-list (square 6))) run)
      (ui:ui-run-step run)
      (ok (member (first (square 6)) (picture run) :test #'equal))
      (ok (equal (core:rendered-damage run) '((20 20 40 30))) "its rectangle and no more")
      (ok (= layouts (getf (core:rendered-counts run) :layouts)) "its size is given: no layout"))
    (core:rendered-damage run)
    (ui:ui-send (list :set :props (list :draw-list (square 6))) run)
    (ui:ui-run-step run)
    (ok (null (core:rendered-damage run)) "an equal list is no change")))

(deftest a-drawing-without-its-props
  ;; ui-protocol gives a prop only when it is not at its default
  (let ((run (start (program (lambda (model)
                               (ui:window (list (if (getf model :bare)
                                                    (ui:drawing-view :key "d")
                                                    (ui:drawing-view :key "d" :draw-list (square)
                                                                     :width 40 :height 30)))
                                          :key "main" :title "T"))
                             :update #'set-update))))
    (ok (member (first (square)) (picture run) :test #'equal))
    (ui:ui-send '(:set :bare t) run)
    (ui:ui-run-step run)
    (ok (equal (core:rendered-rectangle run +drawing+) '(20 20 360 0)))
    (ok (not (member (first (square)) (picture run) :test #'equal)) "nothing of it stays")))

(deftest a-drawing-that-is-none
  (dolist (list (list '((:nonsense)) (list (canvas:draw-save)) 3))
    (let ((condition (handler-case (progn (start-sketch (list :draw-list list :width 9 :height 9)) nil)
                       (ui:ui-backend-error (condition) condition))))
      (ok (typep (and condition (ui:ui-error-cause condition)) 'canvas:invalid-draw-list)
          (format nil "~S" list)))))

(deftest a-drawing-for-an-assistive-client
  (let ((run (start (window-of (ui:drawing-view :key "d" :a11y '(:label "A plan"))))))
    (ok (equal (names-of (tree run) :image) '("A plan")))
    (ok (null (tree-problems (tree run)))))
  (let ((run (start-sketch (list :draw-list (list (canvas:draw-text "inside" 1 9 (canvas:make-text-style))) :width 90 :height 30))))
    (ok (null (access-node (tree run) :label "inside")) "what is drawn is not read")))

(deftest the-pointer-on-a-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :pointer :p)))
    (ok (equal (input run :pointer-down :x 25 :y 31 :button :left :modifiers '(:shift))
               '((("main" "d") :pointer :down 5 11 :left (:shift)))))
    (ok (equal (input run :pointer-move :x 200 :y 200)
               '((("main" "d") :pointer :move 180 180 nil nil)))
        "it has the pointer until the button is up")
    (ok (equal (input run :pointer-up :x 200 :y 200 :button :left)
               '((("main" "d") :pointer :up 180 180 :left nil))))
    (ok (equal (program-log (ui:ui-run-program run))
               '((:p :down 5 11 :left (:shift)) (:p :move 180 180 nil nil)
                 (:p :up 180 180 :left nil))))
    (ok (equal (input run :pointer-down :x 25 :y 25 :button :right)
               '((("main" "d") :pointer :down 5 5 :right nil))))))

(deftest moves-are-held-to-the-rate
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30 :pointer-rate 10)
                           :pointer :p)))
    (flet ((new () (let ((log (program-log (ui:ui-run-program run)))) (first (last log)))))
      (ok (equal (input run :pointer-move :x 25 :y 25)
                 '((("main" "d") :pointer :move 5 5 nil nil)))
          "the first goes at once")
      (ok (null (input run :pointer-move :x 26 :y 25)))
      (ok (null (input run :pointer-move :x 27 :y 25)))
      (ok (eql (core:rendered-next-timer run) 1/10))
      (advance run 1/10)
      (ok (equal (new) '(:p :move 7 5 nil nil)) "the newest, and the one between is lost")
      (ok (= 2 (length (program-log (ui:ui-run-program run)))))
      (ok (null (input run :pointer-move :x 28 :y 25)))
      (ok (equal (input run :pointer-down :x 28 :y 25 :button :left)
                 '((("main" "d") :pointer :move 8 5 nil nil)
                   (("main" "d") :pointer :down 8 5 :left nil)))
          "no press overtakes a move"))))

(deftest the-pointer-leaves-a-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :pointer :p)))
    (input run :pointer-move :x 25 :y 25)
    (ok (equal (input run :pointer-move :x 200 :y 200)
               '((("main" "d") :pointer :leave 180 180 nil nil))))
    (ok (null (input run :pointer-move :x 201 :y 200)))
    (advance run 1)
    (input run :pointer-move :x 26 :y 25)
    (ok (equal (input run :pointer-leave) '((("main" "d") :pointer :leave 6 5 nil nil))))))

(deftest a-drawing-that-hears-nothing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30))))
    (ok (null (input run :pointer-down :x 25 :y 25 :button :left)))
    (ok (equal (core:rendered-focus-order run) '(("main" "b"))) "no key handler, no focus"))
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30 :enabled nil)
                           :pointer :p :key :k)))
    (ok (null (input run :pointer-down :x 25 :y 25 :button :left)))
    (ok (equal (core:rendered-focus-order run) '(("main" "b"))))))

(deftest the-keys-of-a-drawing
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30) :key :k)))
    (ok (equal (core:rendered-focus-order run) '(("main" "d") ("main" "b"))))
    (click run +drawing+)
    (ok (equal (core:rendered-focus run) +drawing+) "a press gives it the focus")
    (ok (equal (press run "a") '((("main" "d") :key :press "a"))))
    (ok (equal (input run :key :chord "ArrowLeft" :action :repeat)
               '((("main" "d") :key :repeat "ArrowLeft"))))
    (ok (equal (press run "Enter" "Space")
               '((("main" "d") :key :press "Enter") (("main" "d") :key :press "Space"))))
    (ok (null (press run "Tab")) "a person can always get out")
    (ok (equal (core:rendered-focus run) '("main" "b")))
    (ok (null (press run "Shift+Tab")))
    (ok (equal (core:rendered-focus run) +drawing+))))
