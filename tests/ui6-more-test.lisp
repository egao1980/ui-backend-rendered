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
      (ok (= (1+ said) (length (program-log (ui:ui-run-program run))))
          "the owed move is dropped and the leave arrives"))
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

;;; ---- several windows ----

(defclass window-host (platform-host) ()
  (:documentation "Notes (CALL WINDOW) for all that is about a window."))

(macrolet ((note (&rest calls)
             `(progn
                ,@(loop for (name function . lambda-list) in calls
                        collect `(defmethod ,function :after ((host window-host) ,@lambda-list)
                                   (when (host-run host)
                                     (push (list ,name (core:rendered-window (host-run host)))
                                           (newest-notes host))))))))
  (note (:cursor core:host-set-cursor shape)
        (:caret core:host-place-input-method x y width height)
        (:text-input core:host-set-text-input type &key &allow-other-keys)
        (:cancel core:host-cancel-composition)
        (:tree core:host-accessibility-changed)))

(defun window-host (&rest abilities)
  (make-instance 'window-host :scale 1 :appearance :light :theme canvas:*default-theme*
                              :abilities (list* :windows abilities)))

(deftest the-host-is-told-inside-the-window
  (let* ((host (window-host)) (run (start-many host)))
    (flet ((told-of (key function)
             (notes host)
             (core:with-rendered-window (run (list key)) (funcall function))
             (let ((notes (remove-if-not #'consp (notes host))))
               (ok (every (lambda (note) (equal (second note) (list key))) notes))
               (remove-duplicates (mapcar #'first notes)))))
      (ok (null (set-difference '(:cursor :caret :tree)
                                (told-of "two" (lambda ()
                                                 (tree run)
                                                 (click run '("two" "f")))))))
      (told-of "two" (lambda () (input run :composition :text "x" :start 1 :length 0)))
      (ok (null (core:rendered-composition run)) "nothing is composed in the active window")
      (told-of "one" (lambda () (press run "Tab")))
      (ok (core:with-rendered-window (run '("two")) (core:rendered-composition run)))
      (ok (member :cancel (told-of "two" (lambda () (input run :window-focus :focused nil))))))))

(deftest a-node-of-another-window-has-no-place
  (let ((run (start-many)))
    (ok (core:rendered-rectangle run '("one" "b")))
    (ok (null (core:rendered-rectangle run '("two" "b"))))
    (ok (null (core:rendered-visible-rectangle run '("two" "b"))))
    (ok (null (core:rendered-scroll run '("two" "l"))))
    (ok (null (core:rendered-draw-list run '("two"))))
    (core:with-rendered-window (run '("two"))
      (ok (core:rendered-rectangle run '("two" "b")))
      (ok (null (core:rendered-rectangle run '("one" "b")))))))

(deftest a-window-hidden-and-shown-again
  (let ((run (start-many)))
    (core:with-rendered-window (run '("two"))
      (input run :window-focus :focused t)
      (input run :resize :width 300 :height 280)
      (click run '("two" "f"))
      (input run :text :text "Z")
      (input run :pointer-move :x 20 :y 20))
    (let ((before (core:with-rendered-window (run '("two")) (window-state run))))
      (change run :set :hidden "two")
      (ok (equal (core:rendered-window run) '("one")) "the active one went")
      (ok (null (core:with-rendered-window (run '("two")) t)))
      (change run :set :hidden nil)
      (ok (equal (core:rendered-window run) '("one")) "until it gets the focus")
      (let ((after (core:with-rendered-window (run '("two")) (window-state run))))
        (ok (equal (different before after) '(:hover))
            "its focus, its text and its size are there; the pointer is not")))))

(deftest what-waits-goes-with-its-window
  (dolist (how '(:gone :hidden))
    (let ((run (start-many)))
      (core:with-rendered-window (run '("two"))
        (multiple-value-bind (x y) (centre run '("two" "o"))
          (input run :pointer-move :x x :y y)))
      (ok (core:rendered-next-timer run))
      (change run :set how "two")
      (ok (null (core:rendered-next-timer run))))))

(deftest a-close-that-the-program-follows-at-once
  ;; the window goes while its own event is handled
  (let* ((host (window-host))
         (run (start-with host (program (lambda (model)
                                          (loop for key in '("one" "two")
                                                unless (equal key (getf model :gone))
                                                  collect (ui:window (list (ui:text key :key "t"))
                                                                     :key key
                                                                     :on-close (list :set :gone key))))
                                        :update #'set-update))))
    (core:with-rendered-window (run '("one"))
      (input run :window-focus :focused t)
      (input run :close)
      (ok (null (core:rendered-window run)))
      (ok (null (picture run)))
      (ok (null (input run :key :chord "Tab"))))
    (ok (equal (core:rendered-windows run) '(("two"))))
    (ok (equal (core:rendered-window run) '("two")))))

(deftest a-drawing-in-another-window
  (let ((run (start-with (platform-host :windows)
                         (program (lambda (model)
                                    (declare (ignore model))
                                    (loop for key in '("one" "two")
                                          collect (ui:window
                                                   (list (sketch "s" (list :draw-list (square)
                                                                           :width 40 :height 30)
                                                                 :pointer key))
                                                   :key key)))))))
    (flet ((said () (length (program-log (ui:ui-run-program run)))))
      (core:with-rendered-window (run '("two"))
        (multiple-value-bind (x y) (centre run '("two" "s"))
          (dotimes (i 3) (input run :pointer-move :x (+ x i) :y y))))
      (let ((before (said)))
        (advance run 1/10)
        (ok (= (said) (1+ before)) "the move that was held back, in no window's name")))))

(deftest an-agent-writes-in-another-window
  (let ((run (start-on (make-backend :host (platform-host :windows))
                       (program (lambda (model)
                                  (loop for key in '(:one :two)
                                        collect (ui:window
                                                 (list (ui:text-input "f" :key "f"
                                                                          :value (getf model key "abc")
                                                                          :on-change (list :set key)))
                                                 :key (string-downcase key))))
                                :update #'set-update)
                       :agent-access :act)))
    (ui:ui-act '("two" "f") :change :value "pear" :run run)
    (ui:ui-run-step run)
    (ok (member "pear" (core:with-rendered-window (run '("two")) (texts (picture run)))
                :test #'equal))
    (ok (not (shows-p run "pear")))
    ;; a person's undo in that window takes it back
    (core:with-rendered-window (run '("two"))
      (press run "Ctrl+z")
      (ok (shows-p run "abc")))))

(deftest a-secret-in-another-window
  (flet ((fields (keys &rest options)
           (start-with (apply #'platform-host options)
                       (program (lambda (model)
                                  (declare (ignore model))
                                  (loop for key in keys
                                        collect (ui:window
                                                 (list (ui:text-input "f" :key "f" :value "pear"
                                                                          :a11y (when (equal key "two")
                                                                                  '(:secret t))))
                                                 :key key)))))))
    (let ((run (fields '("one" "two") :windows)))
      (dolist (key '("one" "two"))
        (ok (equal (core:with-rendered-window (run (list key))
                     (core:rendered-draw-list run nil t))
                   (core:rendered-draw-list (fields (list key)) nil t)))))))

(deftest a-tray-with-no-window
  (let ((run (start-with
              (platform-host :windows :tray)
              (program (lambda (model)
                         (list* (ui:tray :key "tray"
                                         :menu (ui:menu "M" (list (ui:menu-item "Quit" :key "q"
                                                                                       :shortcut "Ctrl+q"
                                                                                       :on-click :quit))
                                                        :key "m"))
                                (when (getf model :open)
                                  (list (ui:window (list (ui:text "t" :key "t")) :key "main")))))
                       :update #'set-update))))
    (flet ((heard ()
             (ok (equal (input run :tray :key-path '("tray" "m" "q"))
                        '((("tray" "m" "q") :click))))
             (ok (equal (press run "Ctrl+q") '((("tray" "m" "q") :click))))))
      (ok (null (core:rendered-window run)))
      (ok (null (core:rendered-windows run)))
      (heard)
      (change run :set :open t)
      (ok (equal (core:rendered-window run) '("main")))
      (heard)
      (change run :set :open nil)
      (heard))))

;;; ---- a merged name ----

;;; ---- the size of the only window ----

(deftest a-size-given-back-to-the-program
  (let* ((backend (make-backend))
         (run (start-on backend (program (lambda (model)
                                           (ui:window (list (ui:text "t" :key "t")) :key "main"
                                                                                    :width (getf model :width 500)))
                                         :update #'set-update))))
    (input run :resize :width 520 :height 310)
    (reinitialize-instance backend :width nil)
    (change run :set :width 480)
    (ok (equal (core:rendered-rectangle run '("main")) '(0 0 480 310)))
    (ok (null (core:rendered-backend-width backend)))))

(deftest a-merged-name-is-of-what-shows
  (let ((run (start (window-of (ui:stack (list (ui:text "Two") (ui:text "unseen" :visible nil)
                                               (ui:details "More" (list (ui:text "folded")))
                                               (ui:text "words"))
                                         :key "x" :a11y '(:merge t))))))
    (ok (equal (name-of (second (nodes-of (tree run)))) "Two More words"))))

;;; ---- a window that went ----

(deftest f6-in-a-window-that-went
  ;; three windows, so that there are two to go on to
  (dolist (how '(:gone :hidden))
    (let* ((host (platform-host :windows))
           (run (start-with
                 host
                 (program (lambda (model)
                            (loop for key in '("one" "two" "three")
                                  unless (equal key (getf model :gone))
                                    collect (ui:window (list (ui:button key :key "b"))
                                                       :key key
                                                       :visible (not (equal key (getf model :hidden)))
                                                       :on-close (list :set how key))))
                          :update #'set-update))))
      (flet ((asked () (remove :activate (notes host) :key #'first :test-not #'eq)))
        (core:with-rendered-window (run '("two"))
          (input run :close)
          (asked)
          (ok (null (input run :key :chord "F6")) (string how))
          (ok (null (input run :key :chord "Shift+F6")) (string how))
          (ok (null (asked)) "from nowhere there is no next one"))
        (input run :key :chord "F6")
        (ok (equal (asked) '((:activate ("three")))) "the others go on without it")))))

;;; ---- a press on a drawing that something ends ----

(defun start-pressed ()
  "A drawing that has the pointer since a press at 5, 5, and is owed the move to 7, 5."
  (let ((run (start (program (lambda (model)
                               (ui:window (unless (getf model :gone)
                                            (list* (apply #'sketch "d"
                                                          (append (getf model :props)
                                                                  (list :draw-list (square)
                                                                        :width 40 :height 30))
                                                          '(:pointer :p))
                                                   (when (getf model :dialog)
                                                     (list (ui:dialog (list (ui:text "d"))
                                                                      :key "x" :title "D")))))
                                          :key "main" :title "T"
                                          :visible (not (getf model :hidden))))
                             :update #'set-update))))
    (input run :pointer-down :x 25 :y 25 :button :left)
    (input run :pointer-move :x 26 :y 25)
    (input run :pointer-move :x 27 :y 25)
    run))

(defun heard-of-pointer (run)
  (remove :p (program-log (ui:ui-run-program run)) :key #'first :test-not #'eq))

(deftest-parametrize a-press-ends-with-a-leave
    ((how)
     ('(:focus))
     ('(:set :dialog t)))
  (let ((run (start-pressed)))
    (ok (= 2 (length (heard-of-pointer run))))
    (cond ((equal how '(:focus)) (input run :window-focus :focused nil))
          (t (change run :set (second how) (third how))
             (ui:ui-run-step run)))
    (ok (equal (nthcdr 2 (heard-of-pointer run)) '((:p :move 7 5 nil nil) (:p :leave 7 5 nil nil))))
    (ok (null (input run :pointer-up :x 27 :y 25 :button :left)))
    (advance run 1)
    (ok (= 4 (length (heard-of-pointer run))) "and that was all of it")))

;; The core sends the owed move and the leave here too: ui-protocol delivers the
;; press's leave to a disabled or hidden node, and keeps dropping the move.
(deftest-parametrize a-press-on-what-is-put-out-of-reach
    ((name off on)
     (:props '(:enabled nil) '())
     (:props '(:visible nil) '())
     (:hidden t nil))
  (let ((run (start-pressed)))
    (change run :set name off)
    (ui:ui-run-step run)
    (ok (null (input run :pointer-up :x 27 :y 25 :button :left)))
    (advance run 1)
    (ok (= 3 (length (heard-of-pointer run))) (string name))
    (change run :set name on)
    (input run :pointer-move :x 200 :y 200)
    (ok (notany (lambda (event) (equal (cddr event) '(180 180 nil nil))) (heard-of-pointer run))
        "the press is over: no move outside of it")))

(deftest a-drawing-that-has-gone-hears-nothing
  (let ((run (start-pressed)))
    (change run :set :gone t)
    (advance run 1)
    (input run :pointer-up :x 27 :y 25 :button :left)
    (ok (= 2 (length (heard-of-pointer run))))))

(deftest a-press-in-a-window-that-is-put-away
  (dolist (how '(:hidden :gone))
    (let ((run (start-with (platform-host :windows)
                           (program (lambda (model)
                                      (loop for key in '("one" "two")
                                            unless (equal key (getf model :gone))
                                              collect (ui:window
                                                       (list (sketch "s" (list :draw-list (square)
                                                                               :width 40 :height 30)
                                                                     :pointer :p))
                                                       :key key
                                                       :visible (not (equal key (getf model :hidden))))))
                                    :update #'set-update))))
      (core:with-rendered-window (run '("two"))
        (input run :pointer-down :x 25 :y 25 :button :left))
      (change run :set how "two")
      (ui:ui-run-step run)
      ;; of a hidden one see the case before
      (ok (equal (mapcar #'second (heard-of-pointer run))
                 (if (eq how :hidden) '(:down :leave) '(:down)))
          (string how))
      (ok (null (core:with-rendered-window (run '("two"))
                  (input run :pointer-up :x 25 :y 25 :button :left)))
          (string how)))))

(deftest the-rate-holds-in-and-out
  (let ((run (start-sketch (list :draw-list (square) :width 40 :height 30 :pointer-rate 10)
                           :pointer :p)))
    (input run :pointer-move :x 25 :y 25)
    (input run :pointer-move :x 200 :y 200)
    (ok (null (input run :pointer-move :x 26 :y 25)) "it had one just before it left")
    (advance run 1/10)
    (ok (equal (heard-of-pointer run)
               '((:p :move 5 5 nil nil) (:p :leave 180 180 nil nil) (:p :move 6 5 nil nil))))
    (input run :pointer-move :x 200 :y 200)
    (advance run 1/10)
    (ok (equal (input run :pointer-move :x 27 :y 25) '((("main" "d") :pointer :move 7 5 nil nil)))
        "after its time the first goes at once")))

;;; ---- what a capture has in place of a picture ----

(deftest-parametrize a-secret-picture-keeps-its-size
    ((make options)
     ('ui:drawing-view '())
     ('ui:drawing-view '(:width 40))
     ('ui:drawing-view '(:height 50))
     ('ui:drawing-view '(:width 40 :height 30))
     ('ui:chart '())
     ('ui:chart '(:width 120))
     ('ui:chart '(:width 120 :height 80)))
  (let ((run (start (window-of (apply (if (eq make 'ui:chart)
                                          (lambda (&rest options)
                                            (apply #'ui:chart :line :title "Money"
                                                   :series (list (canvas:make-series "s" '((1 . 2) (2 . 3))))
                                                   options))
                                          (lambda (&rest options)
                                            (apply #'ui:drawing-view :draw-list (square) options)))
                                      :key "p" :a11y '(:secret t) options)
                               (ui:button "B" :key "b")))))
    (dolist (key '("p" "b"))
      (ok (equal (core:rendered-visible-rectangle run (list "main" key) t)
                 (core:rendered-visible-rectangle run (list "main" key)))
          key))))

(deftest a-check-item-in-a-secret-tray
  (let ((run (start (program (lambda (model)
                               (list (ui:window '() :key "main")
                                     (ui:tray :key "tray"
                                              :a11y (when (getf model :secret) '(:secret t))
                                              :menu (ui:menu "M"
                                                             (list (ui:menu-item "On" :key "c" :kind :check
                                                                                      :checked t))
                                                             :key "m"))))
                             :update #'set-update))))
    (flet ((item () (first (getf (first (core:rendered-trays run)) :entries))))
      (ok (eq t (getf (item) :checked)))
      (change run :set :secret t)
      (ok (eq :checkbox (getf (item) :kind)))
      (ok (null (getf (item) :checked)) "what was chosen is as secret as its label"))))

;;; ---- the items of a tree in their groups ----

(defun items-of (tree)
  "(NAME LEVEL POSITION SIZE CHILD...) of the items of TREE, each below the one it is in."
  (labels ((item (node)
             (list* (name-of node) (said node :level) (said node :position-in-set)
                    (said node :size-of-set) (mapcar #'item (children-of tree node)))))
    (mapcar #'item (children-of tree (access-node tree :tree)))))

(deftest the-parents-of-what-shows
  (let* ((run (start (window-of
                      (ui:tree (list (ui:tree-item "first" '() :key "f")
                                     (ui:tree-item
                                      "outer"
                                      (list (ui:tree-item
                                             "inner"
                                             (loop for i below 60
                                                   collect (ui:tree-item (format nil "leaf ~D" i) '()
                                                                         :key (format nil "~D" i)))
                                             :key "i" :expanded t))
                                      :key "o" :expanded t))
                               :key "l"))))
         (before (tree run)))
    (press run "End")
    (let* ((tree (tree run)) (items (items-of tree)))
      (ok (null (tree-problems tree)))
      (ok (= 1 (length items)) "the first item is out of view and has nothing in it")
      (ok (equal (subseq (first items) 0 4) '("outer" 0 1 1)))
      (let ((inner (fifth (first items))))
        (ok (equal (subseq inner 0 4) '("inner" 1 0 60)))
        (ok (equal (first (last inner)) '("leaf 59" 2 59 nil)))
        (ok (< (length inner) 40) "but not all that is in it"))
      (ok (minusp (second (said (access-node tree :tree-item "outer") :bounds))) "it is above the window")
      (ok (equal (first (access-node tree :tree-item "outer"))
                 (first (access-node before :tree-item "outer"))))
      (ok (equal (name-of (focused-node tree)) "leaf 59")))))

(deftest an-item-that-is-hidden-from-clients
  (let ((run (start (window-of (ui:tree (list (ui:tree-item "a" (list (ui:tree-item "b" '() :key "b"))
                                                            :key "a" :expanded t :a11y '(:hidden t))
                                              (ui:tree-item "c" '() :key "c"))
                                        :key "l")))))
    (ok (equal (items-of (tree run)) '(("c" 0 1 nil))) "with what is in it, as of every node")))

;;; ---- rows with keys ----

(deftest a-table-that-gets-its-keys-later
  (let ((run (start (program (lambda (model)
                               (ui:window (list (ui:table '(("Ada" 1) ("Bob" 0))
                                                          (list (canvas:column "Name" #'first :name "n"))
                                                          :key "t" :selection-mode :single
                                                          :row-key (and (getf model :keys) #'second)))
                                          :key "main"))
                             :update #'set-update))))
    (press run "ArrowDown")
    (change run :set :keys t)
    (ok (equal (name-of (focused-node (tree run))) "Bob") "the number of a row is no key")))

(deftest a-current-row-that-goes
  (let ((run (start-people :row-key #'first :selection-mode :multiple)))
    (press run "ArrowDown")
    (give-rows run '("Ada" 36) '("Cid" 41))
    (ok (equal (name-of (focused-node (tree run))) "Cid, 41") "the nearest number")
    (give-rows run '("Cid" 41) '("Ada" 36))
    (ok (equal (name-of (focused-node (tree run))) "Cid, 41") "and that is the record from then on")))

(deftest records-that-come-and-go
  ;; the ids of those that went are let go of in time; those that stay keep theirs
  (let* ((run (start-people :row-key #'first)) (client (make-client run))
         (ada (ids-of-row (row-ids (client-tree client)) "Ada, 36")))
    (loop for i below 100
          do (give-rows run (list (format nil "n~D" i) i) '("Ada" 36))
             (follow client))
    (ok (equal (ids-of-row (row-ids (client-tree client)) "Ada, 36") ada))
    (ok (same-as-asked-p client))
    (ok (null (tree-problems (tree run))))))

;;; ---- a text for the window ----

(deftest a-window-that-takes-files-only
  (let ((run (start (drop-program))))
    (multiple-value-bind (x y) (centre run '("main" "b"))
      (ok (null (getf (core:rendered-explain run (list :drop-text :x x :y y :text "xy")) :intent))))))
