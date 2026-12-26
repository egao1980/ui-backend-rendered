(in-package #:ui-backend-rendered/tests)

;;; Defects a review found, each as the case that showed it.

(defun pick-table (&rest options)
  "A program: a table of three rows whose selection the model holds under :SEL."
  (lambda (model)
    (apply #'people :key "x" :selection-mode :multiple :on-select '(:set :sel)
           (append options (list :selected (getf model :sel))))))

(defun start-model (node init &rest options)
  "A run of one window with the node NODE makes of the model, a plist."
  (apply #'start (program (lambda (model) (ui:window (list (funcall node model))
                                                     :key "main" :title "T"))
                          :init init :update #'set-update)
         options))

;;; ---- the selection of a table ----

(deftest a-table-shows-what-a-click-selects
  (let ((run (start-model (pick-table) '()))
        (reference (start-model (pick-table) '(:sel (0)))))
    (dolist (each (list run reference))
      (click each (of '("x")) :part :row :index 1))
    (ok (equal (picture run) (picture reference)) "with no :SELECTED before")
    (ok (equal (press run "ArrowDown" "Space") '((("main" "x") :select (1 2)))))))

(deftest a-table-keeps-a-selection-of-its-own
  (flet ((table (&rest options)
           (start (window-of (apply #'people :key "x" :selection-mode :multiple
                                    :on-select :s options)))))
    (let ((run (table :initial-selected '(1))))
      (ok (equal (picture run) (picture (table :selected '(1)))) ":INITIAL-SELECTED shows")
      (focus run (of '("x")))
      (ok (equal (press run "Space") '((("main" "x") :select (0 1)))))
      (ok (equal (press run "ArrowDown" "Space") '((("main" "x") :select (0))))))))

;;; ---- lists and menus longer than the window ----

(defun wheel (run key-path part dy)
  "Turn the wheel by DY over the middle of PART."
  (multiple-value-bind (x y) (centre run key-path part)
    (input run :wheel :x x :y y :dy dy)))

(defun inside-window-p (rectangle &optional (width 400) (height 300))
  (destructuring-bind (x y wide high) rectangle
    (and (<= 0 x) (<= 0 y) (<= (+ x wide) width) (<= (+ y high) height)
         (plusp wide) (plusp high))))

(defun many-options (count)
  (loop for i below count collect (cons (format nil "k~D" i) (format nil "Option ~D" i))))

(defun many-rows (count)
  (loop for (key . label) in (many-options count) collect (ui:option label :key key)))

(deftest-parametrize a-long-option-list-scrolls
    ((title make)
     ("select" (lambda () (ui:select-input "s" (many-options 60) :initial-value "k50"
                                                                 :on-change :c :key "x")))
     ("combobox" (lambda () (ui:combobox "s" (many-rows 60) :initial-value "k50"
                                                            :on-change :c :key "x"))))
  (testing title
    (let ((run (start (window-of (funcall make)))) (path (of '("x"))))
      (flet ((at (part &optional index) (core:rendered-rectangle run path part index)))
        (click run path :part :arrow)
        (ok (inside-window-p (at :list)))
        (ok (and (at :option 50) (inside-window-p (at :option 50))) "the current option shows")
        (ok (null (at :option 0)))
        (ok (at :scroll-thumb) "a scroll bar")
        (loop repeat 9 do (press run "ArrowDown"))
        (ok (inside-window-p (at :option 59)) "the keys keep the cursor in view")
        (wheel run path :list -10000)
        (ok (inside-window-p (at :option 0)) "the wheel")
        (ok (equal (click run path :part :option :index 2) '((("main" "x") :change "k2"))))))))

(deftest a-list-opens-where-there-is-more-room
  (flet ((list-at (filler)
           (let ((run (start (window-of (ui:stack (loop repeat filler collect (ui:text "line")))
                                        (ui:select-input "s" (many-options 60) :key "x")))))
             (click run (of '("x")) :part :arrow)
             (values (core:rendered-rectangle run (of '("x")) :list)
                     (core:rendered-rectangle run (of '("x")) :control)))))
    (multiple-value-bind (list control) (list-at 1)
      (ok (inside-window-p list))
      (ok (= (second list) (+ (second control) (fourth control))) "below"))
    (multiple-value-bind (list control) (list-at 6)
      (ok (inside-window-p list))
      (ok (= (+ (second list) (fourth list)) (second control)) "above"))))

(defun long-menu ()
  (window-of (ui:menu-bar (list (ui:menu "Go" (loop for i below 30
                                                    collect (ui:menu-item (format nil "Item ~D" i)
                                                                          :on-click (list :item i)
                                                                          :key i))
                                         :key "go"))
                          :key "bar")
             (ui:text "page")))

(deftest a-long-menu-scrolls
  (let ((run (start (long-menu))))
    (flet ((item (i) (core:rendered-rectangle run (list "main" "bar" "go" i))))
      (press run "F10")
      (ok (inside-window-p (core:rendered-rectangle run (of '("bar" "go")) :list)))
      (ok (loop for i below 30 always (= (fourth (item i)) (fourth (item 0))))
          "every item keeps its height")
      (press run "ArrowUp")
      (ok (inside-window-p (item 29)) "the focused item is in view")
      (ok (shows-p run "Item 29"))
      (ok (not (shows-p run "Item 0")))
      (wheel run (of '("bar" "go")) :list -10000)
      (ok (inside-window-p (item 0)) "the wheel")
      (ok (core:rendered-rectangle run (of '("bar" "go")) :scroll-thumb) "a scroll bar"))))

;;; ---- work for each event, not for each row ----

(defclass counting-measurer (canvas:fixed-measurer)
  ((count :initform 0 :accessor measured))
  (:default-initargs :advance 1/2 :line-height 3/2 :ascent 1))

(defmethod canvas:layout-text :before ((measurer counting-measurer) string style width)
  (declare (ignore string style))
  (when (and width (<= width 0)) (error "Asked for a text ~A wide." width))
  (incf (measured measurer)))

(defun many-lines (count)
  (format nil "~{line ~D~^~%~}" (loop for i below count collect i)))

(defun people-table (count)
  (ui:table (loop for i below count collect (list (format nil "Name ~D" i) i))
            (list (canvas:column "Name" #'first :name "name")
                  (canvas:column "Age" #'second :name "age"))
            :selection-mode :single :on-select :s :key "x"))

(deftest-parametrize an-event-measures-what-shows ((title node)
   ("table" (people-table 3000))
   ("list" (ui:listbox (loop for i below 3000
                             collect (ui:option (format nil "Option ~D" i) :key i))
                       :on-select :s :key "x"))
   ("code" (ui:code-block (many-lines 3000) :key "x"))
   ("text area" (ui:textarea "T" :initial-value (many-lines 3000) :key "x")))
  (testing title
    (let* ((measurer (make-instance 'counting-measurer))
           (run (start (window-of node) :measurer measurer)))
      (flet ((count-of (&rest event)
               (setf (measured measurer) 0)
               (apply #'input run event)
               (picture run)
               (measured measurer)))
        (press run "Tab")
        (testing "the pointer moves"
          (count-of :pointer-move :x 60 :y 100)
          (ok (< (count-of :pointer-move :x 60 :y 130) 400)))
        (testing "the wheel turns"
          (ok (< (count-of :wheel :x 60 :y 100 :dy 40) 400)))
        (testing "a key is pressed"
          (ok (< (count-of :key :chord "ArrowDown") 400)))))))
