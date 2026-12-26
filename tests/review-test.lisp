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

;;; ---- no room ----

(defun set-model (run key value)
  (ui:ui-send (list :set key value) run)
  (ui:ui-run-step run))

(deftest a-field-without-room-is-drawn-as-nothing
  (let ((run (start (window-of (ui:textarea "t" :initial-value "hello there" :key "t"))
                    :width 55 :height 200 :measurer (make-instance 'counting-measurer))))
    (ok (canvas:validate-draw-list (picture run)))
    (press run "Tab" "ArrowRight" "ArrowDown")
    (input run :pointer-move :x 30 :y 30)
    (input run :resize :width 300 :height 200)
    (ok (shows-p run "hello there")))
  (loop for (kind . props) in '((:textarea :value "a b") (:text :text "a b") (:alert :message "a b")
                                (:text-input :value "a") (:code-block :text "a b")
                                (:select-input :options ("a") :value "a"))
        do (ok (listp (canvas:validate-draw-list
                       (draw kind props '(:caret 1) '(0 0 3 200)
                             :measurer (make-instance 'counting-measurer))))
               (princ-to-string kind))))

(deftest a-child-without-width-is-reported
  (let* ((names '("Cancel" "Apply" "Save" "Save as"))
         (run (start (window-of (ui:stack (loop for name in names
                                                collect (ui:button name :key name))
                                          :direction :horizontal :key "row"))
                     :width 200)))
    (ok (equal (core:rendered-layout-report run)
               '(:no-width (("main" "row" "Save") ("main" "row" "Save as")))))
    (input run :resize :width 600 :height 300)
    (ok (null (core:rendered-layout-report run)))))

;;; ---- read-only, disabled, secret ----

(deftest-parametrize a-read-only-field-does-not-change
    ((title chord part index make)
     ("select-input" "ArrowDown" nil nil
      (lambda (&rest more) (apply #'ui:select-input "f" '("a" "b") :value "a" more)))
     ("checkbox" "Space" :box nil
      (lambda (&rest more) (apply #'ui:checkbox "f" :label "L" more)))
     ("radio-group" "ArrowDown" :option 1
      (lambda (&rest more) (apply #'ui:radio-group "f" '("a" "b") :value "a" more)))
     ("slider" "ArrowRight" :control nil
      (lambda (&rest more) (apply #'ui:slider "f" :value 1 :min 0 :max 9 more)))
     ("number-input" "ArrowUp" :up nil
      (lambda (&rest more) (apply #'ui:number-input "f" :value 1 more)))
     ("date-input" "ArrowUp" :up nil
      (lambda (&rest more) (apply #'ui:date-input "f" :value "2026-01-01" more))))
  (testing title
    (flet ((run-of (read-only)
             (start (window-of (funcall make :read-only read-only :on-change :c :key "f")))))
      (let ((run (run-of nil)))
        (press run "Tab")
        (ok (press run chord) "it changes when it is not read-only"))
      (let ((run (run-of t)))
        (press run "Tab")
        (ok (equal (core:rendered-focus run) (of '("f"))) "it takes the focus")
        (ok (null (press run chord)))
        (ok (assoc :read-only
                   (getf (core:rendered-explain run (list :key :chord chord)) :blocked)))
        (when part (ok (null (click run (of '("f")) :part part :index index))))))))

(deftest an-open-list-that-becomes-read-only
  (let* ((run (start-model (lambda (m)
                             (ui:select-input "f" '("a" "b") :value "a" :on-change :c :key "f"
                                                             :read-only (getf m :read-only)))
                           '(:read-only nil)))
         (path (of '("f"))))
    (click run path :part :arrow)
    (ok (core:rendered-rectangle run path :option 1))
    (set-model run :read-only t)
    (ok (null (core:rendered-rectangle run path :option 1)))
    (ok (null (press run "Tab" "ArrowDown" "Enter")))))

(deftest-parametrize a-disabled-row-is-not-taken
    ((title node keys)
     ("listbox" (ui:listbox (list (ui:option "A" :key "a" :enabled nil) (ui:option "B" :key "b")
                                  (ui:option "C" :key "c"))
                            :selection-mode :multiple :on-select :s :on-activate :go :key "x")
      '("b" "c"))
     ("tree" (ui:tree (list (ui:tree-item "A" '() :key "a" :enabled nil)
                            (ui:tree-item "B" '() :key "b") (ui:tree-item "C" '() :key "c"))
                      :selection-mode :multiple :on-select :s :on-activate :go :key "x")
      '(("b") ("c"))))
  (testing title
    (let ((run (start (window-of node))) (path (of '("x"))))
      (ok (null (click run path :part :row :index 0)))
      (press run "Home")
      (ok (null (press run "Space" "Enter")))
      (ok (assoc :row-off (getf (core:rendered-explain run '(:key :chord "Space")) :blocked)))
      (ok (equal (press run "Ctrl+a") `((,path :select ,keys))))
      (ok (equal (click run path :part :row :index 1) `((,path :select ,(list (first keys)))))))))

(deftest-parametrize a-disabled-item-does-not-turn
    ((expanded) (nil) (t))
  (let* ((run (start (window-of (ui:tree (list (ui:tree-item "A" (list (ui:tree-item "B" '() :key "b"))
                                                             :initial-expanded expanded
                                                             :on-toggle :t :enabled nil :key "a"))
                                         :key "x"))))
         (path (of '("x"))))
    (ok (null (press run "Tab" (if expanded "ArrowLeft" "ArrowRight"))))
    (ok (null (click run path :part :toggle :index 0)))))

(deftest-parametrize a-disabled-row-looks-disabled
    ((kind rows) (:listbox '(:options ("A" "B"))) (:tree '(:items (("A" 1 nil) ("B" 1 nil)))))
  (flet ((picture-with (&rest props)
           (draw kind (append props rows) '() '(0 0 200 100))))
    (ok (not (equal (picture-with) (picture-with :off-rows '(0)))))
    (ok (not (equal (picture-with) (picture-with :enabled nil))))))

(deftest a-secret-choice-is-not-marked
  (let* ((run (start (window-of (ui:select-input "se" '(("o" . "other") ("k" . "hunter2"))
                                                 :value "k" :a11y '(:secret t) :key "se")
                                (ui:text "T" :key "t"))))
         (path (of '("se"))))
    (ok (not (shows-p run "hunter2")))
    (click run path :part :arrow)
    (ok (shows-p run "hunter2") "a person reads the options")
    (let ((looks (loop for index below 2
                       collect (core:rendered-rectangle run path :option index))))
      (ok (every #'identity looks)))
    (let ((open (picture run)))
      ;; the same picture for the other value: nothing tells which is chosen
      (let ((other (start (window-of (ui:select-input "se" '(("o" . "other") ("k" . "hunter2"))
                                                      :value "o" :a11y '(:secret t) :key "se")
                                     (ui:text "T" :key "t")))))
        (click other path :part :arrow)
        (ok (equal (remove-if (lambda (text) (find #\• text)) (texts open))
                   (remove-if (lambda (text) (find #\• text)) (texts (picture other)))))
        (ok (equal (remove :text open :key #'first) (remove :text (picture other) :key #'first)))))
    (press run "Escape")
    (ok (not (shows-p run "hunter2")))))

;;; ---- a surface that opens ----

(defun covered-program (&rest children)
  "CHILDREN, and a modal dialog once the model says :OPEN."
  (program (lambda (model)
             (ui:window (append children
                                (when (getf model :open)
                                  (list (ui:dialog (list (ui:button "OK" :key "ok"))
                                                   :title "D" :key "d"))))
                        :key "main" :title "T"))
           :init '() :update #'set-update))

(deftest a-drag-ends-under-a-modal-dialog
  (let ((run (start (covered-program (ui:slider "s" :initial-value 5 :min 0 :max 9 :on-change :c
                                                    :key "s")))))
    (multiple-value-bind (x y) (centre run (of '("s")) :thumb)
      (input run :pointer-down :x x :y y :button :left)
      (ok (input run :pointer-move :x (+ x 60) :y y))
      (set-model run :open t)
      (ok (null (input run :pointer-move :x (+ x 160) :y y))))))

(deftest a-tooltip-closes-under-a-modal-dialog
  (flet ((hovered ()
           (let ((run (start (covered-program (ui:button "A" :key "a" :tooltip "the tip")))))
             (multiple-value-bind (x y) (centre run (of '("a")))
               (input run :pointer-move :x x :y y))
             run)))
    (let ((run (hovered)))
      (advance run 1)
      (ok (shows-p run "the tip"))
      (set-model run :open t)
      (ok (not (shows-p run "the tip")) "one that shows"))
    (let ((run (hovered)))
      (set-model run :open t)
      (advance run 1)
      (ok (not (shows-p run "the tip")) "one that is expected"))))

;;; ---- places ----

(deftest tabs-wider-than-their-room-scroll
  (let* ((run (start (window-of (ui:tabs '(("a" . "A first tab with a rather long label") ("b" . "B")
                                           ("c" . "C"))
                                         :initial-active "a" :on-select :s :key "t"))
                     :width 260))
         (path (of '("t"))))
    (flet ((shows (index)
             (inside-window-p (core:rendered-rectangle run path :tab index) 260)))
      (ok (not (shows 2)))
      (press run "Tab" "End")
      (ok (shows 2))
      (ok (<= (first (core:rendered-rectangle run path :tab 0)) 0))
      (press run "Home")
      (ok (= 20 (first (core:rendered-rectangle run path :tab 0))))
      (input run :wheel :x 100 :y 35 :dy 1000)
      (ok (shows 2) "the wheel")
      (ok (equal (click run path :part :tab :index 1) `((,path :select "b")))))))

(deftest a-check-of-a-form-stands-in-the-control-column
  (let ((run (start (window-of (ui:form (list (ui:text-input "n" :label "A longer label" :key "n")
                                              (ui:checkbox "c" :label "C" :key "c")
                                              (ui:switch "w" :label "W" :key "w"))
                                        :key "f"))
                    :width 460)))
    (flet ((at (key &optional (part :self)) (core:rendered-rectangle run (of (list "f" key)) part)))
      (ok (= (first (at "n" :control)) (first (at "c" :box)) (first (at "w" :box))))
      (ok (= (third (at "n")) (third (at "c")) (third (at "w"))) "the whole row"))))

(deftest an-unknown-action-is-refused-at-once
  (ok (signals (make-backend :rules (append (core:rendered-rules)
                                            '((logic:rule (:intent 5 :nothing-known ?h)
                                                          :- (:focus ?h)))))
               'type-error)))

(deftest a-tab-shows-as-the-active-one
  (let ((tabs '(("a" . "A") ("b" . "B"))))
    (ok (equal (draw :tabs (list :tabs tabs) '() '(0 0 200 100))
               (draw :tabs (list :tabs tabs :active "a") '() '(0 0 200 100))))
    (ok (not (equal (draw :tabs (list :tabs tabs) '() '(0 0 200 100))
                    (draw :tabs (list :tabs tabs :active "b") '() '(0 0 200 100)))))))

(deftest a-file-chooser-shows-one-focus
  (let ((run (start (window-of (ui:file-chooser :title "Open" :key "f")))))
    (flet ((frames () (length (ops :rounded-rect (picture run)))))
      ;; its field has the focus from the start, and then one of its buttons
      (let ((first (frames)))
        (press run "Tab")
        (ok (= first (frames)))
        (press run "Tab")
        (ok (= first (frames)))))))

;;; ---- a window of the rows ----

(defun row-name (index) (format nil "r~D" index))

(defun rows-between (make first count)
  (loop for index from first repeat count
        collect (funcall make (format nil "Row ~D" index) (row-name index))))

(defun option-row (label key) (ui:option label :key key))
(defun item-row (label key) (ui:tree-item label '() :key key))
(defun text-row (label key) (ui:text label :key key))

(defun ranged-node (kind first count)
  (let ((window (list :total 1000 :offset first :on-range :range :key "x")))
    (ecase kind
      (:listbox (apply #'ui:listbox (rows-between #'option-row first count)
                       :on-select :select window))
      (:tree (apply #'ui:tree (rows-between #'item-row first count) :on-select :select window))
      (:combobox (apply #'ui:combobox "x" (rows-between #'option-row first count)
                        :on-change :change window))
      (:collection (apply #'ui:collection (rows-between #'text-row first count) window)))))

(defun start-ranged (kind &key (answer t))
  "A run with 5 of 1000 rows, and a function that answers the ranges asked for so far. With
ANSWER the program mounts what is asked for."
  (let ((asked '()))
    (values (start (program (lambda (model)
                              (ui:window (list (apply #'ranged-node kind model))
                                         :key "main" :title "T"))
                            :init '(0 5)
                            :update (lambda (model message)
                                      (if (eq (first message) :range)
                                          (progn (push (rest message) asked)
                                            (if answer (rest message) model))
                                          model))))
            (lambda () (reverse asked)))))

(defun row-part (kind) (if (eq kind :combobox) :option :row))

(defun turn-wheel (run dy)
  (let ((popup (core:rendered-rectangle run (of '("x")) :list)))
    (if popup
        (input run :wheel :x (+ 20 (first popup)) :y (+ 20 (second popup)) :dy dy)
        (input run :wheel :x 100 :y 100 :dy dy))))

(deftest-parametrize rows-are-asked-for-when-they-are-missing
    ((kind) (:listbox) (:tree) (:combobox) (:collection))
  (multiple-value-bind (run asked) (start-ranged kind)
    (when (eq kind :combobox) (click run (of '("x")) :part :arrow))
    (ok (shows-p run "Row 4"))
    (ok (shows-p run "…") "a row that is not mounted")
    (ok (null (funcall asked)) "nothing is sent at once")
    (advance run 1)
    (ok (= 1 (length (funcall asked))))
    (destructuring-bind (offset count) (first (funcall asked))
      (ok (zerop offset))
      (ok (< 5 count 100)))
    (ok (not (shows-p run "…")))
    (turn-wheel run 2000)
    (turn-wheel run 2000)
    (ok (shows-p run "…"))
    (advance run 1)
    (ok (= 2 (length (funcall asked))) "once for both")
    (ok (not (shows-p run "…")))
    (turn-wheel run 100000)
    (advance run 1)
    (ok (shows-p run "Row 999"))
    (destructuring-bind (offset count) (third (funcall asked))
      (ok (= 1000 (+ offset count)) "not beyond the last"))
    (advance run 1)
    (ok (= 3 (length (funcall asked))))))

(deftest-parametrize a-range-is-not-asked-for-again
    ((kind) (:listbox) (:tree) (:collection))
  (multiple-value-bind (run asked) (start-ranged kind :answer nil)
    (advance run 1)
    (ok (= 1 (length (funcall asked))))
    (input run :pointer-move :x 100 :y 60)
    (turn-wheel run 1)
    (advance run 1)
    (ok (= 1 (length (funcall asked))) "no answer, the same rows")
    (turn-wheel run 5000)
    (advance run 1)
    (ok (= 2 (length (funcall asked))) "other rows")))

(deftest-parametrize the-cursor-stands-on-a-row-that-is-not-mounted
    ((kind key) (:listbox "r999") (:tree '("r999")))
  (multiple-value-bind (run) (start-ranged kind)
    (press run "Tab" "End")
    (ok (null (press run "Space")) "it cannot be taken yet")
    (advance run 1)
    (ok (shows-p run "Row 999"))
    (ok (equal (press run "Space") `((,(of '("x")) :select (,key)))))))

(deftest a-lazy-item-asks-for-its-first-rows
  (let* ((run (start (window-of (ui:tree (list (ui:tree-item "A" '() :key "a" :total nil :initial-expanded nil
                                                                     :on-toggle :t :on-range :r)
                                               (ui:tree-item "B" '() :key "b"))
                                         :key "x"))))
         (path (of '("x" "a"))))
    (press run "Tab")
    (destructuring-bind (&optional toggle range &rest more) (press run "ArrowRight")
      (ok (equal toggle `(,path :toggle t)))
      (ok (equal (subseq range 0 3) `(,path :range 0)))
      (ok (plusp (fourth range)))
      (ok (null more)))
    (advance run 1)
    (ok (equal (press run "ArrowLeft") `((,path :toggle nil))))))

(deftest rows-stand-at-their-indices
  (flet ((top (kind node index path)
           (let ((run (start (window-of node))))
             (second (if (eq kind :collection)
                         (core:rendered-rectangle run (of path))
                         (core:rendered-rectangle run (of '("x")) :row index))))))
    (let ((near (top :collection (ui:collection (list (text-row "A" "a") (text-row "B" "b"))
                                                :key "x")
                     1 '("x" "b")))
          (far (top :collection (ui:collection (list (text-row "A" "a") (text-row "B" "b"))
                                               :indices '(0 5) :total 9 :key "x")
                    5 '("x" "b")))
          (start 20))
      (ok (= (- far start) (* 5 (- near start)))))
    (ok (shows-p (start (window-of (ui:listbox (list (option-row "A" "a") (option-row "B" "b"))
                                               :indices '(0 5) :total 9 :key "x")))
                 "B"))))

;;; ---- what a window of a real system needs ----

(deftest the-next-timer-is-known
  (let ((run (start (window-of (ui:button "A" :key "a" :tooltip "tip")))))
    (ok (null (core:rendered-next-timer run)))
    (multiple-value-bind (x y) (centre run (of '("a"))) (input run :pointer-move :x x :y y))
    (ok (= 1/2 (core:rendered-next-timer run)))
    (advance run 1/4)
    (ok (= 1/4 (core:rendered-next-timer run)))
    (advance run 1)
    (ok (null (core:rendered-next-timer run)))))

(defclass late-host (core:recording-host)
  ((measurer :initform nil :accessor late-measurer)
   (values-now :initform '() :accessor late-values)))

(defmethod core:host-measurer ((host late-host)) (late-measurer host))
(defmethod core:host-scale-factor ((host late-host)) (getf (late-values host) :scale 1))
(defmethod core:host-appearance ((host late-host)) (getf (late-values host) :scheme :light))
(defmethod core:host-theme ((host late-host))
  (getf (late-values host) :theme canvas:*default-theme*))

(defun other-theme () (canvas:derive-theme canvas:*default-theme* :name :other))

(deftest the-host-is-asked-when-the-run-starts
  (flet ((started (&rest options)
           (let* ((host (make-instance 'late-host))
                  (backend (apply #'core:make-rendered-backend :host host :clock :virtual options))
                  (measurer (canvas:make-fixed-measurer)) (theme (other-theme)))
             ;; the window is there only now
             (setf (late-values host) (list :scale 2 :scheme :dark :theme theme)
                   (late-measurer host) measurer)
             (start-on backend (window-of (ui:text "x" :key "t")))
             (values backend measurer theme))))
    (multiple-value-bind (backend measurer theme) (started)
      (ok (= 2 (core:rendered-backend-scale backend)))
      (ok (eq :dark (core:rendered-backend-scheme backend)))
      (ok (eq theme (core:rendered-backend-theme backend)))
      (ok (eq measurer (core:rendered-backend-measurer backend))))
    (let* ((own (canvas:make-fixed-measurer))
           (backend (started :scale 1 :scheme :light :theme canvas:*default-theme*
                             :measurer own)))
      (ok (= 1 (core:rendered-backend-scale backend)))
      (ok (eq :light (core:rendered-backend-scheme backend)))
      (ok (eq canvas:*default-theme* (core:rendered-backend-theme backend)))
      (ok (eq own (core:rendered-backend-measurer backend)))))
  (ok (null (core:host-measurer (make-instance 'core:rendered-host)))))

(deftest a-live-resize-sends-nothing
  (let ((run (start (program (lambda (model)
                               (declare (ignore model))
                               (ui:window (list (ui:alert "m" :key "t"))
                                          :key "main" :title "T" :on-resize :sized)))
                    :width 400 :height 300)))
    (flet ((width () (third (core:rendered-rectangle run '("main")))))
      (let ((before (width)))
        (ok (null (input run :resize :width 500 :height 300 :live t)))
        (ok (= 100 (- (width) before)))
        (ok (equal (input run :resize :width 500 :height 300) '((("main") :resize 500 300))))
        (ok (null (input run :resize :width 500 :height 300)))))))

(deftest the-visible-part-of-a-node
  (let* ((run (start (window-of (ui:scroll (list (ui:stack (rows-between #'text-row 0 100) :key "k"))
                                           :key "s"))))
         (view (core:rendered-rectangle run (of '("s"))))
         (rows (loop for index below 100 collect (of (list "s" "k" (row-name index))))))
    (ok (equal view (core:rendered-visible-rectangle run (of '("s")))))
    (ok (equal (core:rendered-rectangle run (first rows))
               (core:rendered-visible-rectangle run (first rows))))
    (ok (null (core:rendered-visible-rectangle run (first (last rows)))))
    (input run :wheel :x 100 :y 100 :dy 8)
    (let ((whole (core:rendered-rectangle run (first rows)))
          (part (core:rendered-visible-rectangle run (first rows))))
      (ok (< 0 (fourth part) (fourth whole)))
      (ok (= (+ (second part) (fourth part)) (+ (second whole) (fourth whole)))))
    (ok (null (core:rendered-visible-rectangle run '("nothing"))))))

(deftest the-ui-thread-knows-itself
  (let* ((run (start (window-of (ui:text "x" :key "t")))) (backend (ui:ui-run-backend run)))
    (ok (ui:backend-ui-thread-p backend))
    (ok (not (bt:join-thread (bt:make-thread (lambda () (ui:backend-ui-thread-p backend))))))))

(deftest a-theme-comes-while-the-run-shows
  (let* ((run (start (window-of (ui:button "A" :key "a"))))
         (before (picture run))
         (theme (canvas:derive-theme canvas:*default-theme*
                                     :name :other
                                     :tokens (list (canvas:make-theme-token :fg :color (canvas:parse-theme-color "#ff0000"))))))
    (core:rendered-damage run)
    (ok (null (input run :theme :theme theme)))
    (ok (eq theme (core:rendered-backend-theme (ui:ui-run-backend run))))
    (ok (not (equal before (picture run))))
    (ok (equal (core:rendered-damage run) (list (core:rendered-rectangle run '("main")))))
    (input run :appearance :appearance :dark)
    (ok (eq theme (core:rendered-backend-theme (ui:ui-run-backend run)))
        "the host's does not take its place")
    (ok (signals (input run :theme :theme :dark) 'type-error))))

;;; An agent's access is no matter of the display's: a run closed to agents is drawn, answers its
;;; user and tells its rules how wide a node is.
(deftest-parametrize a-run-closed-to-agents-works
    ((name) (:counter) (:vocabulary) (:selection) (:windows))
  (call-with-placeholders
   (lambda ()
     (let ((run (start-on (make-backend) (gallery:gallery-program name) :agent-access :none)))
       (ok (canvas:validate-draw-list (picture run)))
       (input run :key :chord "Tab")
       (ok (canvas:validate-draw-list (picture run)))))))

(deftest a-choice-by-width-in-a-run-closed-to-agents
  (flet ((shown (width)
           (let ((run (start-on
                       (make-backend :width width)
                       (window-of
                        (ui:choose
                         (list (ui:alternative (ui:text "wide" :key "label") :name :wide
                                                                             :when '((:node-fact ?view "main" :width ?w)
                                                                                     (>= ?w 300)))
                               (ui:alternative (ui:text "narrow" :key "label") :name :narrow))
                         :key "place"))
                       :agent-access :none)))
             (texts (picture run)))))
    (ok (equal '("wide") (shown 400)))
    (ok (equal '("narrow") (shown 200)))))

;;; canvas-protocol 0.15.0: Mod in a chord is the platform's command key. The host says which.
(defclass apple-host (core:rendered-host) ())

(defmethod core:host-platform ((host apple-host)) :apple)

(deftest-parametrize mod-is-the-command-key-of-the-platform
    ((host-class key other palette shown)
     ('core:rendered-host "Ctrl+o" "Meta+o" "Ctrl+k" "Ctrl+o")
     ('apple-host "Meta+o" "Ctrl+o" "Meta+k" "Meta+o"))
  (let* ((program (program (lambda (model)
                             (declare (ignore model))
                             (ui:window
                              (list (ui:menu-bar
                                     (list (ui:menu "File"
                                                    (list (ui:menu-item "Open" :key "open"
                                                                               :shortcut "Mod+O"
                                                                               :on-click :open))
                                                    :key "file"))
                                     :key "bar"))
                              :key "main" :title "T"))
                           :subscriptions (constantly (list (ui:shortcut "Mod+k" :palette)))))
         (run (start-on (make-backend :host (make-instance host-class)) program)))
    (press run other)
    (ok (null (program-log program)) "the other platform's key does nothing")
    (press run key palette)
    (ok (equal '(:open :palette) (program-log program)))
    (click run '("main" "bar" "file"))
    (ok (member shown (texts (picture run)) :test #'string=))))

(deftest every-export-is-documented
  (do-external-symbols (symbol :ui-backend-rendered)
    (ok (or (documentation symbol 'function) (documentation symbol 'type)
            (documentation symbol 'variable))
        (string symbol))))
