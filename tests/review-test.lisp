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
    (ok (not (threads:join-thread
              (threads:make-thread (lambda () (ui:backend-ui-thread-p backend))))))))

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

;;; ---- the second review ----

(defun many-buttons (count)
  (loop for i below count
        collect (ui:button (format nil "B~D" i) :key (format nil "b~D" i) :on-click :c)))

(deftest-parametrize what-is-too-large-is-cut-and-the-window-stands
    ((title node)
     ("a column" (ui:scroll (list (ui:stack (many-buttons 40) :key "st"))
                            :direction :horizontal :key "s"))
     ("rows" (ui:scroll (list (ui:collection (many-buttons 3) :total 40 :key "st"))
                        :direction :horizontal :key "s"))
     ("a row" (ui:stack (many-buttons 40) :direction :horizontal :key "s")))
  (testing title
    (let ((run (start (window-of (ui:text "Beside" :key "t") node))))
      (ok (shows-p run "Beside"))
      (ok (inside-window-p (core:rendered-rectangle run (of '("t")))))
      (ok (core:rendered-rectangle run (of '("s"))))
      (unless (equal title "a row")
        (ok (shows-p run "B0"))
        (ok (inside-window-p (core:rendered-rectangle run (of '("s")))))
        (ok (= 28 (fourth (core:rendered-rectangle run (of '("s" "st" "b0"))))))))))

;;; ---- what holds the pointer ----

(defun split-model ()
  "A run of a split whose position the model holds under :POSITION."
  (start (program (lambda (model)
                    (ui:window (list (ui:split (list (ui:text "A" :key "a") (ui:text "B" :key "b"))
                                               :position (getf model :position)
                                               :on-change '(:set :position)
                                               :key "s"))
                               :key "main" :title "T"))
                  :init '(:position 98) :update #'set-update)))

(deftest a-split-ends-before-its-edge
  (let ((run (split-model)) (path (of '("s"))))
    (press run "Tab")
    (ok (equal (press run "ArrowRight" "ArrowRight" "ArrowRight") `((,path :change 99))))
    (multiple-value-bind (x y) (centre run path :divider)
      (input run :pointer-down :x x :y y :button :left)
      (ok (equal (input run :pointer-move :x 0 :y y) `((,path :change 1))))
      (ok (equal (input run :pointer-move :x 399 :y y) `((,path :change 99)))))))

(deftest-parametrize what-is-held-lets-go-when-it-is-refused
    ((title make change)
     ("a disabled slider"
      (lambda (model) (ui:slider "v" :min 0 :max 10 :value 3 :on-change :c :key "x"
                                     :enabled (not (getf model :off))))
      '(:off t))
     ("a read-only slider"
      (lambda (model) (ui:slider "v" :min 0 :max 10 :value 3 :on-change :c :key "x"
                                     :read-only (getf model :off)))
      '(:off t))
     ("a slider in what is disabled"
      (lambda (model) (ui:stack (list (ui:slider "v" :min 0 :max 10 :value 3 :on-change :c :key "y"))
                                :key "x" :enabled (not (getf model :off))))
      '(:off t))
     ("a hidden slider"
      (lambda (model) (ui:slider "v" :min 0 :max 10 :value 3 :on-change :c :key "x"
                                     :visible (not (getf model :off))))
      '(:off t)))
  (testing title
    (let* ((run (start-model make '())) (path (of '("x")))
           (path (if (core:rendered-rectangle run path :thumb) path (of '("x" "y"))))
           (before (core:rendered-rectangle run path :thumb)))
      (multiple-value-bind (x y) (centre run path :thumb)
        (input run :pointer-down :x x :y y :button :left)
        (progn (ok (input run :pointer-move :x 250 :y y))
          (set-model run (first change) (second change)))
        (ok (null (input run :pointer-move :x 370 :y y)))
        (ok (null (input run :pointer-up :x 370 :y y :button :left)))
        (set-model run (first change) nil)
        (ok (equal (core:rendered-rectangle run path :thumb) before))
        ;; it is not held any more, and can be again
        (ok (null (input run :pointer-move :x 300 :y y)))
        (input run :pointer-down :x x :y y :button :left)
        (ok (input run :pointer-move :x 370 :y y))))))

(defun start-drag (run from to &optional (part :self) index)
  "Press on FROM and move to TO."
  (multiple-value-bind (x y) (centre run from part index)
    (input run :pointer-down :x x :y y :button :left))
  (multiple-value-bind (x y) (centre run to)
    (input run :pointer-move :x x :y y)))

(defun release-at (run key-path &optional (part :self) index)
  (multiple-value-bind (x y) (centre run key-path part index)
    (input run :pointer-up :x x :y y :button :left)))

(deftest escape-cancels-a-drag
  (let ((run (start (window-of (ui:button "From" :drag :it :on-click :c :key "from")
                               (ui:card (list (ui:text "To" :key "t")) :on-drop :got :key "to"))))
        (from (of '("from"))) (to (of '("to"))))
    (start-drag run from to)
    (ok (release-at run to))
    (start-drag run from to)
    (ok (equal (getf (core:rendered-explain run '(:key :chord "Escape")) :intent)
               `(10 :release ,from)))
    (press run "Escape")
    (ok (null (release-at run to)))
    (testing "and a source that is disabled is let go"
      (let ((run (start (program (lambda (model)
                                   (ui:window (list (ui:button "From" :drag :it :key "from"
                                                                      :enabled (not (getf model :off)))
                                                    (ui:card (list (ui:text "To" :key "t")) :on-drop :got :key "to"))
                                              :key "main" :title "T"))
                                 :init '() :update #'set-update))))
        (start-drag run from to)
        (set-model run :off t)
        (ok (null (release-at run to)))))))

(deftest each-bar-of-a-scroll-moves-its-own-way
  (flet ((run ()
           (start (window-of (ui:scroll (list (ui:stack (many-buttons 40) :key "col")
                                              (ui:text (make-string 90 :initial-element #\a) :key "wide")
                                              (ui:button (make-string 90 :initial-element #\b) :key "long"))
                                        :direction :both :key "s")))))
    (let ((run (run)) (path (of '("s"))))
      (input run :pointer-down :x 60 :y 277 :button :left)
      (input run :pointer-move :x 120 :y 277)
      (destructuring-bind (x y) (core:rendered-scroll run path)
        (ok (plusp x)) (ok (eql y 0)))
      (input run :pointer-up :x 120 :y 277 :button :left))
    (let ((run (run)) (path (of '("s"))))
      (click-at run 360 277)
      (destructuring-bind (x y) (core:rendered-scroll run path)
        (ok (plusp x)) (ok (eql y 0)))
      (click-at run 377 200)
      (ok (plusp (second (core:rendered-scroll run path)))))))

;;; ---- menus ----

(defun context-program (&rest nodes)
  "NODES in a window with the menu \"cm\": an item and a menu with one more."
  (apply #'window-of
         (append nodes
                 (list (ui:menu "C" (list (ui:menu-item "Ctx" :key "m" :on-click :ctx)
                                          (ui:menu "Sub" (list (ui:menu-item "Deep" :key "d" :on-click :deep))
                                                   :key "sub"))
                                :key "cm" :on-open :opened)))))

(deftest escape-in-a-submenu-leaves-the-context-menu
  (let ((run (start (context-program (ui:button "Go" :key "go" :context-menu "cm")))))
    (click run (of '("go")) :button :right)
    (press run "ArrowDown" "ArrowRight")
    (ok (shows-p run "Deep"))
    (press run "Escape")
    (ok (not (shows-p run "Deep")))
    (ok (shows-p run "Ctx"))
    (ok (equal (core:rendered-surface run) (of '("cm"))))
    (press run "Escape")
    (ok (not (shows-p run "Ctx")))
    (ok (equal (core:rendered-focus run) (of '("go"))))))

(deftest a-context-menu-goes-with-its-node
  (let ((run (start (program (lambda (model)
                               (ui:window (append (unless (getf model :gone)
                                                    (list (ui:button "Go" :key "go" :context-menu "cm")))
                                                  (list (ui:button "Stay" :key "stay" :on-click :stay)
                                                        (ui:menu "C" (list (ui:menu-item "Ctx" :key "m" :on-click :ctx))
                                                                 :key "cm")))
                                          :key "main" :title "T"))
                             :init '() :update #'set-update))))
    (click run (of '("go")) :button :right)
    (ok (shows-p run "Ctx"))
    (set-model run :gone t)
    (ok (not (shows-p run "Ctx")))
    (ok (equal (core:rendered-surface run) '("main")))))

(defun with-a-bar ()
  (window-of (ui:menu-bar (list (ui:menu "File" (list (ui:menu-item "New" :key "n" :on-click :new)) :key "f")
                                (ui:menu "Edit" (list (ui:menu-item "Cut" :key "c" :on-click :cut)) :key "e"))
                          :key "bar")
             (ui:button "Go" :key "go" :on-click :go :context-menu "cm")
             (ui:menu "C" (list (ui:menu-item "Ctx" :key "m" :on-click :ctx)) :key "cm")))

(deftest a-press-on-the-title-closes-the-open-menu
  (let ((run (start (with-a-bar))) (file (of '("bar" "f"))))
    (click run file)
    (ok (shows-p run "New"))
    (ok (null (click run file)))
    (ok (not (shows-p run "New")))
    (ok (equal (core:rendered-surface run) '("main")))
    (click run file)
    (ok (shows-p run "New"))
    (multiple-value-bind (x y) (centre run (of '("bar" "e")))
      (input run :pointer-down :x x :y y :button :left))
    (ok (shows-p run "Cut"))))

(deftest-parametrize a-press-outside-closes-a-menu-and-does-nothing-else
    ((button) (:left) (:right))
  (let ((run (start (with-a-bar))))
    (click run (of '("bar" "f")))
    (multiple-value-bind (x y) (values 390 250)
      (ok (null (click-at run x y :button button))))
    (ok (not (shows-p run "New")))
    (click run (of '("bar" "e")))
    (destructuring-bind (x y width height) (core:rendered-rectangle run (of '("go")))
      (declare (ignore width))
      ;; the button beside the list
      (ok (null (click-at run (1+ x) (+ y height -1) :button button))))
    (ok (not (shows-p run "Cut")))
    (ok (not (shows-p run "Ctx")))))

;;; ---- a popover without room ----

(defun long-popover (&rest options)
  (window-of (ui:button "Open" :key "b")
             (apply #'ui:popover (many-buttons 40) :key "p" options)))

(deftest-parametrize a-long-popover-scrolls
    ((options) ('(:anchor "b")) ('()))
  (let* ((run (start (apply #'long-popover options))) (path (of '("p")))
         (last (of '("p" "b39"))))
    (ok (inside-window-p (core:rendered-rectangle run path)))
    (ok (core:rendered-rectangle run path :scroll-thumb))
    (ok (not (shows-p run "B39")))
    (input run :wheel :x 40 :y 200 :dy 100000)
    (ok (shows-p run "B39"))
    (ok (inside-window-p (core:rendered-rectangle run last)))
    (ok (equal (click run last) `((,last :click))))
    (press run "Tab")
    (press run "Tab")
    (let ((focus (core:rendered-focus run)))
      (ok (inside-window-p (core:rendered-rectangle run focus))))
    (loop repeat 45 until (equal (core:rendered-focus run) last) do (press run "Tab"))
    (ok (inside-window-p (core:rendered-visible-rectangle run last)))
    (ok (= 28 (fourth (core:rendered-visible-rectangle run last))))))

(deftest a-popover-that-fits-has-no-bar
  (let ((run (start (window-of (ui:button "Open" :key "b")
                               (ui:popover (many-buttons 2) :key "p" :anchor "b")))))
    (ok (null (core:rendered-rectangle run (of '("p")) :track)))
    (ok (shows-p run "B1"))))

;;; ---- fewer buttons, no room, a position of its own ----

(deftest home-in-a-textarea-without-room
  (let ((run (start-on (make-backend :width 10 :height 10)
                       (window-of (ui:textarea "t" :value (format nil "one~%two") :key "x")))))
    (ok (null (core:rendered-rectangle run (of '("x")))))
    (press run "Tab")
    (ok (equal (core:rendered-focus run) (of '("x"))))
    (dolist (chord '("Home" "End" "Shift+Home" "Shift+End" "ArrowUp" "ArrowDown" "ArrowLeft"))
      (ok (null (press run chord)) chord))))

(deftest an-alert-with-fewer-buttons-still-answers
  (let ((run (start-model (lambda (model)
                            (ui:alert "Sure?" :key "x"
                                              :buttons (if (getf model :few)
                                                           '(("One" . :one))
                                                           '(("One" . :one) ("Two" . :two) ("Three" . :three)))))
                          '())))
    (press run "ArrowRight" "ArrowRight")
    (set-model run :few t)
    (ok (equal (press run "Enter") `((,(of '("x")) :button "One"))))))

(deftest a-split-with-a-position-of-its-own
  (let ((run (start (window-of (ui:split (list (ui:text "A" :key "a") (ui:text "B" :key "b"))
                                         :initial-position 40 :key "s"))))
        (path (of '("s"))))
    (ok (member path (core:rendered-focus-order run) :test #'equal))
    (multiple-value-bind (x y) (centre run path :divider)
      (input run :pointer-move :x x :y y)
      (ok (eq :resize-horizontal (core:rendered-cursor run)))
      (let ((before (core:rendered-rectangle run path :divider)))
        (press run "Tab" "ArrowRight")
        (ok (< (first before) (first (core:rendered-rectangle run path :divider))))))))

;;; ---- rows ----

(defun rows-model (make-rows)
  "A program of a list of the rows the function MAKE-ROWS makes of the model."
  (start (program (lambda (model)
                    (ui:window (list (funcall make-rows model)) :key "main" :title "T"))
                  :init '() :update #'set-update)))

(defun options-of (&rest keys)
  (loop for key in keys collect (ui:option (string-upcase key) :key key)))

(deftest the-cursor-stays-with-its-row
  (testing "a row above"
    (let ((run (rows-model (lambda (model)
                             (ui:listbox (apply #'options-of (getf model :rows '("r1" "r2" "r3")))
                                         :on-select :s :on-activate :go :key "x"))))
          (path (of '("x"))))
      (click run path :part :row :index 1)
      (set-model run :rows '("r0" "r1" "r2" "r3"))
      (ok (equal (press run "Enter") `((,path :activate "r2"))))
      (testing "and the nearest when it is gone"
        (set-model run :rows '("r0" "r1" "r3"))
        (ok (equal (press run "Enter") `((,path :activate "r3"))))
        (set-model run :rows '("r0" "r1"))
        (ok (equal (press run "Enter") `((,path :activate "r1")))))
      (testing "no rows for a while"
        (set-model run :rows '())
        (ok (null (press run "Enter")))
        (set-model run :rows '("r0" "r9" "r1"))
        (ok (equal (press run "Enter") `((,path :activate "r1")))))))
  (testing "the start of a selection"
    (let ((run (rows-model (lambda (model)
                             (ui:listbox (apply #'options-of (getf model :rows '("r1" "r2" "r3")))
                                         :selection-mode :multiple :on-select :s :key "x"))))
          (path (of '("x"))))
      (click run path :part :row :index 1)
      (set-model run :rows '("r0" "r1" "r2" "r3"))
      (ok (equal (press run "Shift+ArrowDown") `((,path :select ("r2" "r3")))))))
  (testing "items of a tree"
    (let ((run (start (window-of (ui:tree (list (ui:tree-item "A" (list (ui:tree-item "A1" '() :key "a1")
                                                                        (ui:tree-item "A2" '() :key "a2"))
                                                              :key "a" :initial-expanded t)
                                                (ui:tree-item "B" '() :key "b")
                                                (ui:tree-item "C" '() :key "c")
                                                (ui:tree-item "D" '() :key "d"))
                                          :on-activate :go :key "x"))))
          (path (of '("x"))))
      (click run path :part :row :index 3)
      (click run path :part :toggle :index 0)
      (ok (equal (press run "Enter") `((,path :activate ("b")))))
      (click run path :part :toggle :index 0)
      (ok (equal (press run "Enter") `((,path :activate ("b")))))
      (click run path :part :row :index 2)
      (click run path :part :toggle :index 0)
      (ok (equal (press run "Enter") `((,path :activate ("c")))) "the nearest number"))))

(deftest-parametrize a-lazy-item-opens-without-a-handler
    ((title open)
     ("a key" (lambda (run) (press run "Tab") (press run "ArrowRight")))
     ("a click" (lambda (run) (click run (of '("x")) :part :toggle :index 0))))
  (testing title
    (let ((run (start (window-of (ui:tree (list (ui:tree-item "A" '() :key "a" :total 40 :on-range :rg)
                                                (ui:tree-item "L" '() :key "l" :on-range :rg :total 0))
                                          :key "x")))))
      (ok (null (core:rendered-rectangle run (of '("x")) :toggle 1)) "nothing to open")
      (destructuring-bind (&optional range &rest more) (funcall open run)
        (ok (equal (subseq range 0 3) `(,(of '("x" "a")) :range 0)))
        (ok (null more)))
      (ok (shows-p run "…")))))

(deftest-parametrize a-hidden-row-is-not-missing
    ((title node)
     ("with a total" (ui:listbox (list (ui:option "A" :key "a") (ui:option "B" :key "b" :visible nil)
                                       (ui:option "C" :key "c"))
                                 :total 3 :on-range :rg :on-activate :go :key "x"))
     ("without" (ui:listbox (list (ui:option "A" :key "a") (ui:option "B" :key "b" :visible nil)
                                  (ui:option "C" :key "c"))
                            :on-range :rg :on-activate :go :key "x"))
     ("a collection" (ui:collection (list (ui:text "A" :key "a") (ui:text "B" :key "b" :visible nil)
                                          (ui:text "C" :key "c"))
                                    :total 3 :on-range :rg :key "x")))
  (testing title
    (let* ((program (window-of node)) (run (start program)) (path (of '("x"))))
      (ok (not (shows-p run "…")))
      (ok (not (shows-p run "B")))
      (ok (shows-p run "C"))
      (advance run 2)
      (ok (null (program-log program)))
      (if (equal title "a collection")
          (destructuring-bind (x y width height) (core:rendered-rectangle run (of '("x" "a")))
            (declare (ignore x width))
            (ok (< (- (second (core:rendered-rectangle run (of '("x" "c")))) (+ y height)) height)
                "no room between them"))
          (progn (press run "Tab")
            (ok (equal (press run "ArrowDown" "Enter") `((,path :activate "c")))))))))

(deftest-parametrize a-list-asks-once-it-is-enabled
    ((title make)
     ("the list" (lambda (model)
                   (ui:listbox (many-rows 3) :total 200 :on-range :rg1 :enabled (getf model :on) :key "x")))
     ("what it is in" (lambda (model)
                        (ui:stack (list (ui:listbox (many-rows 3) :total 200 :on-range :rg1 :key "x"))
                                  :enabled (getf model :on) :key "st"))))
  (testing title
    (let* ((log '())
           (run (start (program (lambda (model)
                                  (ui:window (list (funcall make model)) :key "main" :title "T"))
                                :init '()
                                :update (lambda (model message)
                                          (push message log)
                                          (set-update model message))))))
      (flet ((asked () (count :rg1 log :key (lambda (message) (if (consp message) (first message) message)))))
        (advance run 1)
        (input run :pointer-move :x 60 :y 60)
        (advance run 1)
        (ok (= 0 (asked)))
        (set-model run :on t)
        (advance run 5)
        (ok (= 1 (asked)))))))

(defun rows-with-props ()
  "A list and a tree whose rows have what every node may have."
  (context-program
   (ui:listbox (list (ui:option "Plain" :key "r0")
                     (ui:option "Own" :key "r1" :context-menu "own" :tooltip "Row tip"
                                      :drag :row :on-drop :on-row)
                     (ui:option "Off" :key "r2" :enabled nil :drag :off :context-menu "own"))
               :key "x" :on-select :s :context-menu "cm" :tooltip "List tip" :on-drop :on-list)
   (ui:tree (list (ui:tree-item "A" (list (ui:tree-item "A1" '() :key "a1" :context-menu "own" :on-drop :on-item))
                                :key "a" :initial-expanded t))
            :key "t")
   (ui:button "From" :key "from" :drag :it)
   (ui:card (list (ui:text "To" :key "text")) :key "to" :on-drop :got)
   (ui:menu "O" (list (ui:menu-item "Mine" :key "m" :on-click :mine)) :key "own" :on-open :opened)))

(deftest a-row-has-its-own-menu
  (let ((run (start (rows-with-props))) (list (of '("x"))) (own (of '("own"))))
    (flet ((opened (menu &rest path) `((,(of (list menu)) :open ,(of path)))))
      (ok (equal (click run list :part :row :index 1 :button :right) (opened "own" "x" "r1")))
      (ok (shows-p run "Mine"))
      (ok (equal (click run (append own '("m"))) `((,(append own '("m")) :click))))
      (ok (equal (click run list :part :row :index 0 :button :right) (opened "cm" "x")))
      (press run "Escape")
      (ok (equal (click run (of '("t")) :part :row :index 1 :button :right) (opened "own" "t" "a" "a1")))
      (press run "Escape")
      (ok (null (click run (of '("t")) :part :row :index 0 :button :right)))
      (testing "by key: the row of the cursor"
        (click run list :part :row :index 1)
        (ok (equal (press run "Shift+F10") (opened "own" "x" "r1")))
        (destructuring-bind (x y width height) (core:rendered-rectangle run list :row 1)
          (declare (ignore width))
          (ok (equal (subseq (core:rendered-rectangle run own :list) 0 2) (list x (+ y height)))
              "under it"))
        (press run "Escape")
        (press run "Home")
        (ok (equal (press run "Shift+F10") (opened "cm" "x")))))))

(deftest a-row-has-its-own-tooltip
  (let ((run (start (rows-with-props))) (list (of '("x"))))
    (flet ((over (index)
             (multiple-value-bind (x y) (centre run list :row index)
               (input run :pointer-move :x x :y y)
               (advance run 2))))
      (over 0)
      (ok (shows-p run "List tip"))
      (over 1)
      (ok (shows-p run "Row tip"))
      (ok (not (shows-p run "List tip")))
      (over 0)
      (ok (shows-p run "List tip"))
      (ok (not (shows-p run "Row tip"))))))

(deftest a-row-is-dragged-and-dropped-on
  (let ((run (start (rows-with-props))) (list (of '("x"))) (tree (of '("t")))
        (from (of '("from"))) (to (of '("to"))))
    (start-drag run list to :row 1)
    (ok (equal (release-at run to) `((,to :drop :row :on "text"))))
    (testing "within its list"
      (multiple-value-bind (x y) (centre run list :row 1)
        (input run :pointer-down :x x :y y :button :left))
      (multiple-value-bind (x y) (centre run list :row 0)
        (input run :pointer-move :x x :y y))
      (ok (equal (release-at run list :row 0) `((,list :drop :row :on "r0")))))
    (testing "not on itself"
      (start-drag run list to :row 1)
      (ok (null (release-at run list :row 1))))
    (testing "a row with no payload, and a disabled one"
      (dolist (index '(0 2))
        (start-drag run list to :row index)
        (ok (null (release-at run to)))))
    (testing "a drop on a row"
      (start-drag run from to)
      (ok (equal (release-at run list :row 1) `((,(append list '("r1")) :drop :it :on nil))))
      (start-drag run from to)
      (ok (equal (release-at run list :row 0) `((,list :drop :it :on "r0"))))
      (start-drag run from to)
      (ok (equal (release-at run tree :row 1) `((,(append tree '("a" "a1")) :drop :it :on nil)))))
    (testing "and Escape"
      (start-drag run list to :row 1)
      (press run "Escape")
      (ok (null (release-at run to))))))

(deftest a-pointer-inside-one-row-asks-nothing
  (let* ((program (rows-with-props)) (run (start program)) (list (of '("x"))))
    (multiple-value-bind (x y) (centre run list :row 1)
      (input run :pointer-move :x x :y y)
      (let ((serial (length (program-log program))))
        (loop for step below 5 do (ok (null (input run :pointer-move :x (+ x step) :y y))))
        (ok (= serial (length (program-log program))))))))

;;; ---- where the keyboard is ----

(defun rings (run)
  "What the focus rings in RUN's picture enclose, their line included: (X Y WIDTH HEIGHT)..."
  (loop for (nil x y width height nil paint) in (ops :rounded-rect (picture run))
        when (equal paint (canvas:make-stroke-paint (color :accent :light)
                                                    :width (token :focus-width)))
          collect (let ((half (/ (token :focus-width) 2)))
                    (list (- x half) (- y half) (+ width half half) (+ height half half)))))

(defun around (rectangle)
  "Where the ring of a button at RECTANGLE ends."
  (destructuring-bind (x y width height) rectangle
    (let ((reach (+ (token :focus-width) (token :focus-offset))))
      (list (- x reach) (- y reach) (+ width reach reach) (+ height reach reach)))))

(defun rows-node (kind &rest options)
  "A list, a tree or a table of three rows, key \"rows\"."
  (ecase kind
    (:listbox (apply #'ui:listbox (options-of "a" "b" "c") :key "rows" options))
    (:tree (apply #'ui:tree (loop for key in '("a" "b" "c")
                                  collect (ui:tree-item key '() :key key))
                  :key "rows" options))
    (:table (apply #'people :key "rows" options))))

(deftest-parametrize rows-show-the-focus
    ((kind) (:listbox) (:tree) (:table))
  (testing (string-downcase kind)
    (let* ((run (start (window-of (ui:button "Go" :key "go") (rows-node kind))))
           (path '("main" "rows")))
      (ok (null (rings run)) "nothing at the start")
      (press run "Tab")
      (ok (equal (core:rendered-focus run) path))
      (ok (member (around (core:rendered-rectangle run path)) (rings run) :test #'equal)
          "a button's ring round the box")
      (ok (member (core:rendered-rectangle run path :row 0) (rings run) :test #'equal)
          "and one inside the row the cursor is on")
      (press run "ArrowDown")
      (ok (= (length (rings run)) 2))
      (ok (member (core:rendered-rectangle run path :row 1) (rings run) :test #'equal)
          "it goes with the cursor")
      (press run "Tab")
      (ok (equal (rings run) (list (around (core:rendered-rectangle run '("main" "go")))))
          "the button's own, and no other")
      (click run path :part :row :index 2)
      (ok (equal (core:rendered-focus run) path))
      (ok (null (rings run)) "none when the focus came by the pointer, as for a button"))))

(deftest a-header-shows-the-focus
  ;; the theme's outline stands outside the cell, where the header is cut
  (let ((run (start (window-of (rows-node :table)))) (path '("main" "rows")))
    (press run "Tab" "ArrowRight")
    (ok (member (core:rendered-rectangle run path :header 0) (rings run) :test #'equal))
    (press run "ArrowRight")
    (ok (member (core:rendered-rectangle run path :header 1) (rings run) :test #'equal))
    (ok (= (length (rings run)) 2) "and the box's")))

(deftest-parametrize the-cursor-is-not-the-selection
    ((kind selected) (:listbox '("b")) (:table '(1)))
  (testing (string-downcase kind)
    (let* ((run (start (window-of (rows-node kind :selection-mode :multiple
                                                  :initial-selected selected))))
           (path '("main" "rows")))
      (flet ((tinted ()
               (loop for op in (append (ops :rect (picture run)) (ops :rounded-rect (picture run)))
                     when (equal (first (last op))
                                 (canvas:make-fill-paint (color :accent-soft :light)))
                       collect (subseq op 1 5))))
        (press run "Tab")
        (ok (equal (tinted) (list (core:rendered-rectangle run path :row 1)))
            "the row that is selected")
        (press run "Space")
        (ok (= (length (tinted)) 2) "Space on the first row selects that one too")))))

(deftest-parametrize a-ring-is-not-cut
    ((kind) (:listbox) (:tree) (:table))
  (testing (string-downcase kind)
    ;; the pane has no room round the rows
    (let* ((run (start (window-of (ui:scroll (list (rows-node kind)) :key "pane"))))
           (path '("main" "pane" "rows")))
      (press run "Tab")
      (ok (equal (core:rendered-focus run) path))
      (ok (member (core:rendered-rectangle run path) (rings run) :test #'equal)
          "just inside the edge of the box"))))

(deftest the-bar-of-a-split-shows-the-focus
  (let ((run (split-model)))
    (ok (null (rings run)))
    (press run "Tab")
    (ok (equal (core:rendered-focus run) '("main" "s")))
    (destructuring-bind (x y width height) (core:rendered-rectangle run '("main" "s") :divider)
      (let ((reach (+ (token :focus-width) (token :focus-offset))))
        (ok (equal (rings run) (list (list (- x reach) y (+ width reach reach) height)))
            "along the bar, and not beyond its ends")))))

(deftest every-export-is-documented
  (do-external-symbols (symbol :ui-backend-rendered)
    (ok (or (documentation symbol 'function) (documentation symbol 'type)
            (documentation symbol 'variable))
        (string symbol))))

;;; ---- secrets (ui-backend-impeller#1) ----

(defparameter *marks* (make-string 8 :initial-element (code-char #x2022))
  "What a secret shows where its length must not be told.")

(defparameter *short-secret* "hunter2")
(defparameter *long-secret*
  (format nil "hunter2 and a good deal more of it than that~%on two lines"))

(defun secret-options (secret)
  (list :key "s" :a11y (when secret '(:secret t))))

(defun shown-secret (kind text &optional (secret t))
  "A node of KIND, key \"s\", that shows TEXT."
  (flet ((make (function &rest arguments)
           (apply function (append arguments (secret-options secret)))))
    (ecase kind
      (:text (make #'ui:text text))
      (:heading (make #'ui:heading text))
      (:link (make #'ui:link text :href "#x"))
      (:badge (make #'ui:badge text))
      (:code-block (make #'ui:code-block text))
      (:alert (make #'ui:alert text :title "Title"))
      (:progress (make #'ui:progress :label text :value (/ 1 (length text))))
      (:kv-list (make #'ui:kv-list (list (cons "Key" text))))
      (:table (make #'ui:table (list (list text)) (list (canvas:column "C" #'first :name "c"))))
      (:icon (make #'ui:icon "no-such-icon" :label text))
      (:image (make #'ui:image "no-such-image" :alt text)))))

(defun with-neighbours (node)
  "NODE, key \"s\", with one text at its right and one below; what floats is the window's."
  (let ((right (ui:text "Right" :key "right")) (below (ui:text "Below" :key "below")))
    (if (typep node '(or ui:alert ui:file-chooser))
        (window-of right below node)
        (window-of (ui:stack (list node right) :direction :horizontal :key "row") below))))

(defun secret-path (kind)
  "Where WITH-NEIGHBOURS puts a node of KIND."
  (of (if (eq kind :file-chooser) '("s") '("row" "s"))))

(deftest-parametrize a-secret-text-is-eight-marks
    ((kind) :ids ("text" "heading" "link" "badge" "code-block" "alert" "progress" "kv-list"
                  "table" "icon" "image")
     (:text) (:heading) (:link) (:badge) (:code-block) (:alert) (:progress) (:kv-list)
     (:table) (:icon) (:image))
  (let ((run (start (with-neighbours (shown-secret kind *short-secret*))))
        (other (start (with-neighbours (shown-secret kind *long-secret*)))))
    (ok (shows-p (start (with-neighbours (shown-secret kind *short-secret* nil))) "hunter2")
        "without the mark it is read")
    (ok (not (shows-p run "hunter2")))
    (ok (member *marks* (texts (picture run)) :test #'equal))
    (ok (equal (picture run) (picture other)) "neither it nor its neighbours tell the length")
    (ok (equal (core:rendered-damage run) (core:rendered-damage other)))
    (ok (equal (core:rendered-layout-report run) (core:rendered-layout-report other)))))

(deftest the-title-of-a-secret-alert-stays
  (let ((run (start (window-of (shown-secret :alert "hunter2")))))
    (ok (shows-p run "Title"))
    (ok (shows-p run *marks*))))

(deftest a-secret-widget-without-a-run
  (ok (equal (list *marks*)
             (texts (draw :badge '(:text "hunter2" :a11y (:secret t)) '() '(0 0 100 18))))))

(deftest a-secret-row-and-a-secret-tooltip
  (let ((run (start (window-of (ui:listbox (list (ui:option "plain" :key "p")
                                                 (ui:option "hunter2" :key "s" :a11y '(:secret t)))
                                           :key "l")
                               (ui:tree (list (ui:tree-item "hunter2" '() :key "i" :a11y '(:secret t)))
                                        :key "tree")
                               (ui:button "B" :key "b" :tooltip "hunter2" :a11y '(:secret t))))))
    (multiple-value-bind (x y) (centre run (of '("b")))
      (input run :pointer-move :x x :y y)
      (advance run 2))
    (ok (shows-p run "plain"))
    (ok (not (shows-p run "hunter2")))
    (ok (= 3 (count *marks* (texts (picture run)) :test #'equal)) "two rows and the tooltip")))

(defun secret-field (kind text)
  "A field of KIND, key \"s\", that holds TEXT, or nothing for NIL."
  (flet ((make (function &rest arguments)
           (apply function (append arguments (secret-options t)))))
    (ecase kind
      (:text-input (make #'ui:text-input "n" :label "L" :value text :placeholder "Holder"))
      (:textarea (make #'ui:textarea "n" :label "L" :value text :rows 3))
      (:number-input (make #'ui:number-input "n" :label "L" :value text))
      (:date-input (make #'ui:date-input "n" :label "L" :value text))
      (:select-input (make #'ui:select-input "n" (list (cons "k" (or text "")))
                           :label "L" :value (and text "k")))
      (:combobox (make #'ui:combobox "n" (list (ui:option "one" :key "o")) :label "L" :text text))
      (:file-chooser (make #'ui:file-chooser :directory text :on-choose :chosen)))))

(defparameter *many-lines*
  (format nil "~{~A~%~}" (loop for index below 30 collect (format nil "hunter~D" index))))

(deftest-parametrize a-capture-does-not-tell-the-length
    ((kind text) :ids ("text-input" "textarea" "number-input" "date-input" "select-input"
                       "combobox" "file-chooser")
     (:text-input "hunter2") (:textarea nil) (:number-input "1234567")
     (:date-input "2026-12-26") (:select-input "hunter2") (:combobox "hunter2")
     (:file-chooser "/hunter2"))
  (flet ((captured (text &optional select)
           (let ((run (start (with-neighbours (secret-field kind text))))
                 (path (secret-path kind)))
             (press run "Tab" "Shift+Tab")
             (when select (press run "Ctrl+a"))
             (core:rendered-damage run)
             (flet ((standing ()
                      (list (picture run) (core:rendered-counts run)
                            (core:rendered-text-selection run path)
                            (core:rendered-scroll run path) (core:rendered-focus run))))
               (let* ((before (standing)) (capture (core:rendered-draw-list run nil t)))
                 (ok (equal before (standing)) "the screen is as it was")
                 (ok (null (core:rendered-damage run)))
                 capture)))))
    (let* ((text (or text *many-lines*)) (capture (captured text)))
      (ok (= 1 (count *marks* (texts capture) :test #'equal)))
      (ok (equal capture (captured text t)) "no selection")
      (ok (equal capture (captured "7")) "no length")
      (ok (equal capture (captured nil)) "not even whether there is any"))))

(deftest-parametrize the-person-sees-a-mark-a-character
    ((kind text) :ids ("text-input" "number-input" "date-input" "select-input" "combobox")
     (:text-input "hunter2") (:number-input "123") (:date-input "2026-12-26")
     (:select-input "hunter2") (:combobox "hunter2"))
  (let ((run (start (window-of (secret-field kind text)))))
    (ok (not (shows-p run text)))
    (ok (member (make-string (length text) :initial-element (code-char #x2022))
                (texts (picture run)) :test #'equal))))

(deftest an-open-list-of-a-secret-in-a-capture
  (let ((run (start (window-of (ui:select-input "n" (many-options 40)
                                                :key "s" :a11y '(:secret t))))))
    (click run (of '("s")) :part :arrow)
    (let ((opened (core:rendered-draw-list run nil t)))
      (apply #'press run (loop repeat 30 collect "ArrowDown"))
      (ok (not (equal opened (picture run))) "the person sees where the keys are")
      (ok (equal opened (core:rendered-draw-list run nil t)) "a capture does not"))))

(deftest a-capture-of-what-is-no-secret
  (let ((run (start (window-of (ui:text-input "n" :key "n" :value "plain")))))
    (press run "Ctrl+a")
    (ok (equal (picture run) (core:rendered-draw-list run nil t)))))

(deftest-parametrize a-secret-is-not-taken-out
    ((kind text) :ids ("text-input" "textarea" "number-input" "date-input" "combobox")
     (:text-input "hunter2") (:textarea "hunter2") (:number-input "1234567")
     (:date-input "2026-12-26") (:combobox "hunter2"))
  (let* ((host (core:make-recording-host))
         (program (window-of (secret-field kind text)))
         (run (start program :host host))
         (path (of '("s"))))
    (destructuring-bind (x y width height) (core:rendered-rectangle run path :text)
      (let ((middle (+ y (/ (min height 20) 2))))
        (input run :pointer-down :x (+ x 1) :y middle :button :left :clicks 1)
        (input run :pointer-move :x (+ x (/ width 2)) :y middle)
        (input run :pointer-up :x (+ x (/ width 2)) :y middle :button :left :clicks 1)))
    (press run "Ctrl+c" "Ctrl+x")
    (press run "Ctrl+a")
    (let ((selection (core:rendered-text-selection run path)))
      (ok (/= (car selection) (cdr selection)) "something is selected"))
    (press run "Ctrl+c" "Ctrl+x")
    (ok (null (core:host-clipboard-text host)))
    (ok (notany (lambda (call) (eq (first call) :clipboard)) (core:recording-host-calls host)))
    (ok (null (program-log program)) "nothing is cut")))

(deftest an-explanation-has-no-secret
  (dolist (kind '(:text-input :textarea :number-input :combobox :select-input))
    (let* ((run (start (window-of (secret-field kind "1234567")))) (path (of '("s"))))
      (multiple-value-bind (x y) (centre run path :control)
        (dolist (event (list (list :pointer-down :x x :y y :button :left :clicks 1)
                             '(:key :chord "Ctrl+c") '(:key :chord "Ctrl+x")
                             '(:key :chord "ArrowDown")))
          (ok (not (search "1234567" (prin1-to-string (core:rendered-explain run event))))
              (format nil "~A ~A" kind event)))))))

(deftest a-secret-path-is-chosen-as-it-is
  (let ((run (start (window-of (secret-field :file-chooser "/hunter2")))))
    (ok (not (shows-p run "hunter2")))
    (ok (equal (list (list (of '("s")) :choose '("/hunter2")))
               (click run (of '("s")) :part :choose)))))
