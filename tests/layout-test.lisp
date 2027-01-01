(in-package #:ui-backend-rendered/tests)

;;; Rectangles of small trees in a 400 by 300 window with the fixed measurer, at four
;;; scales; menus, overlays, scrolling, resizing, an impossible layout; what is drawn
;;; again and what is not.

(defun column ()
  (window-of (ui:heading "Title" :level 1 :key "title")
             (ui:button "Go" :key "go")
             (ui:text "Hi" :key "hi")))

(defun row ()
  (window-of (ui:stack (list (ui:text "ab" :key "a") (ui:button "Go" :key "go"))
                       :direction :horizontal :key "r")))

(defun three-cells ()
  (window-of (ui:grid (list (ui:text "a" :key "a") (ui:text "b" :key "b") (ui:text "c" :key "c"))
                      :columns 2 :key "g")))

(defun one-card ()
  (window-of (ui:card (list (ui:text "a" :key "a")) :title "T" :key "card")))

(defun two-fields ()
  (window-of (ui:form (list (ui:text-input "name" :label "Name" :key "name")
                            (ui:text-input "email" :label "Email" :key "email"))
                      :key "form")))

(defun one-tab ()
  (window-of (ui:tabs '(("x" . "X")) :active "x" :content (ui:text "a" :key "a") :key "tabs")))

(defun two-panes ()
  (window-of (ui:split (list (ui:text "a" :key "a") (ui:text "b" :key "b"))
                       :position 30 :on-change :split :key "split")))

(deftest-parametrize a-tree-is-laid-out
    ((title make scale expected)
     ("column" #'column 1
      '((("title") (20 20 360 23)) (("go") (20 55 39 28)) (("hi") (20 95 360 20))))
     ("column at 5/4" #'column 5/4
      '((("title") (20 20 360 112/5)) (("go") (20 272/5 196/5 28))
        (("hi") (20 472/5 360 20))))
     ("column at 3/2" #'column 3/2
      '((("title") (20 20 360 68/3)) (("go") (20 164/3 40 28)) (("hi") (20 284/3 360 20))))
     ("column at 2" #'column 2
      '((("title") (20 20 360 45/2)) (("go") (20 109/2 39 28))
        (("hi") (20 189/2 360 39/2))))
     ("row: one line of text" #'row 1
      '((("r") (20 20 360 28)) (("r" "a") (20 24 13 20)) (("r" "go") (45 20 39 28))))
     ("row at 5/4" #'row 5/4
      '((("r" "a") (20 24 68/5 20)) (("r" "go") (228/5 20 196/5 28))))
     ("grid" #'three-cells 1
      '((("g" "a") (20 20 174 20)) (("g" "b") (206 20 174 20)) (("g" "c") (20 52 174 20))))
     ("grid at 5/4" #'three-cells 5/4
      '((("g" "a") (20 20 872/5 20)) (("g" "b") (1032/5 20 868/5 20))))
     ("card" #'one-card 1
      '((("card") (20 20 360 75)) (("card" "a") (35 60 330 20))))
     ("card at 3/2" #'one-card 3/2
      '((("card") (20 20 360 76)) (("card" "a") (106/3 182/3 988/3 20))))
     ("form: the labels in a column" #'two-fields 1
      '((("form") (20 20 360 68)) (("form" "name") (20 20 360 28))
        (("form" "email") (20 60 360 28)) (("form" "name") (66 20 314 28) :control)
        (("form" "email") (20 60 30 28) :label)))
     ("form at 5/4" #'two-fields 5/4
      '((("form" "name") (332/5 20 1568/5 28) :control)
        (("form" "email") (20 60 152/5 28) :label)))
     ("tabs" #'one-tab 1
      '((("tabs") (20 20 360 75)) (("tabs" "a") (20 63 360 20))))
     ("tabs at 3/2" #'one-tab 3/2
      '((("tabs") (20 20 360 226/3)) (("tabs" "a") (20 190/3 360 20))))
     ("split: it fills the window" #'two-panes 1
      '((("split") (20 20 360 260)) (("split" "a") (32 30 83 20))
        (("split" "b") (142 30 226 20)) (("split") (127 20 3 260) :divider)))
     ("split at 2" #'two-panes 2
      '((("split" "a") (32 30 83 39/2)) (("split" "b") (142 30 226 39/2)))))
  (testing title
    (let ((run (start (funcall make) :scale scale)))
      (loop for (path rectangle part) in expected
            do (ok (equal (core:rendered-rectangle run (cons "main" path) (or part :self))
                          rectangle)
                   (format nil "~S ~@[~A~]" path part)))
      (ok (null (core:rendered-layout-report run)) "feasible"))))

;;; ---- texts of one row ----

(defun drawn-baseline (run string)
  "How far down the window the baseline of the first line of STRING is drawn."
  (destructuring-bind (string x y style &optional width)
      (rest (find string (ops :text (picture run)) :key #'second :test #'equal))
    (declare (ignore x))
    (canvas:with-text-layout (layout (canvas:make-fixed-measurer) string style width)
      (+ y (canvas:text-layout-baseline layout)))))

(defun many-children ()
  "Widgets of different heights and font sizes, each with a text."
  (list (ui:link "Docs" :key "docs")
        (ui:button "Info" :key "info")
        (ui:text "Saved" :key "saved")
        (ui:icon "save" :label "Icon" :key "icon")
        (ui:text-input "field" :label "Find" :value "typed" :key "field")
        (ui:select-input "select" '("chosen") :value "chosen" :key "select")
        (ui:separator :orientation :vertical :key "line")
        (ui:heading "Large" :level 1 :key "large")
        (ui:heading "Small" :level 3 :key "small")
        (ui:checkbox "check" :label "Check" :key "check")
        (ui:badge "Badge" :key "badge")))

(defparameter *row-texts*
  '("Docs" "Info" "Saved" "Icon" "typed" "chosen" "Large" "Small" "Check" "Badge"))

(defun apart (run strings)
  "The largest difference between the baselines of STRINGS."
  (let ((lines (loop for string in strings collect (drawn-baseline run string))))
    (- (reduce #'max lines) (reduce #'min lines))))

(deftest-parametrize the-texts-of-a-row-are-on-one-line
    ((title make scale)
     ("toolbar" (lambda (children) (ui:toolbar children :key "r")) 1)
     ("toolbar at 5/4" (lambda (children) (ui:toolbar children :key "r")) 5/4)
     ("toolbar at 2" (lambda (children) (ui:toolbar children :key "r")) 2)
     ("stack" (lambda (children) (ui:stack children :direction :horizontal :key "r")) 1)
     ("status bar" (lambda (children) (ui:status-bar children :key "r")) 1)
     ("row in a toolbar"
      (lambda (children)
        (ui:toolbar (list (first children)
                          (ui:stack (rest children) :direction :horizontal :key "in"))
                    :key "r"))
      1))
  (testing title
    (let ((run (start (window-of (funcall make (many-children))) :width 1200 :scale scale)))
      (ok (<= (apart run '("Docs" "Info" "Saved" "Icon")) 0) "one font, one line")
      ;; each text begins on a pixel, so another font may be half a pixel off either way
      (ok (<= (apart run *row-texts*) (/ scale)) "other fonts to the pixel")
      (ok (null (core:rendered-layout-report run)) "feasible"))))

(defun no-higher-than-p (run inner outer)
  (destructuring-bind ((y height) (top room))
      (loop for path in (list inner outer)
            collect (destructuring-bind (x y width height)
                        (core:rendered-rectangle run (cons "main" path))
                      (declare (ignore x width))
                      (list y height)))
    (<= top y (+ y height) (+ top room))))

(deftest a-row-with-something-taller
  (let ((run (start (window-of (ui:stack (list (ui:image "a.png" :alt "A" :width 40 :height 80 :key "image")
                                               (ui:button "Info" :key "info")
                                               (ui:link "Docs" :key "docs"))
                                         :direction :horizontal :key "r")))))
    (ok (zerop (apart run '("Info" "Docs"))) "the texts are on one line")
    (ok (equal (core:rendered-rectangle run '("main" "r" "image")) '(20 20 40 80)))
    (ok (equal (core:rendered-rectangle run '("main" "r" "info")) '(72 46 52 28))
        "which is in the middle")))

(deftest a-row-with-a-text-of-several-lines
  (let* ((long "many words that are far too long for one line of this window, so they wrap")
         (run (start (window-of (ui:stack (list (ui:button "Info" :key "info")
                                                (ui:text long :key "long"))
                                          :direction :horizontal :key "r"))
                     :width 200)))
    (ok (< 40 (fourth (core:rendered-rectangle run '("main" "r" "long")))) "it wraps")
    (ok (zerop (apart run (list "Info" long))) "its first line is the row's")
    (ok (equal (subseq (core:rendered-rectangle run '("main" "r" "info")) 0 2) '(20 20))
        "and the row no higher than it must be")
    (ok (no-higher-than-p run '("r" "long") '("r")))))

(deftest a-row-with-a-label-above-a-field
  (let ((run (start (window-of (ui:stack (list (ui:text-input "q" :label "Find" :value "typed" :key "q")
                                               (ui:button "Go" :key "go"))
                                         :direction :horizontal :key "r")))))
    (ok (zerop (apart run '("typed" "Go"))) "the button goes with the field, not with its label")))

(deftest a-scroll-child-fills-the-window
  (let ((run (start (window-of (ui:text "a" :key "t")
                               (ui:scroll (loop for i below 40
                                                collect (ui:text (format nil "line ~D" i)
                                                                 :key (format nil "~D" i)))
                                          :key "s")))))
    (ok (equal (core:rendered-rectangle run '("main" "s")) '(20 52 360 228)))
    (ok (equal (core:rendered-scroll run '("main")) '(0 0)))
    (input run :wheel :x 100 :y 100 :dx 0 :dy 48)
    (ok (equal (core:rendered-scroll run '("main" "s")) '(0 48)) "the wheel scrolls it")
    (ok (equal (core:rendered-scroll run '("main")) '(0 0)) "and not the window")))

(deftest a-dialog-is-in-the-middle
  ;; half the window wide, or its natural width
  (let ((run (start (window-of (ui:dialog (list (ui:text "hi" :key "a")) :title "D" :key "d")))))
    (ok (equal (core:rendered-rectangle run '("main" "d")) '(100 109 200 82)))
    (ok (equal (core:rendered-rectangle run '("main" "d" "a")) '(117 154 166 20)))))

(deftest a-menu-bar-is-on-top
  (let ((run (start (window-of
                     (ui:menu-bar (list (ui:menu "File" (list (ui:menu-item "Open" :key "open"))
                                                 :key "file"))
                                  :key "bar")
                     (ui:text "a" :key "a")))))
    (ok (equal (core:rendered-rectangle run '("main" "bar")) '(0 0 400 33)))
    (ok (equal (core:rendered-rectangle run '("main" "bar" "file")) '(2 2 50 28)))
    (ok (equal (core:rendered-rectangle run '("main" "a")) '(20 53 360 20)))
    (ok (null (core:rendered-rectangle run '("main" "bar" "file" "open"))) "closed")
    (click run '("main" "bar" "file"))
    (ok (equal (core:rendered-rectangle run '("main" "bar" "file") :list) '(2 30 60 38)))
    (ok (equal (core:rendered-rectangle run '("main" "bar" "file" "open")) '(7 35 50 28)))))

(deftest what-is-not-shown-has-no-rectangle
  (let ((run (start (window-of (ui:text "a" :key "a" :visible nil)
                               (ui:details "More" (list (ui:text "b" :key "b")) :key "d")
                               (ui:text "c" :key "c")))))
    (ok (null (core:rendered-rectangle run '("main" "a"))))
    (ok (null (core:rendered-rectangle run '("main" "d" "b"))))
    (ok (null (core:rendered-rectangle run '("main" "nobody"))))
    (ok (equal (core:rendered-rectangle run '("main" "c")) '(20 70 360 20))
        "and takes no room: a closed details is 38 high")))

(deftest a-window-is-resized
  (let* ((program (program (lambda (model)
                             (declare (ignore model))
                             (ui:window (list (ui:text "a" :key "a"))
                                        :key "main" :title "T" :on-resize :resized))))
         (run (start program)))
    (ok (equal (input run :resize :width 500 :height 200) '((("main") :resize 500 200))))
    (ok (equal (program-log program) '((:resized 500 200))))
    (ok (equal (core:rendered-rectangle run '("main" "a")) '(20 20 460 20)))
    (ok (null (input run :resize :width 500 :height 200)) "the same size is no event")))

(deftest the-scale-changes
  (let ((run (start (column))))
    (ok (null (input run :scale :scale 2)) "no event")
    (ok (equal (core:rendered-rectangle run '("main" "go")) '(20 109/2 39 28)))))

(deftest an-impossible-layout-is-data
  (let ((run (start (column))))
    (input run :resize :width 10 :height 10)
    (ok (equal (core:rendered-rectangle run '("main" "go")) '(20 55 39 28))
        "the last rectangles stay")
    (ok (core:rendered-layout-report run) "and there is a report")
    (ok (canvas:validate-draw-list (picture run)))
    (input run :resize :width 400 :height 300)
    (ok (null (core:rendered-layout-report run)))))

(defun long-page ()
  (window-of (ui:stack (loop for i below 30
                             collect (ui:button (format nil "b~2,'0D" i) :key (format nil "~D" i)))
                       :key "s")))

(deftest the-window-scrolls
  ;; 30 buttons of 28 and 29 gaps of 12 inside a padding of 20: 1228 high
  (let* ((run (start (long-page)))
         (at (lambda () (second (core:rendered-scroll run '("main"))))))
    (ok (eql (funcall at) 0))
    (input run :wheel :x 200 :y 100 :dx 0 :dy 48)
    (ok (eql (funcall at) 48))
    (input run :wheel :x 200 :y 100 :dx 0 :dy -100)
    (ok (eql (funcall at) 0) "not above the start")
    (input run :wheel :x 200 :y 100 :dx 0 :dy 5000)
    (ok (eql (funcall at) 928) "not below the end")
    (press run "Home")
    (ok (eql (funcall at) 0))
    (press run "PageDown")
    (ok (eql (funcall at) 280) "a page is the viewport less one line")
    (press run "PageUp" "ArrowDown")
    (ok (eql (funcall at) 20) "a line")
    (press run "End")
    (ok (eql (funcall at) 928))
    (ok (equal (core:rendered-focus run) '("main" "s" "0")) "scrolling leaves the focus")
    (ok (equal (core:rendered-rectangle run '("main" "s" "0")) '(20 -908 46 28))
        "a rectangle is not clipped")))

(deftest the-focus-is-brought-into-view
  (let ((run (start (long-page))))
    (loop repeat 9 do (press run "Tab"))
    ;; button 9 ends at 20 + 9 * 40 + 28 = 408: the smallest move shows it
    (ok (equal (core:rendered-focus run) '("main" "s" "9")))
    (ok (equal (core:rendered-scroll run '("main")) '(0 108)))
    (press run "Shift+Tab")
    (ok (equal (core:rendered-scroll run '("main")) '(0 108)) "it is in view: no move")))

(deftest the-scroll-bar
  (let* ((run (start (long-page)))
         (thumb (core:rendered-rectangle run '("main") :scroll-thumb)))
    (ok (equal (core:rendered-rectangle run '("main") :track) '(394 0 6 300)))
    (ok (equal thumb '(394 0 6 73)) "300 * 300 / 1228, on the grid")
    (input run :pointer-down :x 397 :y 40 :button :left :clicks 1)
    (input run :pointer-move :x 397 :y 150)
    ;; 110 of the 227 the thumb can move, of 928
    (ok (equal (core:rendered-scroll run '("main")) '(0 450)))
    (input run :pointer-up :x 397 :y 150 :button :left :clicks 1)
    (input run :pointer-move :x 397 :y 200)
    (ok (equal (core:rendered-scroll run '("main")) '(0 450)) "released")
    (input run :pointer-down :x 397 :y 295 :button :left :clicks 1)
    (ok (equal (core:rendered-scroll run '("main")) '(0 730)) "the track: a page")))

(deftest offsets-are-kept-for-another-view
  (let ((run (start (long-page))))
    (input run :wheel :x 200 :y 100 :dx 0 :dy 48)
    (ok (equal (ui:ui-restoration run :display) '((("main") :scroll (0 48)))))
    (let ((again (start-on (make-backend) (long-page)
                           :restoration (list (cons :display (ui:ui-restoration run :display))))))
      (ok (equal (core:rendered-scroll again '("main")) '(0 48))))))

(deftest only-what-changed-is-drawn-again
  (let* ((program (program (lambda (n)
                             (ui:window (cons (ui:text (format nil "n=~D" n) :key "n")
                                              (loop for i below 10
                                                    collect (ui:button "Go" :key (format nil "~D" i))))
                                        :key "main" :title "T"))
                           :init 0
                           :update (lambda (n message) (declare (ignore message)) (1+ n))))
         (run (start program)))
    (picture run)
    (core:rendered-damage run)
    (let ((before (core:rendered-counts run)))
      (ui:ui-send :next run)
      (ui:ui-run-step run)
      (ok (shows-p run "n=1"))
      (let ((after (core:rendered-counts run)))
        (ok (= (- (getf after :pictures) (getf before :pictures)) 1) "one picture")
        (ok (= (getf after :layouts) (getf before :layouts))
            "a text of the same size is no new layout")))
    (ok (equal (core:rendered-damage run) '((20 20 360 20))) "its rectangle")
    (ok (null (core:rendered-damage run)) "taken once")))

(defun in-the-dark (program &rest options)
  "PROGRAM started in the light and switched to the dark, the same started in the dark, and how
many layouts the switch took."
  (let* ((run (apply #'start (funcall program) options))
         (before (progn (picture run) (getf (core:rendered-counts run) :layouts))))
    (input run :appearance :appearance :dark)
    (values run (apply #'start (funcall program) :scheme :dark options)
            (- (getf (core:rendered-counts run) :layouts) before))))

(defun every-rectangle (run)
  (loop for key in '("toolbar" "field" "area" "list" "table")
        collect (core:rendered-rectangle run (list "main" key))))

(defun many-kinds ()
  (window-of (ui:toolbar (many-children) :key "toolbar")
             (ui:text-input "field" :label "Name" :value "Ada" :key "field")
             (ui:textarea "area" :value "one two three four five six seven eight nine ten" :key "area")
             (ui:listbox (list (ui:option "One" :key "1")) :key "list")
             (ui:table '(("Ada" 36)) (list (canvas:column "Name" #'first :name "n")
                                           (canvas:column "Age" #'second :name "a"))
                       :key "table")))

(deftest another-scheme-is-no-new-layout
  (multiple-value-bind (run dark layouts) (in-the-dark #'many-kinds)
    (ok (zerop layouts))
    (ok (equal (every-rectangle run) (every-rectangle dark)))
    (ok (equal (picture run) (picture dark)) "the picture of a run that began in the dark")
    (ok (core:rendered-damage run) "and it is to be drawn")
    (let ((layouts (getf (core:rendered-counts run) :layouts)))
      (input run :appearance :appearance :light)
      (ok (= layouts (getf (core:rendered-counts run) :layouts)) "nor is the way back")
      (ok (equal (picture run) (picture (start (many-kinds))))))))

(deftest a-theme-with-other-sizes-in-the-dark
  (let ((theme (canvas:derive-theme
                canvas:*default-theme*
                :tokens (list (canvas:make-theme-token :control :length 28 40)))))
    (multiple-value-bind (run dark layouts) (in-the-dark #'many-kinds :theme theme)
      (ok (= layouts 1) "is laid out anew")
      (ok (equal (every-rectangle run) (every-rectangle dark)))
      (ok (equal (picture run) (picture dark))))))

(deftest a-choose-can-ask-for-a-width
  (let* ((program (program
                   (lambda (model)
                     (declare (ignore model))
                     (ui:window (list (ui:choose
                                       (list (ui:alternative (ui:text "wide") :when '(:wide 1)
                                                                              :name :wide)
                                             (ui:alternative (ui:text "narrow") :name :narrow))
                                       :key "c"))
                                :key "main" :title "T"))))
         (run (start-on (make-backend) program
                        :view-rules '((logic:rule (:wide 1)
                                       :- (:node-fact :display "main" :width ?w)
                                       (>= ?w 300))))))
    (ui:ui-run-step run)
    (ok (shows-p run "wide"))
    (ok (= (length (ui:ui-node-facts run)) 1) "only the fact a choose depends on")
    (input run :resize :width 200 :height 300)
    (ui:ui-run-step run)
    (ok (shows-p run "narrow"))))
