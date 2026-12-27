(in-package #:ui-backend-rendered/tests)

;;; What every widget draws in every state, frozen in goldens.sexp. The leaves DRAW-TEST has
;;; lists for are not repeated. These lists say what was drawn when they were written, not
;;; that it was right: read the difference before you keep it. After a wanted change:
;;;   (ui-backend-rendered/tests::write-goldens)

(defparameter +more-columns+
  '((:header "Name" :name "name" :sortable t :align nil)
    (:header "Age" :name "age" :sortable t :align :end)))

(defparameter +tree-items+
  '(("In" 1 t :key "in") ("New" 2 nil :key "new") ("Old" 2 nil :key "old" :leaf t)))

(defparameter +small-cases+
  ;; (KIND NAME PROPS RECTANGLE STATES MORE-STATES...): one case for STATES, and one for
  ;; STATES with each of MORE-STATES. A row with no name also is :DISABLED and :BUSY.
  (let ((two '(("a" . "Red") ("b" . "Blue"))))
    `((:window "" () (0 0 60 40) ())
      (:window "scrolled" () (0 0 60 40) (:extent (60 80) :viewport (0 0 60 40) :scroll (0 20))
               (:hover (:scroll-thumb)) (:pressed (:scroll-thumb)))
      ;; texts
      (:text "" (:string "Hi") (10 20 30 20) ())
      (:text "wrapped" (:string "Hi you") (10 20 20 40) ())
      (:text "secret" (:string "Hi" :a11y (:secret t)) (10 20 60 20) ())
      (:heading "" (:text "Top" :level 1) (10 20 40 23) ())
      (:heading "2" (:text "Top" :level 2) (10 20 40 20) ())
      (:heading "3" (:text "Top" :level 3) (10 20 40 17) ())
      (:heading "4" (:text "Top" :level 4) (10 20 40 16) ())
      (:heading "cut" (:text "Top" :level 1) (10 20 20 23) ())
      (:link "" (:label "Docs") (10 20 26 20) () (:hover t) (:pressed t) (:focused t))
      (:badge "plain" (:text "new") (10 20 33 18) ())
      (:badge "info" (:text "new" :status :info) (10 20 33 18) ())
      (:badge "warn" (:text "new" :status :warn) (10 20 33 18) ())
      (:badge "error" (:text "new" :status :error) (10 20 33 18) ())
      (:separator "vertical" (:orientation :vertical) (10 20 25 40) ())
      (:menu-separator "" () (10 20 60 9) ())
      (:kv-list "" (:pairs (("a" . "1") ("key" . "2"))) (10 20 60 44) ())
      (:code-block "" ,(list :text (format nil "ab~%cd")) (10 20 60 60) ())
      (:code-block "scrolled" ,(list :text (format nil "abcdefgh~%cd~%ef")) (10 20 60 50)
                   (:scroll (10 20)))
      ;; pictures: "a.png" is one, nothing else is
      (:image "" (:source "a.png" :alt "X") (10 20 60 40) ())
      (:image "missing" (:source "b.png" :alt "X") (10 20 60 40) ())
      (:icon "" (:name "a.png" :label "Save") (10 20 17 20) ())
      (:icon "with a label" (:name "b.png" :label "Save") (10 20 26 20) ())
      (:icon "with a name" (:name "save") (10 20 26 20) ())
      ;; buttons
      (:button "pressed" (:label "Go") (10 20 39 28) (:pressed t))
      (:button "off" (:label "Go") (10 20 39 28) (:disabled t :hover t) (:pressed t) (:focused t))
      (:button "cut" (:label "Long") (10 20 39 28) ())
      (:button "primary" (:label "Go") (10 20 39 28) (:primary t) (:hover t) (:pressed t)
               (:focused t) (:disabled t))
      (:button "in a toolbar" (:label "Go") (10 20 39 28) (:toolbar t) (:hover t) (:pressed t)
               (:focused t) (:disabled t))
      (:submit-button "pressed" (:label "Go") (10 20 39 28) (:pressed t))
      ;; choices
      (:checkbox "mixed" (:label "OK" :checked :mixed) (10 20 36 20) () (:hover t) (:pressed t)
                 (:focused t) (:disabled t))
      (:checkbox "invalid" (:label "OK" :error "Bad") (10 20 60 42) () (:focused t))
      (:checkbox "with a hint" (:label "OK" :description "Why") (10 20 60 42) ())
      (:checkbox "in a form" (:label "OK") (10 20 90 20) (:label-width 30))
      (:switch "off" (:label "OK") (10 20 36 20) () (:hover t) (:pressed t) (:focused t)
               (:disabled t))
      (:switch "on" (:label "OK" :checked t) (10 20 36 20) (:hover t))
      (:radio-group "plain" (:name "r" :options ,two) (10 20 80 78) () (:focused (:option 0)))
      (:radio-group "invalid" (:name "r" :options ,two :value "b" :error "Bad") (10 20 80 100)
                    ())
      ;; values
      (:progress "unknown" (:label "Wait") (10 20 90 28) ())
      (:progress "full" (:value 10 :max 10) (10 20 90 6) ())
      (:slider "labelled" (:label "Size" :value 10 :min 0 :max 10) (10 20 90 36) ()
               (:focused t))
      (:slider "invalid" (:value 0 :min 0 :max 10 :error "Bad") (10 20 90 36) ())
      (:slider "in a form" (:label "Size" :value 5 :min 0 :max 10) (10 20 120 28)
               (:label-width 30))
      ;; fields
      (:text-input "plain" (:value "Ada") (10 20 80 28) (:disabled t :focused t))
      (:text-input "empty" (:value "" :placeholder "name") (10 20 80 28) ()
                   (:focused t :caret 0))
      (:text-input "with a hint" (:label "Name" :value "Ada" :description "Why") (10 20 80 72) ())
      (:text-input "in a form" (:label "Name" :value "Ada") (10 20 126 28) (:label-width 30))
      (:text-input "too long" (:value "Ada Lovelace") (10 20 60 28) ()
                   (:focused t :caret 12))
      (:text-input "invalid" (:value "Ada" :error "Bad") (10 20 80 50) (:hover t)
                   (:focused t :caret 3))
      (:text-input "read-only" (:value "Ada" :read-only t) (10 20 80 28) (:hover t)
                   (:focused t :caret 3))
      (:text-input "secret" (:value "Ada" :a11y (:secret t)) (10 20 80 28) ()
                   (:focused t :caret 3))
      (:textarea "" ,(list :value (format nil "one~%two") :rows 2) (10 20 80 54) () (:hover t)
                 (:pressed t) (:focused t :caret 5) (:focused t :caret 5 :selection (1 . 5)))
      (:textarea "empty" (:value "" :placeholder "name" :rows 2) (10 20 80 54) ())
      (:textarea "scrolled" ,(list :value (format nil "a~%b~%c") :rows 2) (10 20 80 54)
                 (:scroll (0 18)))
      (:textarea "read-only" (:value "one" :rows 2 :read-only t) (10 20 80 54) ())
      (:textarea "invalid" (:value "one" :rows 2 :error "Bad") (10 20 80 76) ())
      (:number-input "" (:value "3") (10 20 80 28) () (:hover t) (:hover (:up)) (:pressed (:down))
                     (:focused t :caret 1))
      (:number-input "read-only" (:value "3" :read-only t) (10 20 80 28) ())
      (:number-input "invalid" (:value "3" :error "Bad") (10 20 80 50) ())
      (:date-input "" (:value "2026-01-31") (10 20 113 28) () (:hover t) (:pressed (:up))
                   (:focused t :caret 10))
      (:date-input "read-only" (:value "2026-01-31" :read-only t) (10 20 113 28) ())
      (:date-input "invalid" (:value "2026-01-31" :error "Bad") (10 20 113 50) ()))))

(defparameter +large-cases+
  ;; rows, containers and what floats; the same shape
  (let ((two '(:options (("a" . "Red") ("b" . "Blue"))))
        (table (list :columns +more-columns+ :rows +rows+))
        (tabs '(:tabs (("a" . "One") ("b" . "Two")) :active "b"))
        (alert '(:title "Delete" :text "Sure?" :buttons (("Yes" . :y) ("No" . :n)))))
    `(,@(loop for kind in '(:select-input :combobox)
              append `((,kind "" (,@two :value "a") (10 20 80 28) () (:hover t) (:pressed t)
                        (:focused t))
                       (,kind "open" (,@two :value "a") (10 20 80 28) (:open t) (:option 1)
                        (:hover (:option 0)) (:pressed (:option 0)))
                       (,kind "empty" (,@two :placeholder "name") (10 20 80 28) ())
                       (,kind "read-only" (,@two :value "a" :read-only t) (10 20 80 28) ())
                       (,kind "invalid" (,@two :value "a" :error "Bad") (10 20 80 50) ())))
      (:select-input "open above" (,@two :value "a") (10 90 80 28) (:open :above))
      (:select-input "open and scrolled" (,@two :value "a") (10 20 80 28)
                     (:open t :list (10 48 80 38) :scroll (0 28)))
      (:select-input "open with an option off" (,@two :off-rows (1)) (10 20 80 28) (:open t))
      (:select-input "open with a missing option" (,@two :total 3) (10 20 80 28) (:open t))
      (:select-input "secret" (,@two :value "a" :a11y (:secret t)) (10 20 80 28) ())
      (:option "" (:label "Red") (10 20 60 24) ())
      (:tree-item "" (:label "Red") (10 20 60 24) ())
      (:listbox "" ,two (10 20 60 50) () (:hover (:row 1)) (:pressed (:row 1)) (:focused (:row 1))
                (:focused t) (:focused (:row 1) :ring-inside t))
      (:listbox "selected" (,@two :label "Size" :selected ("b")) (10 20 60 72) ()
                (:hover (:row 1)) (:focused (:row 1)) (:disabled t))
      (:listbox "scrolled" ,two (10 20 60 38) (:scroll (0 12)) (:hover (:scroll-thumb)))
      (:listbox "with a row off" (,@two :off-rows (1)) (10 20 60 50) () (:disabled t))
      (:listbox "with a missing row" (,@two :total 3) (10 20 60 74) ())
      (:tree "" (:items ,+tree-items+) (10 20 90 72) () (:hover (:row 1)) (:pressed (:row 1))
             (:focused (:row 1)) (:focused t))
      (:tree "selected" (:label "Size" :items ,+tree-items+ :selected ("new")) (10 20 90 94) ())
      (:tree "scrolled" (:items ,+tree-items+) (10 20 90 36) (:scroll (0 36)))
      (:tree "with a row off" (:items ,+tree-items+ :off-rows (1)) (10 20 90 72) ())
      (:table "" ,table (10 20 120 98) () (:hover (:row 1)) (:pressed (:row 1))
              (:focused (:row 1)) (:hover (:header 0)) (:focused (:header 0)))
      (:table "selected" (,@table :selected (1)) (10 20 120 98) ())
      (:table "sorted" (,@table :sort "name") (10 20 120 98) ())
      (:table "sorted down" (,@table :sort "-age") (10 20 120 98) ())
      (:table "empty" (:columns ,+more-columns+ :empty "None") (10 20 120 65) ())
      (:table "scrolled" ,table (10 20 120 65) (:scroll (0 20)))
      (:table "with pages" (,@table :caption "All" :page 1 :page-count 2) (10 20 220 157) ()
              (:hover (:next)) (:pressed (:next)) (:disabled t))
      ;; containers
      (:stack "" () (10 20 60 40) ())
      (:grid "" () (10 20 60 40) ())
      (:form "" () (10 20 60 40) ())
      (:collection "" () (10 20 60 40) ())
      (:collection "with a missing row" () (10 20 60 40) (:missing ((1 (10 40 60 20)))))
      (:card "" (:title "T" :footer "F") (10 20 90 100) ())
      (:card "plain" () (10 20 90 60) ())
      (:fieldset "" (:legend "L") (10 20 90 60) ())
      (:fieldset "plain" () (10 20 90 60) ())
      (:details "" (:summary "More") (10 20 90 38) () (:hover (:summary)) (:pressed (:summary))
                (:focused t))
      (:details "open" (:summary "More" :open t) (10 20 90 70) () (:hover (:summary)))
      (:tabs "with the second one active" ,tabs (10 20 100 60) () (:hover (:tab 1)))
      (:tabs "scrolled" ,tabs (10 20 60 60) (:strip 24))
      (:scroll "" () (10 20 60 40) ())
      (:scroll "labelled" (:label "L") (10 20 60 62)
               (:extent (60 80) :viewport (10 42 60 40) :scroll (0 20)))
      (:scroll "sideways" (:direction :horizontal) (10 20 60 40)
               (:extent (120 40) :viewport (10 20 60 40) :scroll (30 0)))
      (:split "" (:direction :horizontal :position 50) (10 20 81 40) ())
      (:split "resizable" (:direction :horizontal :position 50 :on-change :split) (10 20 83 40)
              () (:hover (:divider)) (:pressed (:divider)) (:focused t))
      (:split "of rows" (:direction :vertical :position 50 :on-change :split) (10 20 60 43)
              () (:focused t))
      (:toolbar "" () (10 20 90 38) ())
      (:status-bar "" () (10 20 90 18) ())
      (:item-list "" () (10 20 90 40) (:children ((24 20 76 20) (24 40 76 20))))
      (:item-list "ordered" (:ordered t) (10 20 90 40)
                  (:children ((38 20 62 20) (38 40 62 20))))
      ;; menus and what stands over the window
      (:menu-bar "" () (0 0 90 33) ())
      (:menu "" (:label "File") (2 2 50 28) () (:hover t) (:pressed t) (:focused t))
      (:menu "open" (:label "File") (2 2 50 28) (:list (2 30 80 38)))
      (:menu "open and scrolled" (:label "File") (2 2 50 28)
             (:list (2 30 80 38) :extent (70 56) :viewport (7 35 70 28) :scroll (0 14)))
      (:menu-item "checked" (:label "Wrap" :checked t) (10 20 80 28) () (:hover t)
                  (:focused t) (:disabled t))
      (:popover "" () (10 20 60 40) ())
      (:popover "scrolled" () (10 20 60 40)
                (:extent (50 60) :viewport (15 25 50 30) :scroll (0 15)))
      (:dialog "" (:title "D") (10 20 90 82) ())
      (:dialog "scrolled" (:title "D") (10 20 90 82)
               (:extent (56 60) :viewport (27 65 56 20) :scroll (0 20)))
      (:alert "" ,alert (10 20 127 124) () (:focused (:button 0)) (:focused (:button 1))
              (:hover (:button 0)) (:hover (:button 1)) (:pressed (:button 1)))
      (:alert "error" (:text "No" :kind :error) (10 20 100 124) ())
      (:alert "warning" (:text "No" :kind :warning) (10 20 100 124) ())
      (:file-chooser "" (:title "Open" :mode :open :directory "/a") (10 20 170 140) ()
                     (:focused (:text)) (:focused (:choose)) (:hover (:cancel))
                     (:pressed (:cancel)))
      (:file-chooser "with a path" (:mode :save :directory "/a") (10 20 170 140)
                     (:path "/a/b")))))

(defun golden-rows (row)
  "Rows (TITLE BASE KIND PROPS STATES RECTANGLE) of ROW; BASE is the title of its first."
  (destructuring-bind (kind name props rectangle states &rest more) row
    (let ((base (format nil "~(~A~)~:[ ~A~;~]" kind (string= name "") name)))
      (loop for extra in `(() ,@more ,@(when (string= name "") '((:disabled t) (:busy t))))
            collect (list (format nil "~A~@[ ~(~S~)~]" base extra)
                          base kind props (append extra states) rectangle)))))

(defparameter +golden-rows+ (mapcan #'golden-rows (append +small-cases+ +large-cases+)))

;;; ---- operations in shorthand, as EXPAND has them and a few more ----

(defun tint (designator scheme)
  "A colour as COLOR has it, or (:FAINT TOKEN): the token's at the placeholder's opacity."
  (if (and (consp designator) (eq (first designator) :faint))
      (destructuring-bind (r g b a) (rest (color (second designator) scheme))
        (list :rgba r g b (* a (token :placeholder-opacity))))
      (color designator scheme)))

(defun expand-operation (golden scheme)
  "One operation of a frozen list as an operation of a draw list."
  (destructuring-bind (operator . arguments) golden
    (ecase operator
      (:rect (destructuring-bind (x y w h paint) arguments
               (canvas:draw-rect x y w h (paint paint scheme))))
      (:rounded-rect (destructuring-bind (x y w h radius paint) arguments
                       (canvas:draw-rounded-rect x y w h radius (paint paint scheme))))
      ((:path :polygon)
       (destructuring-bind (points paint) arguments
         (canvas:draw-path (append (loop for (x y) in points
                                         for segment = #'canvas:path-move then #'canvas:path-line
                                         collect (funcall segment x y))
                                   (when (eq operator :polygon) (list (canvas:path-close))))
                           (paint paint scheme))))
      (:text (destructuring-bind (string x y size weight color
                                  &key (font :font) (leading :leading) width)
                 arguments
               (canvas:draw-text
                string x y
                (canvas:make-text-style :families (token font) :size size :weight weight
                                        :color (tint color scheme) :line-height (token leading))
                :width width)))
      ;; the shadow NUMBER of the token
      (:shadow (destructuring-bind (x y w h radius number) arguments
                 (let ((shadow (nth number (token :shadow :scheme scheme))))
                   (canvas:draw-shadow
                    (canvas:draw-rounded-rect x y w h radius
                                              (canvas:make-fill-paint '(:rgba 0 0 0 1)))
                    (canvas:ensure-draw-color (canvas:theme-shadow-color shadow))
                    :blur (/ (canvas:theme-shadow-blur shadow) 2)
                    :dx (canvas:theme-shadow-x shadow) :dy (canvas:theme-shadow-y shadow)))))
      (:image (apply #'canvas:draw-image arguments))
      (:clip-rect (apply #'canvas:draw-clip-rect arguments))
      (:clip-rounded-rect (apply #'canvas:draw-clip-rounded-rect arguments))
      (:layer (canvas:draw-layer (first arguments)))
      (:save (canvas:draw-save))
      (:restore (canvas:draw-restore)))))

(defun tint-name (light dark)
  "The designator TINT makes LIGHT and DARK of."
  (let ((tokens (loop for token in (canvas:theme-tokens canvas:*default-theme*)
                      when (eq (canvas:theme-token-kind token) :color)
                        collect (canvas:theme-token-name token))))
    (or (find-if (lambda (designator)
                   (and (equal (tint designator :light) light)
                        (equal (tint designator :dark) dark)))
                 (append tokens
                         (loop for token in tokens collect (list :bright token))
                         (loop for token in tokens collect (list :faint token))))
        (error "No token is ~S in light and ~S in dark." light dark))))

(defun paint-name (light dark)
  (destructuring-bind (kind color &key width cap &allow-other-keys) light
    (let ((name (tint-name color (second dark))))
      (cond ((eq kind :fill) (list :fill name))
            ((eq cap :round) (list :mark name width))
            (t (list :stroke name width))))))

(defun one-radius (radii)
  "RADII, or the one number all four are."
  (if (every (lambda (radius) (= radius (first radii))) radii) (first radii) radii))

(defun shorten-operation (light dark)
  "The shorthand of an operation, drawn LIGHT and DARK: what EXPAND-OPERATION takes."
  (destructuring-bind (operator . arguments) light
    (case operator
      (:rect `(:rect ,@(subseq arguments 0 4)
                     ,(paint-name (fifth arguments) (sixth dark))))
      (:rounded-rect `(:rounded-rect ,@(subseq arguments 0 4) ,(one-radius (fifth arguments))
                                     ,(paint-name (sixth arguments) (seventh dark))))
      (:clip-rounded-rect `(:clip-rounded-rect ,@(subseq arguments 0 4)
                                               ,(one-radius (fifth arguments))))
      (:path (destructuring-bind (segments rule paint) arguments
               (declare (ignore rule))
               (list (if (equal (first (last segments)) '(:close)) :polygon :path)
                     (mapcar #'rest (remove '(:close) segments :test #'equal))
                     (paint-name paint (fourth dark)))))
      (:text (destructuring-bind (string x y style &optional width) arguments
               (destructuring-bind (&key families size weight color line-height
                                    &allow-other-keys)
                   style
                 `(:text ,string ,x ,y ,size ,weight
                         ,(tint-name color (getf (fifth dark) :color))
                         ,@(when (equal families (token :font-mono)) '(:font :font-mono))
                         ,@(unless (eql line-height (token :leading))
                             (list :leading
                                   (find line-height '(:leading-heading :leading-code)
                                         :key #'token)))
                         ,@(when width (list :width width))))))
      (:shadow (destructuring-bind (shape color blur dx dy) arguments
                 (declare (ignore color blur dx))
                 `(:shadow ,@(subseq shape 1 5) ,(one-radius (sixth shape))
                           ,(position dy (token :shadow) :key #'canvas:theme-shadow-y))))
      (:image `(:image ,@(subseq arguments 0 5)))
      (t light))))

(defun draw-row (row scheme)
  (destructuring-bind (kind props states rectangle) (cddr row)
    (draw kind props states rectangle
          :scheme scheme
          :images (lambda (name) (when (equal name "a.png") name)))))

;;; ---- the file ----

;;; An entry is (TITLE OPERATION...), (TITLE :SAME-AS TITLE) or (TITLE :DIMMED TITLE), the
;;; other list in the layer of what is off.

(defun goldens-path ()
  (asdf:system-relative-pathname "ui-backend-impeller" "tests/core/goldens.sexp"))

(defun read-goldens ()
  (with-open-file (in (goldens-path) :external-format :utf-8)
    (with-standard-io-syntax
        (let ((*read-eval* nil))
          (loop for entry = (read in nil) while entry collect entry)))))

(defparameter *goldens* (read-goldens))

(defun golden (title goldens)
  "The operations frozen for TITLE."
  (let ((entry (rest (assoc title goldens :test #'equal))))
    (case (first entry)
      (:same-as (golden (second entry) goldens))
      (:dimmed (dimmed (golden (second entry) goldens)))
      (t entry))))

(defun golden-entry (row lists)
  "What the file says of ROW, whose list is in LISTS, (TITLE . OPERATIONS) for each row."
  (destructuring-bind (title base &rest widget) row
    (declare (ignore widget))
    (let* ((entry (assoc title lists :test #'equal))
           (own (rest entry))
           (normal (rest (assoc base lists :test #'equal)))
           (first (find own lists :key #'rest :test #'equal)))
      (cond ((null own) entry)
            ((and (not (equal title base)) (equal own normal)) (list title :same-as base))
            ((equal own (dimmed normal)) (list title :dimmed base))
            ((eq first entry) entry)
            (t (list title :same-as (first first)))))))

(defun write-goldens ()
  "Write goldens.sexp again from what the core draws now, and return its path. No test calls
this. Use it after a wanted change of the picture, then read the file's diff: each line in it
is a change a user sees."
  (let ((lists (loop for row in +golden-rows+
                     for light = (draw-row row :light)
                     for dark = (draw-row row :dark)
                     for golden = (mapcar #'shorten-operation light dark)
                     do (assert (null (golden-difference golden row)) ()
                                "The shorthand cannot say ~A: ~A" (first row)
                                (golden-difference golden row))
                     collect (cons (first row) golden))))
    (with-open-file (out (goldens-path) :direction :output :if-exists :supersede
                                        :external-format :utf-8)
      (with-standard-io-syntax
          (let ((*print-case* :downcase) (*print-readably* nil))
            (format out ";;; Written by WRITE-GOLDENS in golden-test.lisp, which says what this is.~%")
            (dolist (row +golden-rows+)
              (destructuring-bind (title &rest golden) (golden-entry row lists)
                (format out (if (keywordp (first golden)) "(~S~{ ~S~})~%" "(~S~{~% ~S~})~%")
                        title golden))))))
    (setf *goldens* (read-goldens))
    (goldens-path)))

;;; ---- the comparison ----

(defun golden-difference (golden row)
  "NIL when ROW is drawn as GOLDEN says, light and dark, else the first operation that is not."
  (let ((light (draw-row row :light))
        (dark (draw-row row :dark))
        (*print-pretty* nil))
    (flet ((as-frozen-p (index drawn scheme)
             (let ((frozen (nth index golden)))
               (equal (nth index drawn) (when frozen (expand-operation frozen scheme)))))
           (shown (operation other)
             (when operation
               (or (ignore-errors (shorten-operation operation other)) operation))))
      (loop for index below (max (length golden) (length light) (length dark))
            unless (and (as-frozen-p index light :light) (as-frozen-p index dark :dark))
              return (format nil "operation ~D is ~:[missing~;~:*~S~], frozen as ~
                                  ~:[nothing~;~:*~S~]"
                             index
                             (shown (nth index light) (nth index dark)) (nth index golden))))))

(deftest-parametrize a-widget-is-drawn-as-frozen
    ((row) :ids (mapcar #'first +golden-rows+) :rows (mapcar #'list +golden-rows+))
  (testing (first row)
    (ok (assoc (first row) *goldens* :test #'equal) "it has a list")
    (ok (listp (canvas:validate-draw-list (draw-row row :light))) "a valid draw list")
    (let ((difference (golden-difference (golden (first row) *goldens*) row)))
      (ok (null difference) (or difference "as frozen")))))

(deftest every-widget-has-a-frozen-list
  (let ((titles (mapcar #'first +golden-rows+)))
    (ok (equal titles (remove-duplicates titles :test #'equal)) "each title once")
    (ok (equal (mapcar #'first *goldens*) titles) "the file has these lists and no other"))
  ;; a chart is canvas-protocol's picture, and has its lists there
  (ok (equal (loop for (kind support) in (core:rendered-widgets)
                   unless (or (eq support :refused)
                              (find kind +leaves+ :key #'second)
                              (find kind +golden-rows+ :key #'third))
                     collect kind)
             '(:chart :drawing-view :tray))
      "every kind but a chart, the program's own drawing and a tray"))
