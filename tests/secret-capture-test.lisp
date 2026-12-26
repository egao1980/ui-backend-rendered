(in-package #:ui-backend-rendered/tests)

;;; What a capture hides (ui-backend-impeller#6): what the agent's tree hides, of a secret
;;; node and of all below it. A capture is laid out for itself, so no size tells a length.

(defparameter *much* (format nil "hunter2 and a good deal more~%in two lines")
  "A text that no width and no height of the short one fits.")

(defun capture (run)
  (core:rendered-draw-list run nil t))

(defun telling (kind text &rest options)
  "A node of KIND, key \"s\", that says TEXT wherever it can; a longer one more often too."
  (let* ((times (if (< (length text) 10) 1 3))
         (keys (subseq '("a" "b" "c") 0 times)))
    (flet ((make (function &rest arguments)
             (apply function (append arguments (list :key "s") options)))
           (field (function &rest arguments)
             (apply function "n" (append arguments
                                         (list :label text :description text :error text :key "s")
                                         options)))
           (each (function)
             (mapcar function keys)))
      (ecase kind
        (:text (make #'ui:text text))
        (:heading (make #'ui:heading text))
        (:link (make #'ui:link text :href "#x"))
        (:badge (make #'ui:badge text))
        (:code-block (make #'ui:code-block text))
        (:button (make #'ui:button text :tooltip text))
        (:progress (make #'ui:progress :label text :value (/ 1 (length text))))
        (:icon (make #'ui:icon "no-such-icon" :label text))
        (:image (make #'ui:image text :alt text))
        (:kv-list (make #'ui:kv-list (each (lambda (key) (declare (ignore key)) (cons text text)))))
        (:table (make #'ui:table (each (lambda (key) (declare (ignore key)) (list text)))
                      (list (canvas:column text #'first :name "c")) :caption text
                      :page 1 :page-size times))
        (:chart (make #'ui:chart :line :width 120 :height 80 :title text
                      :series (list (canvas:make-series text (list (cons 1 (length text))
                                                                   (cons 2 3))))))
        (:listbox (make #'ui:listbox (list (ui:option text :key "a")) :label text))
        (:tree (make #'ui:tree (list (ui:tree-item text '() :key "a")) :label text))
        (:card (make #'ui:card (list (ui:text text :key "t")) :title text :footer text))
        (:fieldset (make #'ui:fieldset (list (ui:button text :key "t")) :legend text))
        (:details (make #'ui:details text (list (ui:text text :key "t")) :initial-open t))
        (:tabs (make #'ui:tabs (each (lambda (key) (cons key text)))
                     :active (first (last keys)) :content (ui:text text :key "t")))
        (:menu-bar (make #'ui:menu-bar
                         (list (ui:menu text (list (ui:menu-item text :key "i" :checked t))
                                        :key "m"))))
        (:alert (make #'ui:alert text :title text
                      :buttons (each (lambda (key) (declare (ignore key)) (cons text :value)))))
        (:dialog (make #'ui:dialog (list (ui:text text :key "t")) :title text))
        (:file-chooser (make #'ui:file-chooser :title text :directory text :on-choose :chosen))
        (:text-input (field #'ui:text-input :value text :placeholder text))
        (:textarea (field #'ui:textarea :value text :rows 3))
        (:number-input (field #'ui:number-input :value (length text)))
        (:slider (field #'ui:slider :value (length text) :min (- times) :max (* 60 times)))
        (:checkbox (field #'ui:checkbox :checked (= times 1)))
        (:switch (field #'ui:switch :checked (= times 1)))
        (:select-input (field #'ui:select-input (each (lambda (key) (cons key text)))
                              :value (first (last keys))))
        (:radio-group (make #'ui:radio-group "n" (each (lambda (key) (cons key text)))
                            :legend text :value (first (last keys)) :error text))
        (:combobox (field #'ui:combobox (list (ui:option text :key "a")) :text text))))))

(defun placed-p (node)
  "True for what may stand only in a window."
  (typep node '(or ui:alert ui:dialog ui:file-chooser ui:menu-bar)))

(defun inside-secret (node)
  "NODE in a secret container, with a text beside and one below that are no secret. What may
stand only in a window is in a secret window, and so are the texts."
  (let ((right (ui:text "Right" :key "right")) (below (ui:text "Below" :key "below")))
    (if (placed-p node)
        (program (lambda (model)
                   (declare (ignore model))
                   (ui:window (list node (ui:stack (list right) :key "row") below)
                              :key "main" :title "T" :a11y '(:secret t))))
        (window-of (ui:stack (list (ui:stack (list node) :key "box" :a11y '(:secret t)) right)
                             :direction :horizontal :key "row")
                   below))))

(defun told-p (run string)
  "True when STRING is in a text of RUN's capture."
  (some (lambda (text) (search string text)) (texts (capture run))))

(deftest-parametrize a-capture-hides-what-is-inside
    ((kind) :ids ("text" "heading" "link" "badge" "code-block" "button" "progress" "icon" "image"
                  "kv-list" "table" "chart" "listbox" "tree" "card" "fieldset" "details" "tabs"
                  "menu-bar" "alert" "dialog" "file-chooser" "text-input" "textarea"
                  "number-input" "slider" "checkbox" "switch" "select-input" "radio-group"
                  "combobox")
     (:text) (:heading) (:link) (:badge) (:code-block) (:button) (:progress) (:icon) (:image)
     (:kv-list) (:table) (:chart) (:listbox) (:tree) (:card) (:fieldset) (:details) (:tabs)
     (:menu-bar) (:alert) (:dialog) (:file-chooser) (:text-input) (:textarea) (:number-input)
     (:slider) (:checkbox) (:switch) (:select-input) (:radio-group) (:combobox))
  (let* ((run (start (inside-secret (telling kind "hunter2"))))
         (other (start (inside-secret (telling kind *much*))))
         (screen (picture run)) (counts (core:rendered-counts run)))
    (core:rendered-damage run)
    (ok (not (told-p run "hunter")))
    (ok (told-p run *marks*))
    (ok (eq (placed-p (telling kind "hunter2")) (not (told-p run "Below")))
        "what is no secret stays")
    (ok (equal (capture run) (capture other)) "neither it nor its neighbours tell the length")
    (ok (equal (core:rendered-visible-rectangle run (of '("row" "right")) t)
               (core:rendered-visible-rectangle other (of '("row" "right")) t)))
    (ok (equal (list screen counts) (list (picture run) (core:rendered-counts run)))
        "the screen is as it was")
    (ok (null (core:rendered-damage run)))))

(deftest-parametrize a-capture-hides-the-names-of-a-secret
    ((kind) :ids ("button" "kv-list" "table" "chart" "listbox" "tree" "card" "fieldset" "details"
                  "tabs" "alert" "file-chooser" "menu-bar")
     (:button) (:kv-list) (:table) (:chart) (:listbox) (:tree) (:card) (:fieldset) (:details)
     (:tabs) (:alert) (:file-chooser) (:menu-bar))
  (labels ((node (text &rest options)
             (if (eq kind :alert)
                 ;; the labels of its buttons are told, so that one can be chosen (#8)
                 (apply #'ui:alert text :title text :buttons '(("Fine" . :value)) :key "s" options)
                 (apply #'telling kind text options)))
           (run-of (text)
             (start (window-of (node text :a11y '(:secret t)) (ui:text "Below" :key "b")))))
    (let ((run (run-of "hunter2")))
      (ok (not (told-p run "hunter")))
      (ok (told-p run *marks*))
      (ok (equal (capture run) (capture (run-of *much*))))
      (when (eq kind :alert)
        (ok (told-p run "Fine"))
        (ok (shows-p run "Fine") "no more than the person sees")
        (ok (not (told-p (start (inside-secret (node "hunter2"))) "Fine"))
            "below a secret container nothing is told")))))

(deftest-parametrize the-caption-of-a-secret-field-is-told
    ((kind) :ids ("text-input" "textarea" "number-input" "slider" "checkbox" "switch"
                  "select-input" "combobox")
     (:text-input) (:textarea) (:number-input) (:slider) (:checkbox) (:switch) (:select-input)
     (:combobox))
  ;; as UI-TREE tells it: the mark on a field is about what is in it
  (let ((run (start (window-of (telling kind "hunter2" :a11y '(:secret t))))))
    (ok (= 1 (count "hunter2" (texts (capture run)) :test #'equal)) "the label, not the error")))

(deftest a-choice-is-not-in-a-capture
  (flet ((captured (make &rest options)
           (capture (start (window-of (apply make (append options '(:key "s" :a11y (:secret t)))))))))
    (dolist (make (list (lambda (&rest options) (apply #'ui:checkbox "n" :label "L" options))
                        (lambda (&rest options) (apply #'ui:switch "n" :label "L" options))))
      (ok (equal (captured make :checked t) (captured make :checked nil))))
    (flet ((radio (&rest options)
             (apply #'ui:radio-group "n" '(("a" . "A") ("b" . "B")) options))
           (slider (&rest options)
             (apply #'ui:slider "n" :min 0 :max 10 options)))
      (ok (equal (captured #'radio :value "a") (captured #'radio :value "b")))
      (ok (equal (captured #'radio :value "a") (captured #'radio)) "nor that there is one")
      (ok (equal (captured #'slider :value 2) (captured #'slider :value 9))))))

(deftest an-open-list-has-no-options-in-a-capture
  (dolist (kind '(:select-input :combobox))
    (let ((run (start (window-of (telling kind "hunter2" :a11y '(:secret t))
                                 (ui:text "Below" :key "b")))))
      (click run (of '("s")) :part :arrow)
      (ok (shows-p run "hunter2") "a person reads the options")
      (ok (= 1 (count "hunter2" (texts (capture run)) :test #'equal)) "only the caption"))))

(deftest an-open-menu-and-a-tooltip-in-a-capture
  (let ((run (start (inside-secret (telling :menu-bar "hunter2")))))
    (click run (of '("s" "m")))
    (ok (core:rendered-rectangle run (of '("s" "m" "i"))))
    (ok (shows-p run "hunter2"))
    (ok (not (told-p run "hunter2"))))
  (let ((run (start (inside-secret (ui:button "B" :key "s" :tooltip "hunter2")))))
    (multiple-value-bind (x y) (centre run (of '("row" "box" "s")))
      (input run :pointer-move :x x :y y)
      (advance run 2))
    (ok (member *marks* (texts (picture run)) :test #'equal))
    (ok (not (shows-p run "hunter2")))
    (ok (= 2 (count *marks* (texts (capture run)) :test #'equal)) "the button and its tooltip")))

;;; ---- the person at the window ----

(deftest-parametrize the-screen-masks-values-inside-too
    ((kind) :ids ("text" "heading" "link" "badge" "code-block" "listbox" "tree" "kv-list" "table")
     (:text) (:heading) (:link) (:badge) (:code-block) (:listbox) (:tree) (:kv-list) (:table))
  (let ((run (start (inside-secret (shown-or-row kind "hunter2")))))
    (ok (not (shows-p run "hunter2")))
    (ok (member *marks* (texts (picture run)) :test #'equal))))

(defun shown-or-row (kind text)
  "A node of KIND that shows TEXT, and has no name that says it."
  (case kind
    (:listbox (ui:listbox (list (ui:option text :key "a")) :key "s"))
    (:tree (ui:tree (list (ui:tree-item text '() :key "a")) :key "s"))
    (t (shown-secret kind text nil))))

(deftest labels-stay-on-the-screen
  (let ((run (start (inside-secret (ui:stack (list (ui:button "Press" :key "b")
                                                   (ui:text-input "n" :label "Word" :key "i"
                                                                      :value "hunter2"))
                                             :key "s")))))
    (ok (shows-p run "Press"))
    (ok (shows-p run "Word"))
    (ok (not (shows-p run "hunter2")))
    (ok (member (make-string 7 :initial-element (code-char #x2022)) (texts (picture run))
                :test #'equal)
        "a mark a character for the one who types")))

(deftest a-field-inside-is-not-taken-out
  (let* ((host (core:make-recording-host))
         (run (start (inside-secret (ui:text-input "n" :key "s" :value "hunter2")) :host host)))
    (click run (of '("row" "box" "s")) :part :control)
    (press run "Ctrl+a" "Ctrl+c")
    (let ((selection (core:rendered-text-selection run (of '("row" "box" "s")))))
      (ok (/= (car selection) (cdr selection)) "something is selected"))
    (ok (null (core:host-clipboard-text host)))))

(deftest-parametrize nothing-else-tells-what-is-inside
    ((kind) :ids ("text-input" "textarea" "select-input" "combobox" "listbox" "button")
     (:text-input) (:textarea) (:select-input) (:combobox) (:listbox) (:button))
  (let* ((run (start (inside-secret (telling kind "hunter2")))) (path (of '("row" "box" "s"))))
    (ok (not (search "hunter2" (prin1-to-string
                                (multiple-value-list (core:rendered-layout-report run))))))
    (multiple-value-bind (x y) (centre run path)
      (dolist (event (list (list :pointer-down :x x :y y :button :left :clicks 1)
                           '(:key :chord "Ctrl+c") '(:key :chord "ArrowDown")
                           '(:key :chord "Enter")))
        (ok (not (search "hunter2" (prin1-to-string (core:rendered-explain run event)))))))))

;;; ---- a tree that changes ----

(deftest a-container-that-becomes-secret
  (let* ((run (start (program (lambda (model)
                                (ui:window (list (ui:stack (list (ui:text "hunter2" :key "t")
                                                                 (ui:button "Press" :key "b"))
                                                           :key "box"
                                                           :a11y (when (getf model :secret)
                                                                   '(:secret t))))
                                           :key "main" :title "T"))
                              :init '() :update #'set-update))))
    (ok (told-p run "hunter2"))
    (set-model run :secret t)
    (ok (not (told-p run "hunter2")))
    (ok (not (told-p run "Press")))
    (ok (not (shows-p run "hunter2")) "on the screen too")
    (ok (shows-p run "Press"))
    (set-model run :secret nil)
    (ok (told-p run "hunter2"))
    (ok (shows-p run "hunter2"))))

(deftest a-node-that-comes-under-a-secret
  (let* ((run (start (program (lambda (model)
                                (let ((node (ui:stack (list (ui:text "hunter2" :key "t"))
                                                      :key "n")))
                                  (ui:window (list (ui:stack (when (eq (getf model :at) :in)
                                                               (list node))
                                                             :key "box" :a11y '(:secret t))
                                                   (ui:stack (when (eq (getf model :at) :out)
                                                               (list node))
                                                             :key "open"))
                                             :key "main" :title "T")))
                              :init '() :update #'set-update))))
    (ok (not (told-p run "hunter2")))
    (set-model run :at :out)
    (ok (told-p run "hunter2"))
    (set-model run :at :in)
    (ok (not (told-p run "hunter2")))
    (ok (told-p run *marks*))
    (ok (not (shows-p run "hunter2")))))

(deftest a-capture-reports-nothing
  ;; the capture of a scrolled page is shorter, and holds the offset for itself
  (let* ((run (start (window-of (ui:scroll (loop for index below 12
                                                 collect (ui:text *much* :key index))
                                           :key "page" :a11y '(:secret t))))))
    (multiple-value-bind (x y) (centre run (of '("page")))
      (input run :wheel :x x :y y :dx 0 :dy 10000))
    (let ((offset (core:rendered-scroll run (of '("page")))) (screen (picture run)))
      (ok (plusp (second offset)))
      (ok (not (told-p run "hunter2")))
      (ok (equal offset (core:rendered-scroll run (of '("page")))))
      (ok (equal screen (picture run))))))
