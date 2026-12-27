(in-package #:ui-backend-rendered)

;;; The rule set: what a key or a pointer gesture does, as data (contract: "Rules").
;;; This file is specification. A program extends it through :RULES.
;;;
;;; Facts of a node H (a handle):
;;;   (:node H KIND) (:child P H) (:position H N) (:enabled H) (:visible H)
;;;   (:current H) the window on screen     (:expanded H) an open details
;;;   (:open H) an open menu                (:list-open H) an open option list
;;;   (:modal-node H) a dialog with :MODAL  (:dismiss H MODE) a dialog's or popover's
;;;   (:shortcut H CHORD) (:subscribed CHORD) (:focus H)
;;;   (:scrollable H) a viewport whose content does not fit
;;;   (:wide-strip H) tabs that do not fit beside each other
;;;   (:resizable H) a split that takes a :CHANGE or has a position of its own
;;;   (:read-only H) a field with :READ-ONLY
;;;   (:hears H EVENT) the program takes EVENT: :KEY or :POINTER of a drawing, :DROP or
;;;     :DROP-TEXT of a window
;;;   (:cursor-off H) the row or option the keys are on in H is disabled or not mounted
;;;   (:context-menu H M) (:draggable H) (:drop-target H)
;;;   (:captured H PART) the pointer is held by a drag of PART; PART is :DRAG when H, or a
;;;     row of H, is dragged to be dropped, and :DRAWING while a button is down on a drawing
;;; Facts of the event being judged:
;;;   (:key CHORD), with (:plain 1) when the key alone would type, and with (:pressed CHORD),
;;;     the chord of the keys, when they mean another on the platform (+APPLE-KEYS+)
;;;   (:pointer GESTURE PART H) H is the deepest node under the pointer, PART one of
;;;     its WIDGET-PARTS or :SELF; GESTURE is :press :click :double :triple :context
;;;     :middle :drag :drop :move :wheel or :drop-text
;;;   (:pointed-off H) the row or option under the pointer is disabled or not mounted
;;;   (:row H R) R is the option or tree item under the pointer, for a key that of the cursor
;;;   (:row-has R WHAT) R is enabled and has WHAT itself: :CONTEXT-MENU :DRAG or :ON-DROP.
;;;     Rows are no nodes here: a long list would make each event dear
;;;   (:chosen H) the system says so of a tray or of something in its menu
;;;   (:files-dropped 1) on the window, from the desktop, and (:text-dropped 1) so of a text,
;;;     beside (:pointer :drop-text PART H): a field takes it before the window does
;;; Answers: (:top H) (:modal 1) (:focus-order N H) (:hidden H) (:off H)
;;;   (:refused ACTION H) H does not take ACTION now, and (:row-off H) because of its row
;;;   (:let-go H) H cannot take the drag that holds the pointer any more

;;; Text input:
;;;   (:composing H) an input method composes in the field H: every key is the input method's
;;;   (:edit-what WHAT H) which edit the key is when the intent is :EDIT, from the facts
;;;     (:edit-binding KIND CHORD WHAT); none for a key that only gives a character

(defparameter +focus-kinds+
  '(:button :submit-button :link :checkbox :switch :radio-group :slider :text-input
    :textarea :number-input :date-input :select-input :combobox :details :tabs :table
    :listbox :tree :menu-item))

(defparameter +text-kinds+
  '(:text-input :textarea :number-input :date-input :combobox :file-chooser))

(defparameter +bindings+
  '(;; (KINDS CHORDS ACTION): the chord on the focused node of a kind
    ((:button :submit-button :menu-item) ("Enter" "Space") :click)
    ((:link) ("Enter") :click)
    ((:menu) ("Enter" "Space" "ArrowRight") :open-menu)
    ((:checkbox :switch) ("Space") :check)
    ((:details) ("Enter" "Space") :toggle)
    ((:radio-group) ("ArrowDown" "ArrowRight") :option-next)
    ((:radio-group) ("ArrowUp" "ArrowLeft") :option-previous)
    ((:slider) ("ArrowRight" "ArrowUp") :step-up)
    ((:slider) ("ArrowLeft" "ArrowDown") :step-down)
    ((:slider) ("Home") :value-first)
    ((:slider) ("End") :value-last)
    ((:number-input :date-input) ("ArrowUp") :step-up)
    ((:number-input :date-input) ("ArrowDown") :step-down)
    ((:number-input :date-input) ("Enter") :submit)
    ((:split) ("ArrowRight" "ArrowDown") :step-up)
    ((:split) ("ArrowLeft" "ArrowUp") :step-down)
    ((:select-input) ("ArrowDown") :option-next)
    ((:select-input) ("ArrowUp") :option-previous)
    ((:select-input) ("Enter" "Space" "Alt+ArrowDown") :open-list)
    ((:combobox) ("ArrowDown" "Alt+ArrowDown") :open-list)
    ((:tabs) ("ArrowRight") :tab-next)
    ((:tabs) ("ArrowLeft") :tab-previous)
    ((:tabs) ("Home") :tab-first)
    ((:tabs) ("End") :tab-last)
    ((:table :listbox :tree) ("ArrowDown") :row-next)
    ((:table :listbox :tree) ("ArrowUp") :row-previous)
    ((:table :listbox :tree) ("Home") :row-first)
    ((:table :listbox :tree) ("End") :row-last)
    ((:table :listbox :tree) ("PageDown") :row-page-down)
    ((:table :listbox :tree) ("PageUp") :row-page-up)
    ((:table :listbox :tree) ("Shift+ArrowDown") :extend-next)
    ((:table :listbox :tree) ("Shift+ArrowUp") :extend-previous)
    ((:table :listbox :tree) ("Space") :select)
    ((:table :listbox :tree) ("Ctrl+a") :select-all)
    ((:table :listbox :tree) ("Enter") :activate)
    ((:table) ("ArrowRight") :column-next)
    ((:table) ("ArrowLeft") :column-previous)
    ((:table) ("Ctrl+Space") :sort)
    ((:table) ("Ctrl+PageDown") :page-next)
    ((:table) ("Ctrl+PageUp") :page-previous)
    ((:tree) ("ArrowRight") :expand)
    ((:tree) ("ArrowLeft") :collapse)
    ((:alert) ("ArrowRight" "Tab") :button-next)
    ((:alert) ("ArrowLeft" "Shift+Tab") :button-previous)
    ((:alert) ("Enter" "Space") :dismiss)
    ((:alert) ("Escape") :close)
    ((:file-chooser) ("Enter") :choose)
    ((:file-chooser) ("Escape") :cancel)
    ((:file-chooser) ("Tab") :button-next)
    ((:file-chooser) ("Shift+Tab") :button-previous)
    ((:text-input) ("Enter") :submit)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("ArrowLeft") :caret-left)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("ArrowRight") :caret-right)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Home") :caret-first)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("End") :caret-last)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Shift+ArrowLeft") :extend-left)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Shift+ArrowRight") :extend-right)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Shift+Home") :extend-first)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Shift+End") :extend-last)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+a") :select-text)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+c") :copy)
    ((:textarea) ("ArrowUp") :caret-up)
    ((:textarea) ("ArrowDown") :caret-down))
  "Rank 20.")

(defparameter +text-bindings+
  '(;; (KINDS CHORDS ACTION): what moves the caret of a text field further than a key alone
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+ArrowLeft") :word-left)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+ArrowRight") :word-right)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Shift+ArrowLeft") :extend-word-left)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Shift+ArrowRight") :extend-word-right)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Home") :text-first)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+End") :text-last)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Shift+Home") :extend-text-first)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Shift+End") :extend-text-last)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     ("Ctrl+Insert") :copy)
    ((:textarea) ("Shift+ArrowUp") :extend-up)
    ((:textarea) ("Shift+ArrowDown") :extend-down)
    ((:textarea) ("PageUp") :caret-page-up)
    ((:textarea) ("PageDown") :caret-page-down)
    ((:textarea) ("Shift+PageUp") :extend-page-up)
    ((:textarea) ("Shift+PageDown") :extend-page-down)
    ;; and what changes the text; a date is not typed
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Ctrl+x" "Shift+Delete") :cut)
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Ctrl+v" "Shift+Insert") :paste)
    ((:text-input :textarea :number-input :combobox :file-chooser) ("Ctrl+z") :undo)
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Ctrl+y" "Ctrl+Shift+z") :redo))
  "Rank 20.")

(defparameter +edit-bindings+
  '(;; (KINDS CHORDS WHAT): which edit the intent :EDIT is
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Backspace" "Shift+Backspace") :delete-back)
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Delete") :delete-forward)
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Ctrl+Backspace") :delete-word-back)
    ((:text-input :textarea :number-input :combobox :file-chooser)
     ("Ctrl+Delete") :delete-word-forward)
    ((:textarea) ("Enter" "Shift+Enter") :line-break))
  "The second answer to a key whose intent is :EDIT.")

(defparameter +list-bindings+
  '(((:select-input :combobox) ("ArrowDown") :option-next)
    ((:select-input :combobox) ("ArrowUp") :option-previous)
    ((:select-input :combobox) ("Enter") :choose-option)
    ((:select-input) ("Space") :choose-option)
    ((:select-input :combobox) ("Escape" "Tab") :close-list))
  "Rank 19: while the option list of the focused node is open.")

(defparameter +surface-bindings+
  '(((:menu) ("Escape" "F10") :close-menu)
    ((:menu) ("ArrowDown") :focus-next)
    ((:menu) ("ArrowUp") :focus-previous)
    ((:menu) ("ArrowRight") :menu-next)
    ((:menu) ("ArrowLeft") :menu-previous))
  "Rank 25: while a surface of the kind is on top.")

(defparameter +pointer-bindings+
  '(;; (KINDS GESTURE PARTS ACTION)
    ((:button :submit-button :link :menu-item) :click (:self) :click)
    ((:checkbox :switch) :click (:self :box :label) :check)
    ((:details) :click (:summary) :toggle)
    ((:radio-group) :click (:option) :choose-option)
    ((:slider) :press (:control :thumb) :grab)
    ((:split) :press (:divider) :grab)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     :press (:control :text) :caret)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     :drop-text (:control :text) :drop-text)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     :double (:control :text) :select-word)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     :triple (:control :text) :select-line)
    ((:number-input :date-input) :click (:up) :step-up)
    ((:number-input :date-input) :click (:down) :step-down)
    ((:select-input :combobox) :click (:arrow) :open-list)
    ((:select-input) :click (:control :text) :open-list)
    ((:select-input :combobox) :click (:option) :choose-option)
    ((:tabs) :click (:tab) :select-tab)
    ((:table) :click (:header) :sort)
    ((:table :listbox :tree) :click (:row) :select)
    ((:table :listbox :tree) :double (:row) :activate)
    ((:table) :click (:previous) :page-previous)
    ((:table) :click (:next) :page-next)
    ((:tree) :click (:toggle) :toggle-row)
    ((:menu) :press (:self) :open-menu)
    ((:alert) :click (:button) :dismiss)
    ((:file-chooser) :click (:choose) :choose)
    ((:file-chooser) :click (:cancel) :cancel))
  "Rank 20: a gesture on a part of a node of the kind.")

(defparameter +cursors+
  '(((:button :submit-button :link :menu-item :menu) (:self) :pointer)
    ((:checkbox :switch) (:self :box :label) :pointer)
    ((:details) (:summary) :pointer)
    ((:radio-group :select-input :combobox) (:option :arrow) :pointer)
    ((:slider) (:control :thumb) :pointer)
    ((:tabs) (:tab) :pointer)
    ((:text-input :textarea :number-input :date-input :combobox :file-chooser)
     (:control :text) :text))
  "(KINDS PARTS SHAPE). Everything else is :DEFAULT, a split's divider apart.")

(defparameter +globals+
  '(("Tab" :focus-next) ("Shift+Tab" :focus-previous))
  "Rank 50, on the app (0), also under a modal surface.")

(defparameter +window-globals+
  '(("F6" :window-next) ("Shift+F6" :window-previous) ("F10" :menu-bar))
  "Rank 50, on the app (0), stopped by a modal surface.")

(defparameter +drawing-gestures+ '(:press :context :middle :move)
  "What a drawing that hears the pointer has for itself.")

(defparameter +apple-keys+
  '(("Meta+a" "Ctrl+a") ("Meta+c" "Ctrl+c") ("Meta+x" "Ctrl+x") ("Meta+v" "Ctrl+v")
    ("Meta+z" "Ctrl+z") ("Shift+Meta+z" "Ctrl+Shift+z")
    ("Alt+ArrowLeft" "Ctrl+ArrowLeft") ("Alt+Shift+ArrowLeft" "Ctrl+Shift+ArrowLeft")
    ("Alt+ArrowRight" "Ctrl+ArrowRight") ("Alt+Shift+ArrowRight" "Ctrl+Shift+ArrowRight")
    ("Alt+Backspace" "Ctrl+Backspace") ("Alt+Delete" "Ctrl+Delete")
    ("Meta+ArrowLeft" "Home") ("Shift+Meta+ArrowLeft" "Shift+Home")
    ("Meta+ArrowRight" "End") ("Shift+Meta+ArrowRight" "Shift+End"))
  "(PRESSED MEANT): what the keys of a Mac mean in the tables above.")

(defparameter +ways-out+ '("Tab" "Shift+Tab" "F6" "Shift+F6")
  "The keys a drawing that hears keys does not get: a person can always leave it.")

(defparameter +tray-kinds+ '(:tray :menu-item)
  "What sends a click when it is chosen in a tray.")

(defparameter +scroll-keys+
  '(("PageDown" :scroll-page-down) ("PageUp" :scroll-page-up)
    ("Home" :scroll-first) ("End" :scroll-last)
    ("ArrowDown" :scroll-line-down) ("ArrowUp" :scroll-line-up))
  "Rank 45, on the nearest viewport that scrolls.")

(defparameter +change-actions+
  '(:check :option-next :option-previous :open-list :choose-option :step-up :step-down
    :value-first :value-last :grab :edit :cut :paste :undo :redo :drop-text)
  "What a read-only field does not do. The caret, the selection and the focus stay.")

(defparameter +row-actions+ '(:select :activate :choose-option :toggle-row :expand)
  "What needs a row or an option that is enabled and mounted.")

(defparameter +derivations+
  '(;; ---- hidden and off are inherited ----
    (logic:rule (:hidden ?h) :- (:node ?h ?k) (not (:visible ?h)))
    (logic:rule (:hidden ?h) :- (:child ?p ?h) (:hidden ?p))
    (logic:rule (:hidden ?h) :- (:child ?d ?h) (:node ?d :details) (not (:expanded ?d)))
    (logic:rule (:off ?h) :- (:node ?h ?k) (not (:enabled ?h)))
    (logic:rule (:off ?h) :- (:child ?p ?h) (:off ?p))
    ;; ---- surfaces and the one on top ----
    (logic:rule (:overlay ?h 20) :- (:node ?h :dialog) (:modal-node ?h))
    (logic:rule (:overlay ?h 30) :- (:node ?h :file-chooser))
    (logic:rule (:overlay ?h 40) :- (:node ?h :alert))
    (logic:rule (:surface ?h 10) :- (:current ?h))
    (logic:rule (:surface ?h ?r)
                :- (:current ?w) (:child ?w ?h) (:overlay ?h ?r) (not (:hidden ?h)))
    (logic:rule (:surface ?h 50) :- (:open ?h))
    (logic:rule (:is-surface ?h) :- (:surface ?h ?r))
    (logic:rule (:top-rank ?r) :- (aggregate :max ?r ?x (:surface ?y ?x)))
    (logic:rule (:top-candidate ?h ?n) :- (:top-rank ?r) (:surface ?h ?r) (:position ?h ?n))
    (logic:rule (:top-position ?n) :- (aggregate :max ?n ?x (:top-candidate ?y ?x)))
    (logic:rule (:top ?h) :- (:top-position ?n) (:top-candidate ?h ?n))
    (logic:rule (:modal 1) :- (:top ?s) (:overlay ?s ?r))
    (logic:rule (:covered 1) :- (:surface ?s ?r) (:overlay ?s ?r))
    (logic:rule (:within ?s ?h) :- (:is-surface ?s) (:child ?s ?h) (not (:is-surface ?h)))
    (logic:rule (:within ?s ?h) :- (:within ?s ?p) (:child ?p ?h) (not (:is-surface ?h)))
    (logic:rule (:reachable ?h) :- (:top ?h))
    (logic:rule (:reachable ?h) :- (:top ?s) (:within ?s ?h))
    (logic:rule (:in-closed ?h) :- (:node ?m :menu) (not (:open ?m)) (:child ?m ?h))
    (logic:rule (:in-closed ?h) :- (:in-closed ?p) (:child ?p ?h))
    ;; ---- what floats without being modal: a popover, a dialog with :modal nil ----
    (logic:rule (:floating ?h) :- (:node ?h :popover) (:reachable ?h) (not (:hidden ?h)))
    (logic:rule (:floating ?h)
                :- (:node ?h :dialog) (not (:modal-node ?h)) (:reachable ?h) (not (:hidden ?h)))
    (logic:rule (:front ?h) :- (:floating-position ?n) (:floating ?h) (:position ?h ?n))
    (logic:rule (:floating-at ?h ?n) :- (:floating ?h) (:position ?h ?n))
    (logic:rule (:any-floating 1) :- (:floating ?h))
    (logic:rule (:floating-position ?n) :- (aggregate :max ?n ?x (:floating-at ?y ?x)))
    (logic:rule (:inside ?h ?h) :- (:front ?h))
    (logic:rule (:inside ?h ?h) :- (:open ?h))
    (logic:rule (:front ?h) :- (:top ?h) (:overlay ?h ?r) (not (:any-floating 1)))
    (logic:rule (:inside ?s ?h) :- (:inside ?s ?p) (:child ?p ?h))
    ;; ---- focus ----
    (logic:rule (:focusable ?h)
                :- (:top ?s) (:within ?s ?h) (:node ?h ?k) (:focus-kind ?k)
                (not (:hidden ?h)) (not (:off ?h)) (not (:in-closed ?h)))
    (logic:rule (:focusable ?h)
                :- (:resizable ?h) (:reachable ?h) (not (:hidden ?h)) (not (:off ?h)))
    (logic:rule (:focusable ?h)
                :- (:top ?s) (:node ?s :menu) (:child ?s ?h) (:node ?h :menu)
                (not (:hidden ?h)) (not (:off ?h)))
    (logic:rule (:focusable ?s) :- (:top ?s) (:node ?s :alert))
    (logic:rule (:focusable ?s) :- (:top ?s) (:node ?s :file-chooser))
    (logic:rule (:focusable ?h)
                :- (:top ?s) (:within ?s ?h) (:hears ?h :key)
                (not (:hidden ?h)) (not (:off ?h)) (not (:in-closed ?h)))
    (logic:rule (:focus-order ?n ?h) :- (:focusable ?h) (:position ?h ?n))
    ;; ---- the nearest ancestor that ... ----
    (logic:rule (:scroller ?h ?h) :- (:scrollable ?h))
    (logic:rule (:scroller ?h ?s)
                :- (:child ?p ?h) (not (:scrollable ?h)) (not (:is-surface ?h)) (:scroller ?p ?s))
    (logic:rule (:has-context ?h) :- (:context-menu ?h ?m))
    (logic:rule (:context ?h ?h) :- (:has-context ?h))
    (logic:rule (:context ?h ?n) :- (:child ?p ?h) (not (:has-context ?h)) (:context ?p ?n))
    (logic:rule (:drag-source ?h ?h) :- (:draggable ?h))
    (logic:rule (:drag-source ?h ?s)
                :- (:child ?p ?h) (not (:draggable ?h)) (:drag-source ?p ?s))
    (logic:rule (:drop-place ?h ?h) :- (:drop-target ?h))
    (logic:rule (:drop-place ?h ?s)
                :- (:child ?p ?h) (not (:drop-target ?h)) (:drop-place ?p ?s))
    (logic:rule (:in-tray ?h) :- (:node ?h :tray))
    (logic:rule (:in-tray ?h) :- (:in-tray ?p) (:child ?p ?h))
    (logic:rule (:in-window ?w ?h) :- (:node ?w :window) (:child ?w ?h))
    (logic:rule (:in-window ?w ?h) :- (:in-window ?w ?p) (:child ?p ?h))
    (logic:rule (:elsewhere ?h) :- (:in-window ?w ?h) (not (:current ?w)))
    (logic:rule (:live ?h) :- (:reachable ?h) (not (:hidden ?h)) (not (:off ?h)))
    ;; a program's chords are those that are pressed, not what the platform means by them
    (logic:rule (:asked ?c) :- (:pressed ?c))
    (logic:rule (:translated 1) :- (:pressed ?c))
    (logic:rule (:asked ?c) :- (:key ?c) (not (:translated 1)))
    (logic:rule (:edit-what ?w ?h)
                :- (:key ?c) (:focus ?h) (:node ?h ?k) (:edit-binding ?k ?c ?w)
                (not (:refused :edit ?h)))
    (logic:rule (:typing 1) :- (:plain 1) (:focus ?h) (:node ?h ?k) (:text-kind ?k))
    (logic:rule (:typing 1) :- (:edit-what ?w ?h))
    (logic:rule (:row-off ?h) :- (:cursor-off ?h) (:key ?c))
    (logic:rule (:row-off ?h) :- (:pointed-off ?h))
    (logic:rule (:refused ?a ?h) :- (:read-only ?h) (:change-action ?a))
    (logic:rule (:refused ?a ?h) :- (:row-off ?h) (:row-action ?a))
    (logic:rule (:let-go ?h) :- (:captured ?h ?p) (not (:reachable ?h)))
    (logic:rule (:let-go ?h) :- (:captured ?h ?p) (:hidden ?h))
    (logic:rule (:let-go ?h) :- (:captured ?h ?p) (:off ?h) (/= ?p :scroll-thumb))
    (logic:rule (:let-go ?h)
                :- (:captured ?h ?p) (:node ?h ?k) (:pointer-binding ?k :press ?p :grab)
                (:refused :grab ?h)))
  "What the facts say about the tree.")

(defparameter +intents+
  '((logic:rule (:intent 5 :input-method ?h) :- (:key ?c) (:composing ?h))
    ;; a drawing has the keys to itself, but for the ways out
    (logic:rule (:intent 8 :press-key ?h)
                :- (:key ?c) (:focus ?h) (:hears ?h :key) (:live ?h) (not (:way-out ?c)))
    (logic:rule (:intent 10 :release ?h)
                :- (:key "Escape") (:captured ?h ?p) (/= ?p :drawing))
    ;; along a menu bar while one of its menus is open
    (logic:rule (:in-bar ?m) :- (:node ?b :menu-bar) (:child ?b ?m))
    (logic:rule (:intent 14 :open-menu ?m)
                :- (:pointer :move ?p ?m) (:in-bar ?m) (not (:open ?m)) (not (:off ?m))
                (:open ?o) (:in-bar ?o))
    (logic:rule (:intent 14 :open-menu ?m)
                :- (:pointer :press ?p ?m) (:in-bar ?m) (not (:open ?m)) (not (:off ?m))
                (:open ?o) (:in-bar ?o))
    ;; a press outside: it dismisses and does nothing else
    (logic:rule (:intent 15 :close-menu ?t)
                :- (:pointer :press ?p ?h) (:top ?t) (:node ?t :menu) (not (:inside ?t ?h)))
    (logic:rule (:intent 15 :close-menu ?t)
                :- (:pointer :context ?p ?h) (:top ?t) (:node ?t :menu) (not (:inside ?t ?h)))
    ;; the title of the open menu of a bar
    (logic:rule (:intent 14 :close-menu ?m)
                :- (:pointer :press :self ?m) (:in-bar ?m) (:open ?m))
    ;; a row has it before the widget it is in
    (logic:rule (:intent 19 :drag ?r)
                :- (:pointer :drag ?p ?h) (:live ?h) (:row ?h ?r) (:row-has ?r :drag))
    (logic:rule (:intent 19 :drop ?r)
                :- (:pointer :drop ?p ?h) (:live ?h) (:row ?h ?r) (:row-has ?r :on-drop))
    (logic:rule (:intent 21 :context-menu ?r)
                :- (:pointer :context ?p ?h) (:live ?h) (:row ?h ?r) (:row-has ?r :context-menu))
    (logic:rule (:intent 21 :context-menu ?r)
                :- (:key "Shift+F10") (:focus ?h) (:row ?h ?r) (:row-has ?r :context-menu))
    (logic:rule (:intent 15 :close-list ?f)
                :- (:pointer :press ?p ?h) (:list-open ?f) (/= ?h ?f))
    (logic:rule (:intent 15 :close ?f)
                :- (:pointer :press ?p ?h) (:front ?f) (:dismiss ?f :any) (not (:inside ?f ?h)))
    (logic:rule (:intent 19 ?a ?h)
                :- (:key ?c) (:focus ?h) (:list-open ?h) (:node ?h ?k) (:list-binding ?k ?c ?a)
                (not (:refused ?a ?h)))
    (logic:rule (:intent 20 ?a ?h)
                :- (:key ?c) (:focus ?h) (:node ?h ?k) (:binding ?k ?c ?a) (not (:refused ?a ?h)))
    (logic:rule (:intent 20 ?a ?h)
                :- (:pointer ?g ?p ?h) (:node ?h ?k) (:pointer-binding ?k ?g ?p ?a) (:live ?h)
                (not (:refused ?a ?h)))
    (logic:rule (:intent 18 :point ?h)
                :- (:pointer ?g ?p ?h) (:drawing-gesture ?g) (:hears ?h :pointer) (:live ?h))
    (logic:rule (:intent 20 :page-track ?h) :- (:pointer :press :track ?h) (:reachable ?h))
    (logic:rule (:intent 20 :grab ?h) :- (:pointer :press :scroll-thumb ?h) (:reachable ?h))
    (logic:rule (:intent 20 :drag ?s)
                :- (:pointer :drag ?p ?h) (:live ?h) (:drag-source ?h ?s))
    (logic:rule (:intent 20 :drop ?s)
                :- (:pointer :drop ?p ?h) (:live ?h) (:drop-place ?h ?s))
    (logic:rule (:intent 22 :context-menu ?n)
                :- (:pointer :context ?p ?h) (:live ?h) (:context ?h ?n))
    (logic:rule (:intent 22 :context-menu ?n) :- (:key "Shift+F10") (:focus ?h) (:context ?h ?n))
    ;; the menu of a tray is the system's: no surface of a window is over it
    (logic:rule (:intent 20 :click ?h)
                :- (:chosen ?h) (:in-tray ?h) (:node ?h ?k) (:tray-kind ?k)
                (not (:hidden ?h)) (not (:off ?h)))
    (logic:rule (:intent 20 :drop-files ?w)
                :- (:files-dropped 1) (:current ?w) (:hears ?w :drop) (not (:covered 1))
                (not (:off ?w)))
    (logic:rule (:intent 30 :tell-text ?w)
                :- (:text-dropped 1) (:current ?w) (:hears ?w :drop-text) (not (:covered 1))
                (not (:off ?w)))
    (logic:rule (:intent 25 ?a ?s)
                :- (:key ?c) (:top ?s) (:node ?s ?k) (:surface-binding ?k ?c ?a))
    (logic:rule (:intent 26 :close ?f)
                :- (:key "Escape") (:front ?f) (:dismiss ?f ?m) (/= ?m :none))
    (logic:rule (:intent 30 :click ?h)
                :- (:asked ?c) (:shortcut ?h ?c) (not (:typing 1)) (not (:modal 1))
                (not (:hidden ?h)) (not (:off ?h)) (not (:elsewhere ?h)))
    (logic:rule (:intent 40 :shortcut 0) :- (:asked ?c) (:subscribed ?c) (not (:typing 1)))
    (logic:rule (:intent 45 ?a ?s)
                :- (:key ?c) (:scroll-key ?c ?a) (:focus ?h) (:scroller ?h ?s))
    (logic:rule (:intent 46 ?a ?s)
                :- (:key ?c) (:scroll-key ?c ?a) (:top ?t) (:scroller ?t ?s))
    (logic:rule (:intent 44 :scroll-strip ?h)
                :- (:pointer :wheel :tab ?h) (:reachable ?h) (:wide-strip ?h))
    (logic:rule (:intent 45 :scroll-wheel ?s)
                :- (:pointer :wheel ?p ?h) (:reachable ?h) (:scroller ?h ?s))
    (logic:rule (:intent 50 ?a 0) :- (:key ?c) (:global ?c ?a))
    (logic:rule (:intent 50 ?a 0) :- (:key ?c) (:window-global ?c ?a) (not (:modal 1)))
    (logic:rule (:intent 60 :edit ?h)
                :- (:key ?c) (:focus ?h) (:node ?h ?k) (:text-kind ?k) (not (:refused :edit ?h)))
    ;; ---- the cursor ----
    (logic:rule (:cursor-shape ?s)
                :- (:pointer ?g ?p ?h) (:node ?h ?k) (:cursor ?k ?p ?s) (:live ?h))
    (logic:rule (:cursor-shape :resize) :- (:pointer ?g :divider ?h) (:resizable ?h) (:live ?h)))
  "What an event does.")

(defun table-rules (relation table)
  "One fact rule per kind and chord of a (KINDS CHORDS ACTION) table."
  (loop for (kinds chords action) in table
        nconc (loop for kind in kinds
                    nconc (loop for chord in chords
                                collect `(logic:rule (,relation ,kind ,chord ,action))))))

(defun rendered-rules ()
  "A fresh list of the default rules, as logic-protocol rule forms."
  (append
   (loop for kind in +focus-kinds+ collect `(logic:rule (:focus-kind ,kind)))
   (loop for kind in +text-kinds+ collect `(logic:rule (:text-kind ,kind)))
   (loop for action in +change-actions+ collect `(logic:rule (:change-action ,action)))
   (loop for action in +row-actions+ collect `(logic:rule (:row-action ,action)))
   (table-rules :binding +bindings+)
   (table-rules :binding +text-bindings+)
   (table-rules :edit-binding +edit-bindings+)
   (table-rules :list-binding +list-bindings+)
   (table-rules :surface-binding +surface-bindings+)
   (table-rules :cursor +cursors+)
   (loop for (kinds gesture parts action) in +pointer-bindings+
         nconc (loop for kind in kinds
                     nconc (loop for part in parts
                                 collect `(logic:rule
                                           (:pointer-binding ,kind ,gesture ,part ,action)))))
   (loop for row in +globals+ collect `(logic:rule (:global ,@row)))
   (loop for row in +window-globals+ collect `(logic:rule (:window-global ,@row)))
   (loop for row in +scroll-keys+ collect `(logic:rule (:scroll-key ,@row)))
   (loop for gesture in +drawing-gestures+
         collect `(logic:rule (:drawing-gesture ,gesture)))
   (loop for chord in +ways-out+ collect `(logic:rule (:way-out ,chord)))
   (loop for kind in +tray-kinds+ collect `(logic:rule (:tray-kind ,kind)))
   (copy-tree +derivations+)
   (copy-tree +intents+)))
