# ui-backend-rendered

Drawn widgets for [ui-protocol](https://github.com/egao1980/ui-protocol): the widgets, the layout and the input rules of a backend that draws everything itself. It turns a ui run into a [canvas-protocol](https://github.com/egao1980/canvas-protocol) draw list, and pointer and key events into the program's events. It opens no window and touches no GPU. The window system is a host that you pass in.

[ui-backend-impeller](https://github.com/egao1980/ui-backend-impeller) is the first host: SDL3 windows drawn with Impeller. To show a program in a window, use that. This system is for a second backend, for pictures of a UI with no window, and for tests.

## A run with no window

```lisp
(asdf:load-system "ui-backend-rendered")

(defclass counter () ())
(defmethod stack-ui:ui-init ((program counter)) 0)
(defmethod stack-ui:ui-update ((program counter) model message)
  (if (eq message :more) (1+ model) model))
(defmethod stack-ui:ui-view ((program counter) model)
  (stack-ui:window (list (stack-ui:text (format nil "~D" model) :key "count")
                         (stack-ui:button "More" :key "more" :on-click :more))
                   :key "main" :title "Counter"))

(let ((run (stack-ui:make-ui-run (make-instance 'counter)
                                 (ui-backend-rendered:make-rendered-backend :width 320 :height 200))))
  (stack-ui:ui-run-start run)
  (stack-ui:ui-run-step run)
  (ui-backend-rendered:rendered-input run '(:key :chord "Enter"))   ; the button has the focus
  (stack-ui:ui-run-step run)
  (ui-backend-rendered:rendered-draw-list run))   ; the window, with the number 1
```

Every `rendered-` function that takes a run belongs to the thread that started it. Elsewhere it signals `ui-wrong-thread`.

## Write a host

A backend for another window system needs three things. All of it is exported and has docstrings.

**1. A renderer**, canvas-protocol's `draw-renderer`. The core never sees it: the host asks for `(rendered-draw-list run)`, in units, back to front, and gives it to `render-draw-list` at its scale.

**2. A measurer**, canvas-protocol's `text-measurer`, from `host-measurer`: the one whose layouts match what the renderer draws. Without one the core takes the fixed measurer, which knows no font. One that measures whole strings is enough for every widget. With `:cluster-boxes` and `:hit-testing` the measurer itself says where a caret stands and what a click hits; without them the core adds up the widths of the parts. Text from right to left needs both and `:bidi`.

**3. A host**, a subclass of `rendered-host`. It specialises what it has; every generic function has a default.

| Function | Called | Default |
|---|---|---|
| `host-capabilities` | to know what the host does itself: a list of the words below | `NIL` |
| `host-measurer` `host-theme` `host-scale-factor` `host-appearance` | when the backend is made and again when a run starts, for what the maker was not given | the fixed measurer, canvas-protocol's theme, 1, `:light` |
| `host-platform` | for `Mod` in a chord and the keys of text fields: `:apple` or `:other` | `:other` |
| `host-request-redraw` | when something in a rectangle changed | nothing |
| `host-set-cursor` | when the pointer's shape becomes `:default` `:pointer` `:text` `:resize-horizontal` or `:resize-vertical` | nothing |
| `host-clipboard-text`, `(setf host-clipboard-text)` | for paste, copy and cut | a text kept in the host |
| `host-set-text-input` | when typed text is wanted (`:text` `:number` `:password`) or no longer (`NIL`) | nothing |
| `host-place-input-method` | when the caret's rectangle moves | nothing |
| `host-cancel-composition` | when the core ends a composition by itself | nothing |
| `host-accessibility-changed` | when a client that read the accessibility tree may want it again | nothing |
| `host-activate-window` | when F6 asks for another window; only with `:windows` | nothing |
| `host-trays-changed` | when the tray's data changed; only with `:tray` | nothing |

**What a host cannot do** it leaves out of `host-capabilities`: `:redraw` `:cursor` `:clipboard` `:input-method` `:appearance` `:windows` `:tray`. The core goes by two of them. Without `:windows` one window node shows at a time, and F6 goes on to the next. Without `:tray` a program with a `tray` node runs and shows none, and `backend-capabilities` says so. The other words are for whoever reads the host: the core calls the function either way, and the default does no harm. It refuses no widget on a host's behalf ([#1](https://github.com/egao1980/ui-backend-rendered/issues/1)).

**The backend** is a subclass of `rendered-backend`, or `make-rendered-backend` with `:host`. The host's loop does this:

1. Turn an event of the window system into one of the core's and call `rendered-input`. The events are lists such as `(:pointer-down :x 10 :y 20 :button :left)`, `(:key :chord "Ctrl+A")`, `(:text :text "a")`, `(:resize :width 400 :height 300)`. The whole table is under "Input" in the contract, with what later slices added.
2. Call `stack-ui:ui-run-step`.
3. When `rendered-damage` has rectangles, draw `rendered-draw-list` again.
4. Sleep no longer than `rendered-next-timer` says.

**Take the draw list only to show it.** The core counts a question as read once a host has asked for the picture with it (0.1.1). An alert that is new, that asks something else or that was answered begins at its first button, and an answer from before that picture does nothing: Enter pressed twice, a click that began on the last question, a key still held down. For a picture that no person sees, take a capture. A run whose picture nobody ever asked for has no such rule, so a test without drawing needs no change. Give the core what is queued before you draw, or a key pressed while the program was busy comes after the picture and counts as an answer to it.

`stack-ui:backend-wait` and `stack-ui:backend-capture` are the backend's own. For a capture take `(rendered-draw-list run nil t)`: it hides what an agent may not read.

`recording-host` writes down what it is told. It is for tests of a host's loop. `tests/second-host-test.lisp` is a small host that is no window: it draws programs of ui-protocol's gallery on canvas-protocol's recording renderer, and as SVG with [canvas-backend-svg](https://github.com/egao1980/canvas-backend-svg):

```lisp
(canvas:to-html (canvas:drawing-node (ui-backend-rendered:rendered-draw-list run)
                                     :width 320 :height 200 :id "counter"
                                     :backend canvas-backend-svg:*svg-drawing-backend*))
```

## One widget, with no run

A toolkit that has controls of its own can take single widgets.

| Call | What it gives |
|---|---|
| `(make-draw-context :scheme :dark :scale 2)` | what a widget is drawn with: also `:theme`, `:measurer`, `:images` |
| `(draw-widget :button '(:label "More") '(:hover t) '(0 0 80 28) context)` | the draw list |
| `(widget-size :button '(:label "More") '() context)` | the natural width and height |
| `(widget-parts kind props states rectangle context)` | the parts and their places, for hit testing |
| `(widget-theme kind props states part)` | the theme's component, variant and states |
| `(rendered-widgets)` | the table of all kinds and how far each is drawn |

## Several windows, trays and drops

- **`:windows`: several windows at a time.** Each visible window node then has its own picture, size, scale, focus, offsets and accessibility tree. `(with-rendered-window (run '("two")) …)` says which window every `rendered-` function in its body means, `rendered-input` too; for a window that is not shown the body does not run and the value is `NIL`. Outside of it the active window is meant, the last that got `(:window-focus :focused t)`. `rendered-windows` lists the windows. A call of the host about a window is made inside that window. F6 asks for the next one with `host-activate-window`. A program has one display, so a view that chooses by the width of the display goes by the active window. A window that is hidden and shown again has its focus, its offsets and its size again.
- **`:tray`: trays as data.** `rendered-trays` says what to show and `host-trays-changed` that it is another now. `(:tray :key-path PATH)` is a choice in one.
- **Drops from outside** come as `(:drop-files :x X :y Y :paths PATHS)` and `(:drop-text :x X :y Y :text TEXT)`. A text on a field that can be edited is typed there. Anywhere else the window gets it with `:on-drop-text`.
- **Limits:** one `constrained` without a solution stops the layout of its window. A drawing that is disabled or hidden while a button is down on it is not told that the press ended: the core sends the `:leave`, and ui-protocol gives no event to such a node ([ui-protocol#119](https://github.com/egao1980/ui-protocol/issues/119)).
- With the `host-platform` `:apple` the text fields and the lists take a Mac's keys.

## The accessibility tree as data

The core gives the tree as data and takes what a client asks as data. The names are AccessKit's, as keywords; `(rendered-accessibility-words)` has the tables.

| Call, on the UI thread | What it gives |
|---|---|
| `(rendered-accessibility-tree run)` | `(:token T :root ID :focus ID :nodes ((ID ROLE PROPERTIES CHILDREN)…))`, places in physical pixels |
| `(rendered-accessibility-update run token)` | what is new since that token, in the same form, or `NIL` |
| `(rendered-accessibility-act run '(:action :click :target ID))` | `(:done EVENT…)` or `(:refused REASON)` |
| `(rendered-text-lines run key-path)` | the lines of a text field with the place of each character |

`host-accessibility-changed` tells a host that there may be something new, once until it asks again. A run that nobody asked makes no node.

- A request does what the person's own hand would do: the same rules, the same events, `:user` as their origin, and one undo step for a text. Setting a selection or a value does not move the focus.
- One difference to the pointer: a person's first click elsewhere only closes an open list of options or a popover with `:dismiss :any`. A client's `:click` does what it names at once and leaves those open. Behind an open menu a client is refused with `:not-now`, as a person's click there only closes the menu.
- What an input method composes is entered before a request is done, as a press of the pointer enters it. Only scrolling the field itself leaves it.
- While a dialog, an alert or a file chooser shows, the tree has only that, with its popovers, and a menu of the bar that is open over it.
- A list, a tree, a table and a block of code have the rows in view and one more at each edge. A text field has all its text and the places of what is in view.
- An item of a tree is below the item it is in, and its place is counted among those beside it. The items that hold one in view are there too, also when they are scrolled away.
- A secret field gives its role, its caption and its flags, and takes a new text. Any other secret has eight bullets for its name, also when it has no name or an empty text, and tells no value, state, position or count. A name the program writes itself, `:a11y (:label ...)`, is public and is told, as in `ui-tree`. So a client hears neither whether a secret box is checked nor which secret option is chosen.
- A row of a table that can be chosen is a toggle for a client of UI Automation, on when it is chosen: AccessKit gives such a client no selection of rows. Toggling the chosen row leaves it chosen where one is chosen at a time.
- A client cannot extend a selection of several rows (a click takes one row), activate a row, type a date, or walk through a label character by character. A row of a table is named by the texts of its cells ("Ada, 36"; a cell with no text gives nothing) and goes by its place: after sorting the nodes stay and the texts move. In a table with `:row-key` it goes by its record: the nodes move with their texts, and so do the cursor and the start of a selection.

## Text and secrets

The keys of the text fields and what a node marked `:a11y (:secret t)` shows, copies and tells are written in ui-backend-impeller's README ([Text](https://github.com/egao1980/ui-backend-impeller#text), [Secrets](https://github.com/egao1980/ui-backend-impeller#secrets)). They are this system's rules and hold on every host. `rendered-snapshot`, `rendered-rectangle` and `rendered-draw-list` without its last argument are the program's own view: they have the values or the sizes.

## What it needs

No library of a window system, here or below; a test walks the dependencies. Loaded are ICU, through [cl-stack-unicode](https://github.com/egao1980/cl-stack-unicode), and what canvas-protocol brings: cffi, and on Windows the system's `bcrypt.dll`. A test compares what is loaded with that list.

## Where it came from

Up to version 0.4.1 of ui-backend-impeller this was its system `ui-backend-impeller/core`. It was moved here with its history from commit [`048b5d5`](https://github.com/egao1980/ui-backend-impeller/commit/048b5d5), `src/core` to `src` and `tests/core` to `tests`. The package was named `ui-backend-rendered` from the start, so no symbol changed. In the older commit messages `ui-backend-impeller#N` is an issue there.

The contracts are "UI3 contract, the core", "UI4 contract (text input)", "UI5 contract, the core", "UI6 contract" and "UIR as built" in [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md).

## Changes

**0.1.4** In a row, a toolbar or a status bar, the texts of the children stand on one line, whatever their sizes and heights ([#7](https://github.com/egao1980/ui-backend-rendered/issues/7)). A widget says where its first line is (`:line` in `define-widget`); images, cards and columns have none and stand at the bottom as before. A change of the scheme lays nothing out and measures no text again when the two schemes of the theme differ in colours and shadows only ([ui-backend-rendered-html#6](https://github.com/egao1980/ui-backend-rendered-html/issues/6)).

**0.1.3** No dependency on bordeaux-threads: the run is asked which thread it belongs to. The system makes no thread and waits only through `ui-run-wait` of ui-protocol.

**0.1.0** The core of ui-backend-impeller 0.4.1, unchanged, as a system of its own.

## Tests

```sh
cl-repo test --system ui-backend-rendered/tests
```

## Licence

MIT.
