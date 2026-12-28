(defpackage #:ui-backend-rendered
  (:documentation "Drawn widgets for ui-protocol: nothing here opens a window or touches a GPU. ICU is
loaded, through cl-stack-unicode. The contracts are \"UI3 contract, the core (ui-backend-rendered)\",
\"UI4 contract (text input)\" and \"UI5 contract, the core (accessibility as data)\" in cl-stack's
docs/capabilities/ui.md.")
  (:use #:cl)
  (:local-nicknames (#:ui #:stack-ui)
                    (#:canvas #:canvas-protocol)
                    (#:theme #:theme-protocol)
                    (#:layout #:ui-layout)
                    (#:logic #:logic-protocol)
                    (#:unicode #:unicode-protocol)
                    (#:bt #:bordeaux-threads-2))
  (:export
   ;; the backend
   #:rendered-backend #:make-rendered-backend
   #:rendered-backend-host #:rendered-backend-measurer #:rendered-backend-theme
   #:rendered-backend-scheme #:rendered-backend-scale #:rendered-backend-width
   #:rendered-backend-height #:rendered-backend-rules
   ;; the host
   #:rendered-host #:host-capabilities #:host-request-redraw #:host-set-cursor
   #:host-clipboard-text #:host-scale-factor #:host-appearance #:host-theme #:host-measurer
   #:host-place-input-method #:host-set-text-input #:host-cancel-composition
   #:host-platform #:host-accessibility-changed
   #:host-activate-window #:host-trays-changed
   #:recording-host #:make-recording-host #:recording-host-calls #:reset-recording-host
   ;; a run: input, picture, and what an agent or a test reads
   #:rendered-input #:rendered-explain
   #:rendered-draw-list #:rendered-damage #:rendered-counts #:rendered-next-timer
   #:rendered-rectangle #:rendered-visible-rectangle #:rendered-node-at #:rendered-window
   #:rendered-surface
   #:rendered-focus #:rendered-focus-order #:rendered-hover #:rendered-cursor
   #:rendered-text-selection #:rendered-caret-rectangle #:rendered-selection-rectangles
   #:rendered-text-lines
   #:rendered-composition #:rendered-undo-counts
   #:rendered-scroll #:rendered-layout-report #:rendered-snapshot
   #:rendered-trays
   ;; which window all of these mean
   #:rendered-windows #:with-rendered-window #:call-with-rendered-window
   ;; a run for an assistive client
   #:rendered-accessibility-tree #:rendered-accessibility-update #:rendered-accessibility-act
   ;; one widget, with no run
   #:draw-context #:make-draw-context #:draw-context-theme #:draw-context-scheme
   #:draw-context-measurer #:draw-context-scale #:draw-context-images
   #:draw-widget #:widget-size #:widget-parts #:widget-theme #:widget-kind
   ;; data
   #:rendered-widgets #:rendered-rules #:rendered-accessibility-words))
