(in-package #:ui-backend-rendered)

;;; What a host, a test or an agent asks a run. All of it belongs to the UI thread.

(defun run-backend (run)
  "RUN's backend, which must be this one."
  (let ((backend (ui:ui-run-backend run)))
    (check-type backend rendered-backend)
    backend))

(defun mounted-at (run key-path)
  "The native mounted at KEY-PATH in any window, or NIL."
  (check-type key-path list)
  (let ((handle (and key-path (ui:ui-handle run key-path))))
    (and handle (find-native (run-backend run) handle))))

(defun native-at (run key-path)
  "The native mounted at KEY-PATH in the window that is meant or in a tray, or NIL."
  (let ((native (mounted-at run key-path)))
    (and native
         (in-stage-p (backend-stage (run-backend run)) (root-of native))
         native)))

(defun path-of (run native)
  (and native (key-path run native)))

(defun rendered-draw-list (run &optional window capture)
  "The picture of the window as a valid draw list in units, back to front. One window shows
at a time: for the key path WINDOW of another one the answer is NIL. With CAPTURE it is the
picture for a reader that is not the person at the window: it has what an agent is told of a
secret node and of all below it, the same marks for any other text, no caret and no
selection, and is laid out with these. Asking changes nothing in what shows. Without CAPTURE the
picture counts as seen: an alert takes no answer from before that."
  (ui:check-ui-thread run 'rendered-draw-list)
  (let ((backend (run-backend run)))
    (when (or (null window)
              (eq (native-at run window) (stage-window (backend-stage backend))))
      (if capture
          (call-as-captured backend (lambda () (window-picture backend)))
          (prog1 (window-picture backend)
            (note-drawn backend))))))

(defun rendered-damage (run)
  "The rectangles that changed since the last call, which are then forgotten. They may be
larger than what changed, never smaller."
  (ui:check-ui-thread run 'rendered-damage)
  (let ((stage (backend-stage (run-backend run))))
    (shiftf (stage-damage stage) '())))

(defun rendered-counts (run)
  "A plist of counters that only grow: :PICTURES node pictures built, :LAYOUTS layouts
solved, :PROGRAMS runs of the rule program, :ACCESSIBILITY nodes of the accessibility tree made."
  (ui:check-ui-thread run 'rendered-counts)
  (copy-list (stage-counts (backend-stage (run-backend run)))))

(defun rendered-rectangle (run key-path &optional (part :self) index)
  "(X Y WIDTH HEIGHT) in the window of a node or of its PART, scrolling applied, not clipped;
NIL when it is not shown."
  (ui:check-ui-thread run 'rendered-rectangle)
  (let ((backend (run-backend run)) (native (native-at run key-path)))
    (copy-list
     (cond ((null native) nil)
           ;; a context menu has a list and no title
           ((and (eq part :list) (native-list native)))
           ((null (native-rectangle native)) nil)
           ((eq part :self) (native-rectangle native))
           (t (third (find-if (lambda (row)
                                (and (eq (first row) part) (equal (second row) index)))
                              (native-parts backend native))))))))

(defun native-parts (backend native)
  (widget-parts (native-kind native) (widget-props (backend-run backend) native)
                (native-states backend native) (native-rectangle native)
                (backend-context backend)))

(defun rendered-visible-rectangle (run key-path &optional capture)
  "(X Y WIDTH HEIGHT), the part of the node's rectangle that is seen: what its containers
scroll away and the window cuts off is not in it. NIL when nothing of it is. What lies over
it does not count. With CAPTURE it is the place in RENDERED-DRAW-LIST's capture."
  (ui:check-ui-thread run 'rendered-visible-rectangle)
  (let ((backend (run-backend run)))
    (flet ((visible ()
             (let ((native (native-at run key-path)))
               (when native
                 (copy-list (visible-part backend native))))))
      (if capture
          (call-as-captured backend #'visible)
          (visible)))))

(defun rendered-window (run)
  "The key path of the window shown, or NIL."
  (ui:check-ui-thread run 'rendered-window)
  (path-of run (stage-window (backend-stage (run-backend run)))))

(defun rendered-scroll (run key-path)
  "(X Y), the offset of what the node at KEY-PATH scrolls. NIL when there is no such node."
  (ui:check-ui-thread run 'rendered-scroll)
  (let ((native (native-at run key-path)))
    (and native (copy-list (offset native)))))

(defun natives-without-width (stage)
  "The outermost natives in the window shown that have a place and no width."
  (labels ((below (native)
             (loop for child in (flow-children native)
                   for rectangle = (native-rectangle child)
                   when rectangle
                     append (if (plusp (third rectangle)) (below child) (list child)))))
    (when (stage-window stage)
      (below (stage-window stage)))))

(defun rendered-layout-report (run)
  "What is wrong with the window's layout, or NIL. When it has no solution: ui-layout's
report, and as second value the path of the container. Else (:NO-WIDTH (KEY-PATH...)) for
nodes that show and got no width."
  (ui:check-ui-thread run 'rendered-layout-report)
  (let* ((stage (backend-stage (run-backend run))) (tree (stage-tree stage)))
    (multiple-value-bind (report path) (and tree (layout:layout-tree-report tree))
      (if report
          (values report path)
          (let ((none (natives-without-width stage)))
            (when none
              (list :no-width (mapcar (lambda (native) (path-of run native)) none))))))))

(defun rendered-node-at (run x y)
  "The key path of the deepest node at the point X, Y of the window, or NIL."
  (ui:check-ui-thread run 'rendered-node-at)
  (check-type x real)
  (check-type y real)
  (let ((hit (find-hit (run-backend run) x y)))
    (and hit (path-of run (hit-native hit)))))

(defun rendered-surface (run)
  "The key path of the surface on top: the window, a modal one over it, or an open menu."
  (ui:check-ui-thread run 'rendered-surface)
  (path-of run (stage-top (backend-stage (run-backend run)))))

(defun rendered-focus (run)
  "The key path of the node that has the focus, or NIL."
  (ui:check-ui-thread run 'rendered-focus)
  (path-of run (stage-focus (backend-stage (run-backend run)))))

(defun rendered-focus-order (run)
  "The key paths of the nodes Tab goes through, in its order."
  (ui:check-ui-thread run 'rendered-focus-order)
  (loop for native in (stage-order (backend-stage (run-backend run)))
        collect (path-of run native)))

(defun rendered-hover (run)
  "The key path of the node under the pointer, or NIL."
  (ui:check-ui-thread run 'rendered-hover)
  (let ((hit (stage-hover (backend-stage (run-backend run)))))
    (and hit (path-of run (hit-native hit)))))

(defun rendered-cursor (run)
  "The pointer's shape: :DEFAULT :POINTER :TEXT :RESIZE-HORIZONTAL or :RESIZE-VERTICAL."
  (ui:check-ui-thread run 'rendered-cursor)
  (stage-cursor (backend-stage (run-backend run))))

(defun rendered-text-selection (run key-path)
  "(ANCHOR . CARET) of the text field at KEY-PATH, indices of its text; equal when nothing is
selected. NIL when no text field is there."
  (ui:check-ui-thread run 'rendered-text-selection)
  (let ((native (native-at run key-path)))
    (when (and native (member (native-kind native) +text-kinds+))
      (multiple-value-call #'cons (text-ends (run-backend run) native)))))

(defun seen-rectangles (run key-path)
  "What is seen of the caret and of the selection of the text field at KEY-PATH, two values: a
rectangle or NIL, and a list of them."
  (let* ((backend (run-backend run)) (native (native-at run key-path))
         (seen (and native (native-rectangle native) (member (native-kind native) +text-kinds+)
                    (visible-part backend native))))
    (when seen
      (multiple-value-bind (caret selection)
          (field-rectangles (native-kind native) (props-of backend native)
                            (native-states backend native) (control-of backend native)
                            (backend-context backend))
        (flet ((seen-part (rectangle) (and rectangle (meet rectangle seen))))
          (values (seen-part caret) (remove nil (mapcar #'seen-part selection))))))))

(defun rendered-caret-rectangle (run key-path)
  "(X Y WIDTH HEIGHT) of the caret of the text field at KEY-PATH in the window, scrolling applied.
NIL when the field shows none or it is clipped away."
  (ui:check-ui-thread run 'rendered-caret-rectangle)
  (values (seen-rectangles run key-path)))

(defun rendered-selection-rectangles (run key-path)
  "The rectangles (X Y WIDTH HEIGHT) the selection of the text field at KEY-PATH shows in, top to
bottom and left to right; NIL for none."
  (ui:check-ui-thread run 'rendered-selection-rectangles)
  (values (nth-value 1 (seen-rectangles run key-path))))

(defun rendered-composition (run)
  "What the input method composes now, a plist of :KEY-PATH :TEXT :START :LENGTH, or NIL. :TEXT is
:REDACTED in a secret field, which tells no numbers either."
  (ui:check-ui-thread run 'rendered-composition)
  (let* ((backend (run-backend run)) (composition (stage-composition (backend-stage backend))))
    (when composition
      (let ((native (composition-native composition)))
        (list* :key-path (path-of run native)
               (if (native-secrecy native)
                   (list :text :redacted :start nil :length nil)
                   (list :text (copy-seq (composition-text composition))
                         :start (composition-start composition)
                         :length (composition-length composition))))))))

(defun rendered-undo-counts (run key-path)
  "(UNDO . REDO), how many edits of the text field at KEY-PATH can be undone and redone. NIL when no
text field is there."
  (ui:check-ui-thread run 'rendered-undo-counts)
  (let ((native (native-at run key-path)))
    (when (and native (member (native-kind native) +text-kinds+))
      (let ((history (history-of native)))
        (if history
            (cons (length (history-undos history)) (length (history-redos history)))
            (cons 0 0))))))

(defun rendered-next-timer (run)
  "Seconds until something is due by itself, a tooltip or what the program scheduled, 0 when
it is due already; NIL when nothing is. A host with an event loop of its own waits no longer
than that before it calls UI:UI-RUN-STEP."
  (ui:check-ui-thread run 'rendered-next-timer)
  (let* ((backend (run-backend run))
         (timer (first (stage-timers (backend-stage backend)))))
    (when timer
      (max 0 (- (timer-due timer) (ui:backend-clock backend))))))

(defun rendered-snapshot (run)
  "The native tree, (CLASS KEY PROPS CHILDREN) for each root, in the shape of the headless
backend's UI-SNAPSHOT."
  (ui:check-ui-thread run 'rendered-snapshot)
  (labels ((snapshot (native)
             (list (native-class native) (ui:ui-handle-key run (native-handle native))
                   (copy-alist (native-props native))
                   (mapcar #'snapshot (native-children native)))))
    (mapcar #'snapshot (stage-roots (backend-stage (run-backend run))))))
