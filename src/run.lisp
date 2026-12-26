(in-package #:ui-backend-rendered)

;;; What a host, a test or an agent asks a run. All of it belongs to the UI thread.

(defun run-backend (run)
  "RUN's backend, which must be this one."
  (let ((backend (ui:ui-run-backend run)))
    (check-type backend rendered-backend)
    backend))

(defun native-at (run key-path)
  "The native mounted at KEY-PATH, or NIL."
  (check-type key-path list)
  (let ((handle (and key-path (ui:ui-handle run key-path))))
    (and handle (find-native (run-backend run) handle))))

(defun path-of (run native)
  (and native (key-path run native)))

(defun rendered-draw-list (run &optional window)
  "The picture of the window as a valid draw list in units, back to front. One window shows
at a time: for the key path WINDOW of another one the answer is NIL."
  (ui:check-ui-thread run 'rendered-draw-list)
  (let ((backend (run-backend run)))
    (when (or (null window)
              (eq (native-at run window) (stage-window (backend-stage backend))))
      (window-picture backend))))

(defun rendered-damage (run)
  "The rectangles that changed since the last call, which are then forgotten. They may be
larger than what changed, never smaller."
  (ui:check-ui-thread run 'rendered-damage)
  (let ((stage (backend-stage (run-backend run))))
    (shiftf (stage-damage stage) '())))

(defun rendered-counts (run)
  "A plist of counters that only grow: :PICTURES node pictures built, :LAYOUTS layouts
solved, :PROGRAMS runs of the rule program."
  (ui:check-ui-thread run 'rendered-counts)
  (copy-list (stage-counts (backend-stage (run-backend run)))))

(defun rendered-rectangle (run key-path &optional (part :self) index)
  "(X Y WIDTH HEIGHT) in the window of a node or of its PART, scrolling applied, not clipped;
NIL when it is not shown."
  (ui:check-ui-thread run 'rendered-rectangle)
  (let* ((backend (run-backend run)) (native (native-at run key-path)))
    (cond ((null native) nil)
          ((and (eq part :list) (eq native (stage-open-menu (backend-stage backend))))
           (copy-list (stage-menu-list (backend-stage backend))))
          ((null (native-rectangle native)) nil)
          ((eq part :self) (copy-list (native-rectangle native)))
          (t (copy-list (third (find-if (lambda (row)
                                          (and (eq (first row) part) (equal (second row) index)))
                                        (native-parts backend native))))))))

(defun native-parts (backend native)
  (widget-parts (native-kind native) (widget-props (backend-run backend) native)
                (native-states backend native) (native-rectangle native)
                (backend-context backend)))

(defun rendered-window (run)
  "The key path of the window shown, or NIL."
  (ui:check-ui-thread run 'rendered-window)
  (path-of run (stage-window (backend-stage (run-backend run)))))

(defun rendered-scroll (run key-path)
  "(X Y), the offset of what the node at KEY-PATH scrolls. NIL when there is no such node."
  (ui:check-ui-thread run 'rendered-scroll)
  (let ((native (native-at run key-path)))
    (and native (copy-list (offset native)))))

(defun rendered-layout-report (run)
  "NIL, or ui-layout's report when the window's layout has no solution; its second value is
the path of the container."
  (ui:check-ui-thread run 'rendered-layout-report)
  (let ((tree (stage-tree (backend-stage (run-backend run)))))
    (and tree (layout:layout-tree-report tree))))

(defun rendered-snapshot (run)
  "The native tree, (CLASS KEY PROPS CHILDREN) for each root, in the shape of the headless
backend's UI-SNAPSHOT."
  (ui:check-ui-thread run 'rendered-snapshot)
  (labels ((snapshot (native)
             (list (native-class native) (ui:ui-handle-key run (native-handle native))
                   (copy-alist (native-props native))
                   (mapcar #'snapshot (native-children native)))))
    (mapcar #'snapshot (stage-roots (backend-stage (run-backend run))))))
