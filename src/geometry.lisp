(in-package #:ui-backend-rendered)

;;; Where everything stands. One layout tree for the window shown, updated in place; then
;;; each native gets its rectangle, floats are moved to their places and offsets are held to
;;; what there is to scroll.

(defun widget-size-of (backend native width)
  (widget-size (native-kind native) (widget-props (backend-run backend) native)
               (native-given native) (backend-context backend) width))

(defun measure-native (backend datum width)
  "The measurer of the layout tree. DATUM is (HANDLE TICK): the native's text may differ
with the tick, so an old answer is never taken for a new text."
  (widget-size-of backend (find-native backend (first datum)) width))

(defun box-form (backend box)
  "What BOX says, to compare it with another. A measured box stands for its size: alone, and
at the width it has now. A text that is as large as the one before is no new layout."
  (list (layout:box-key box) (layout:box-scroll box) (layout:box-flexible box)
        (layout:box-content box) (layout:box-constraints box)
        (let ((datum (layout:box-measured box)))
          (when datum
            (let* ((native (find-native backend (first datum)))
                   (width (third (native-rectangle native))))
              (list* (first datum)
                     (multiple-value-list (widget-size-of backend native nil))
                     (when width
                       (multiple-value-list (widget-size-of backend native width)))))))
        (loop for child in (layout:box-children box) collect (box-form backend child))))

(defun window-room (backend window)
  "The size of the layout: the backend's, else the window's own, else as large as needed."
  (flet ((size (own wished)
           (if (or own wished)
               (snap (backend-context backend) (or own wished))
               :natural)))
    (values (size (rendered-backend-width backend) (prop window :width))
            (size (rendered-backend-height backend) (prop window :height)))))

(defun bar-height (backend window)
  "The height of WINDOW's menu bar, 0 for none."
  (let ((bar (find :menu-bar (flow-children window) :key #'native-kind))
        (context (backend-context backend)))
    (if bar
        (+ (nth-value 1 (widget-size :menu-bar (widget-props (backend-run backend) bar) '()
                                     context))
           (look-metric context (look context :menu-item) :height))
        0)))

(defun make-window-box (backend window height)
  (let ((room (when (realp height) (max 0 (- height (bar-height backend window))))))
    (window-box window (make-plan backend (backend-context backend) room)
                (open-menus (backend-stage backend)))))

(defun update-tree (tree)
  "Lay TREE out. When it has no solution its last rectangles stay and it keeps the report."
  (handler-bind ((layout:layout-tree-infeasible
                   (lambda (condition)
                     (invoke-restart (find-restart 'continue condition)))))
    (layout:update-layout-tree tree)))

(defun ensure-tree (backend window box width height)
  "The layout tree of WINDOW, made anew for another window or draw context."
  (let* ((stage (backend-stage backend))
         (context (backend-context backend))
         (key (list window context)))
    (unless (equal key (stage-tree-key stage))
      (setf (stage-tree stage)
            (layout:make-layout-tree box :width width :height height
                                         :grid (/ (draw-context-scale context))
                                         :measure (lambda (datum width)
                                                    (measure-native backend datum width)))
            (stage-tree-key stage) key))
    (stage-tree stage)))

(defun forget-places (backend)
  "What the layout set, before it is set again: a native that does not show has no place."
  (loop for native being the hash-values of (stage-natives (backend-stage backend))
        do (setf (native-path native) nil
                 (native-viewport-path native) nil
                 (native-given native) '())))

(defun lay-out (backend window)
  "Bring the layout tree of WINDOW up to date, solving only when a box or the size differs. True
when it was solved."
  (let ((stage (backend-stage backend)) (solved nil))
    (forget-places backend)
    (multiple-value-bind (width height) (window-room backend window)
      (let ((box (make-window-box backend window height))
            (room (list window (backend-context backend) width height)))
        ;; in a room of another size there is nothing to compare
        (unless (and (equal room (first (stage-form stage)))
                     (equal (box-form backend box) (second (stage-form stage))))
          (let ((tree (ensure-tree backend window box width height)))
            (layout:layout-tree-follow tree box)
            (layout:layout-tree-resize tree width height)
            (scroll-tree backend)
            (count-one backend :layouts)
            (update-tree tree)
            ;; the form of the next time, with the widths texts have from now on
            (place-all backend window)
            (setf solved t
                  (stage-form stage) (list room (box-form backend box)))))))
    (setf (stage-stale-p stage) nil)
    solved))

(defun pane-filled-p (native)
  "True for a pane with a child as high as its viewport: only a layout tells how high that is."
  (and (eq (native-kind native) :scroll) (native-viewport native) (pane-filler native) t))

;;; ---- scrolling ----

(defun offset (native)
  "The offset of what NATIVE scrolls, (X Y)."
  (or (view native :scroll) (list 0 0)))

(defun viewport-natives (backend)
  "The natives whose children the layout tree scrolls."
  (loop for native being the hash-values of (stage-natives (backend-stage backend))
        when (native-viewport-path native) collect native))

(defun scroll-tree (backend)
  "Give the layout tree the offsets of the natives. True when one differs."
  (let ((tree (stage-tree (backend-stage backend))) (moved nil))
    (dolist (native (viewport-natives backend) moved)
      (let ((path (native-viewport-path native)))
        (when (box-scrolls-p tree path)
          (unless (equal (offset native) (layout:layout-tree-offset tree path))
            (layout:layout-tree-scroll tree path (first (offset native))
                                       (second (offset native)))
            (setf moved t)))))))

(defun box-scrolls-p (tree path)
  "True when the box at PATH of TREE is one that scrolls."
  (loop with box = (layout:layout-tree-box tree)
        for key in (rest path)
        for keys = (layout:box-keys (layout:box-children box))
        do (setf box (elt (layout:box-children box) (position key keys :test #'equal)))
        finally (return (layout:box-scroll box))))

(defun scrolls-children-p (native)
  "True for what scrolls the natives in it, and not rows of its own."
  (or (native-viewport-path native) (eq (native-kind native) :menu)))

(defun held-offset (native)
  "NATIVE's offset held to what there is to scroll. How far a line of text is scrolled is held
where its caret is shown."
  (if (and (native-viewport native) (native-extent native))
      (destructuring-bind (x y) (offset native)
        (destructuring-bind (width height) (cddr (native-viewport native))
          (list (if (line-field-p native)
                    x
                    (clamp x 0 (offset-limit width (first (native-extent native)))))
                (clamp y 0 (offset-limit height (second (native-extent native)))))))
      (offset native)))

(defun note-offset (backend native)
  "Report the offset of NATIVE, for a view that takes this one's place."
  (unless (stage-capture-p (backend-stage backend))
    (let ((run (backend-run backend)))
      (if (member (native-kind native) +text-kinds+)
          (report-field backend native)
          (ui:ui-report-restoration run :display
                                    (list (list (key-path run native) :scroll (offset native))))))))

(defun hold-offsets (backend)
  "Hold every offset. True when one changed."
  (let ((changed nil))
    (loop for native being the hash-values of (stage-natives (backend-stage backend))
          do (when (view native :scroll)
               (let ((held (held-offset native)))
                 (unless (equal held (offset native))
                   (setf (view native :scroll) held changed t)
                   (note-offset backend native)))))
    changed))

;;; ---- places ----

(defun place-under (anchor size window gap context)
  "The corner of a float of SIZE at the rectangle ANCHOR: below it at its left edge, above it
when there is room only there, and inside the rectangle WINDOW."
  (destructuring-bind (x y width height) anchor
    (declare (ignore width))
    (destructuring-bind (left top room-x room-y) window
      (destructuring-bind (wide high) size
        (let* ((below (+ y height gap))
               (above (- y gap high))
               (at (if (and (> (+ below high) (+ top room-y)) (>= above top)) above below)))
          (values (snap context (clamp x left (max left (- (+ left room-x) wide))))
                  (snap context (clamp at top (max top (- (+ top room-y) high))))))))))

(defun drop-down (anchor size window least context)
  "The rectangle of an open list of SIZE at ANCHOR in the rectangle WINDOW: below it, or
above it when it fits only there. When it fits on neither side it is on the one with more
room and as high as that, but LEAST high."
  (destructuring-bind (x y width height) anchor
    (declare (ignore width))
    (destructuring-bind (left top room-x room-y) window
      (destructuring-bind (wide high) size
        (let* ((below (- (+ top room-y) (+ y height)))
               (above (- y top))
               (up (and (> high below) (or (>= above high) (> above below))))
               (shown (min high (max least (if up above below)))))
          (list (snap context (clamp x left (max left (- (+ left room-x) wide))))
                (clamp (if up (- y shown) (+ y height))
                       top (max top (- (+ top room-y) shown)))
                wide shown))))))

(defun place-in-the-middle (size window context)
  (destructuring-bind (left top room-x room-y) window
    (destructuring-bind (wide high) size
      (values (+ left (snap context (/ (max 0 (- room-x wide)) 2)))
              (+ top (snap context (/ (max 0 (- room-y high)) 2)))))))

(defun standing-rectangle (backend native)
  "Where NATIVE is: its rectangle, that of a row as its widget draws it, or of the widget when
the row is not in view. NIL when nothing shows."
  (let ((widget (row-widget native)))
    (if (or (eq widget native) (null (native-rectangle widget)))
        (native-rectangle native)
        (let* ((table (rows-of widget)) (at (position native (row-table-natives table)))
               (index (and at (nth at (row-table-indices table)))))
          (or (and index
                   (third (find-if (lambda (part)
                                     (and (member (first part) '(:row :option))
                                          (eql (second part) index)))
                                   (native-parts backend widget))))
              (native-rectangle widget))))))

(defun anchor-rectangle (backend native)
  "What a popover stands under: the sibling its :ANCHOR names, else its parent."
  (let* ((run (backend-run backend))
         (parent (native-parent native))
         (anchor (and (prop native :anchor) parent
                      (find (prop native :anchor) (native-children parent) :test #'equal
                            :key (lambda (child)
                                   (ui:ui-handle-key run (native-handle child)))))))
    (or (and anchor (native-rectangle anchor))
        (and parent (native-rectangle parent)))))

(defun place (backend native dx dy)
  "Set the places of NATIVE and what is in its flow, moved by DX and DY."
  (let ((tree (stage-tree (backend-stage backend))))
    (labels ((rectangle-at (path)
               (let ((found (and path (layout:layout-tree-rectangle tree path))))
                 (when found (moved found dx dy)))))
      (setf (native-rectangle native) (rectangle-at (native-path native)))
      (let ((path (native-viewport-path native)))
        (if path
            (setf (native-viewport native) (rectangle-at path)
                  (native-extent native) (layout:layout-tree-extent tree path))
            (set-own-viewport backend native)))
      (when (and (eq (native-kind native) :tabs) (native-rectangle native))
        (place-strip backend native))
      (dolist (child (flow-children native))
        (place backend child dx dy)))))

(defun set-own-viewport (backend native)
  "The viewport of a widget that scrolls its own rows."
  (multiple-value-bind (viewport width height)
      (when (native-rectangle native)
        (viewport (native-kind native) (widget-props (backend-run backend) native)
                  ;; what is composed may take a line more
                  (append (native-given native) (composition-states backend native))
                  (native-rectangle native) (backend-context backend)))
    (setf (native-viewport native) viewport
          (native-extent native) (when viewport (list width height)))))

(defun place-strip (backend native)
  "Tabs that do not fit beside each other scroll. The active one comes into view when it is
another or the room is; in between the wheel moves them."
  (multiple-value-bind (places total)
      (tab-places :tabs (widget-props (backend-run backend) native) (native-given native)
                  (backend-context backend))
    (let* ((room (third (native-rectangle native)))
           (limit (max 0 (- total room)))
           (active (nth (active-tab (widget-props (backend-run backend) native)) places))
           (strip (or (view native :strip) 0)))
      (unless (or (null active) (equal (list active room) (view native :strip-shows)))
        (destructuring-bind (left width) active
          (setf strip (min left (max strip (- (+ left width) room)))
                (view native :strip-shows) (list active room))))
      (setf (view native :strip) (clamp strip 0 limit)
            (native-strip native) (when (plusp limit) limit)))))

(defun place-float (backend native window)
  "Lay NATIVE, a float at the corner, at its place in the rectangle WINDOW."
  (let* ((context (backend-context backend))
         (found (layout:layout-tree-rectangle (stage-tree (backend-stage backend))
                                              (native-path native)))
         (anchor (when (eq (native-kind native) :popover) (anchor-rectangle backend native))))
    (when found
      (multiple-value-bind (x y)
          (if anchor
              (place-under anchor (cddr found) window (metric context :gap-xs) context)
              (place-in-the-middle (cddr found) window context))
        (place backend native x y)))))

(defun place-menu-list (backend menu window)
  "Lay the open list of MENU under its title, or at what a context menu was opened on; that
of a menu in a list beside its line. Items without room are scrolled."
  (let* ((stage (backend-stage backend)) (context (backend-context backend))
         (path (menu-list-path menu))
         (size (cddr (and path (layout:layout-tree-rectangle (stage-tree stage) path))))
         (outer (ancestor menu '(:menu)))
         (asked-on (and (null outer) (stage-menu-anchor stage)))
         (anchor (standing-rectangle backend (or asked-on menu)))
         (insets (menu-list-insets context)))
    (when (and size anchor)
      (let ((list (if (or outer asked-on)
                      (let ((size (list (first size) (min (second size) (fourth window)))))
                        (multiple-value-bind (x y)
                            (place-under (if outer
                                             (list (+ (first anchor) (third anchor))
                                                   (second anchor) 0 0)
                                             anchor)
                                         size window 0 context)
                          (list* x y size)))
                      (drop-down anchor size window
                                 (+ (inset-height insets)
                                    (look-metric context (look context :menu-item) :height))
                                 context))))
        (setf (native-list menu) list
              (native-viewport menu) (inset list insets)
              (native-extent menu) (list (third (native-viewport menu))
                                         (- (second size) (inset-height insets))))
        (dolist (item (flow-children menu))
          (place backend item (first list) (- (second list) (second (offset menu)))))))))

(defun menu-list-path (menu)
  "The path of the box of MENU's open list: the parent of its first item's."
  (let ((item (first (flow-children menu))))
    (when item (butlast (native-path item)))))

(defun place-option-list (backend native window)
  "Lay the open options of NATIVE, a select or a combobox, at its control."
  (let* ((context (backend-context backend)) (kind (native-kind native))
         (props (widget-props (backend-run backend) native))
         (look (part-look context kind props '() :list))
         (control (nth-value 1 (field-bands kind props (native-given native)
                                            (native-rectangle native) context)))
         (natural (option-list-rectangle kind props '() control context))
         (list (drop-down control (cddr natural) window
                          (+ (metric context :control)
                             (inset-height (frame-insets context look)))
                          context)))
    (multiple-value-bind (viewport extent)
        (option-viewport context look list (all-rows kind props))
      (setf (native-list native) list
            (native-viewport native) viewport
            (native-extent native) (list (third viewport) extent)))))

(defun place-all (backend window)
  "Every native of WINDOW gets its place; what does not show has none."
  (let ((stage (backend-stage backend)))
    (loop for native being the hash-values of (stage-natives stage)
          do (setf (native-rectangle native) nil
                   (native-viewport native) nil
                   (native-extent native) nil
                   (native-list native) nil))
    (place backend window 0 0)
    (let ((whole (native-rectangle window)))
      (when whole
        (dolist (float (shown-floats window))
          (place-float backend float whole))
        (dolist (menu (open-menus stage))
          (place-menu-list backend menu whole))
        (let ((native (stage-open-list stage)))
          (when (and native (native-rectangle native))
            (place-option-list backend native whole)))))))

(defun shown-windows (stage)
  "The windows that can be shown, in the order of the tree."
  (remove-if-not (lambda (native)
                   (and (eq (native-kind native) :window) (native-visible-p native)))
                 (stage-roots stage)))

(defun shown-window (stage)
  "The window that shows: the one chosen as long as it is there, else the first."
  (let ((windows (shown-windows stage)))
    (or (find (stage-window stage) windows) (first windows))))

(defun arrange-window (backend)
  "Lay out and place the window shown. An offset that was too large is held, which moves
what is in the viewport but solves nothing."
  (let* ((stage (backend-stage backend)) (window (shown-window stage)))
    (setf (stage-window stage) window)
    (when window
      (when (and (stage-stale-p stage)
                 (lay-out backend window)
                 (loop for native being the hash-values of (stage-natives stage)
                       thereis (pane-filled-p native)))
        ;; solves only when the height of such a pane is another one
        (lay-out backend window))
      (when (scroll-tree backend) (update-tree (stage-tree stage)))
      (place-all backend window)
      (when (hold-offsets backend)
        (when (scroll-tree backend) (update-tree (stage-tree stage)))
        (place-all backend window)))))

;;; ---- what is seen of it ----

(defun scrolled-by-p (child native)
  "True when CHILD is in what NATIVE scrolls: the menu bar of a window is not."
  (let ((outer (native-viewport-path native)) (path (native-path child)))
    (and outer path (eql (mismatch outer path :test #'equal) (length outer)))))

(defun visible-part (backend native)
  "NATIVE's rectangle as its containers and the window clip it, or NIL."
  (loop with visible = (native-rectangle native)
        for child = native then parent
        for parent = (and visible (not (float-p child)) (native-parent child))
        while parent
        do (when (and (native-viewport parent)
                      (or (eq (native-kind parent) :menu) (scrolled-by-p child parent)))
             (setf visible (meet visible (native-viewport parent))))
        finally (let ((window (stage-window (backend-stage backend))))
                  (return (and visible window (native-rectangle window)
                               (meet visible (native-rectangle window)))))))

(defun windowed-p (native)
  "True for a collection that stands for more rows than are mounted."
  (and (eq (native-kind native) :collection) (ranged-p native)
       (not (eq (prop native :direction) :horizontal))))

(defun row-pitch (backend native)
  "How far a row of the collection NATIVE is below the one before: as its first mounted one."
  (let* ((context (backend-context backend))
         (first (second (first (placed-children native))))
         (rectangle (and first (native-rectangle first))))
    (+ (if rectangle (fourth rectangle) (metric context :control))
       (gap-of (make-plan backend context) native))))

(defun missing-rows (backend native)
  "(INDEX RECTANGLE) for each row in view of the collection NATIVE that is not mounted."
  (let ((visible (visible-part backend native))
        (gap (gap-of (make-plan backend (backend-context backend)) native))
        (pitch (row-pitch backend native)) (missing '()))
    (when visible
      (destructuring-bind (x y width height) (native-rectangle native)
        (declare (ignore height))
        (flet ((between (index count top)
                 (multiple-value-bind (first end)
                     (visible-rows (fourth visible) pitch count (- (second visible) top))
                   (loop for at from first below end
                         do (push (list (+ index at)
                                        (list x (+ top (* at pitch)) width (- pitch gap)))
                                  missing)))))
          (multiple-value-bind (rows total) (numbered-children native)
            (loop with next = 0 and top = y
                  for (index child) in rows
                  for rectangle = (native-rectangle child)
                  do (between next (- index next) top)
                     (setf top (if rectangle
                                   (+ (second rectangle) (fourth rectangle) gap)
                                   ;; a hidden one takes no room
                                   (+ top (* (- index next) pitch))))
                     (setf next (1+ index))
                  finally (between next (- total next) top))))))
    (nreverse missing)))
