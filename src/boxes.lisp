(in-package #:ui-backend-rendered)

;;; From natives to the boxes of ui-layout. A box says how its children stand; the solver
;;; finds where. Required constraints are the frames and gaps only, so a window that is too
;;; narrow squeezes its texts before it has no solution.

(defparameter +natural-width-kinds+
  '(:button :submit-button :checkbox :switch :badge :link :icon :image)
  "What keeps its width at the start of a column; everything else takes the full width.")

(defparameter +scrolling-kinds+ '(:scroll :table :listbox :tree :code-block)
  "What fills the window when it is the only child, and is held to half of it otherwise.")

(defparameter +float-kinds+ '(:popover :dialog :alert :file-chooser)
  "What stands over the window wherever it is in the tree.")

(defparameter +row-kinds+ '(:listbox :combobox :tree)
  "What draws its children as its own rows.")

(defun float-p (native)
  "True for what is not in the flow of its container: also a menu outside a menu bar."
  (or (member (native-kind native) +float-kinds+)
      (and (eq (native-kind native) :menu)
           (not (ancestor native '(:menu-bar :menu))))))

(defun shown-children (native)
  "The children of NATIVE that show when it does, floats among them."
  (cond ((member (native-kind native) +row-kinds+) '())
        ((and (eq (native-kind native) :details) (not (prop native :open))) '())
        (t (remove-if-not #'native-visible-p (native-children native)))))

(defun flow-children (native)
  (remove-if #'float-p (shown-children native)))

(defun constrained-p (native)
  "True for a container whose children stand where constraints put them."
  (and native (eq (native-kind native) :stack) (prop native :constraints) t))

(defun height-given-p (native)
  "True when a constraint gives the height of the container NATIVE a number, at most or exactly."
  (flet ((own-height-p (form)
           (and (consp form) (symbolp (first form)) (string= (first form) 'height)
                (equal (rest form) '(:self)))))
    (loop for constraint in (prop native :constraints)
          for (relation left right) = (if (eq (first constraint) :constraint)
                                          (third constraint)
                                          constraint)
          thereis (or (and (member relation '(= <=) :test #'string=)
                           (own-height-p left) (realp right))
                      (and (member relation '(= >=) :test #'string=)
                           (realp left) (own-height-p right))))))

(defun fills-p (native)
  "True for a container that takes the height left over in a window or a pane."
  (or (member (native-kind native) '(:scroll :split))
      (and (constrained-p native) (not (height-given-p native)))))

(defun shown-floats (native)
  "The floats in what NATIVE shows, in tree order; not the menus, which must be opened."
  (loop for child in (shown-children native)
        when (and (float-p child) (not (eq (native-kind child) :menu))) collect child
        unless (eq (native-kind child) :menu) append (shown-floats child)))

;;; ---- constraints ----

(defun column-constraints (keys insets gap &key fill (natural '()) cut)
  "KEYS from top to bottom inside INSETS, GAP apart. Those in NATURAL are as wide as they
need, the others as wide as there is. With FILL the last ends at the bottom. With CUT they
may be higher than the room and reach beyond it, for a viewport to cut."
  (destructuring-bind (top right bottom left) insets
    (if (null keys)
        `((>= (layout:height :self) ,(+ top bottom))
          (>= (layout:width :self) ,(+ left right)))
        (let ((end `(,(if fill '= '<=) (layout:bottom ,(first (last keys)))
                     (- (layout:height :self) ,bottom))))
          `((= (layout:top ,(first keys)) ,top)
            ,@(layout:column keys :gap gap)
            ;; a natural height is :STRONG and does not give way to this
            ,(if cut `(:constraint cut ,end :strength :medium) end)
            ,@(loop for key in keys
                    collect `(= (layout:left ,key) ,left)
                    collect `(,(if (member key natural :test #'equal) '<= '=)
                              (layout:right ,key) (- (layout:width :self) ,right))))))))

(defun line-constraints (context lines top bottom)
  "The boxes of LINES, rows (KEY ABOVE BELOW), with their lines of text on one line, and that
in the middle when there is more room between TOP and BOTTOM than they take. ABOVE and BELOW
are what a box has over its baseline and under it."
  (flet ((most (size) (first (sort (copy-list lines) #'> :key size))))
    (when lines
      (destructuring-bind (highest most-above below) (most #'second)
        (declare (ignore below))
        `((>= (layout:top ,highest) ,top)
          ,@(loop for (key above) in lines
                  unless (equal key highest)
                    collect `(= (layout:top ,key)
                                (+ (layout:top ,highest) ,(snap context (- most-above above))))
                  ;; a wrapped text is higher than it is alone
                  collect `(<= (layout:bottom ,key) (- (layout:height :self) ,bottom)))
          ;; weaker than what keeps the row itself low
          (:constraint middle
                       (= (- (layout:top ,highest) ,top)
                          (- (layout:height :self) ,bottom (layout:bottom ,(first (most #'third)))))
           :strength (:weak 1/100000)))))))

(defun row-constraints (context keys insets gap &key (lines '()) (stretched '()))
  "KEYS from left to right inside INSETS, GAP apart. Those in LINES, see LINE-CONSTRAINTS, have
their texts on one line, those in STRETCHED go from top to bottom, and the rest stands at the
bottom. A row whose gaps alone are wider than the room reaches beyond it."
  (destructuring-bind (top right bottom left) insets
    (if (null keys)
        (column-constraints keys insets gap)
        `((= (layout:left ,(first keys)) ,left)
          ,@(layout:row keys :gap gap)
          (:constraint cut
                       (<= (layout:right ,(first (last keys))) (- (layout:width :self) ,right))
           :strength (:strong 4))
          ,@(line-constraints context lines top bottom)
          ,@(loop for key in keys
                  unless (assoc key lines :test #'equal)
                    collect `(,(if (member key stretched :test #'equal) '= '>=)
                              (layout:top ,key) ,top)
                    and collect `(= (layout:bottom ,key) (- (layout:height :self) ,bottom)))))))

(defun at-least (width name)
  "A wish of a container for the width of its own title."
  `(:constraint ,name (>= (layout:width :self) ,width) :strength :medium))

;;; ---- one node ----

(defstruct (plan (:constructor make-plan (backend context &optional room)) (:copier nil))
  "What the boxes of one window are made with. ROOM is the height of the window's viewport,
NIL when the window is as high as its content."
  (backend nil :read-only t) (context nil :read-only t) (room nil :read-only t))

(defun plan-props (plan native)
  (widget-props (backend-run (plan-backend plan)) native))

(defun own-key (plan native)
  (ui:ui-handle-key (backend-run (plan-backend plan)) (native-handle native)))

(defun node-key (plan native)
  "The key of NATIVE's box among its siblings: the node's own when that is a string, or when
constraints name it."
  (let ((key (own-key plan native)))
    (if (and (or (stringp key) (constrained-p (native-parent native))) (not (float-p native)))
        key
        (list (native-class native) (native-handle native)))))

(defun natural-size (plan native &optional width)
  (widget-size (native-kind native) (plan-props plan native) (native-given native)
               (plan-context plan) width))

(defun frame-insets-of (plan native)
  (content-insets (native-kind native) (plan-props plan native) (native-given native)
                  (plan-context plan)))

(defun gap-of (plan native)
  "The gap between the children of NATIVE: its prop, its component's, or the page's."
  (let ((context (plan-context plan)))
    (case (native-kind native)
      ((:stack :collection :grid)
       (ecase (prop native :gap :m)
         ((:none nil) 0)
         (:s (metric context :gap-s))
         (:m (metric context :gap))
         (:l (metric context :gap-l))))
      ((:toolbar :menu-bar :card :fieldset)
       (look-metric context (part-look context (native-kind native) (plan-props plan native)
                                       (native-given native) :self)
                    :gap))
      (:item-list (metric context :gap-xs))
      (t (metric context :gap)))))

(defgeneric node-box (kind native plan path fill)
  (:documentation "The box of NATIVE, whose path in the layout tree is PATH. With FILL it
takes the height that is left over in the window."))

(defun child-boxes (plan children path &key fill)
  "The boxes of CHILDREN in the box at PATH, FILL the one that fills or NIL."
  (loop for child in children
        for its-path = (append path (list (node-key plan child)))
        do (setf (native-path child) its-path)
        collect (node-box (native-kind child) child plan its-path (eq child fill))))

(defun natural-keys (plan children)
  (loop for child in children
        when (or (member (native-kind child) +natural-width-kinds+)
                 (and (eq (native-kind child) :drawing-view) (prop child :width)))
          collect (node-key plan child)))

(defun filled-height (plan &optional (least 0))
  "The sizes of something that scrolls and takes what is left over: no wish, and a quarter
of the window at least, or LEAST when that is more."
  (list :preferred-height 0
        :min-height (max least
                         (if (plan-room plan)
                             (snap (plan-context plan) (/ (plan-room plan) 4))
                             0))))

;;; Leaves.

(defmethod node-box (kind native plan path fill)
  (declare (ignore fill))
  (multiple-value-bind (width height) (natural-size plan native)
    (layout:box (first (last path))
                :content (list :natural-width width :natural-height height))))

(defun measured-box (native path)
  "A leaf whose height depends on its width: ui-layout asks MEASURE-NATIVE."
  (layout:box (first (last path)) :measured (list (native-handle native) (native-tick native))))

(defmethod node-box ((kind (eql :text)) native plan path fill)
  (declare (ignore plan fill))
  (measured-box native path))

(defmethod node-box ((kind (eql :alert)) native plan path fill)
  (declare (ignore plan fill))
  (measured-box native path))

(defun rows-box (native plan path fill)
  "Something with rows: all of them, but at most half the window, unless it fills it."
  (multiple-value-bind (width height) (natural-size plan native)
    (layout:box (first (last path))
                :content (list* :natural-width width
                                (if fill
                                    (filled-height plan)
                                    (list :natural-height
                                          (if (plan-room plan)
                                              (min height (/ (plan-room plan) 2))
                                              height)))))))

(defmethod node-box ((kind (eql :table)) native plan path fill)
  (rows-box native plan path fill))

(defmethod node-box ((kind (eql :listbox)) native plan path fill)
  (rows-box native plan path fill))

(defmethod node-box ((kind (eql :tree)) native plan path fill)
  (rows-box native plan path fill))

(defmethod node-box ((kind (eql :code-block)) native plan path fill)
  (rows-box native plan path fill))

;;; Containers.

(defun column-box (native plan path &optional (natural (flow-children native)))
  "The children of NATIVE below each other; only those in NATURAL may keep their own width."
  (let ((children (flow-children native)))
    (layout:box (first (last path))
                :children (child-boxes plan children path)
                :constraints
                (append (column-constraints (mapcar (lambda (child) (node-key plan child)) children)
                                            (frame-insets-of plan native) (gap-of plan native)
                                            :natural (natural-keys plan natural))
                        (list (at-least (natural-size plan native) 'title))))))

(defun row-container-p (native)
  "True for a container that places its children beside each other."
  (case (native-kind native)
    ((:status-bar :menu-bar) t)
    (:toolbar (eq (prop native :orientation :horizontal) :horizontal))
    ((:stack :collection) (and (eq (prop native :direction) :horizontal)
                               (not (constrained-p native))
                               (not (windowed-p native))))))

(defun own-line (plan native)
  "What NATIVE has above and below the baseline of its line of text, a list; NIL for what has
no such line. The line of a row is that of its children when all of them have one."
  (if (row-container-p native)
      (destructuring-bind (top right bottom left) (frame-insets-of plan native)
        (declare (ignore right left))
        (let ((lines (loop for child in (flow-children native)
                           unless (eq (native-kind child) :separator)
                             collect (own-line plan child))))
          (when (and lines (notany #'null lines))
            (list (+ top (reduce #'max lines :key #'first))
                  (+ bottom (reduce #'max lines :key #'second))))))
      (let ((above (widget-baseline (native-kind native) (plan-props plan native)
                                    (native-given native) (plan-context plan))))
        (when above
          (list above (- (nth-value 1 (natural-size plan native)) above))))))

(defun row-box (native plan path)
  (let* ((children (flow-children native))
         (boxes (child-boxes plan children path)))
    (layout:box (first (last path))
                :children boxes
                :constraints
                (row-constraints (plan-context plan)
                                 (loop for child in children collect (node-key plan child))
                                 (frame-insets-of plan native) (gap-of plan native)
                                 :lines (loop for child in children
                                              for line = (own-line plan child)
                                              when line
                                                collect (cons (node-key plan child) line))
                                 :stretched (loop for child in children
                                                  when (eq (native-kind child) :separator)
                                                    collect (node-key plan child))))))

(macrolet ((columns (&rest kinds)
             `(progn ,@(loop for kind in kinds
                             collect `(defmethod node-box ((kind (eql ,kind)) native plan path fill)
                                        (declare (ignore fill))
                                        (column-box native plan path))))))
  (columns :card :fieldset :details :tabs :item-list))

(defun windowed-constraints (rows total gap natural)
  "ROWS, ((INDEX KEY)...), at their places among TOTAL rows GAP apart, each row that is not
there as high as the first of ROWS."
  (let ((model (second (first rows))))
    (flet ((beyond (edge count)
             ;; COUNT rows and their gaps after EDGE
             (if (plusp count)
                 `(+ ,edge (* ,count (layout:height ,model)) ,(* count gap))
                 edge)))
      (append
       (loop for ((index key) (next below)) on rows
             when below
               collect `(= (layout:top ,below)
                           ,(beyond `(+ (layout:bottom ,key) ,gap) (- next index 1))))
       (destructuring-bind (index key) (first rows)
         `((= (layout:top ,key) ,(beyond 0 index))))
       (destructuring-bind (index key) (first (last rows))
         `((<= ,(beyond `(layout:bottom ,key) (- total index 1)) (layout:height :self))))
       (loop for (nil key) in rows
             collect `(= (layout:left ,key) 0)
             collect `(,(if (member key natural :test #'equal) '<= '=)
                       (layout:right ,key) (layout:width :self)))))))

(defun windowed-box (native plan path)
  "A collection as high as all its rows, with those that are mounted at their indices."
  (multiple-value-bind (rows total) (placed-children native)
    (let ((gap (gap-of plan native)) (children (mapcar #'second rows)))
      (if rows
          (layout:box (first (last path))
                      :children (child-boxes plan children path)
                      :constraints (windowed-constraints
                                    (loop for (index child) in rows
                                          collect (list index (node-key plan child)))
                                    total gap (natural-keys plan children)))
          (layout:box (first (last path))
                      :content (list :natural-width 0
                                     :natural-height
                                     (max 0 (- (* total (+ gap (metric (plan-context plan) :control)))
                                               gap))))))))

(defun directed-box (native plan path direction)
  (if (eq direction :horizontal)
      (row-box native plan path)
      (column-box native plan path)))

(defun constrained-box (native plan path fill)
  "The children of NATIVE where its constraints put them, none above it and none below. One
that is not in the flow is there with no size: a constraint may name it."
  (let* ((shown (flow-children native))
         (children (child-boxes plan shown path)))
    (layout:box (first (last path))
                :flexible (when fill :height)
                :children (append children
                                  (loop for child in (native-children native)
                                        unless (member child shown)
                                          collect (layout:box (own-key plan child)
                                                              :content '(:natural-width 0
                                                                         :natural-height 0))))
                :constraints (append (prop native :constraints)
                                     (loop for key in (mapcar #'layout:box-key children)
                                           collect `(>= (layout:top ,key) 0)
                                           collect `(<= (layout:bottom ,key)
                                                        (layout:height :self)))))))

(defmethod node-box ((kind (eql :stack)) native plan path fill)
  (if (constrained-p native)
      (constrained-box native plan path fill)
      (directed-box native plan path (prop native :direction))))

(defmethod node-box ((kind (eql :collection)) native plan path fill)
  (declare (ignore fill))
  (if (windowed-p native)
      (windowed-box native plan path)
      (directed-box native plan path (prop native :direction))))

(defmethod node-box ((kind (eql :toolbar)) native plan path fill)
  (declare (ignore fill))
  (dolist (child (flow-children native))
    (setf (native-given child) '(:toolbar t)))
  (directed-box native plan path (prop native :orientation :horizontal)))

(defmethod node-box ((kind (eql :status-bar)) native plan path fill)
  (declare (ignore fill))
  (row-box native plan path))

(defmethod node-box ((kind (eql :menu-bar)) native plan path fill)
  (declare (ignore fill))
  (row-box native plan path))

(defmethod node-box ((kind (eql :grid)) native plan path fill)
  (declare (ignore fill))
  (let ((children (flow-children native)))
    (layout:box (first (last path))
                :children (child-boxes plan children path)
                :constraints (layout:grid-constraints
                              (loop for child in children collect (node-key plan child))
                              :columns (or (prop native :columns) 1)
                              :gap (gap-of plan native)))))

(defmethod node-box ((kind (eql :form)) native plan path fill)
  (declare (ignore fill))
  ;; one column for all labels: every field is told how wide it is
  (let* ((children (flow-children native))
         (context (plan-context plan))
         (width (or (loop for child in children
                          unless (member (native-kind child) '(:checkbox :switch))
                            when (part-p (native-kind child) :label)
                              maximize (text-width context (look context :label)
                                                   (label-text (native-kind child) (plan-props plan child))))
                    0)))
    (dolist (child children)
      (setf (native-given child)
            (when (and (plusp width) (part-p (native-kind child) :label)
                       (or (member (native-kind child) '(:checkbox :switch))
                           (part-p (native-kind child) :control)))
              (list :label-width width))))
    (column-box native plan path
                ;; a check stands in the column of the controls, beside the labels' own
                (remove-if (lambda (child) (getf (native-given child) :label-width)) children))))

(defun viewport-box (native plan path children direction &key (insets (even-insets 0)) fill
                                                           (least 0))
  "A box with no key of its own that scrolls CHILDREN of NATIVE. PATH is the path it gets.
What scrolls only sideways cuts what is too high: that must not be without a layout. With
FILL, one of CHILDREN, the content is at least LEAST high, and that one takes what is left."
  (setf (native-viewport-path native) path)
  (layout:box nil
              :scroll direction
              :children (child-boxes plan children path :fill fill)
              :constraints (append
                            (column-constraints
                             (loop for child in children collect (node-key plan child))
                             insets (gap-of plan native)
                             :fill fill
                             :natural (natural-keys plan children)
                             :cut (eq direction :horizontal))
                            (when fill `((>= (layout:height :self) ,least))))))

(defun pane-filler (native)
  "The constrained child that takes what is left over in NATIVE, a pane that scrolls down."
  (unless (eq (prop native :direction) :horizontal)
    (find-if (lambda (child) (and (constrained-p child) (fills-p child)))
             (flow-children native))))

(defun unnamed (index)
  "The name ui-layout gives a box with no key among its siblings."
  (list 'layout:box index))

(defun framed-viewport (native plan path direction content &optional fill)
  "A frame, and in it the box that scrolls the children, FILL the one that fills or NIL. How
high the viewport is, the layout before tells: see ARRANGE-WINDOW."
  (layout:box (first (last path))
              :children (list (viewport-box native plan (append path (list (unnamed 0)))
                                            (flow-children native) direction
                                            :fill fill
                                            :least (or (fourth (native-viewport native)) 0)))
              :content content
              :constraints (append
                            (column-constraints (list (unnamed 0)) (frame-insets-of plan native)
                                                0 :fill t)
                            (list (at-least (natural-size plan native) 'title)))))

(defmethod node-box ((kind (eql :scroll)) native plan path fill)
  ;; however small the window is, its label has its room and a line shows below it
  (destructuring-bind (top right bottom left) (frame-insets-of plan native)
    (declare (ignore right left))
    (let* ((context (plan-context plan))
           (least (+ top bottom (line-height context (look context :text)))))
      (framed-viewport native plan path (or (prop native :direction) :vertical)
                       (cond (fill (filled-height plan least))
                             ((plan-room plan)
                              (list :max-height (max least (/ (plan-room plan) 2)))))
                       (when fill (pane-filler native))))))

(defmethod node-box ((kind (eql :dialog)) native plan path fill)
  (declare (ignore fill))
  (framed-viewport native plan path :vertical nil))

(defmethod node-box ((kind (eql :popover)) native plan path fill)
  (declare (ignore fill))
  (framed-viewport native plan path :vertical nil))

(defmethod node-box ((kind (eql :split)) native plan path fill)
  (let* ((children (flow-children native))
         (context (plan-context plan))
         (insets (frame-insets-of plan native))
         (divider (look-metric context (part-look context :split (plan-props plan native) '()
                                                  :divider)
                               :border-width)))
    (flet ((pane (child index)
             ;; what scrolls by itself fills its pane
             (let ((path (append path (list (unnamed index))))
                   (scrolls (or (fills-p child)
                                (member (native-kind child) +scrolling-kinds+))))
               (layout:box nil
                           :children (child-boxes plan (list child) path
                                                  :fill (when scrolls child))
                           :constraints (column-constraints
                                         (list (node-key plan child)) insets 0
                                         :fill scrolls
                                         :natural (natural-keys plan (list child)))))))
      (layout:box (first (last path))
                  :flexible (when fill :height)
                  :children (loop for child in children
                                  for index from 0
                                  collect (pane child index))
                  :constraints (if (= (length children) 2)
                                   (layout:split-constraints
                                    (unnamed 0) (unnamed 1)
                                    :direction (or (prop native :direction) :horizontal)
                                    :position (split-position (plan-props plan native))
                                    :divider divider)
                                   (column-constraints
                                    (loop for index below (length children)
                                          collect (unnamed index))
                                    (even-insets 0) 0 :fill t))))))

;;; ---- the window ----

(defun filling-child (children)
  "What takes the height left over in a window: the first that fills, or an only child that
scrolls by itself."
  (or (find-if #'fills-p children)
      (and (null (rest children)) children
           (member (native-kind (first children)) +scrolling-kinds+)
           (first children))))

(defun body-box (window plan path children)
  "The window's content. It scrolls when the window's height is given, and is then at least
as high as its viewport, so that one child can fill it."
  (let ((fill (and (plan-room plan) (filling-child children))))
    (setf (native-viewport-path window) path)
    (layout:box nil
                :scroll (when (plan-room plan) :vertical)
                :children (child-boxes plan children path :fill fill)
                :constraints (append
                              (column-constraints
                               (loop for child in children collect (node-key plan child))
                               (frame-insets-of plan window) (gap-of plan window)
                               :fill fill :natural (natural-keys plan children))
                              (when fill
                                `((>= (layout:height :self) ,(plan-room plan))))))))

(defun menu-list-key (menu)
  (list 'menu-list (native-handle menu)))

(defun menu-list-box (menu plan path)
  "The open list of MENU: its items below each other in a frame. It is no part of MENU's own
box, which is the title."
  (let ((children (flow-children menu)) (context (plan-context plan)))
    (layout:box (first (last path))
                :children (child-boxes plan children path)
                :constraints (column-constraints
                              (loop for child in children collect (node-key plan child))
                              (menu-list-insets context)
                              (look-metric context (look context :menu) :gap)))))

(defun float-box (box centred padding &key tall)
  "BOX over the whole window, at its corner: a float is moved to its place afterwards. It is
no larger than the window less PADDING, and with CENTRED at least half as wide; with TALL as
high as its content, for one that is cut to its room there. In a window that is too small
these wishes give way, not the layout."
  (let ((key (layout:box-key box)))
    (layout:box nil
                :children (list box)
                :constraints
                `((= (layout:left ,key) 0)
                  (= (layout:top ,key) 0)
                  (:constraint wide (<= (layout:width ,key)
                                        (- (layout:width :self) ,(* 2 padding)))
                   :strength (:strong 4))
                  ,@(unless tall
                      `((:constraint high (<= (layout:height ,key)
                                              (- (layout:height :self) ,(* 2 padding)))
                         :strength (:strong 4))))
                  ,@(when centred
                      `((:constraint half (>= (layout:width ,key) (/ (layout:width :self) 2))
                         :strength (:strong 2))))))))

(defun window-box (window plan open-menus)
  "The box of a whole window: the menu bar, the content, and each float over both.
OPEN-MENUS are the menus whose lists show, the outermost first."
  (let* ((root (list (node-key plan window)))
         (children (flow-children window))
         (bar (find :menu-bar children :key #'native-kind))
         (content (remove bar children))
         (padding (first (frame-insets-of plan window)))
         (boxes '()))
    (setf (native-path window) root)
    (flet ((add (box) (push box boxes))
           (next () (append root (list (unnamed (length boxes))))))
      (when bar
        (let ((path (append root (list (node-key plan bar)))))
          (setf (native-path bar) path)
          (add (node-box :menu-bar bar plan path nil))))
      (add (body-box window plan (next) content))
      (dolist (float (shown-floats window))
        (let ((path (append (next) (list (node-key plan float)))))
          (setf (native-path float) path)
          (add (float-box (node-box (native-kind float) float plan path nil)
                          (not (eq (native-kind float) :popover)) padding))))
      (dolist (menu open-menus)
        (add (float-box (menu-list-box menu plan (append (next) (list (menu-list-key menu))))
                        nil 0 :tall t))))
    (setf boxes (nreverse boxes))
    (let ((keys (layout:box-keys boxes)))
      (layout:box (first root)
                  :children boxes
                  :constraints
                  (append
                   (column-constraints (subseq keys 0 (if bar 2 1)) (even-insets 0) 0 :fill t)
                   ;; every float has the whole window
                   (loop for key in (nthcdr (if bar 2 1) keys)
                         append (column-constraints (list key) (even-insets 0) 0 :fill t)))))))
