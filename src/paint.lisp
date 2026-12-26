(in-package #:ui-backend-rendered)

;;; Items to draw operations. A widget says what its parts are and what stands in them, as
;;; items (widget.lisp); how a frame, a text or a mark is drawn is here, once.

(defstruct (item (:constructor make-item (part index rectangle
                                               &key look frame content clip (layer :under)))
                 (:copier nil))
  "One part of a widget. LOOK is its style; FRAME is true when the part shows LOOK's
background, border, ring, shadow and outline. CONTENT is a list of
  (:text ROOM STRING LOOK &key ALIGN WRAP SHIFT COLOR)  ALIGN :start, :center or :end
  (:fill RECTANGLE COLOR [RADIUS])
  (:line RECTANGLE COLOR)                a border that is no frame
  (:check RECTANGLE LOOK)                the mark of a checked box
  (:triangle RECTANGLE DIRECTION COLOR)  :up, :down or :right
  (:operations . DRAW-LIST).
CLIP is NIL or (RECTANGLE RADIUS). LAYER is :under or :over a container's children, or
:float, over the whole window. OPACITY is of this part alone, NIL for all of it."
  part index rectangle look frame content clip layer opacity)

;;; ---- colours ----

(defun brighter (color factor)
  (destructuring-bind (red green blue alpha) (rest color)
    (flet ((channel (value) (min 255 (floor (+ (* value factor) 1/2)))))
      (canvas:make-draw-color (channel red) (channel green) (channel blue) alpha))))

(defun fainter (color opacity)
  (destructuring-bind (red green blue alpha) (rest color)
    (canvas:make-draw-color red green blue (* alpha opacity))))

(defun shown-color (look color)
  "COLOR as LOOK's :BRIGHTNESS changes it."
  (if (getf look :brightness) (brighter color (getf look :brightness)) color))

;;; ---- shapes ----

(defun held-radius (rectangle radius)
  "RADIUS, but no more than half the shorter side."
  (max 0 (min radius (/ (min (third rectangle) (fourth rectangle)) 2))))

(defun shape (rectangle radius paint)
  (destructuring-bind (x y width height) rectangle
    (if (zerop radius)
        (canvas:draw-rect x y width height paint)
        (canvas:draw-rounded-rect x y width height radius paint))))

(defun filled (rectangle color &optional (radius 0))
  "A filled shape, as a list of operations; none for an empty rectangle."
  (unless (empty-rectangle-p rectangle)
    (list (shape rectangle (held-radius rectangle radius) (canvas:make-fill-paint color)))))

(defun border (rectangle radius color width)
  "A line of WIDTH just inside RECTANGLE."
  (let ((middle (inset rectangle (even-insets (/ width 2)))))
    (unless (empty-rectangle-p middle)
      (list (shape middle (held-radius middle (- radius (/ width 2)))
                   (canvas:make-stroke-paint color :width width))))))

(defun shadows (look rectangle radius)
  "The last shadow of the token first: it is the one furthest down."
  (loop for shadow in (reverse (getf look :shadow))
        collect (canvas:draw-shadow (shape rectangle radius (canvas:make-fill-paint
                                                             (list :rgba 0 0 0 1)))
                                    (canvas:ensure-draw-color
                                     (canvas:theme-shadow-color shadow))
                                    :blur (/ (canvas:theme-shadow-blur shadow) 2)
                                    :dx (canvas:theme-shadow-x shadow)
                                    :dy (canvas:theme-shadow-y shadow))))

(defun paint-frame (context look rectangle)
  "Ring, shadows, background and border of LOOK, in this order."
  (unless (empty-rectangle-p rectangle)
    (let ((radius (held-radius rectangle (getf look :radius 0)))
          (ring (look-metric context look :ring-width)))
      (append
       (when (getf look :ring)
         (filled (grow rectangle ring) (getf look :ring) (+ radius ring)))
       (shadows look rectangle radius)
       (when (getf look :background)
         (filled rectangle (shown-color look (getf look :background)) radius))
       (when (getf look :border)
         (border rectangle radius (shown-color look (getf look :border))
                 (metric context :line-width)))))))

(defun paint-outline (context look rectangle)
  (when (and (getf look :outline) (not (empty-rectangle-p rectangle)))
    (let* ((width (look-metric context look :outline-width))
           (by (+ (look-metric context look :outline-offset) (/ width 2)))
           (radius (held-radius rectangle (getf look :radius 0))))
      (list (shape (grow rectangle by) (+ radius by)
                   (canvas:make-stroke-paint (getf look :outline) :width width))))))

;;; ---- what stands in a part ----

(defun clipped (rectangle radius operations)
  "OPERATIONS clipped to RECTANGLE. RADIUS is one for all corners or a list of four."
  (destructuring-bind (x y width height) rectangle
    (append (list (canvas:draw-save)
                  (if (eql radius 0)
                      (canvas:draw-clip-rect x y width height)
                      (canvas:draw-clip-rounded-rect x y width height radius)))
            operations
            (list (canvas:draw-restore)))))

(defun paint-text (context room string look
                   &key (align :start) wrap (shift 0) left (color (look-color context look)))
  "STRING in ROOM: one line in the middle of its height, clipped when it is too wide, then
with its first SHIFT scrolled away; or with WRAP lines from the top. With LEFT it is a line from
right to left that stands there."
  (destructuring-bind (x y width height) room
    (let ((style (text-style context look (shown-color look color) (if left :rtl :ltr))))
      (cond ((or (empty-rectangle-p room) (string= string "")) nil)
            (wrap (list (canvas:draw-text string x y style :width width)))
            (t (let* ((spare (- width (text-extent context look string)))
                      (top (+ y (snap context (/ (- height (font-line context look)) 2))))
                      (left (or left
                                (- (if (minusp spare)
                                       x
                                       (+ x (ecase align
                                              (:start 0)
                                              (:center (snap context (/ spare 2)))
                                              (:end (snap context spare)))))
                                   shift)))
                      (text (list (canvas:draw-text string left top style))))
                 (if (or (minusp spare) (plusp shift)) (clipped room 0 text) text)))))))

(defun paint-path (points paint &key closed)
  (list (canvas:draw-path (append (loop for (x y) in points
                                        for segment = #'canvas:path-move
                                          then #'canvas:path-line
                                        collect (funcall segment x y))
                                  (when closed (list (canvas:path-close))))
                          paint)))

(defun paint-check (context rectangle look)
  (destructuring-bind (x y width height) rectangle
    (paint-path (loop for (across down) in '((1/4 1/2) (1/2 3/4) (3/4 1/4))
                      collect (list (+ x (* across width)) (+ y (* down height))))
                (canvas:make-stroke-paint (getf look :mark)
                                          :width (look-metric context look :mark-width)
                                          :cap :round :join :round))))

(defun paint-triangle (rectangle direction color)
  (destructuring-bind (x y width height) rectangle
    (let ((right (+ x width)) (bottom (+ y height)))
      (paint-path (ecase direction
                    (:down (list (list x y) (list right y) (list (+ x (/ width 2)) bottom)))
                    (:up (list (list x bottom) (list right bottom) (list (+ x (/ width 2)) y)))
                    (:right (list (list x y) (list right (+ y (/ height 2))) (list x bottom))))
                  (canvas:make-fill-paint color) :closed t))))

(defun paint-content (context content)
  (destructuring-bind (what . arguments) content
    (ecase what
      (:text (apply #'paint-text context arguments))
      ((:fill :line) (apply #'filled arguments))
      (:check (apply #'paint-check context arguments))
      (:triangle (apply #'paint-triangle arguments))
      (:operations arguments))))

;;; ---- items ----

(defun faded (opacity operations)
  "OPERATIONS as one layer of OPACITY."
  (append (list (canvas:draw-layer opacity)) operations (list (canvas:draw-restore))))

(defun ring-look (context)
  "The outline of a focused button: the ring of whatever the theme has none for."
  (look context :button :states '(:focused)))

(defun ring-reach (context)
  "How far that ring reaches beyond what it is round."
  (let ((look (ring-look context)))
    (+ (look-metric context look :outline-width) (look-metric context look :outline-offset))))

(defun ring-item (context rectangle radius &key inside clip (layer :under))
  "The focus ring round RECTANGLE, whose corners have RADIUS; with INSIDE just inside its edge."
  (let* ((reach (if inside (ring-reach context) 0))
         (look (list* :radius (max 0 (- radius reach)) (ring-look context))))
    (make-item :self nil rectangle
               :clip clip :layer layer
               :content `((:operations
                           ,@(paint-outline context look (inset rectangle (even-insets reach))))))))

(defun paint-item (context item)
  (let* ((look (item-look item)) (rectangle (item-rectangle item))
         (operations
           (append (when (item-frame item) (paint-frame context look rectangle))
                   (loop for content in (item-content item)
                         append (paint-content context content))
                   (when (item-frame item) (paint-outline context look rectangle)))))
    (if (item-opacity item) (faded (item-opacity item) operations) operations)))

(defun paint-items (context items)
  "The operations of ITEMS, back to front. Neighbours with one clip share it."
  (loop while items
        append (let* ((clip (item-clip (first items)))
                      (end (position clip items :key #'item-clip :test-not #'equal))
                      (operations (loop for item in (subseq items 0 end)
                                        append (paint-item context item))))
                 (setf items (nthcdr (or end (length items)) items))
                 (if (and clip operations)
                     (clipped (first clip) (second clip) operations)
                     operations))))
