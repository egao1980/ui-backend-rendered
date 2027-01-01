(in-package #:ui-backend-rendered)

;;; Widgets that are one text, one line or one picture.

;;; ---- texts ----

(define-widget (:text) (kind props states context)
  (:size (width)
         (text-extent context (part-look context kind props states :self)
                      (shown-of props (getf props :string)) width))
  (:line ()
         (let ((look (part-look context kind props states :self)))
           (values look 0 (font-line context look))))
  (:items (rectangle)
          (list (text-item :self nil rectangle (shown-of props (getf props :string))
                           (part-look context kind props states :self) :wrap t))))

(defun line-label (kind props)
  "The text of a widget that is one line of text."
  (shown-of props (ecase kind
                    ((:heading :badge) (getf props :text))
                    (:link (getf props :label)))))

(define-widget (:heading :link) (kind props states context)
  (:size (width)
    (text-extent context (part-look context kind props states :self) (line-label kind props)))
  (:line () (whole-line kind props states context :self))
  (:items (rectangle)
    (let ((look (part-look context kind props states :self)))
      (list (make-item :self nil rectangle
                       :look look :frame t
                       :content `((:text ,rectangle ,(line-label kind props) ,look)))))))

;;; ---- buttons ----

(defun button-size (context look label)
  "A button's width and height: also of the buttons that are parts of an alert."
  (values (+ (text-width context look label) (inset-width (frame-insets context look)))
          (look-metric context look :height)))

(defun button-item (context look part index rectangle label)
  (let ((room (inset rectangle (sides-only (frame-insets context look)))))
    (make-item part index rectangle :look look :frame t
                                    :content `((:text ,room ,label ,look :align :center)))))

(define-widget (:button :submit-button) (kind props states context)
  (:size (width)
    (button-size context (part-look context kind props states :self)
                 (shown (getf props :label))))
  (:line () (whole-line kind props states context :self))
  (:items (rectangle)
    (list (button-item context (part-look context kind props states :self) :self nil
                       rectangle (shown (getf props :label))))))

;;; ---- a badge ----

(define-widget (:badge) (kind props states context)
  (:size (width)
         (button-size context (part-look context kind props states :self) (line-label kind props)))
  (:line () (whole-line kind props states context :self))
  (:items (rectangle)
          (list (button-item context (part-look context kind props states :self) :self nil
                             rectangle (line-label kind props)))))

;;; ---- lines ----

(define-widget (:separator :menu-separator) (kind props states context)
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (across (+ (* 2 (look-metric context look :margin)) (metric context :line-width))))
      (if (eq (getf props :orientation) :vertical) (values across 0) (values 0 across))))
  (:items (rectangle)
    (destructuring-bind (x y width height) rectangle
      (let* ((look (part-look context kind props states :self))
             (margin (look-metric context look :margin))
             (line (metric context :line-width)))
        (list (make-item :self nil rectangle
                         :look look
                         :content `((:line ,(if (eq (getf props :orientation) :vertical)
                                                (list (+ x margin) y line height)
                                                (list x (+ y margin) width line))
                                           ,(getf look :border)))))))))

;;; ---- pictures ----

(defun image-source (context name)
  "What the context's IMAGES gives for the asset NAME, or NIL."
  (and name (draw-context-images context) (funcall (draw-context-images context) name)))

(define-widget (:image) (kind props states context)
  (:size (width)
    (let ((room (metric context :gap-m)))
      (multiple-value-bind (text-width text-height)
          (text-extent context nil (shown-of props (getf props :alt)))
        (values (or (getf props :width) (+ text-width room room))
                (or (getf props :height) (+ text-height room room))))))
  (:items (rectangle)
    (let ((source (image-source context (getf props :source))))
      (list (if source
                (make-item :self nil rectangle
                           :content `((:operations
                                       ,(apply #'canvas:draw-image source rectangle))))
                (make-item :self nil rectangle
                           :look (list :border (token context :line)) :frame t
                           :content `((:text ,(inset rectangle
                                                     (even-insets (metric context :line-width)))
                                             ,(shown-of props (getf props :alt)) nil
                                             :align :center))))))))

(defun icon-side (context look)
  "An icon is as large as its text, times the theme's factor."
  (snap context (* (token context :text) (getf look :size))))

(defun icon-label (props)
  (shown-of props (or (getf props :label) (getf props :name))))

(define-widget (:icon) (kind props states context)
  (:size (width)
    (let ((look (part-look context kind props states :self)))
      (if (image-source context (getf props :name))
          (values (icon-side context look) (line-height context look))
          (text-extent context look (icon-label props)))))
  (:line () (whole-line kind props states context :self))
  (:items (rectangle)
    (let* ((look (part-look context kind props states :self))
           (source (image-source context (getf props :name)))
           (side (icon-side context look)))
      (list (make-item :self nil rectangle
                       :look look
                       :content (if source
                                    `((:operations
                                       ,(canvas:draw-image
                                         source (first rectangle)
                                         (+ (second rectangle)
                                            (snap context (/ (- (fourth rectangle) side) 2)))
                                         side side)))
                                    `((:text ,rectangle ,(icon-label props) ,look))))))))

;;; ---- a chart is canvas-protocol's ----

(defun chart-from-props (props width height)
  "The chart of PROPS at a size. Series and axes may be objects, or the plists that
UI:UI-NODE-PROPS gives."
  (flet ((axis (axis)
           (if (consp axis) (apply #'canvas:make-axis axis) axis))
         (series (series)
           (if (consp series)
               (destructuring-bind (&key name points &allow-other-keys) series
                 (apply #'canvas:make-series name points :allow-other-keys t series))
               series)))
    (apply #'canvas:make-chart (getf props :kind)
           :series (mapcar #'series (getf props :series))
           :x-axis (axis (getf props :x-axis)) :y-axis (axis (getf props :y-axis))
           :width width :height height
           (loop for key in '(:title :description :legend :bins)
                 when (getf props key) collect key and collect (getf props key)))))

(define-widget (:chart) (kind props states context)
  (:size (width)
    (values (getf props :width) (getf props :height)))
  (:items (rectangle)
    (destructuring-bind (x y width height) rectangle
      (unless (empty-rectangle-p rectangle)
        (list (make-item :self nil rectangle
                         :content `((:operations
                                     ,(canvas:draw-save)
                                     ,(canvas:draw-translate x y)
                                     ,@(canvas:chart-draw-list
                                        (chart-from-props props width height)
                                        :measurer (draw-context-measurer context)
                                        :theme (draw-context-theme context)
                                        :scheme (draw-context-scheme context))
                                     ,(canvas:draw-restore)))))))))
