(in-package #:ui-backend-rendered)

;;; Widgets with children: their frame, title and padding. Where the children stand is the
;;; layout's; what the frame keeps for itself is CONTENT-INSETS, for both.

(defun frame-item (context kind props states rectangle &key (layer :under))
  (make-item :self nil rectangle
             :look (part-look context kind props states :self) :frame t :layer layer))

(defun insets-size (insets &optional (width 0))
  "The size of a container with nothing in it but a title WIDTH wide."
  (values (+ width (inset-width insets)) (inset-height insets)))

(defun scroll-bar-items (context rectangle states &key (direction :vertical))
  "The bars of what a host scrolls: :EXTENT and :SCROLL of STATES in its :VIEWPORT."
  (destructuring-bind (&optional (width 0) (height 0)) (getf states :extent)
    (destructuring-bind (&optional (left 0) (top 0)) (getf states :scroll)
      (let ((viewport (getf states :viewport rectangle)))
        (append (unless (eq direction :horizontal)
                  (bar-items context viewport height top :layer :over))
                (unless (eq direction :vertical)
                  (bar-items context viewport width left :direction :horizontal
                                                         :layer :over)))))))

;;; ---- no frame at all ----

(define-widget (:stack :grid :form) (kind props states context)
  (:size (width) (values 0 0))
  (:items (rectangle) nil))

;;; ---- the window ----

(define-widget (:window) (kind props states context)
  (:insets () (look-padding context (part-look context kind props states :self)))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle)
    (cons (frame-item context kind props states rectangle)
          (scroll-bar-items context rectangle states))))

(define-widget (:scroll) (kind props states context)
  (:insets ()
    (list (if (blank-p (getf props :label))
              0
              (+ (part-line context kind props states :label) (metric context :gap-xs)))
          0 0 0))
  (:size (width)
    (insets-size (content-insets kind props states context)
                 (text-width context (part-look context kind props states :label)
                             (shown (getf props :label)))))
  (:items (rectangle)
    (let ((insets (content-insets kind props states context)))
      (cons (unless (blank-p (getf props :label))
              (text-item :label nil
                         (top-band rectangle (part-line context kind props states :label))
                         (shown (getf props :label))
                         (part-look context kind props states :label)))
            (scroll-bar-items context (inset rectangle insets) states
                              :direction (getf props :direction :vertical))))))

;;; ---- a frame with a title ----

(defun title-room (context kind props states part gap)
  "What the title PART and the GAP under it take; the text of a title is the prop PART."
  (if (blank-p (getf props part))
      0
      (+ (part-line context kind props states part) gap)))

(defun title-item (context kind props states part rectangle)
  "The title PART as the first line inside the frame."
  (unless (blank-p (getf props part))
    (let ((insets (frame-insets context (part-look context kind props states :self))))
      (text-item part nil
                 (top-band (inset rectangle insets)
                           (part-line context kind props states part))
                 (shown (getf props part)) (part-look context kind props states part)))))

(defun title-width (context kind props states &rest parts)
  (loop for part in parts
        maximize (text-width context (part-look context kind props states part)
                             (shown (getf props part)))))

(define-widget (:card) (kind props states context)
  (:insets ()
    (let* ((look (part-look context kind props states :self))
           (gap (look-metric context look :gap)))
      (add-insets (frame-insets context look)
                  (list (title-room context kind props states :title gap) 0
                        (title-room context kind props states :footer gap) 0))))
  (:size (width)
    (insets-size (content-insets kind props states context)
                 (title-width context kind props states :title :footer)))
  (:items (rectangle)
    (list (frame-item context kind props states rectangle)
          (title-item context kind props states :title rectangle)
          (unless (blank-p (getf props :footer))
            (let* ((look (part-look context kind props states :self))
                   (inside (inset rectangle (frame-insets context look)))
                   (line (part-line context kind props states :footer)))
              (text-item :footer nil (without-top inside (max 0 (- (fourth inside) line)))
                         (shown (getf props :footer))
                         (part-look context kind props states :footer)))))))

(define-widget (:fieldset) (kind props states context)
  (:insets ()
    (let ((look (part-look context kind props states :self)))
      (add-insets (frame-insets context look)
                  (list (title-room context kind props states :legend
                                    (look-metric context look :gap))
                        0 0 0))))
  (:size (width)
    (insets-size (content-insets kind props states context)
                 (title-width context kind props states :legend)))
  (:items (rectangle)
    (list (frame-item context kind props states rectangle)
          (title-item context kind props states :legend rectangle))))

;;; ---- details ----

(defun summary-height (context kind props states)
  (let ((look (part-look context kind props states :summary)))
    (+ (line-height context look) (inset-height (look-padding context look)))))

(defun arrow-column-width (context)
  "The room of a triangle at the start of a line."
  (+ (* 2 (metric context :arrow)) (metric context :gap-s)))

(defun turning-triangle (context line open color)
  "The triangle at the start of LINE: down when OPEN, else to the right."
  (let* ((short (metric context :arrow))
         (long (* 2 short)))
    (destructuring-bind (x y width height) line
      (declare (ignore width))
      (flet ((middle (tall) (+ y (snap context (/ (- height tall) 2)))))
        (if open
            `(:triangle ,(list x (middle short) long short) :down ,color)
            `(:triangle ,(list x (middle long) short long) :right ,color))))))

(define-widget (:details) (kind props states context)
  (:insets ()
    (let ((look (part-look context kind props states :self)))
      (add-insets (frame-insets context look)
                  (list (summary-height context kind props states) 0
                        (if (getf props :open) (look-metric context look :gap) 0) 0))))
  (:size (width)
    (insets-size (content-insets kind props states context)
                 (+ (arrow-column-width context)
                    (title-width context kind props states :summary))))
  (:items (rectangle)
    (let* ((look (part-look context kind props states :summary))
           (inside (inset rectangle
                          (frame-insets context (part-look context kind props states :self))))
           (line (top-band inside (summary-height context kind props states))))
      (list (frame-item context kind props states rectangle)
            (make-item :summary nil line
                       :look look :frame t
                       :content `(,(turning-triangle context line (getf props :open)
                                                     (getf look :text))
                                  (:text ,(inset line (list 0 0 0 (arrow-column-width context)))
                                         ,(shown (getf props :summary)) ,look)))))))

;;; ---- tabs ----

(defun tab-strip-height (context kind props states)
  (+ (look-metric context (part-look context kind props states :tab 0) :height)
     (metric context :line-width)))

(defun tab-width (context look tab)
  (+ (text-width context look (shown (cdr tab))) (inset-width (look-padding context look))))

(defun tab-places (kind props states context)
  "(LEFT WIDTH) for each tab, from the start of the strip, and the width of all, two values."
  (loop with gap = (look-metric context (part-look context kind props states :self) :gap)
        for tab in (getf props :tabs)
        for index from 0
        for left = 0 then (+ left width gap)
        for width = (tab-width context (part-look context kind props states :tab index) tab)
        collect (list left width) into places
        finally (return (values places (if places (+ left width) 0)))))

(defun tab-item (context kind props states index tab rectangle clip)
  "A tab. Its border is the bar under the active one; the text stands above the bar's room."
  (let* ((look (part-look context kind props states :tab index))
         (bar (look-metric context look :border-width)))
    (make-item :tab index rectangle
               :look (list* :border nil look) :frame t :clip clip
               :content `(,@(when (getf look :border)
                              `((:fill ,(without-top rectangle (- (fourth rectangle) bar))
                                       ,(getf look :border))))
                          (:text ,(inset rectangle
                                         (add-insets (sides-only (look-padding context look))
                                                     (list 0 0 bar 0)))
                                 ,(shown (cdr tab)) ,look)))))

(define-widget (:tabs) (kind props states context)
  (:insets ()
    (add-insets (list (tab-strip-height context kind props states) 0 0 0)
                (look-padding context (part-look context kind props states :pane))))
  (:size (width)
         (insets-size (content-insets kind props states context)
                      (nth-value 1 (tab-places kind props states context))))
  (:items (rectangle)
          (destructuring-bind (x y width height) rectangle
            (declare (ignore height))
            (multiple-value-bind (places total) (tab-places kind props states context)
              (let* ((strip (part-look context kind props states :self))
                     (line (metric context :line-width))
                     (tall (- (tab-strip-height context kind props states) line))
                     (clip (when (> total width) (list (list x y width (+ tall line)) 0))))
                (append (list (make-item :self nil rectangle
                                         :look strip
                                         :content `((:line ,(list x (+ y tall) width line)
                                                           ,(getf strip :border)))))
                        (loop for tab in (getf props :tabs)
                              for (left wide) in places
                              for index from 0
                              collect (tab-item context kind props states index tab
                                                (list (- (+ x left) (getf states :strip 0)) y wide tall)
                                                clip))
                        (list (make-item :pane nil
                                         (inset rectangle
                                                (content-insets kind props states context))))))))))

;;; ---- split ----

(defun split-position (props)
  "Percent of the room of both panes that the first one has; half of it when not said."
  (rational (clamp (or (getf props :position) (/ 100 2)) 0 100)))

(defun split-parts (kind props states rectangle context)
  "The rectangles of the first pane, the divider and the second pane, three values."
  (destructuring-bind (x y width height) rectangle
    (let* ((across (not (eq (getf props :direction :horizontal) :vertical)))
           (thick (look-metric context (part-look context kind props states :divider)
                               :border-width))
           (room (max 0 (- (if across width height) thick)))
           (first (snap context (* room (/ (split-position props) 100))))
           (rest (- room first)))
      (if across
          (values (list x y first height)
                  (list (+ x first) y thick height)
                  (list (+ x first thick) y rest height))
          (values (list x y width first)
                  (list x (+ y first) width thick)
                  (list x (+ y first thick) width rest))))))

(define-widget (:split) (kind props states context)
  (:insets () (look-padding context (part-look context kind props states :first)))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle)
    (multiple-value-bind (first divider second)
        (split-parts kind props states rectangle context)
      (list* (make-item :first nil first)
             (make-item :second nil second)
             (make-item :divider nil divider
                        :content `((:line ,divider ,(getf (part-look context kind props states
                                                                     :divider)
                                                          :border))))
             ;; over the panes: they reach the edges
             (frame-item context kind props states rectangle :layer :over)
             (when (getf states :focused)
               ;; round the bar, but not beyond its ends
               (let ((reach (ring-reach context)))
                 (list (ring-item context
                                  (inset divider (if (eq (getf props :direction :horizontal) :vertical)
                                                     (list 0 reach 0 reach)
                                                     (list reach 0 reach 0)))
                                  0 :layer :over))))))))

;;; ---- rows of children ----

(define-widget (:toolbar) (kind props states context)
  (:insets () (frame-insets context (part-look context kind props states :self)))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle) (list (frame-item context kind props states rectangle))))

(define-widget (:status-bar) (kind props states context)
  (:size (width) (values 0 (part-line context kind props states :self)))
  (:items (rectangle) nil))

(define-widget (:item-list) (kind props states context)
  (:insets () (list 0 0 0 (* (if (getf props :ordered) 2 1) (metric context :indent))))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle)
          (loop with look = (part-look context kind props states :marker)
                for (nil top) in (getf states :children)
                for index from 1
                collect (text-item :marker (1- index)
                                   (list (first rectangle) top
                                         (fourth (content-insets kind props states context))
                                         (line-height context look))
                                   (if (getf props :ordered) (format nil "~D." index) "•")
                                   look))))
