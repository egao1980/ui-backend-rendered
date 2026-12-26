(in-package #:ui-backend-rendered)

;;; What scrolls by itself: the rows that show, and the scroll bar. The same arithmetic
;;; draws a bar and drags it.

(defun offset-limit (viewport content)
  "The largest offset of CONTENT, a length, in VIEWPORT, a length."
  (max 0 (- content viewport)))

(defun clamp (number low high)
  "NUMBER held to LOW and HIGH, either NIL for no bound; LOW wins."
  (let ((held (if high (min number high) number)))
    (if low (max held low) held)))

(defun thumb-length (context viewport content)
  (min viewport (max (metric context :thumb)
                     (snap context (/ (* viewport viewport) content)))))

(defun bar-items (context viewport content offset &key (direction :vertical) (layer :under))
  "The :TRACK and the :SCROLL-THUMB of a bar inside the right (:HORIZONTAL: the bottom)
edge of the rectangle VIEWPORT, over CONTENT, a length, at OFFSET. NIL when it fits."
  (destructuring-bind (x y width height) viewport
    (let* ((vertical (eq direction :vertical))
           (room (if vertical height width))
           (limit (offset-limit room content))
           (thick (metric context :bar)))
      (when (and (plusp limit) (plusp room))
        (let* ((length (thumb-length context room content))
               (at (snap context (* (/ (clamp offset 0 limit) limit) (- room length)))))
          (flet ((bar (part start length color)
                   (let ((rectangle (if vertical
                                        (list (- (+ x width) thick) (+ y start) thick length)
                                        (list (+ x start) (- (+ y height) thick) length thick))))
                     (make-item part nil rectangle
                                :layer layer
                                :content `((:fill ,rectangle ,(token context color)
                                                  ,(token context :radius-full)))))))
            (list (bar :track 0 room :hover)
                  (bar :scroll-thumb at length :line-strong))))))))

(defun thumb-offset (context viewport content start)
  "The offset at which the thumb begins START after its track does: what a drag means."
  (let ((free (- viewport (thumb-length context viewport content)))
        (limit (offset-limit viewport content)))
    (if (plusp free)
        (snap context (clamp (* (/ start free) limit) 0 limit))
        0)))

(defun visible-rows (viewport row count offset)
  "The first row that shows and the one after the last, of COUNT rows ROW high."
  (values (clamp (floor offset row) 0 count)
          (clamp (ceiling (+ offset viewport) row) 0 count)))

(defun row-offset (states viewport content)
  "The vertical offset in STATES, held to what there is to scroll."
  (clamp (or (second (getf states :scroll)) 0) 0 (offset-limit viewport content)))
