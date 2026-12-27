(in-package #:ui-backend-rendered)

;;; A drawing: the draw list of the program, clipped to its rectangle and moved to its corner.

;;; How high it is when the program does not say: down to the lower end of what the list draws. Of
;;; the transform only what says how far down a point is matters, (B D F): B x + D y + F.

(defun down (row x y)
  (destructuring-bind (b d f) row (+ (* b x) (* d y) f)))

(defun lower-end (row box)
  (destructuring-bind (x y width height) box
    (max (down row x y) (down row (+ x width) y)
         (down row x (+ y height)) (down row (+ x width) (+ y height)))))

(defun cosine-and-sine (degrees)
  "Two values; a quarter turn has no rounding error in it."
  (let ((angle (* pi (/ degrees +half-turn+))))
    (flet ((clean (number) (if (< (abs number) single-float-epsilon) 0 number)))
      (values (clean (cos angle)) (clean (sin angle))))))

(defun transformed (row operation)
  "ROW for what follows OPERATION, one that transforms."
  (destructuring-bind (b d f) row
    (flet ((through (xx xy yx yy x y)
             (list (+ (* b xx) (* d xy)) (+ (* b yx) (* d yy)) (+ (* b x) (* d y) f))))
      (destructuring-bind (kind . parts) operation
        (ecase kind
          (:transform (apply #'through parts))
          (:translate (destructuring-bind (x y) parts (through 1 0 0 1 x y)))
          (:scale (destructuring-bind (x y) parts (through x 0 0 y 0 0)))
          (:rotate (multiple-value-bind (cosine sine) (cosine-and-sine (first parts))
                     (through cosine sine (- sine) cosine 0 0))))))))

(defun drawn-height (draw-list measurer)
  "The lower end of what DRAW-LIST, a valid one, draws; 0 when that is nothing. A line has no
width here, and of the clips the rectangles count."
  (let ((row '(0 1 0)) (limit nil) (kept '()) (height 0))
    (flet ((held (end) (if limit (min limit end) end)))
      (dolist (operation draw-list height)
        (case (first operation)
          ((:save :layer) (push (list row limit) kept))
          (:restore (destructuring-bind (row-before limit-before) (pop kept)
                      (setf row row-before limit limit-before)))
          ((:translate :scale :rotate :transform) (setf row (transformed row operation)))
          ((:clip-rect :clip-rounded-rect)
           (setf limit (held (lower-end row (subseq (rest operation) 0 4)))))
          (t (let ((box (canvas:draw-operation-bounds operation :measurer measurer)))
               (when box (setf height (max height (held (lower-end row box))))))))))))

(define-widget (:drawing-view) (kind props states context)
  (:size (width)
    (values (or (getf props :width) 0)
            (or (getf props :height)
                (drawn-height (getf props :draw-list) (draw-context-measurer context)))))
  (:items (rectangle)
    (destructuring-bind (x y width height) rectangle
      (list (unless (or (empty-rectangle-p rectangle) (null (getf props :draw-list)))
              (make-item :self nil rectangle
                         :content `((:operations
                                     ,(canvas:draw-save)
                                     ,(canvas:draw-clip-rect x y width height)
                                     ,(canvas:draw-translate x y)
                                     ,@(getf props :draw-list)
                                     ,(canvas:draw-restore)))))
            (when (getf states :focused) (ring-item context rectangle 0))))))
