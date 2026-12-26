(in-package #:ui-backend-rendered)

;;; Rectangles are lists (X Y WIDTH HEIGHT); a size is never negative.

(defun rectangle (left top right bottom)
  "The rectangle between two corners, empty rather than turned round."
  (list left top (max 0 (- right left)) (max 0 (- bottom top))))

(defun inset (rectangle insets)
  "RECTANGLE less INSETS, (TOP RIGHT BOTTOM LEFT)."
  (destructuring-bind (x y width height) rectangle
    (destructuring-bind (top right bottom left) insets
      (rectangle (+ x left) (+ y top) (- (+ x width) right) (- (+ y height) bottom)))))

(defun grow (rectangle by)
  (destructuring-bind (x y width height) rectangle
    (list (- x by) (- y by) (+ width by by) (+ height by by))))

(defun add-insets (&rest insets)
  "The sums of (TOP RIGHT BOTTOM LEFT) lists."
  (apply #'mapcar #'+ insets))

(defun even-insets (by)
  (list by by by by))

(defun sides-only (insets)
  "INSETS with nothing at the top and the bottom."
  (list 0 (second insets) 0 (fourth insets)))

(defun inset-width (insets)
  (+ (second insets) (fourth insets)))

(defun inset-height (insets)
  (+ (first insets) (third insets)))

(defun top-band (rectangle height)
  "The first HEIGHT of RECTANGLE."
  (destructuring-bind (x y width whole) rectangle
    (list x y width (max 0 (min height whole)))))

(defun without-top (rectangle height)
  "What is left below the first HEIGHT of RECTANGLE."
  (inset rectangle (list height 0 0 0)))

(defun moved (rectangle dx dy)
  (destructuring-bind (x y width height) rectangle
    (list (+ x dx) (+ y dy) width height)))

(defun empty-rectangle-p (rectangle)
  (or (<= (third rectangle) 0) (<= (fourth rectangle) 0)))

(defun meet (one other)
  "What the two rectangles share, or NIL."
  (destructuring-bind (x y width height) one
    (destructuring-bind (x2 y2 width2 height2) other
      (let ((shared (rectangle (max x x2) (max y y2)
                               (min (+ x width) (+ x2 width2))
                               (min (+ y height) (+ y2 height2)))))
        (unless (empty-rectangle-p shared) shared)))))

(defun join (one other)
  "The smallest rectangle around both."
  (destructuring-bind (x y width height) one
    (destructuring-bind (x2 y2 width2 height2) other
      (rectangle (min x x2) (min y y2)
                 (max (+ x width) (+ x2 width2)) (max (+ y height) (+ y2 height2))))))

(defun within-p (inner outer)
  (equal (join inner outer) outer))

(defun holds-point-p (rectangle x y)
  "True when the point is in RECTANGLE; its right and bottom edges are outside."
  (destructuring-bind (left top width height) rectangle
    (and (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height)))))
