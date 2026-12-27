(in-package #:ui-backend-rendered)

;;; What holds the pointer, what scrolls, what is dropped.

(defun grab-pointer (backend hit function)
  (setf (stage-grab (backend-stage backend))
        (make-grab (hit-native hit) (hit-part hit) function)))

(defun part-rectangle (backend native part)
  (third (assoc part (native-parts backend native))))

(defun bar-at (backend native hit)
  "The rectangles of the track and the thumb of the bar under HIT, two values: what scrolls
both ways has two bars, the last in front."
  (let ((bar nil))
    (loop for rows on (native-parts backend native)
          for (part nil rectangle) = (first rows)
          when (and (eq part :track) (holds-point-p rectangle (hit-x hit) (hit-y hit)))
            do (setf bar rows))
    (values (third (first bar)) (third (assoc :scroll-thumb bar)))))

;;; ---- grabs ----

(defun grab-slider (backend native hit)
  "The thumb follows the pointer; a press beside it brings it there first."
  (destructuring-bind (left top width height) (control-of backend native)
    (declare (ignore top height))
    (let* ((thumb (part-rectangle backend native :thumb))
           (half (/ (third thumb) 2))
           (free (- width (third thumb)))
           ;; where in the thumb it is held
           (inside (if (eq (hit-part hit) :thumb) (- (hit-x hit) (first thumb) half) 0)))
      (flet ((follow (x)
               (when (plusp free)
                 (change backend native
                         (slider-value (props-of backend native)
                                       (clamp (/ (- x inside left half) free) 0 1))))))
        (unless (eq (hit-part hit) :thumb) (follow (hit-x hit)))
        (grab-pointer backend hit (lambda (x y) (declare (ignore y)) (follow x)))))))

(defun grab-divider (backend native hit)
  (multiple-value-bind (first divider second)
      (split-parts :split (props-of backend native) '() (native-rectangle native)
                   (backend-context backend))
    (declare (ignore divider))
    (let* ((across (not (eq (prop native :direction) :vertical)))
           (room (if across
                     (+ (third first) (third second))
                     (+ (fourth first) (fourth second))))
           (start (split-position (props-of backend native))))
      (grab-pointer backend hit
                    (lambda (x y)
                      (when (plusp room)
                        (let ((moved (if across (- x (hit-x hit)) (- y (hit-y hit)))))
                          (set-position backend native
                                        (floor (+ start (* 100 (/ moved room)) 1/2))))))))))

(defun bar-across-p (rectangle)
  (> (third rectangle) (fourth rectangle)))

(defun grab-thumb (backend native hit)
  (multiple-value-bind (track thumb) (bar-at backend native hit)
    (let ((across (bar-across-p track)))
      (flet ((start-of (rectangle) (if across (first rectangle) (second rectangle)))
             (length-of (rectangle) (if across (third rectangle) (fourth rectangle))))
        (let ((inside (- (if across (hit-x hit) (hit-y hit)) (start-of thumb)))
              (context (backend-context backend)))
          (grab-pointer
           backend hit
           (lambda (x y)
             (let ((at (thumb-offset context (length-of track)
                                     (if across
                                         (first (native-extent native))
                                         (second (native-extent native)))
                                     (- (if across x y) inside (start-of track)))))
               (destructuring-bind (from-x from-y) (offset native)
                 (if across
                     (set-offset backend native at from-y)
                     (set-offset backend native from-x at)))))))))))

(define-action (:grab) (backend native hit)
  (cond ((eq (hit-part hit) :scroll-thumb) (grab-thumb backend native hit))
        ((eq (native-kind native) :slider) (grab-slider backend native hit))
        ((eq (native-kind native) :split) (grab-divider backend native hit))))

;;; ---- scrolling ----

(defun scroll-by (backend native dx dy)
  (destructuring-bind (x y) (offset native)
    (set-offset backend native (+ x dx) (+ y dy))))

(defun scroll-line (backend)
  (let ((context (backend-context backend)))
    (line-height context (look context :text))))

(defun scroll-page (backend native)
  "A page: the viewport less a line, so that a line stays in view."
  (max 0 (- (fourth (native-viewport native)) (scroll-line backend))))

(defun scroll-page-across (backend native)
  (max 0 (- (third (native-viewport native)) (scroll-line backend))))

(define-action (:scroll-line-down :scroll-line-up :scroll-page-down :scroll-page-up
                :scroll-first :scroll-last)
    (backend native hit)
  (scroll-by backend native 0
             (ecase action
               (:scroll-line-down (scroll-line backend))
               (:scroll-line-up (- (scroll-line backend)))
               (:scroll-page-down (scroll-page backend native))
               (:scroll-page-up (- (scroll-page backend native)))
               (:scroll-first (- (second (offset native))))
               (:scroll-last (second (native-extent native))))))

(defvar *wheel* '(0 0)
  "How far the wheel event being handled goes.")

(define-action (:scroll-wheel) (backend native hit)
  (scroll-by backend native (first *wheel*) (second *wheel*)))

(define-action (:scroll-strip) (backend native hit)
  (setf (view native :strip)
        (clamp (+ (view native :strip) (first *wheel*) (second *wheel*)) 0 (native-strip native))))

(define-action (:page-track) (backend native hit)
  (multiple-value-bind (track thumb) (bar-at backend native hit)
    (let* ((across (bar-across-p track))
           (page (if across (scroll-page-across backend native) (scroll-page backend native)))
           (step (if (if across (< (hit-x hit) (first thumb)) (< (hit-y hit) (second thumb)))
                     (- page)
                     page)))
      (if across
          (scroll-by backend native step 0)
          (scroll-by backend native 0 step)))))

;;; ---- drops ----

(defun drop-place (backend target hit)
  "Where in TARGET the point is: a position and the key of the child it is about, or :ON and
NIL for TARGET itself. The outer quarters of a child are before and after it."
  (let* ((row (hit-row hit))
         (child (cond ((eq row target) nil)
                      ((and row (eq (hit-native hit) target)) row)
                      (t (loop for each = (hit-native hit) then (native-parent each)
                               while each
                               when (eq (native-parent each) target) return each))))
         (rectangle (and child (standing-rectangle backend child))))
    (if rectangle
        (let* ((across (eq (prop target :direction) :horizontal))
               (at (if across
                       (- (hit-x hit) (first rectangle))
                       (- (hit-y hit) (second rectangle))))
               (size (if across (third rectangle) (fourth rectangle))))
          (values (cond ((< at (/ size 4)) :before)
                        ((> at (* size 3/4)) :after)
                        (t :on))
                  (ui:ui-handle-key (backend-run backend) (native-handle child))))
        (values :on nil))))

(define-action (:drop) (backend native hit)
  (let ((source (stage-dragging (backend-stage backend))))
    ;; what is dropped on itself is no drop, with a rule of the program about drops and without one
    (unless (or (eq source native) (eq source (hit-row hit)))
      (multiple-value-bind (position key) (drop-place backend native hit)
        ;; the program's rules judge a drop by its source
        (let ((ui:*ui-drop-source* (native-handle source)))
          (send backend native :drop (prop source :drag) position key))))))
