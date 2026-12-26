(in-package #:ui-backend-rendered)

;;; The focus: who has it, who gets it back, and that it is seen. Also offsets, which move
;;; for it.

;;; ---- offsets ----

(defun set-offset (backend native x y)
  "Scroll what NATIVE shows to X, Y, held to what there is, and note it for another view."
  (let ((before (offset native)) (context (backend-context backend)))
    (setf (view native :scroll) (list (snap context x) (snap context y)))
    (setf (view native :scroll) (held-offset native))
    (unless (equal before (offset native))
      (note-offset backend native))))

(defun scroll-into-view (backend native rectangle)
  "Move what NATIVE scrolls by the least that shows RECTANGLE, a place in the window; its
start when it is larger than the viewport."
  (flet ((move (at size room-at room)
           (cond ((< at room-at) (- at room-at))
                 ((> (+ at size) (+ room-at room))
                  (min (- at room-at) (- (+ at size) (+ room-at room))))
                 (t 0))))
    (destructuring-bind (x y width height) rectangle
      (destructuring-bind (left top across high) (native-viewport native)
        (destructuring-bind (from-x from-y) (offset native)
          (set-offset backend native
                      (+ from-x (move x width left across))
                      (+ from-y (move y height top high))))))))

(defun reveal (backend native)
  "Scroll every viewport NATIVE is in so that NATIVE shows."
  (loop for inner = native then outer
        for outer = (and (not (float-p inner)) (native-parent inner))
        while outer
        when (and (scrolls-children-p outer) (native-viewport outer) (native-rectangle native))
          do (scroll-into-view backend outer (native-rectangle native))
             (arrange-window backend)))

;;; ---- the focus ----

(defun set-focus (backend native shown)
  "Give NATIVE the focus; SHOWN when it came by a key or an agent."
  (let* ((stage (backend-stage backend)) (before (stage-focus stage)))
    (unless (eq native before)
      (end-composition backend)
      (when (and before (member (native-kind before) +text-kinds+))
        (leave-field backend before))
      (setf (stage-focus stage) native
            (stage-reveal-p stage) t)
      ;; an open list belongs to the focused field
      (unless (eq native (stage-open-list stage))
        (setf (stage-open-list stage) nil)))
    (setf (stage-focus-shown-p stage) shown)))

(defun keep-focus (backend)
  "After the tree changed: a new surface takes the focus, one that is gone gives it back, and
the first in the order has it when nothing else does."
  (let* ((stage (backend-stage backend))
         (top (stage-top stage)) (before (stage-top-before stage))
         (shown (stage-focus-shown-p stage)))
    (unless (eq top before)
      (when before
        (setf (stage-returns stage)
              (acons before (stage-focus stage)
                     (remove before (stage-returns stage) :key #'car))))
      (set-focus backend (cdr (assoc top (stage-returns stage))) shown)
      ;; a closed menu starts anew; a window that does not show keeps its focus
      (setf (stage-top-before stage) top
            (stage-returns stage)
            (remove-if-not (lambda (surface)
                             (or (member surface (stage-surfaces stage))
                                 (and (eq (native-kind surface) :window)
                                      (mounted-p backend surface))))
                           (stage-returns stage) :key #'car)))
    (unless (member (stage-focus stage) (stage-order stage))
      (set-focus backend (first (stage-order stage)) shown))
    (when (stage-reveal-p stage)
      (setf (stage-reveal-p stage) nil)
      (when (stage-focus stage)
        (reveal backend (stage-focus stage))))))

(defun move-focus (backend step)
  "The focus goes STEP places on in its order, round its ends."
  (let* ((stage (backend-stage backend)) (order (stage-order stage))
         (at (position (stage-focus stage) order)))
    (when order
      (set-focus backend
                 (nth (mod (+ (or at (if (plusp step) -1 0)) step) (length order)) order)
                 t))))

;;; ---- the caret, for an input method ----

(defun focus-caret (backend)
  "The rectangle of the caret in the focused field, or NIL."
  (let ((native (stage-focus (backend-stage backend))))
    (when (and native (native-rectangle native) (member (native-kind native) +text-kinds+))
      (caret-rectangle (native-kind native) (widget-props (backend-run backend) native)
                       (native-states backend native) (control-of backend native)
                       (backend-context backend)))))

(defun control-of (backend native)
  "The rectangle of the control of a field."
  (let ((kind (native-kind native)) (props (widget-props (backend-run backend) native))
        (states (native-given native)) (rectangle (native-rectangle native))
        (context (backend-context backend)))
    (if (eq kind :file-chooser)
        (chooser-control kind props states rectangle context)
        (nth-value 1 (field-bands kind props states rectangle context)))))

(defun report-caret (backend)
  "Tell the host where the caret stands when it moved."
  (let ((stage (backend-stage backend)) (place (focus-caret backend)))
    (unless (equal place (stage-caret-place stage))
      (setf (stage-caret-place stage) place)
      (when place
        (apply #'host-place-input-method (rendered-backend-host backend) place)))))
