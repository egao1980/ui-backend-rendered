(in-package #:ui-backend-rendered)

;;; What a drawing hears: the pointer over it, and the keys while it has the focus. The rules say
;;; when; here is what it is told, and how often.

(defvar *button* nil
  "The button of the press being handled, NIL for a move.")

(defvar *key-action* :press
  ":PRESS or :REPEAT, of the key event being handled.")

(defun drawing-live-p (backend native)
  (and (native-rectangle native)
       (ask (backend-stage backend) (list :live (native-handle native)))
       t))

(defun tell-drawing (backend track kind &optional button)
  "Send the drawing of TRACK the place the pointer has, from its own corner. One that is not
enabled or has no place hears it as well while a button is down on it: it heard the press."
  (let* ((native (track-native track)) (rectangle (native-rectangle native)))
    (when rectangle
      (setf (track-corner track) (list (first rectangle) (second rectangle))))
    (when (or (track-buttons track) (and rectangle (native-enabled-p native)))
      (when (eq kind :move) (setf (native-moved native) (ui:backend-clock backend)))
      (destructuring-bind ((x y modifiers) (left top)) (list (track-place track) (track-corner track))
        (send backend native :pointer kind (- x left) (- y top) button modifiers)))))

(defun tell-owed-move (backend track)
  (when (track-owed-p track)
    (setf (track-owed-p track) nil)
    (tell-drawing backend track :move)))

;;; ---- moves, at most so many a second ----

(defun rest-from-moves (backend native)
  "The seconds until the drawing NATIVE may be told a move again; not more than 0 when it may now.
The time of the last one is the node's, so a pointer that goes in and out is no quicker."
  (let ((rate (prop native :pointer-rate)) (moved (native-moved native)))
    (if moved
        (- (+ moved (/ (rational (if (typep rate '(real (0))) rate +pointer-rate+))))
           (ui:backend-clock backend))
        0)))

(defun tell-move-in-time (backend track)
  "Tell the move TRACK is owed, now or when its time has come: then the newest of those that came."
  (let ((rest (rest-from-moves backend (track-native track))) (stage (backend-stage backend)))
    (if (plusp rest)
        (setf (track-timer track)
              (ui:backend-schedule
               backend rest
               (lambda ()
                 (setf (track-timer track) nil)
                 (when (track-owed-p track)
                   (with-stage (backend stage)
                     (if (drawing-live-p backend (track-native track))
                         (tell-move-in-time backend track)
                         (setf (track-owed-p track) nil)))))))
        (tell-owed-move backend track))))

(defun track-move (backend track place)
  (setf (track-place track) place
        (track-owed-p track) t)
  (unless (track-timer track) (tell-move-in-time backend track)))

(defun drop-track (backend)
  "The pointer is on no drawing any more."
  (let* ((stage (backend-stage backend)) (track (stage-track stage)))
    (when track
      (when (track-timer track) (ui:backend-cancel-scheduled backend (track-timer track)))
      (setf (stage-track stage) nil))))

(defun leave-drawing (backend &optional place)
  "The pointer left the drawing it was on, for PLACE when that is known."
  (let ((track (stage-track (backend-stage backend))))
    (when track
      (tell-owed-move backend track)
      (when place (setf (track-place track) place))
      (tell-drawing backend track :leave)
      (drop-track backend))))

(defun end-press (backend)
  "Take the pointer from the drawing a button is down on: it heard the press, so it hears that this
is over, with a :LEAVE. One that is no longer in the tree hears nothing."
  (let ((track (held-track (backend-stage backend))))
    (when track
      (if (mounted-p backend (track-native track))
          (leave-drawing backend)
          (drop-track backend)))))

(defun on-drawing-p (backend hit)
  "True when HIT is on the drawing the pointer was on before, and that still hears it."
  (let ((track (stage-track (backend-stage backend))))
    (and track hit (eq (hit-native hit) (track-native track))
         (drawing-live-p backend (hit-native hit)))))

;;; ---- buttons: from a press to its release a drawing has the pointer ----

(defun press-drawing (backend track place button)
  (let ((native (track-native track)) (stage (backend-stage backend)))
    (tell-owed-move backend track)
    (setf (track-place track) place)
    (pushnew button (track-buttons track))
    (setf (stage-grab stage) (make-grab native :drawing (constantly nil)))
    (when (member native (stage-order stage)) (set-focus backend native nil))
    (tell-drawing backend track :down button)))

(defun release-drawing (backend track place button)
  (when (member button (track-buttons track))
    (tell-owed-move backend track)
    (setf (track-place track) place
          (track-buttons track) (remove button (track-buttons track)))
    (unless (track-buttons track) (release backend))
    (tell-drawing backend track :up button)))

(define-action (:point) (backend native hit)
  (let* ((stage (backend-stage backend)) (track (stage-track stage))
         (place (list (hit-x hit) (hit-y hit) (hit-modifiers hit))))
    (unless (and track (eq (track-native track) native))
      (leave-drawing backend place)
      (setf track (make-track native)
            (stage-track stage) track))
    (if *button*
        (press-drawing backend track place *button*)
        (track-move backend track place))))

(define-action (:press-key) (backend native hit)
  (send backend native :key *key-action* *chord*))
