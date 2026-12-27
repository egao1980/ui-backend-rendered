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
  "Send the drawing of TRACK the place the pointer has, from its own corner."
  (let* ((native (track-native track)) (rectangle (native-rectangle native)))
    (when (and rectangle (native-enabled-p native))
      (destructuring-bind (x y modifiers) (track-place track)
        (send backend native :pointer kind (- x (first rectangle)) (- y (second rectangle))
              button modifiers)))))

(defun tell-owed-move (backend track)
  (when (track-owed-p track)
    (setf (track-owed-p track) nil)
    (tell-drawing backend track :move)))

;;; ---- moves, at most so many a second ----

(defun rest-from-moves (backend track)
  "Hold the moves back for a while, then tell the newest of those that came."
  (let ((rate (prop (track-native track) :pointer-rate)) (stage (backend-stage backend)))
    (setf (track-timer track)
          (ui:backend-schedule
           backend (/ (if (typep rate '(real (0))) rate +pointer-rate+))
           (lambda ()
             (setf (track-timer track) nil)
             (when (track-owed-p track)
               (with-stage (backend stage)
                 (if (drawing-live-p backend (track-native track))
                     (progn (tell-owed-move backend track) (rest-from-moves backend track))
                     (setf (track-owed-p track) nil)))))))))

(defun track-move (backend track place)
  (setf (track-place track) place)
  (if (track-timer track)
      (setf (track-owed-p track) t)
      (progn (tell-drawing backend track :move) (rest-from-moves backend track))))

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
    (unless (track-buttons track) (release (backend-stage backend)))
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
