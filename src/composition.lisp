(in-package #:ui-backend-rendered)

;;; What an input method composes in the focused field. It shows in place of the selection and is
;;; part of nothing else: not of the value, the history or what the program hears, until it is
;;; entered as text.

; (TEXT LOW HIGH . COMPOSED): made once, measured once

(defun composed-text (composition text low high)
  "TEXT with what is composed in place of what is between LOW and HIGH, the same object as long as
nothing changed."
  (destructuring-bind (&optional seen from to . composed) (composition-shown composition)
    (if (and seen (eq seen text) (= from low) (= to high))
        composed
        (let ((composed (with-range text low high (composition-text composition))))
          (setf (composition-shown composition) (list* text low high composed))
          composed))))

(defun composition-states (backend native)
  "The states of a field that is composed in: its text with the composition, where that and its
clause are, and the caret."
  (let ((composition (stage-composition (backend-stage backend))))
    (when (and composition (eq native (composition-native composition)))
      (multiple-value-bind (anchor caret) (text-ends backend native)
        (let* ((low (min anchor caret)) (high (max anchor caret))
               (at (+ low (composition-start composition)))
               (length (composition-length composition)))
          (list :caret at :lean :before
                :composed (composed-text composition (real-text backend native) low high)
                :composition (list (cons low (+ low (length (composition-text composition))))
                                   (when (plusp length) (cons at (+ at length))))))))))

(defun compose (backend native text start length)
  "TEXT is composed in NATIVE now, its caret at START and a clause of LENGTH there."
  (let* ((start (min (or start (length text)) (length text)))
         (length (min (or length 0) (- (length text) start)))
         (stage (backend-stage backend)))
    (setf (stage-caret-moved-p stage) t
          ;; the input method is at another one: that is not to be cancelled
          (stage-cancel-owed-p stage) nil
          (stage-composition stage)
          (make-composition :native native :text text :start start :length length))))

(defun cancel-composition (backend)
  "Tell the input method to forget what is composed; again later when that fails."
  (let ((stage (backend-stage backend)))
    (setf (stage-cancel-owed-p stage) t)
    (host-cancel-composition (rendered-backend-host backend))
    (setf (stage-cancel-owed-p stage) nil)))

(defun drop-composition (backend)
  "Forget what is composed, in the input method too."
  (let ((stage (backend-stage backend)))
    (when (stage-composition stage)
      (setf (stage-composition stage) nil)
      (cancel-composition backend))))

(defun end-composition (backend)
  "The core ends a composition by itself: what a person sees stays, entered as it stands."
  (let* ((stage (backend-stage backend)) (composition (stage-composition stage)))
    (when composition
      (setf (stage-composition stage) nil)
      ;; first, so that a host that fails loses no text
      (when (open-field-p backend (composition-native composition))
        (enter-text backend (composition-native composition) (composition-text composition)
                    :commit))
      (cancel-composition backend))))

(defun drop-lost-composition (backend)
  "A field that went away or takes no text now has nothing composed in it."
  (let ((composition (stage-composition (backend-stage backend))))
    (when (and composition (not (open-field-p backend (composition-native composition))))
      (drop-composition backend))))

(define-action (:input-method) (backend native hit)
  ;; the key is the input method's
  nil)

;;; ---- the events ----

(defun chord-writes-p (chord text)
  "True when the key of CHORD, with Shift at most, writes TEXT."
  (let ((key (unshifted chord)))
    (string-equal text (cond ((string= key "Space") " ")
                             ((string= key "Plus") "+")
                             (t key)))))

(defmethod handle-event ((name (eql :text)) backend &key text)
  (let* ((stage (backend-stage backend)) (native (stage-focus stage))
         (chord (stage-used-chord stage)))
    ;; the key that wrote it did something else already
    (unless (and chord (chord-writes-p chord text))
      (let ((kind (if (or (stage-composition stage) (stage-composed-p stage)) :commit :insert)))
        ;; the text of a composition comes in its place
        (setf (stage-composition stage) nil)
        (when (takes-text-p backend native)
          (enter-text backend native text kind))))))

(defmethod handle-event ((name (eql :composition)) backend &key text start length)
  (let* ((stage (backend-stage backend)) (native (stage-focus stage))
         (composed (remove-if #'surrogate-p text)))
    (flet ((place (index)
             ;; INDEX of TEXT in what is left of it
             (count-if-not #'surrogate-p text :end (min index (length text)))))
      (cond ((string= composed "")
             ;; a text that follows is its commit
             (when (stage-composition stage)
               (setf (stage-composition stage) nil
                     (stage-composed-p stage) t
                     (stage-caret-moved-p stage) t)))
            ((takes-text-p backend native)
             (compose backend native composed (and start (place start))
                      (and start length (- (place (+ start length)) (place start)))))))))

;;; ---- what the host is told ----

(defun wanted-text-input (backend)
  "What text the window is to take now, (TYPE MULTILINE), or NIL."
  (let* ((stage (backend-stage backend)) (native (stage-focus stage)))
    (when (and (stage-window-focused-p stage) (open-field-p backend native))
      (list (cond ((native-secrecy native) :password)
                  ((eq (native-kind native) :number-input) :number)
                  (t :text))
            (eq (native-kind native) :textarea)))))

(defun report-text-input (backend)
  "Tell the host what text to take when that changed."
  (let ((stage (backend-stage backend)) (wanted (wanted-text-input backend)))
    (when (stage-cancel-owed-p stage) (cancel-composition backend))
    (unless (equal wanted (stage-text-input stage))
      (host-set-text-input (rendered-backend-host backend) (first wanted)
                           :multiline (second wanted))
      ;; a call that failed is made again
      (setf (stage-text-input stage) wanted))))
