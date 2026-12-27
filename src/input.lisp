(in-package #:ui-backend-rendered)

;;; From an event of the host to gestures, from a gesture to the rules, and from their
;;; intent to an action. The raw events stay in this file.

;;; ---- what an event is ----

(deftype positive () '(real (0)))
(deftype chord () '(and string (satisfies canvas:key-chord-p)))
(deftype click-count () '(integer 1))
(deftype button-name () '(member :left :middle :right))

(defun strings-p (value)
  (and (listp value) (null (cdr (last value))) (every #'stringp value)))

(deftype paths () '(satisfies strings-p))

(defparameter +events+
  '((:pointer-down (:x real) (:y real) (:button button-name)
     &optional (:modifiers list) (:clicks click-count))
    (:pointer-up (:x real) (:y real) (:button button-name)
     &optional (:modifiers list) (:clicks click-count))
    (:pointer-move (:x real) (:y real) &optional (:modifiers list))
    (:pointer-leave)
    (:wheel (:x real) (:y real) &optional (:dx real) (:dy real) (:modifiers list))
    (:key (:chord chord) &optional (:action (member :press :repeat)))
    (:text (:text string))
    (:composition (:text string)
                  &optional (:start (or null (integer 0))) (:length (or null (integer 0))))
    (:window-focus &optional (:focused t))
    (:resize (:width positive) (:height positive) &optional (:live (member t nil)))
    (:scale (:scale positive))
    (:appearance (:appearance (member :light :dark)))
    (:theme (:theme canvas:theme))
    (:tray (:key-path list))
    (:drop-files (:x real) (:y real) (:paths paths))
    (:drop-text (:x real) (:y real) (:text string))
    (:close))
  "(NAME (KEY TYPE)… &optional (KEY TYPE)…).")

(deftype event ()
  "A list of a name of +EVENTS+ and its keys."
  '(cons (satisfies event-name-p)))

(defun event-name-p (name)
  (and (assoc name +events+) t))

(defun refuse-value (datum type)
  "Signal the TYPE-ERROR for DATUM without a text in it: who types it may be typing a secret."
  ;; a name or a number says what is wrong; of anything else only the class does
  (error 'type-error :datum (if (typep datum '(or symbol real))
                                datum
                                (class-name (class-of datum)))
                     :expected-type type))

(defun check-event (event)
  "Signal a TYPE-ERROR unless EVENT is one, before anything is changed."
  (flet ((refuse-event ()
           (refuse-value (if (consp event) (first event) event) 'event)))
    (unless (typep event 'event) (refuse-event))
    (let ((keys (rest event)) (optional nil))
      (unless (and (null (cdr (last keys))) (evenp (length keys))) (refuse-event))
      (dolist (row (rest (assoc (first event) +events+)))
        (if (eq row '&optional)
            (setf optional t)
            (destructuring-bind (key type) row
              (let ((value (getf keys key event)))
                (cond ((eq value event) (unless optional (refuse-event)))
                      ((not (typep value type)) (refuse-value value type))))))))))

;;; ---- intents ----

(defun no-answer-p (backend native action)
  "True when ACTION on NATIVE is about a question the person has not seen, or has answered, or when
the key is only still held down. A run nobody has drawn yet has no person at it."
  (and native
       (eq (native-kind native) :alert)
       (member action '(:dismiss :close :cancel :button-next :button-previous))
       (or (eq (native-unread native) :answered)
           (and (native-unread native) (stage-drawn-p (backend-stage backend)))
           (and (eq *key-action* :repeat) (not (member action '(:button-next :button-previous)))))))

(defun perform (backend intent hit)
  "Do what the rules answered. True when there was something to do."
  (when intent
    (destructuring-bind (rank action handle) intent
      (declare (ignore rank))
      (let ((native (find-native backend handle)))
        (unless (no-answer-p backend native action)
          (act action backend native hit)
          t)))))

(defun gesture (backend name hit)
  "Judge the gesture NAME on HIT and perform it -> the intent, or NIL."
  (let ((intent (judge backend (pointer-facts backend name hit))))
    (when (perform backend intent hit)
      intent)))

;;; ---- rest: the tooltip ----

(defun tooltip-holder (hit)
  "The native whose tooltip HIT shows: the nearest that has one, from the row HIT is on."
  (when hit
    (flet ((has-p (native) (not (blank-p (prop native :tooltip)))))
      (let ((row (hit-row hit)))
        (if (and row (has-p row))
            row
            (loop for each = (hit-native hit) then (native-parent each)
                  while each
                  when (has-p each) return each))))))

(defun hide-tooltip (backend)
  "Hide the tooltip and expect none."
  (let ((stage (backend-stage backend)))
    (when (stage-rest-timer stage)
      (ui:backend-cancel-scheduled backend (stage-rest-timer stage)))
    (setf (stage-rest-timer stage) nil
          (stage-tooltip stage) nil)))

(defun expect-tooltip (backend holder)
  "Show the tooltip of HOLDER when the pointer has rested for half a second."
  (let ((stage (backend-stage backend)))
    (hide-tooltip backend)
    (when holder
      (setf (stage-rest-timer stage)
            (ui:backend-schedule backend 1/2
                                 (lambda ()
                                   (setf (stage-rest-timer stage) nil)
                                   (when (mounted-p backend holder)
                                     (setf (stage-tooltip stage) holder)
                                     (with-stage (backend stage) (settle backend)))))))))

;;; ---- the cursor ----

(defun show-cursor (backend hit)
  "Ask the rules for the cursor over HIT and tell the host when it is another."
  (let* ((stage (backend-stage backend))
         (shape (or (first (first (and hit (ask stage '(:cursor-shape ?s)
                                                (pointer-facts backend :move hit)))))
                    :default))
         (shape (cond ((not (eq shape :resize)) shape)
                      ((eq (prop (hit-native hit) :direction) :vertical) :resize-vertical)
                      (t :resize-horizontal))))
    (unless (eq shape (stage-cursor stage))
      (host-set-cursor (rendered-backend-host backend) shape)
      (setf (stage-cursor stage) shape))))

;;; ---- one method for each event ----

(defgeneric handle-event (name backend &key &allow-other-keys)
  (:documentation "Do what the event NAME asks. SETTLE follows it."))

(defun held-track (stage)
  "The TRACK of the drawing that has the pointer until every button is up, or NIL."
  (let ((track (stage-track stage)))
    (and track (track-buttons track) track)))

(defmethod handle-event ((name (eql :pointer-down)) backend
                         &key x y button modifiers (clicks 1))
  ;; the text a press ends is entered first: the hit is in what is there then
  (when (stage-composition (backend-stage backend))
    (end-composition backend)
    (arrange-window backend))
  (let* ((stage (backend-stage backend)) (hit (find-hit backend x y modifiers))
         (held (held-track stage)) (*button* button))
    (setf (stage-pointer stage) (list x y))
    (hide-tooltip backend)
    (if held
        (press-drawing backend held (list x y modifiers) button)
        (case button
          (:right (gesture backend :context hit))
          (:middle (gesture backend :middle hit))
          (:left
           (setf (stage-pressed stage) hit
                 (stage-clicking-p stage) (= clicks 1)
                 (stage-grab stage) nil)
           (let ((intent (gesture backend :press hit)))
             (case (second intent)
               ;; it closed something and does nothing else
               ((:close-menu :close-list :close) (setf (stage-pressed stage) nil))
               ;; the drawing has it all
               (:point (setf (stage-clicking-p stage) nil))
               (t (when (and hit (member (hit-native hit) (stage-order stage)))
                    (set-focus backend (hit-native hit) nil))
                  (unless (stage-clicking-p stage)
                    (gesture backend (if (= clicks 2) :double :triple) hit))))))))))

(defmethod handle-event ((name (eql :pointer-up)) backend &key x y button modifiers
                         &allow-other-keys)
  (let* ((stage (backend-stage backend)) (pressed (stage-pressed stage))
         (track (held-track stage)))
    (setf (stage-pointer stage) (list x y))
    (cond (track (release-drawing backend track (list x y modifiers) button))
          ((eq button :left)
           (let ((hit (find-hit backend x y modifiers))
                 (held (stage-grab stage)) (dragged (stage-dragging stage)))
             (cond (held)
                   (dragged (gesture backend :drop hit))
                   ((and pressed (stage-clicking-p stage) (same-hit-p hit pressed))
                    (gesture backend :click hit)))
             (setf (stage-pressed stage) nil
                   (stage-grab stage) nil
                   (stage-dragging stage) nil))))))

(defun left-source-p (pressed hit)
  "True when the pointer, now at HIT, has left what the hit PRESSED can drag: its row, or the
node it is on when that or one above it is dragged."
  (let ((row (hit-row pressed)) (native (hit-native pressed)))
    (if (and row (prop row :drag))
        (not (eq row (hit-row hit)))
        (and (not (and hit (eq (hit-native hit) native)))
             (loop for each = native then (native-parent each)
                   while each
                   thereis (prop each :drag))))))

(defun move-on-drawings (backend hit moved-p place)
  "Tell the drawing the pointer left, and the one it is on. MOVED-P is true when HIT is another
than before."
  (cond ((on-drawing-p backend hit)
         (track-move backend (stage-track (backend-stage backend)) place))
        (t (leave-drawing backend place)
           (when (or moved-p (and hit (hears-p (hit-native hit) :pointer)))
             (gesture backend :move hit)))))

(defmethod handle-event ((name (eql :pointer-move)) backend &key x y modifiers)
  (let* ((stage (backend-stage backend)) (pressed (stage-pressed stage))
         (held (held-track stage)) (*button* nil))
    (setf (stage-pointer stage) (list x y))
    (cond (held (track-move backend held (list x y modifiers)))
          ((stage-grab stage) (funcall (grab-function (stage-grab stage)) x y))
          (t
           (let* ((hit (find-hit backend x y modifiers))
                  (moved-p (not (same-hit-p hit (stage-hover stage)))))
             (when (and pressed (stage-clicking-p stage) (null (stage-dragging stage))
                        (left-source-p pressed hit))
               (let ((intent (gesture backend :drag pressed)))
                 (when (eq (second intent) :drag)
                   (setf (stage-dragging stage) (find-native backend (third intent))))))
             (when moved-p
               (let ((holder (tooltip-holder hit)) (before (tooltip-holder (stage-hover stage))))
                 (setf (stage-hover stage) hit)
                 (unless (eq holder before) (expect-tooltip backend holder))
                 (show-cursor backend hit)))
             (unless (stage-dragging stage)
               (move-on-drawings backend hit moved-p (list x y modifiers))))))))

(defmethod handle-event ((name (eql :pointer-leave)) backend &key)
  (let ((stage (backend-stage backend)))
    (hide-tooltip backend)
    (setf (stage-pointer stage) nil)
    (unless (stage-grab stage)
      (setf (stage-hover stage) nil)
      (leave-drawing backend)
      (show-cursor backend nil))))

(defmethod handle-event ((name (eql :wheel)) backend &key x y (dx 0) (dy 0) modifiers)
  (hide-tooltip backend)
  (let ((*wheel* (list dx dy)))
    (gesture backend :wheel (find-hit backend x y modifiers))))

(defmethod handle-event ((name (eql :key)) backend &key chord (action :press))
  (hide-tooltip backend)
  (let* ((*chord* (canvas:key-chord-p chord)) (*key-action* action)
         (intent (judge backend (key-facts backend *chord*))))
    (perform backend intent nil)
    ;; the character it writes comes as a :TEXT and is not to act twice
    (setf (stage-used-chord (backend-stage backend))
          (when (and intent (not (member (second intent) '(:edit :input-method))))
            *chord*))))

(defmethod handle-event ((name (eql :window-focus)) backend &key focused)
  (let ((stage (backend-stage backend)))
    (cond ((not focused)
           (hide-tooltip backend)
           (end-composition backend)
           (when (stage-focus stage) (end-run (stage-focus stage)))
           (release backend))
          ((stage-window stage)
           (setf (shared-active (stage-shared stage)) stage)))
    (setf (stage-window-focused-p stage) (and focused t))
    (when (stage-window stage)
      (send backend (stage-window stage) :focus (and focused t)))))

(defmethod handle-event ((name (eql :resize)) backend &key width height live)
  (let* ((stage (backend-stage backend)) (window (stage-window stage))
         (rectangle (and window (native-rectangle window)))
         ;; what was asked for last; the window may not have that size when it cannot
         (now (list (or (stage-width stage) (third rectangle))
                    (or (stage-height stage) (fourth rectangle))))
         (other-p (not (equal (list width height) now))))
    (when other-p
      (setf (stage-width stage) width
            (stage-height stage) height
            (stage-stale-p stage) t)
      ;; the only window has its size also in the next run
      (unless (stage-many-p stage)
        (setf (slot-value backend 'width) width
              (slot-value backend 'height) height)))
    ;; while the user still pulls at the edge the program hears nothing
    (when (and window (not live) (or other-p (stage-live-size-p stage)))
      (send backend window :resize width height))
    (setf (stage-live-size-p stage) live)))

(defmethod handle-event ((name (eql :scale)) backend &key scale)
  (let ((stage (backend-stage backend)))
    (unless (= scale (stage-scale stage))
      (setf (stage-scale stage) scale
            ;; the units are the same, the pixels are not
            (stage-caret-place stage) nil)
      (unless (stage-many-p stage) (setf (slot-value backend 'scale) scale))
      (renew-context backend stage))))

(defun renew-contexts (backend)
  "Every window is drawn with the theme and the scheme there are now."
  (dolist (stage (all-stages (backend-stage backend)))
    (renew-context backend stage)))

(defmethod handle-event ((name (eql :appearance)) backend &key appearance)
  (setf (slot-value backend 'scheme) appearance)
  (unless (member :theme (backend-given backend))
    (setf (slot-value backend 'theme) (host-theme (rendered-backend-host backend))))
  (renew-contexts backend))

(defmethod handle-event ((name (eql :theme)) backend &key theme)
  (setf (slot-value backend 'theme) theme)
  (pushnew :theme (backend-given backend))
  (renew-contexts backend))

(defmethod handle-event ((name (eql :close)) backend &key)
  (let ((window (stage-window (backend-stage backend))))
    (when window
      ;; the program may save what it has when it hears of the close
      (end-composition backend)
      (send backend window :close))))

(defun tray-facts (backend key-path)
  "What the rules are told of a choice in a tray, and the native chosen, two values. The system may
be slower than the program: nothing need be there."
  (let ((native (native-at (backend-run backend) key-path)))
    (values (when native (list (list :chosen (native-handle native)))) native)))

(defmethod handle-event ((name (eql :tray)) backend &key key-path)
  (perform backend (judge backend (tray-facts backend key-path)) nil))

;;; ---- the entrance ----

(defun take-input (backend name function)
  "Call FUNCTION, which does what the input NAME asks -> its value, and the events the run took,
(KEY-PATH EVENT . PAYLOAD) each, in their order."
  (let ((stage (backend-stage backend)) (*taken* '()) (value nil))
    ;; all of it is about the window that is meant now, whichever is the active one after it
    (with-stage (backend stage)
      (let ((*entering* t))
        (empty-outbox backend)
        (end-answer backend)
        (setf value (funcall function))
        ;; both are about the very next event
        (unless (eq name :key) (setf (stage-used-chord stage) nil))
        (unless (eq name :composition) (setf (stage-composed-p stage) nil))
        (settle backend)
        ;; the theme is the other windows' too
        (when (stage-many-p stage) (settle-windows backend))))
    ;; after the layout: UI-CALL runs it at once when the run is idle
    (queue-facts backend)
    (values value (reverse *taken*))))

(defun rendered-input (run event)
  "Take one event of the host, a list as the contract's table \"Input\" has it -> the events
the run took, (KEY-PATH EVENT . PAYLOAD) each, in their order."
  (ui:check-ui-thread run 'rendered-input)
  (check-event event)
  (let ((backend (run-backend run)))
    (nth-value 1 (take-input backend (first event)
                             (lambda ()
                               (apply #'handle-event (first event) backend (rest event)))))))

(defun event-facts (backend event)
  "What the rules would be told of EVENT, and the native it is about, two values."
  (destructuring-bind (name &key x y button modifiers chord (clicks 1) key-path paths text
                       &allow-other-keys)
      event
    (labels ((under () (let ((hit (find-hit backend x y modifiers))) (and hit (hit-native hit))))
             (at (gesture)
               (values (pointer-facts backend gesture (find-hit backend x y modifiers)) (under))))
      (case name
        (:key (values (key-facts backend (canvas:key-chord-p chord))
                      (stage-focus (backend-stage backend))))
        (:pointer-down (cond ((eq button :right) (at :context))
                             ((eq button :middle) (at :middle))
                             (t (at (case clicks (1 :press) (2 :double) (t :triple))))))
        (:pointer-up (when (eq button :left) (at :click)))
        (:pointer-move (at :move))
        (:wheel (at :wheel))
        (:tray (tray-facts backend key-path))
        (:drop-files (values (files-facts paths) (stage-window (backend-stage backend))))
        (:drop-text (values (text-facts backend x y text)
                            (or (under) (stage-window (backend-stage backend)))))))))

(defun rendered-explain (run event)
  "What EVENT would do and why, and nothing is done: a plist of :INTENT (RANK ACTION
KEY-PATH) and :PROOF, or with no intent of :BLOCKED, rows (REASON PROOF) for the reasons :OFF,
:HIDDEN, :READ-ONLY, :ROW-OFF (the row or option is disabled or not mounted) and :MODAL that
hold of the target. The app is the key path NIL."
  (ui:check-ui-thread run 'rendered-explain)
  (check-event event)
  (let ((backend (run-backend run)))
    (multiple-value-bind (facts target) (event-facts backend event)
      (reasons backend facts (judge backend facts) target))))
