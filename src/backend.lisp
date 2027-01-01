(in-package #:ui-backend-rendered)

;;; The backend: its options, the ops that build the native tree, and time.

(defclass rendered-backend (ui:ui-backend)
  ((host :initarg :host :initform nil :reader rendered-backend-host
         :documentation "The RENDERED-HOST.")
   (measurer :initarg :measurer :initform nil :reader rendered-backend-measurer
             :documentation "The CANVAS:TEXT-MEASURER.")
   (theme :initarg :theme :initform nil :reader rendered-backend-theme
          :documentation "The CANVAS:THEME in use.")
   (scheme :initarg :scheme :initform nil :reader rendered-backend-scheme
           :documentation ":LIGHT or :DARK.")
   ;; a window starts with these three; what it has now is in its stage
   (scale :initarg :scale :initform nil :documentation "Pixels a unit.")
   (width :initarg :width :initform nil
          :documentation "The window's width in units; NIL: what the window says or needs.")
   (height :initarg :height :initform nil
           :documentation "The window's height, as the width.")
   (rules :initarg :rules :initform nil :reader rendered-backend-rules
          :documentation "The rules events are judged by.")
   (clock :initarg :clock :initform nil :reader backend-clock-kind)
   (images :initarg :images :initform nil :reader backend-images)
   (given :initform '() :accessor backend-given
          :documentation "Which of :MEASURER :THEME :SCHEME :SCALE are not the host's.")
   (program :accessor backend-program
            :documentation "The rules as a program with no facts; each stage has a copy.")
   (run :initform nil :accessor backend-run)
   (stage :accessor backend-stage :documentation "The STAGE of the window that is meant now.")
   (inside :initform nil :accessor backend-inside-p
           :documentation "True while somebody says which window is meant: see CALL-IN-STAGE."))
  (:documentation "A backend that turns a run into a draw list and input into events. A
native system subclasses it and gives it a host."))

(defgeneric rendered-backend-scale (backend)
  (:method ((backend rendered-backend)) (stage-scale (backend-stage backend))))

(defgeneric rendered-backend-width (backend)
  (:method ((backend rendered-backend)) (stage-width (backend-stage backend))))

(defgeneric rendered-backend-height (backend)
  (:method ((backend rendered-backend)) (stage-height (backend-stage backend))))

(defun backend-context (backend)
  "The DRAW-CONTEXT of the window that is meant."
  (stage-context (backend-stage backend)))

(loop for (reader text)
        in '((rendered-backend-host "The RENDERED-HOST of BACKEND.")
             (rendered-backend-measurer
              "The CANVAS:TEXT-MEASURER in use: the one given, the host's or a fixed one.")
             (rendered-backend-theme
              "The CANVAS:THEME in use: the one given, the one of the last :THEME event, or the host's.")
             (rendered-backend-scheme ":LIGHT or :DARK, as given or as the host said last.")
             (rendered-backend-scale "Pixels a unit, as given or as the host said last.")
             (rendered-backend-width
              "The width of the window in units, given or of the last :RESIZE event. NIL: what the
window says or needs.")
             (rendered-backend-height
              "The height of the window in units, given or of the last :RESIZE event. NIL: what the
window says or needs.")
             (rendered-backend-rules
              "The list of rules events are judged by. It is read when the backend is made."))
      do (setf (documentation reader 'function) text))

(defun ask-host (backend)
  "Take from the host what BACKEND was not given."
  (with-slots (host measurer theme scheme scale given) backend
    (unless (member :measurer given)
      (setf measurer (or (host-measurer host) (canvas:make-fixed-measurer))))
    (unless (member :theme given) (setf theme (host-theme host)))
    (unless (member :scheme given) (setf scheme (host-appearance host)))
    (unless (member :scale given) (setf scale (host-scale-factor host)))))

(defmethod initialize-instance :after ((backend rendered-backend) &key)
  (with-slots (host measurer theme scheme scale width height rules clock given) backend
    (setf given (append (when measurer '(:measurer)) (when theme '(:theme))
                        (when scheme '(:scheme)) (when scale '(:scale))))
    (unless host (setf host (make-instance 'rendered-host)))
    (check-type host rendered-host)
    (ask-host backend)
    (unless clock (setf clock :real))
    (unless rules (setf rules (rendered-rules)))
    (check-type width (or null (real (0))))
    (check-type height (or null (real (0))))
    (check-type rules list)
    (check-type clock (member :real :virtual)))
  (setf (backend-program backend)
        (logic:make-program :rules (rendered-backend-rules backend)))
  (check-actions (rendered-backend-rules backend))
  ;; checks the theme, scheme, scale, measurer and images
  (new-stages backend))

(defmethod reinitialize-instance :after ((backend rendered-backend)
                                         &key (width nil width-p) (height nil height-p))
  "A size given again is the size of the window that is meant, too."
  (let ((stage (backend-stage backend)))
    (when width-p (setf (stage-width stage) width))
    (when height-p (setf (stage-height stage) height))
    (when (or width-p height-p) (setf (stage-stale-p stage) t))))

(defun check-actions (rules)
  "Signal a TYPE-ERROR for an action or an edit RULES name that there is not, before a key would."
  (dolist (rule rules)
    (let* ((head (and (consp rule) (second rule)))
           (relation (and (consp head) (first head)))
           (action (case relation
                     (:intent (third head))
                     ((:binding :list-binding :surface-binding :pointer-binding :scroll-key
                       :global :window-global :edit-binding)
                      (first (last head)))
                     (t '?none))))
      (when (keywordp action)
        (if (eq relation :edit-binding)
            (check-type action (member :delete-back :delete-forward :delete-word-back
                                       :delete-word-forward :line-break))
            (check-type action (satisfies action-p)))))))

(defun make-rendered-backend (&rest options &key host measurer theme scheme scale width height
                                              rules clock images)
  "A RENDERED-BACKEND. HOST: a RENDERED-HOST, by default a plain one. MEASURER, THEME, SCHEME
and SCALE: by default what the host says, asked for now and again when a run starts; the
measurer of a host that has none is CANVAS:MAKE-FIXED-MEASURER. WIDTH and HEIGHT: the window
in units, NIL for the shown window's own or its content's. RULES: by default (RENDERED-RULES).
CLOCK: :REAL, the default, or :VIRTUAL. IMAGES: a function from an asset name to a source
CANVAS:DRAW-IMAGE takes, or NIL. A wrong value and an action in RULES that there is not are a
TYPE-ERROR; a bad rule is logic-protocol's error with its restart."
  (declare (ignore host measurer theme scheme scale width height rules clock images))
  (apply #'make-instance 'rendered-backend options))

(defun make-stage (backend shared &optional root)
  "A stage on which nothing is shown and nothing was done yet. One among others, for ROOT, starts
with the size of the stage of no window: BACKEND's own may be another window's by now."
  (with-slots (width height scale program) backend
    (let* ((idle (and root (shared-idle shared)))
           (stage (make-instance 'stage :shared shared :root root
                                        :width (if idle (stage-width idle) width)
                                        :height (if idle (stage-height idle) height)
                                        :scale scale :program (logic:copy-program program))))
      (renew-context backend stage)
      stage)))

(defun new-stages (backend)
  "Nothing is shown and nothing was done yet."
  (let* ((many-p (and (member :windows (host-capabilities (rendered-backend-host backend))) t))
         (shared (make-instance 'shared :many many-p))
         (stage (make-stage backend shared)))
    (if many-p
        (setf (shared-idle shared) stage)
        (setf (shared-stages shared) (list stage)))
    (setf (backend-stage backend) stage)))

(defun renew-context (backend stage)
  "Draw STAGE with BACKEND's theme and scheme and its own scale from now on. Where only colours can
differ, what was measured and laid out stays."
  (let* ((before (and (slot-boundp stage 'context) (stage-context stage)))
         (theme (rendered-backend-theme backend)) (scheme (rendered-backend-scheme backend))
         (now (if (and before
                       (eq theme (draw-context-theme before))
                       (= (stage-scale stage) (draw-context-scale before)))
                  (context-in-scheme before scheme)
                  (make-draw-context :theme theme :scheme scheme
                                     :measurer (rendered-backend-measurer backend)
                                     :scale (stage-scale stage)
                                     :images (backend-images backend)))))
    (setf (stage-context stage) now
          (stage-stale-p stage) (if (and before
                                         (eq (context-measures before) (context-measures now)))
                                    (or (stage-stale-p stage) :colors)
                                    t))))

(defun count-one (backend counter)
  (incf (getf (stage-counts (backend-stage backend)) counter)))

(defun find-native (backend handle)
  (gethash handle (stage-natives (backend-stage backend))))

(defun mounted-p (backend native)
  (eq (find-native backend (native-handle native)) native))

;;; ---- which window is meant ----

(defun call-in-stage (backend stage function)
  "Call FUNCTION with no argument while the window of STAGE is meant -> its values."
  (let ((before (backend-stage backend)) (inside-p (backend-inside-p backend)))
    (unwind-protect
         (progn (setf (backend-stage backend) stage (backend-inside-p backend) t)
           (funcall function))
      ;; FUNCTION may have made another window the active one, or begun another run
      (let ((shared (stage-shared (backend-stage backend))))
        (setf (backend-inside-p backend) inside-p
              (backend-stage backend) (if (and inside-p (eq (stage-shared before) shared))
                                          before
                                          (active-stage shared)))))))

(defmacro with-stage ((backend stage) &body body)
  `(call-in-stage ,backend ,stage (lambda () ,@body)))

(defun return-to-active (backend)
  "Mean the active window again, unless somebody says which one is meant."
  (unless (backend-inside-p backend)
    (setf (backend-stage backend)
          (active-stage (stage-shared (backend-stage backend))))))

(defun stage-for (stage window)
  "The stage among those of STAGE's run that is for the native WINDOW, or NIL."
  (find window (shared-stages (stage-shared stage)) :key #'stage-root))

(defun stage-of (backend native)
  "The stage of the window NATIVE is in. For one in no window that ever showed, and for NIL, it is
the one that is meant now."
  (let ((stage (backend-stage backend)))
    (or (and native (stage-many-p stage) (stage-for stage (root-of native)))
        stage)))

(defun mark-stale (backend native)
  "What NATIVE says may be another thing. All windows know the trays."
  (let ((stage (backend-stage backend)))
    (if (stage-many-p stage)
        (let* ((root (root-of native)) (own (stage-for stage root)))
          (cond (own (setf (stage-stale-p own) t))
                ((eq (native-kind root) :tray)
                 (dolist (each (all-stages stage))
                   (setf (stage-stale-p each) t)))))
        (setf (stage-stale-p stage) t))))

;;; ---- what it can do ----

(defmethod ui:backend-supports-p ((backend rendered-backend) class)
  (let ((row (assoc (widget-kind class) +widgets+)))
    (and row (not (eq (second row) :refused)))))

(defmethod ui:backend-capabilities ((backend rendered-backend))
  (list :multiple-windows t :tooltip t :context-menu t :popover t :drag-and-drop t
        :tray (and (member :tray (host-capabilities (rendered-backend-host backend))) t)))

(defmethod ui:backend-requires-main-thread-p ((backend rendered-backend))
  nil)

;;; ---- a run ----

(defmethod ui:backend-start ((backend rendered-backend) run)
  (setf (backend-run backend) run)
  ;; a host may have its window only now
  (ask-host backend)
  (new-stages backend)
  backend)

(defmethod ui:backend-run-loop ((backend rendered-backend) run)
  (loop while (ui:ui-run-live-p run)
        do (ui:ui-run-step run 'ui:backend-run-loop)
           (when (ui:ui-run-live-p run)
             (ui:backend-wait backend run nil))))

(defmethod ui:backend-quit ((backend rendered-backend))
  nil)

(defmethod ui:backend-stop ((backend rendered-backend))
  (setf (stage-timers (backend-stage backend)) '())
  nil)

(defmethod ui:backend-call ((backend rendered-backend) thunk)
  (ui:ui-run-enqueue-call (backend-run backend) thunk))

(defmethod ui:backend-ui-thread-p ((backend rendered-backend))
  ;; the run knows its thread, also when another one has taken it over
  (let ((run (backend-run backend)))
    (and run
         (handler-case (progn (ui:check-ui-thread run 'ui:backend-ui-thread-p) t)
           (ui:ui-wrong-thread () nil)))))

;;; ---- the ops: they change the tree and compute nothing ----

(defun changed (backend native)
  (touch native)
  (mark-stale backend native))

(defun touch-field (backend native)
  "The program set something of NATIVE: its text may be another one when the commit is there."
  (when (member (native-kind native) +text-kinds+)
    (pushnew native (stage-touched (backend-stage backend)))))

(defun ask-anew (backend native)
  "The alert NATIVE asks something else, or the same again after an answer: it begins at its first
button, and has to be drawn before a person can answer it."
  (setf (view native :button) nil
        (native-unread native) :new)
  (forget-press (stage-of backend native) native)
  ;; also when it looks the same: the host is to draw it
  (touch native))

(defun ask-answered (backend)
  "At a commit the program has handled every answer: an alert that is still there asks again."
  (loop for native being the hash-values of (stage-natives (backend-stage backend))
        when (eq (native-unread native) :answered)
          do (ask-anew backend native)
             (mark-stale backend native)))

(defun note-answer (native event)
  "The run took EVENT of NATIVE. The answer to an alert is the only one until it is handled."
  (when (and (eq (native-kind native) :alert) (member event '(:button :dismiss :close)))
    (setf (native-unread native) :answered)))

(defun shown-props (class props)
  "PROPS with the initial value in place of a value the view owns, as a user first sees it."
  (let ((props (copy-alist props)))
    (loop for (nil prop initial-key) in (ui:ui-reported-props class)
          for initial = (and initial-key (assoc initial-key props))
          for cell = (and initial (assoc prop props))
          do (cond (cell (setf (cdr cell) (cdr initial)))
                   ;; the prop of a table that is absent while it is empty
                   ((and initial (eq prop :selected))
                    (setf props (append props (list (cons prop (cdr initial))))))))
    props))

(defun check-drawing (class props)
  "Signal CANVAS:INVALID-DRAW-LIST for a drawing whose list is none, before the tree has it."
  (let ((cell (assoc :draw-list props)))
    (when (and cell (eq (widget-kind class) :drawing-view))
      (canvas:validate-draw-list (cdr cell)))))

(defmethod ui:backend-create ((backend rendered-backend) handle node props)
  (let* ((class (class-name (class-of node)))
         (native (make-native :handle handle :class class :kind (widget-kind class) :node node
                              :props (shown-props class props))))
    (check-drawing class (native-props native))
    (touch-field backend native)
    (when (eq (native-kind native) :alert)
      (setf (native-unread native) :new))
    (setf (gethash handle (stage-natives (backend-stage backend))) native)))

(defmethod ui:backend-set ((backend rendered-backend) handle prop value node)
  (let* ((native (find-native backend handle)) (stage (stage-of backend native)))
    (check-drawing (native-class native) (list (cons prop value)))
    (setf (native-node native) node)
    (set-prop native prop value)
    (touch-field backend native)
    ;; the program says what a combobox shows from now on
    (when (and (eq (native-kind native) :combobox) (member prop '(:text :value))
               (or value (not (taken-back-p stage native prop))))
      (setf (view native :typed) nil))
    ;; and what a chooser shows, once its path was chosen
    (when (and (eq prop :directory) (view native :chosen))
      (setf (view native :path) nil (view native :chosen) nil)
      (start-anew native))
    (when (and (eq (native-kind native) :alert) (member prop '(:text :title :kind :buttons)))
      (ask-anew backend native))
    (when (eq prop :a11y)
      (setf (stage-secrecy-stale-p stage) t))
    (mark-stale backend native)))

(defun inserted (list element index)
  (append (subseq list 0 index) (list element) (nthcdr index list)))

(defmethod ui:backend-insert ((backend rendered-backend) parent handle index)
  (let ((stage (backend-stage backend))
        (native (find-native backend handle))
        (above (find-native backend parent)))
    (setf (native-parent native) above
          (stage-secrecy-stale-p stage) t)
    (cond (above
           (setf (native-children above) (inserted (native-children above) native index))
           (changed backend above))
          (t (setf (stage-roots stage) (inserted (stage-roots stage) native index))
             (mark-stale backend native)))))

(defmethod ui:backend-remove ((backend rendered-backend) parent handle)
  (let ((stage (backend-stage backend))
        (native (find-native backend handle))
        (above (find-native backend parent)))
    (setf (native-parent native) nil)
    (cond (above
           (setf (native-children above) (remove native (native-children above)))
           (changed backend above))
          (t (setf (stage-roots stage) (remove native (stage-roots stage)))
             (mark-stale backend native)))))

(defmethod ui:backend-destroy ((backend rendered-backend) handle)
  (let ((stage (backend-stage backend)) (native (find-native backend handle)))
    (walk (lambda (native)
            ;; it is in no window any more, so any may have shown it
            (when (member (native-kind native) +text-kinds+)
              (dolist (each (all-stages stage))
                (setf (stage-texts-gone-p each) t)))
            (remhash (native-handle native) (stage-natives stage)))
          native)
    (mark-stale backend native)))

(defmethod ui:backend-commit ((backend rendered-backend))
  (follow-windows backend)
  (ask-answered backend)
  ;; first who is secret: a secret has no records
  (note-secrecy backend)
  (adopt-commit backend)
  (settle-windows backend)
  (report-trays backend)
  ;; also when nothing moved: another choose may ask now
  (queue-facts backend))

(defmethod ui:backend-subscribe ((backend rendered-backend) subscription)
  (push subscription (stage-subscriptions (backend-stage backend)))
  ;; no commit has to follow
  (judge-windows backend))

(defmethod ui:backend-unsubscribe ((backend rendered-backend) subscription)
  (let ((stage (backend-stage backend)))
    (setf (stage-subscriptions stage)
          (remove subscription (stage-subscriptions stage) :test #'equal :count 1))
    (judge-windows backend)))

(defmethod ui:backend-clipboard-read ((backend rendered-backend))
  (host-clipboard-text (rendered-backend-host backend)))

(defmethod ui:backend-clipboard-write ((backend rendered-backend) text)
  (setf (host-clipboard-text (rendered-backend-host backend)) text))

(defmethod ui:backend-view-restoration ((backend rendered-backend) run view record)
  (when (eq view :display)
    (let ((stages '()))
      (loop for (path . state) in record
            for native = (mounted-at run path)
            for offset = (getf state :scroll)
            when native
              do (with-stage (backend (stage-of backend native))
                   (pushnew (backend-stage backend) stages)
                   (when offset (setf (view native :scroll) (copy-list offset)))
                   (when (member (native-kind native) +text-kinds+)
                     (restore-field backend native state))))
      (dolist (stage (reverse stages))
        (with-stage (backend stage) (settle backend))))))

(defmethod ui:backend-perform ((backend rendered-backend) handle action payload)
  ;; as a user's event: the native has the value first, then the program hears of it
  (let ((native (find-native backend handle)))
    (with-stage (backend (stage-of backend native))
      (let ((stage (backend-stage backend))
            (written (and native (member (native-kind native) +typed-kinds+)
                          (member action '(:change :search))))
            (given '()))
        ;; what a person typed before comes first
        (empty-outbox backend)
        (end-answer backend)
        (when written (setf given (given-props stage native)))
        (take-value backend native action payload)
        (when written
          (let ((option-p (show-given backend native action (first payload))))
            (setf (stage-answering stage)
                  (remove native (stage-answering stage) :key #'first))
            (adopt backend native :agent (and option-p (list (first payload))))))
        (when (and (eq action :click) (eq (native-kind native) :menu-item))
          (close-menus backend))
        (multiple-value-prog1 (let ((message (call-next-method)))
                                (when message (note-answer native action))
                                message)
          (when written (expect-answer stage native given))
          (settle backend))))))

(defmethod ui:backend-focus ((backend rendered-backend) handle)
  (let ((native (find-native backend handle)))
    (with-stage (backend (stage-of backend native))
      (when (member native (stage-order (backend-stage backend)))
        (set-focus backend native t)
        (settle backend)))))

;;; ---- time ----

(defstruct (timer (:constructor make-timer (due thunk)) (:copier nil))
  (due 0 :read-only t)
  (thunk nil :read-only t))

(defmethod ui:backend-clock ((backend rendered-backend))
  (ecase (backend-clock-kind backend)
    (:virtual (stage-now (backend-stage backend)))
    (:real (/ (get-internal-real-time) internal-time-units-per-second))))

(defmethod ui:backend-schedule ((backend rendered-backend) seconds thunk)
  (let ((stage (backend-stage backend))
        (timer (make-timer (+ (ui:backend-clock backend) (rational seconds)) thunk)))
    (setf (stage-timers stage)
          (merge 'list (stage-timers stage) (list timer) #'< :key #'timer-due))
    timer))

(defmethod ui:backend-cancel-scheduled ((backend rendered-backend) token)
  (let ((stage (backend-stage backend)))
    (setf (stage-timers stage) (remove token (stage-timers stage)))))

(defun fire-timer (backend)
  (funcall (timer-thunk (pop (stage-timers (backend-stage backend))))))

(defmethod ui:backend-wait ((backend rendered-backend) run seconds)
  (let* ((stage (backend-stage backend))
         (now (ui:backend-clock backend))
         (timer (first (stage-timers stage)))
         (until (when seconds (+ now (rational seconds))))
         (due (and timer (or (null until) (<= (timer-due timer) until)))))
    (ecase (backend-clock-kind backend)
      (:virtual
       (cond ((ui:ui-run-wait run 0) t)
             (due (setf (stage-now stage) (max now (timer-due timer)))
                  (fire-timer backend)
                  t)
             (until (setf (stage-now stage) until)
                    nil)
             (t (ui:ui-run-wait run))))
      (:real
       (cond ((ui:ui-run-wait run (if due (max 0 (- (timer-due timer) now)) seconds)) t)
             (due (fire-timer backend)
                  t))))))
