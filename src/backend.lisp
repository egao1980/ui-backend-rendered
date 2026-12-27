(in-package #:ui-backend-rendered)

;;; The backend: its options, the ops that build the native tree, and time.

(defclass stage ()
  ((natives :initform (make-hash-table) :reader stage-natives
            :documentation "handle -> native")
   (roots :initform '() :accessor stage-roots)
   (subscriptions :initform '() :accessor stage-subscriptions)
   (counts :initform (list :pictures 0 :layouts 0 :programs 0 :accessibility 0) :accessor stage-counts)
   (trays :initform '() :accessor stage-trays :documentation "What the host was told of.")
   ;; geometry
   (window :initform nil :accessor stage-window :documentation "The native of the one shown.")
   (tree :initform nil :accessor stage-tree :documentation "The layout tree.")
   (tree-key :initform nil :accessor stage-tree-key
             :documentation "What TREE cannot outlive: the window and the draw context.")
   (form :initform nil :accessor stage-form
         :documentation "The boxes and the size TREE laid out last, by what they say.")
   (stale :initform t :accessor stage-stale-p :documentation "True when boxes may differ.")
   (facts-queued :initform nil :accessor stage-facts-queued-p
                 :documentation "True while a report of facts waits in the run's queue.")
   ;; secrets
   (secret :initform nil :accessor stage-secret-p :documentation "True when a native is one.")
   (secrecy-stale :initform t :accessor stage-secrecy-stale-p
                  :documentation "True when other natives may be secret.")
   (capture :initform nil :accessor stage-capture-p
            :documentation "True for a copy that a capture is drawn from: it reports nothing.")
   ;; the picture
   (entries :initform '() :accessor stage-entries :documentation "Back to front.")
   (damage :initform '() :accessor stage-damage)
   ;; the rules
   (program :initarg :program :reader stage-program)
   (facts :initform (make-hash-table :test 'equal) :accessor stage-facts
          :documentation "The facts of the tree PROGRAM knows.")
   (top :initform nil :accessor stage-top :documentation "The surface on top.")
   (surfaces :initform '() :accessor stage-surfaces)
   (order :initform '() :accessor stage-order :documentation "What the focus can reach.")
   ;; the focus
   (focus :initform nil :accessor stage-focus)
   (focus-shown :initform nil :accessor stage-focus-shown-p
                :documentation "True when the focus came by a key or an agent.")
   (reveal :initform nil :accessor stage-reveal-p
           :documentation "True when the focus moved and may be out of view.")
   (top-before :initform nil :accessor stage-top-before
               :documentation "The surface whose focus FOCUS is.")
   (returns :initform '() :accessor stage-returns
            :documentation "(SURFACE . FOCUS) for those that will have it back.")
   (caret-place :initform nil :accessor stage-caret-place
                :documentation "Where the host was told the caret is.")
   ;; the pointer
   (pointer :initform nil :accessor stage-pointer :documentation "(X Y), or NIL outside.")
   (hover :initform nil :accessor stage-hover :documentation "The HIT under it, or NIL.")
   (pressed :initform nil :accessor stage-pressed
            :documentation "The HIT of the button that is down, or NIL.")
   (clicking :initform nil :accessor stage-clicking-p
             :documentation "True when the release may be a click.")
   (dragging :initform nil :accessor stage-dragging
             :documentation "The native that is dragged, or NIL.")
   (grab :initform nil :accessor stage-grab :documentation "The GRAB that has the pointer.")
   (track :initform nil :accessor stage-track
          :documentation "The TRACK of the drawing the pointer is on, or NIL.")
   (cursor :initform :default :accessor stage-cursor)
   (live-size :initform nil :accessor stage-live-size-p
              :documentation "True when a size was shown that no event told yet.")
   ;; what is open
   (open-menu :initform nil :accessor stage-open-menu :documentation "The innermost.")
   (menu-anchor :initform nil :accessor stage-menu-anchor
                :documentation "The native a context menu was opened on, or NIL.")
   (open-list :initform nil :accessor stage-open-list
              :documentation "The select or combobox whose options show.")
   (tooltip :initform nil :accessor stage-tooltip
            :documentation "The native whose tooltip shows, or NIL.")
   (rest-timer :initform nil :accessor stage-rest-timer
               :documentation "The timer that will show one.")
   (ranges :initform '() :accessor stage-ranges
           :documentation "What will be asked for: (NATIVE OFFSET COUNT) each.")
   (range-timer :initform nil :accessor stage-range-timer
                :documentation "The timer that will ask.")
   (caret-moved :initform nil :accessor stage-caret-moved-p
                :documentation "True when the caret is to be brought into view.")
   (used-chord :initform nil :accessor stage-used-chord
               :documentation "The chord of the event before, when it did something but edit.")
   (touched :initform '() :accessor stage-touched
            :documentation "The text fields the program set since the last commit.")
   (texts-gone :initform nil :accessor stage-texts-gone-p
               :documentation "True when a field went, or became a secret: see FORGET-TEXTS.")
   (answering :initform '() :accessor stage-answering
              :documentation "(NATIVE HEARD-P GIVEN)...: the fields whose edits the program may answer,
whether a commit came since, and the :TEXT and :VALUE the program gave before.")
   (outbox :initform '() :accessor stage-outbox
           :documentation "(NATIVE EVENT VALUE)... the program is still to be told.")
   (window-focused :initform t :accessor stage-window-focused-p)
   (text-input :initform nil :accessor stage-text-input
               :documentation "The (TYPE MULTILINE) the host was told, or NIL.")
   (composition :initform nil :accessor stage-composition
                :documentation "The COMPOSITION an input method shows, or NIL.")
   (cancel-owed :initform nil :accessor stage-cancel-owed-p
                :documentation "True when the host is still to forget a composition.")
   (composed :initform nil :accessor stage-composed-p
             :documentation "True right after a composition ended: a text now is its commit.")
   (reader :initform nil :accessor stage-reader
           :documentation "The READER that has what assistive clients were told; NIL until one asks.")
   ;; time
   (now :initform 0 :accessor stage-now)
   (timers :initform '() :accessor stage-timers :documentation "The first due first."))
  (:documentation "What one run shows and what the user did to it."))

(defclass rendered-backend (ui:ui-backend)
  ((host :initarg :host :initform nil :reader rendered-backend-host
         :documentation "The RENDERED-HOST.")
   (measurer :initarg :measurer :initform nil :reader rendered-backend-measurer
             :documentation "The CANVAS:TEXT-MEASURER.")
   (theme :initarg :theme :initform nil :reader rendered-backend-theme
          :documentation "The CANVAS:THEME in use.")
   (scheme :initarg :scheme :initform nil :reader rendered-backend-scheme
           :documentation ":LIGHT or :DARK.")
   (scale :initarg :scale :initform nil :reader rendered-backend-scale
          :documentation "Pixels a unit.")
   (width :initarg :width :initform nil :reader rendered-backend-width
          :documentation "The window's width in units; NIL: what the window says or needs.")
   (height :initarg :height :initform nil :reader rendered-backend-height
           :documentation "The window's height, as the width.")
   (rules :initarg :rules :initform nil :reader rendered-backend-rules
          :documentation "The rules events are judged by.")
   (clock :initarg :clock :initform nil :reader backend-clock-kind)
   (images :initarg :images :initform nil :reader backend-images)
   (given :initform '() :accessor backend-given
          :documentation "Which of :MEASURER :THEME :SCHEME :SCALE are not the host's.")
   (program :accessor backend-program
            :documentation "The rules as a program with no facts; each run has a copy.")
   (context :accessor backend-context :documentation "The DRAW-CONTEXT of all of these.")
   (run :initform nil :accessor backend-run)
   (stage :accessor backend-stage))
  (:documentation "A backend that turns a run into a draw list and input into events. A
native system subclasses it and gives it a host."))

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
  (new-stage backend)
  ;; checks the theme, scheme, scale, measurer and images
  (renew-context backend))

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

(defun new-stage (backend)
  "Nothing is shown and nothing was done yet."
  (setf (backend-stage backend)
        (make-instance 'stage :program (logic:copy-program (backend-program backend)))))

(defun renew-context (backend)
  "Draw with BACKEND's theme, scheme and scale from now on."
  (setf (backend-context backend)
        (make-draw-context :theme (rendered-backend-theme backend)
                           :scheme (rendered-backend-scheme backend)
                           :measurer (rendered-backend-measurer backend)
                           :scale (rendered-backend-scale backend)
                           :images (backend-images backend))
        (stage-stale-p (backend-stage backend)) t))

(defun count-one (backend counter)
  (incf (getf (stage-counts (backend-stage backend)) counter)))

(defun find-native (backend handle)
  (gethash handle (stage-natives (backend-stage backend))))

(defun mounted-p (backend native)
  (eq (find-native backend (native-handle native)) native))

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
  (new-stage backend)
  ;; a host may have its window only now
  (ask-host backend)
  (renew-context backend)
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
  ;; bordeaux-threads wraps a native thread, and the run may hold either
  (flet ((native (thread)
           (if (typep thread 'bt:thread) (bt:thread-native-thread thread) thread)))
    (let ((run (backend-run backend)))
      (and run (eq (native (bt:current-thread)) (native (ui:ui-run-ui-thread run)))))))

;;; ---- the ops: they change the tree and compute nothing ----

(defun changed (backend native)
  (touch native)
  (setf (stage-stale-p (backend-stage backend)) t))

(defun touch-field (backend native)
  "The program set something of NATIVE: its text may be another one when the commit is there."
  (when (member (native-kind native) +text-kinds+)
    (pushnew native (stage-touched (backend-stage backend)))))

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
    (setf (gethash handle (stage-natives (backend-stage backend))) native)))

(defmethod ui:backend-set ((backend rendered-backend) handle prop value node)
  (let ((native (find-native backend handle)) (stage (backend-stage backend)))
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
    (when (eq prop :a11y)
      (setf (stage-secrecy-stale-p stage) t))
    (setf (stage-stale-p stage) t)))

(defun inserted (list element index)
  (append (subseq list 0 index) (list element) (nthcdr index list)))

(defmethod ui:backend-insert ((backend rendered-backend) parent handle index)
  (let ((stage (backend-stage backend))
        (native (find-native backend handle))
        (above (find-native backend parent)))
    (setf (native-parent native) above
          (stage-secrecy-stale-p stage) t
          (stage-stale-p stage) t)
    (if above
        (setf (native-children above) (inserted (native-children above) native index))
        (setf (stage-roots stage) (inserted (stage-roots stage) native index)))
    (when above (changed backend above))))

(defmethod ui:backend-remove ((backend rendered-backend) parent handle)
  (let ((stage (backend-stage backend))
        (native (find-native backend handle))
        (above (find-native backend parent)))
    (setf (native-parent native) nil
          (stage-stale-p stage) t)
    (if above
        (setf (native-children above) (remove native (native-children above)))
        (setf (stage-roots stage) (remove native (stage-roots stage))))
    (when above (changed backend above))))

(defmethod ui:backend-destroy ((backend rendered-backend) handle)
  (let ((stage (backend-stage backend)))
    (walk (lambda (native)
            (when (member (native-kind native) +text-kinds+)
              (setf (stage-texts-gone-p stage) t))
            (remhash (native-handle native) (stage-natives stage)))
          (find-native backend handle))
    (setf (stage-stale-p stage) t)))

(defmethod ui:backend-commit ((backend rendered-backend))
  ;; first who is secret: a secret has no records
  (note-secrecy backend)
  (adopt-commit backend)
  (settle backend)
  (report-trays backend)
  ;; also when nothing moved: another choose may ask now
  (queue-facts backend))

(defmethod ui:backend-subscribe ((backend rendered-backend) subscription)
  (push subscription (stage-subscriptions (backend-stage backend)))
  ;; no commit has to follow
  (judge-tree backend))

(defmethod ui:backend-unsubscribe ((backend rendered-backend) subscription)
  (let ((stage (backend-stage backend)))
    (setf (stage-subscriptions stage)
          (remove subscription (stage-subscriptions stage) :test #'equal :count 1))
    (judge-tree backend)))

(defmethod ui:backend-clipboard-read ((backend rendered-backend))
  (host-clipboard-text (rendered-backend-host backend)))

(defmethod ui:backend-clipboard-write ((backend rendered-backend) text)
  (setf (host-clipboard-text (rendered-backend-host backend)) text))

(defmethod ui:backend-view-restoration ((backend rendered-backend) run view record)
  (when (eq view :display)
    (loop for (path . state) in record
          for native = (native-at run path)
          for offset = (getf state :scroll)
          when native
            do (when offset (setf (view native :scroll) (copy-list offset)))
               (when (member (native-kind native) +text-kinds+)
                 (restore-field backend native state)))
    (settle backend)))

(defmethod ui:backend-perform ((backend rendered-backend) handle action payload)
  ;; as a user's event: the native has the value first, then the program hears of it
  (let* ((native (find-native backend handle))
         (stage (backend-stage backend))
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
        (setf (stage-answering stage) (remove native (stage-answering stage) :key #'first))
        (adopt backend native :agent (and option-p (list (first payload))))))
    (when (and (eq action :click) (eq (native-kind native) :menu-item))
      (close-menus backend))
    (multiple-value-prog1 (call-next-method)
      (when written (expect-answer stage native given))
      (settle backend))))

(defmethod ui:backend-focus ((backend rendered-backend) handle)
  (let ((native (find-native backend handle)))
    (when (member native (stage-order (backend-stage backend)))
      (set-focus backend native t)
      (settle backend))))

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
