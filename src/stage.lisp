(in-package #:ui-backend-rendered)

;;; What a run has once, and what each of its windows has. With a host that shows one window there
;;; is one stage, and the window on it is another one after F6. With a host that shows several each
;;; window node has a stage of its own, and one more is for a run that shows none.

(defclass shared ()
  ((natives :initform (make-hash-table) :reader shared-natives
            :documentation "handle -> native")
   (roots :initform '() :accessor shared-roots)
   (subscriptions :initform '() :accessor shared-subscriptions)
   (counts :initform (list :pictures 0 :layouts 0 :programs 0 :accessibility 0)
           :accessor shared-counts)
   (trays :initform '() :accessor shared-trays :documentation "What the host was told of.")
   (facts-queued :initform nil :accessor shared-facts-queued-p
                 :documentation "True while a report of facts waits in the run's queue.")
   (outbox :initform '() :accessor shared-outbox
           :documentation "(NATIVE EVENT VALUE)... the program is still to be told.")
   (touched :initform '() :accessor shared-touched
            :documentation "The text fields the program set since the last commit.")
   (drawn :initform nil :accessor shared-drawn-p
          :documentation "True once a host asked for a picture: a person knows only what was drawn.")
   ;; secrets
   (secret :initform nil :accessor shared-secret-p :documentation "True when a native is one.")
   (secrecy-stale :initform t :accessor shared-secrecy-stale-p
                  :documentation "True when other natives may be secret.")
   ;; time
   (now :initform 0 :accessor shared-now)
   (timers :initform '() :accessor shared-timers :documentation "The first due first.")
   ;; the windows
   (many :initarg :many :initform nil :reader shared-many-p
         :documentation "True when the host shows several windows at a time.")
   (stages :initform '() :accessor shared-stages
           :documentation "One for each window that was shown, in the order of the tree; the only
one when the host shows one window.")
   (idle :initform nil :accessor shared-idle
         :documentation "The stage of no window, for shortcuts and trays; NIL without MANY.")
   (active :initform nil :accessor shared-active
           :documentation "The stage of the window that got the focus last, or NIL."))
  (:documentation "What a run has once, however many windows it shows."))

(defclass stage ()
  ((shared :initarg :shared :reader stage-shared)
   (root :initarg :root :initform nil :reader stage-root
         :documentation "The native of the window the stage is for; NIL when it is for any.")
   (gone :initform nil :accessor stage-gone-p
         :documentation "True when ROOT went: what still runs in the stage does nothing.")
   ;; the window
   (width :initarg :width :initform nil :accessor stage-width)
   (height :initarg :height :initform nil :accessor stage-height)
   (scale :initarg :scale :accessor stage-scale)
   (context :initarg :context :accessor stage-context :documentation "The DRAW-CONTEXT.")
   ;; geometry
   (window :initform nil :accessor stage-window :documentation "The native of the one shown.")
   (tree :initform nil :accessor stage-tree :documentation "The layout tree.")
   (tree-key :initform nil :accessor stage-tree-key
             :documentation "What TREE cannot outlive: the window and the MEASURES.")
   (form :initform nil :accessor stage-form
         :documentation "The boxes and the size TREE laid out last, by what they say.")
   (stale :initform t :accessor stage-stale-p
          :documentation "True when boxes may differ; :COLORS when only what is drawn does.")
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
   (texts-gone :initform nil :accessor stage-texts-gone-p
               :documentation "True when a field went, or became a secret: see FORGET-TEXTS.")
   (answering :initform '() :accessor stage-answering
              :documentation "(NATIVE HEARD-P GIVEN)...: the fields whose edits the program may answer,
whether a commit came since, and the :TEXT and :VALUE the program gave before.")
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
           :documentation "The READER that has what assistive clients were told; NIL until one asks."))
  (:documentation "What a window shows and what the user did to it."))

(macrolet ((of-the-run (&rest names)
             `(progn
                ,@(loop for (name shared) in names
                        collect `(defun ,name (stage) (,shared (stage-shared stage)))
                        unless (member name '(stage-natives stage-many-p))
                          collect `(defun (setf ,name) (value stage)
                                     (setf (,shared (stage-shared stage)) value))))))
  (of-the-run (stage-natives shared-natives)
              (stage-roots shared-roots)
              (stage-subscriptions shared-subscriptions)
              (stage-counts shared-counts)
              (stage-trays shared-trays)
              (stage-facts-queued-p shared-facts-queued-p)
              (stage-outbox shared-outbox)
              (stage-touched shared-touched)
              (stage-drawn-p shared-drawn-p)
              (stage-secret-p shared-secret-p)
              (stage-secrecy-stale-p shared-secrecy-stale-p)
              (stage-now shared-now)
              (stage-timers shared-timers)
              (stage-many-p shared-many-p)))

(defun root-of (native)
  (loop for each = native then above
        for above = (native-parent each)
        unless above return each))

;; what each settling does for every native
(declaim (inline walk-stage))

(defun walk-stage (function stage)
  "Call FUNCTION on the natives of STAGE's window; on all there are when it is for any window."
  (cond ((not (stage-many-p stage))
         (loop for native being the hash-values of (stage-natives stage)
               do (funcall function native)))
        ((stage-root stage) (walk function (stage-root stage)))))

(defun in-stage-p (stage root)
  "True when what is in ROOT is for STAGE: its window, or a tray, which is for all."
  (or (not (stage-many-p stage))
      (eq root (stage-root stage))
      (eq (native-kind root) :tray)))

(defun shown-windows (stage)
  "The windows the run can show, in the order of the tree."
  (remove-if-not (lambda (native)
                   (and (eq (native-kind native) :window) (native-visible-p native)))
                 (stage-roots stage)))

(defun shown-window (stage)
  "The window that shows on STAGE. Where one shows at a time it is the one chosen as long as it is
there, else the first."
  (let ((windows (shown-windows stage)))
    (if (stage-many-p stage)
        (find (stage-root stage) windows)
        (or (find (stage-window stage) windows) (first windows)))))

(defun all-stages (stage)
  "Every stage of the run STAGE is of."
  (let ((shared (stage-shared stage)))
    (if (shared-idle shared)
        (append (shared-stages shared) (list (shared-idle shared)))
        (shared-stages shared))))

(defun active-stage (shared)
  "The stage that is meant when nobody says which: the one of the window that got the focus last,
else of the first that shows, else the one of none."
  (or (shared-active shared)
      (if (shared-many-p shared)
          (or (find-if #'shown-window (shared-stages shared)) (shared-idle shared))
          (first (shared-stages shared)))))
