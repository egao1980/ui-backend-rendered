(in-package #:ui-backend-rendered)

;;; What an intent does. An action changes the native state first and sends the event then;
;;; SETTLE brings the rest up to date after it. A program that adds a rule with an action of
;;; its own adds a method to ACT.

(defgeneric act (action backend native hit)
  (:documentation "Perform ACTION on NATIVE, NIL for the app. HIT is the place of the pointer
for a gesture and NIL for a key."))

(defmacro define-action (names (backend native hit) &body body)
  "What the actions NAMES do. ACTION is bound to the one that is performed."
  `(progn
     ,@(loop for name in names
             collect `(defmethod act ((action (eql ,name)) ,backend ,native ,hit)
                        (declare (ignorable action ,backend ,native ,hit))
                        ,@body))))

(defun action-p (action)
  "True when ACTION is the name of something the core can do."
  (let ((any (find-class t)))
    (and (find-method #'act '() (list `(eql ,action) any any any) nil) t)))

;;; ---- events ----

(defvar *taken*)

(defun take-value (backend native event payload)
  "The native shows what EVENT reports, whether or not the program follows. A table has no
:SELECTED until the program gives one; the user's selection is kept all the same."
  (let ((name (second (assoc event (ui:ui-reported-props (native-class native))))))
    (when (and payload name
               (or (eq name :selected) (assoc name (native-props native))))
      (set-prop native name (first payload))
      (setf (stage-stale-p (backend-stage backend)) t))))

(defun send (backend native event &rest payload)
  "The one way an event leaves. True when the run took it."
  (let* ((run (backend-run backend)) (path (key-path run native)) (text (prop native :text)))
    (take-value backend native event payload)
    (cond ((apply #'ui:ui-dispatch run (native-handle native) event payload)
           (note-answer native event)
           ;; what a commit or a timer causes is no answer to an input
           (when (boundp '*taken*) (push (list* path event payload) *taken*))
           t)
          ;; nobody heard it: what was typed is the field's own, and no :TEXT of the program's
          ((eq event :search) (set-prop native :text text) nil))))

(defun props-of (backend native)
  (widget-props (backend-run backend) native))

(defun change (backend native value &optional label)
  "Report a new value; the value that is there is no change. LABEL is what a combobox shows for
it."
  (let ((new-p (not (equal value (prop native :value)))))
    (cond ((member (native-kind native) +text-kinds+)
           (when new-p (take-value backend native :change (list value)))
           (when label
             (setf (view native :typed) label (view native :chosen) t)
             (changed backend native))
           (adopt backend native :user
                  (and label (or new-p (not (equal label (view native :seen)))) (list value)))
           (when new-p (tell backend native :change value)))
          (new-p (send backend native :change value)))))

(define-action (:drag) (backend native hit)
  ;; a drag has no effect before its drop
  nil)

(defun release (backend)
  "The pointer holds nothing any more: no press, no grab, no drag."
  (let ((stage (backend-stage backend)))
    (end-press backend)
    (setf (stage-pressed stage) nil
          (stage-clicking-p stage) nil
          (stage-grab stage) nil
          (stage-dragging stage) nil)))

(define-action (:release) (backend native hit)
  (release backend))

;;; ---- clicks ----

(defun form-values (form)
  "The fields under FORM as a plist: name and value, a check only when it is on."
  (let ((values '()))
    (walk (lambda (native)
            (let ((name (prop native :name)))
              (when (and name (native-parent native))
                (let ((key (intern (string-upcase name) :keyword)))
                  (case (native-kind native)
                    ((:checkbox :switch)
                     (when (eq (prop native :checked) t)
                       (push (list key (or (prop native :value) "on")) values)))
                    ((:submit-button :button))
                    (t (when (part-p (native-kind native) :label)
                         (push (list key (or (prop native :value) "")) values))))))))
          form)
    (reduce #'append (nreverse values))))

(defun submit-form (backend native)
  (let ((form (ancestor native '(:form))))
    (when form
      (send backend form :submit (form-values form)))))

(define-action (:click) (backend native hit)
  (when (eq (native-kind native) :menu-item)
    (close-menus backend))
  (send backend native :click)
  (when (eq (native-kind native) :submit-button)
    (submit-form backend native)))

(define-action (:submit) (backend native hit)
  (if (prop native :on-submit)
      (send backend native :submit (or (prop native :value) ""))
      (submit-form backend native)))

(define-action (:check) (backend native hit)
  (send backend native :change (not (eq (prop native :checked) t))))

(define-action (:toggle) (backend native hit)
  (send backend native :toggle (not (prop native :open))))

;;; ---- one of several ----

(defun next-index (index step count)
  "STEP on from INDEX, not beyond the ends; NIL starts before the first or at it."
  (clamp (if index (+ index step) 0) 0 (max 0 (1- count))))

(defun open-list-p (backend native)
  (eq native (stage-open-list (backend-stage backend))))

(defun choose-option (backend native index)
  (let ((option (and index (row-datum (native-kind native) (props-of backend native) index))))
    (when option
      (change backend native (option-key option)
              (when (eq (native-kind native) :combobox) (shown (option-label option)))))))

(defun show-option (backend native)
  "Scroll the open list of NATIVE so that the option the keys are on shows."
  (when (and (native-viewport native) (view native :option))
    (let* ((context (backend-context backend)) (props (props-of backend native))
           (look (part-look context (native-kind native) props '() :list))
           (step (nth-value 2 (option-viewport context look (native-list native) 0))))
      (destructuring-bind (x y width height) (native-viewport native)
        (declare (ignore height))
        (scroll-into-view backend native
                          (list x (- (+ y (* step (view native :option)))
                                     (second (offset native)))
                                width (metric context :control)))))))

(defun step-option (backend native step)
  "The arrows choose the next option; while a list is open they only move in it."
  (let* ((props (props-of backend native)) (count (all-rows (native-kind native) props)))
    (cond ((open-list-p backend native)
           (setf (view native :option) (next-index (view native :option) step count))
           (show-option backend native))
          (t (choose-option backend native (next-index (value-index props) step count))))))

(define-action (:option-next) (backend native hit) (step-option backend native 1))
(define-action (:option-previous) (backend native hit) (step-option backend native -1))

(define-action (:open-list) (backend native hit)
  (let ((stage (backend-stage backend)))
    (cond ((open-list-p backend native)
           (setf (stage-open-list stage) nil))
          (t (let ((props (props-of backend native)))
               (setf (stage-open-list stage) native
                     ;; the list of a secret does not tell which option is the value
                     (view native :option) (if (secret-p props) nil (or (value-index props) 0))))
             (arrange-window backend)
             (show-option backend native)))))

(define-action (:close-list) (backend native hit)
  (setf (stage-open-list (backend-stage backend)) nil))

(define-action (:choose-option) (backend native hit)
  (when (open-list-p backend native)
    (setf (stage-open-list (backend-stage backend)) nil))
  (choose-option backend native (if hit (hit-index hit) (view native :option))))

(defun select-tab (backend native index)
  (let* ((props (props-of backend native))
         (key (car (nth index (getf props :tabs)))))
    (when (and (getf props :tabs) (not (equal key (getf props :active))))
      (send backend native :select key))))

(defun step-tab (backend native step)
  (let ((props (props-of backend native)))
    (select-tab backend native
                (next-index (active-tab props)
                            step (length (getf props :tabs))))))

(define-action (:select-tab) (backend native hit)
  (select-tab backend native (hit-index hit)))
(define-action (:tab-next) (backend native hit) (step-tab backend native 1))
(define-action (:tab-previous) (backend native hit) (step-tab backend native -1))
(define-action (:tab-first) (backend native hit) (select-tab backend native 0))
(define-action (:tab-last) (backend native hit)
  (select-tab backend native (max 0 (1- (length (getf (props-of backend native) :tabs))))))

;;; ---- numbers ----

(defun as-given (number props)
  "NUMBER as the program writes numbers: a float when one of its own is."
  (if (loop for name in '(:value :min :max :step) thereis (floatp (getf props name)))
      (coerce number 'double-float)
      number))

(defun slider-value (props fraction)
  "The step of a slider nearest to FRACTION, 0 to 1, of its length."
  (let* ((low (rationalize (or (getf props :min) 0)))
         (high (rationalize (or (getf props :max) 100)))
         (step (rationalize (or (getf props :step) 1))))
    (as-given (clamp (+ low (* step (floor (+ (/ (* fraction (- high low)) step) 1/2))))
                     low high)
              props)))

(defun set-position (backend native percent)
  "Move the divider of a split, by whole percents. Each pane keeps one: a split has no
position without."
  (let ((percent (clamp percent 1 (1- 100))))
    (unless (eql percent (prop native :position))
      (send backend native :change percent))))

(defun step-value (backend native steps)
  "STEPS steps up or down from the value, held to :MIN and :MAX."
  (let* ((props (props-of backend native))
         (step (rationalize (or (getf props :step) 1))))
    (flet ((held (number)
             (clamp number
                    (and (realp (getf props :min)) (rationalize (getf props :min)))
                    (and (realp (getf props :max)) (rationalize (getf props :max))))))
      (ecase (native-kind native)
        (:slider
         (let ((value (rationalize (or (getf props :value) (getf props :min) 0))))
           (change backend native
                   (as-given (clamp (+ value (* steps step))
                                    (rationalize (or (getf props :min) 0))
                                    (rationalize (or (getf props :max) 100)))
                             props))))
        (:number-input
         (let* ((value (parse-decimal (shown (getf props :value))))
                (next (held (+ (or value 0) (* steps step)))))
           ;; at a bound it stays, however the program writes it
           (unless (eql next value)
             (change backend native (decimal-text next)))))
        (:date-input
         ;; ISO days stand in the order of their texts
         (let ((day (parse-day (shown (getf props :value)))))
           (when day
             (let ((text (day-text (+ day steps))))
               (unless (or (and (getf props :min) (string< text (getf props :min)))
                           (and (getf props :max) (string> text (getf props :max))))
                 (change backend native text))))))
        (:split
         (set-position backend native (+ (floor (split-position props)) steps)))))))

(define-action (:step-up) (backend native hit) (step-value backend native 1))
(define-action (:step-down) (backend native hit) (step-value backend native -1))
(define-action (:value-first) (backend native hit)
  (change backend native (slider-value (props-of backend native) 0)))
(define-action (:value-last) (backend native hit)
  (change backend native (or (prop native :max) 100)))
