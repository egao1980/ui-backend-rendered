(in-package #:ui-backend-rendered)

;;; What an assistive client asks a run to do. Its hand is the person's: a click is a gesture the
;;; rules judge, and what no gesture stands for asks the rules whether it is refused.

;;; ---- what a request is ----

(deftype request ()
  "A plist of :ACTION, :TARGET and, for some actions, :DATA."
  '(satisfies request-form-p))

(defun request-form-p (form)
  ;; three keys at most: a longer list, or one without an end, is none
  (loop repeat 4
        when (null form) return t
        unless (and (consp form) (consp (rest form))
                    (member (first form) '(:action :target :data)))
          return nil
        do (setf form (cddr form))))

(defun check-request (request)
  "Signal a TYPE-ERROR unless REQUEST is one, before anything is changed."
  (unless (typep request 'request) (refuse-value request 'request))
  (destructuring-bind (&key action target data) request
    (let ((row (assoc action +accessible-actions+)))
      (unless row
        (refuse-value action `(member ,@(mapcar #'first +accessible-actions+))))
      (unless (typep target '(integer 1)) (refuse-value target '(integer 1)))
      (when (and (rest row) (not (typep data (second row))))
        (refuse-value data (second row))))))

;;; ---- refusals ----

(defun find-voice (backend id)
  "The voice of the node ID in the tree as it is now, or NIL."
  (find id (window-voices backend) :key #'voice-id))

(defun data-held-p (data)
  "True when a double holds each number in the DATA of a request: a client can send no other."
  (loop for each in (if (listp data) data (list data))
        never (and (realp each) (not (double-p each)))))

(defun runs-there-p (voice selection)
  "True when both ends of SELECTION name a run of the text of VOICE."
  (loop for (id) in selection
        always (find-if (lambda (inside) (and (run-voice-p inside) (eql (voice-id inside) id)))
                        (voice-inside voice))))

(defun refusal (voice action data)
  "Why ACTION on VOICE is refused before the rules are asked, one of +ACCESSIBLE-REFUSALS+, or NIL."
  (if (null voice)
      :gone
      (let ((properties (third (voice-node voice))) (native (voice-native voice)))
        (cond ((member action (getf properties :actions))
               (case action
                 ((:set-value :set-scroll-offset) (unless (data-held-p data) :unsupported))
                 (:set-text-selection (unless (runs-there-p voice data) :gone))))
              ((getf properties :disabled) :disabled)
              ((and (prop native :read-only) (member action +changing-actions+)
                    (member action (taken-actions native (voice-part voice))))
               :read-only)
              (t :unsupported)))))

(defun allowed-p (backend native action)
  "True when the rules let ACTION, one that no gesture stands for, be done to NATIVE now."
  (let ((stage (backend-stage backend)) (handle (native-handle native)))
    (and (ask stage (list :live handle))
         (null (ask stage (list :refused action handle))))))

;;; ---- what each does ----

(defgeneric answer-request (action backend voice data)
  (:documentation "Do ACTION, which VOICE lists, with DATA. False when the rules refuse it."))

(defmacro define-request (actions (backend voice data) &body body)
  "What the requests ACTIONS do. NATIVE and PART are those of VOICE; ACTION is the one asked."
  `(progn
     ,@(loop for action in actions
             collect `(defmethod answer-request ((action (eql ,action)) ,backend ,voice ,data)
                        (declare (ignorable ,data))
                        (let ((native (voice-native ,voice)) (part (voice-part ,voice)))
                          (declare (ignorable native part))
                          ,@body)))))

(defparameter +click-places+
  '((:details :click :summary) (:select-input :click :control) (:combobox :click :arrow)
    (:menu :press :self))
  "(KIND GESTURE PART): where a pointer clicks a widget that is not clicked anywhere. The titles of
menus answer the press.")

(defun gesture-on (backend voice name &optional (part (voice-part voice)))
  "Make the gesture NAME on PART of the native of VOICE -> true when the rules had an answer."
  (gesture backend name (make-hit (voice-native voice) part (voice-index voice) 0 0)))

(define-request (:click) (backend voice data)
  (destructuring-bind (&optional (name :click) (place part))
      (and (eq part :self) (rest (assoc (native-kind native) +click-places+)))
    (gesture-on backend voice name place)))

(define-request (:expand :collapse) (backend voice data)
  (cond ((eq (native-kind native) :tree) (gesture-on backend voice :click :toggle))
        ;; a menu in a menu does not close by its line
        ((and (eq action :collapse) (eq (native-kind native) :menu))
         (set-open-menu backend (ancestor native '(:menu)))
         t)
        (t (answer-request :click backend voice data))))

(define-request (:focus) (backend voice data)
  (set-focus backend native t)
  t)

(define-request (:increment :decrement) (backend voice data)
  (when (allowed-p backend native (if (eq action :increment) :step-up :step-down))
    (step-value backend native (if (eq action :increment) 1 -1))
    t))

(define-request (:show-context-menu) (backend voice data)
  (gesture-on backend voice :context))

;;; ---- values and text ----

(defun slide (backend native number)
  "Bring the slider NATIVE to the step nearest to NUMBER."
  (let* ((props (props-of backend native))
         (low (rationalize (or (getf props :min) 0))) (high (rationalize (or (getf props :max) 100))))
    (when (< low high)
      (change backend native
              (slider-value props (clamp (/ (- number low) (- high low)) 0 1))))))

(defun put-text (backend native text)
  "Put TEXT in place of the selection, as a paste of one record; an empty one deletes it."
  (enter-edit backend native :insert :kind :paste
              :inserted (entered-text text (eq (native-kind native) :textarea))))

(define-request (:set-value) (backend voice data)
  (let ((kind (native-kind native)))
    (if (member kind '(:slider :split))
        (let ((number (if (stringp data) (parse-decimal data) (rationalize data))))
          (when (and number (allowed-p backend native :grab))
            (if (eq kind :slider)
                (slide backend native number)
                (set-position backend native (floor (+ number 1/2))))
            t))
        (when (and (allowed-p backend native :edit) (takes-text-p backend native))
          (put-caret backend native (length (real-text backend native)) :before :anchor 0)
          (put-text backend native (if (stringp data) data (decimal-text (rationalize data))))
          t))))

(define-request (:replace-selected-text) (backend voice data)
  (when (and (allowed-p backend native :edit) (takes-text-p backend native))
    (put-text backend native data)
    t))

(define-request (:set-text-selection) (backend voice data)
  (when (allowed-p backend native :caret)
    (flet ((place (place) (place-index native (car place) (cdr place)))
           (held (index) (held-gap (real-text backend native) index nil)))
      (multiple-value-bind (caret lean) (place (second data))
        (put-caret backend native (held caret) lean :anchor (held (place (first data))))))
    t))

;;; ---- scrolling ----

(defun reachable-p (backend native)
  (ask (backend-stage backend) (list :reachable (native-handle native))))

(define-request (:scroll-up :scroll-down :scroll-left :scroll-right) (backend voice data)
  (when (reachable-p backend native)
    (let* ((across (member action '(:scroll-left :scroll-right)))
           (step (cond ((eq data :item) (scroll-line backend))
                       (across (scroll-page-across backend native))
                       (t (scroll-page backend native))))
           (step (if (member action '(:scroll-up :scroll-left)) (- step) step)))
      (scroll-by backend native (if across step 0) (if across 0 step))
      t)))

(define-request (:set-scroll-offset) (backend voice data)
  (when (reachable-p backend native)
    (destructuring-bind (x y) data
      (let ((scale (rendered-backend-scale backend)))
        (set-offset backend native (/ (rationalize x) scale) (/ (rationalize y) scale))))
    t))

(defun standing-of (backend voice)
  "Where the node of VOICE stands in the window, in its units. A run out of view tells no place."
  (if (run-voice-p voice)
      (let ((frame (frame-of backend (voice-native voice))))
        (line-rectangle frame (run-row (voice-native voice) voice)))
      (loop for number in (getf (third (voice-node voice)) :bounds)
            collect (/ number (rendered-backend-scale backend)))))

(defun scrollers-of (voice)
  "The natives that scroll the node of VOICE, the innermost first. An open list is over the window:
what is behind it does not move it."
  (let* ((native (voice-native voice)) (part (voice-part voice)))
    (flet ((list-over-p (native) (eq (native-kind native) :menu)))
      (cond ((and (eq part :option) (not (eq (native-kind native) :radio-group))) (list native))
            ((and (eq part :list) (not (eq (native-kind native) :menu))) '())
            (t (append
                (when (or (member part '(:row :cell :line))
                          (and (eq part :run) (not (line-field-p native))))
                  (list native))
                (loop for inner = native then outer
                      for outer = (and (not (float-p inner)) (native-parent inner))
                      while outer
                      when (or (list-over-p outer) (scrolled-by-p inner outer))
                        collect outer
                      until (list-over-p outer))))))))

(define-request (:scroll-into-view) (backend voice data)
  (let ((rectangle (standing-of backend voice)))
    (dolist (scroller (remove-if-not #'scrolls-p (scrollers-of voice)))
      (destructuring-bind (from-x from-y) (offset scroller)
        (scroll-into-view backend scroller rectangle)
        (destructuring-bind (x y) (offset scroller)
          (setf rectangle (list* (- (first rectangle) (- x from-x))
                                 (- (second rectangle) (- y from-y)) (cddr rectangle)))))
      (arrange-window backend)))
  t)

;;; ---- the entrance ----

(defparameter +scroll-requests+
  '(:scroll-up :scroll-down :scroll-left :scroll-right :set-scroll-offset :scroll-into-view))

(defun ends-composition-p (backend voice action)
  "True when what is being composed is entered before ACTION is done to VOICE, as a press of the
pointer enters it. Only scrolling the field itself leaves it: a client follows the caret with that."
  (let ((composition (stage-composition (backend-stage backend))))
    (and composition
         (not (and (eq (voice-native voice) (composition-native composition))
                   (member action +scroll-requests+))))))

(defun do-request (backend action target data)
  "Do what is asked -> NIL, or why it is refused."
  (let ((voice nil))
    (flet ((look ()
             (setf voice (find-voice backend target))
             (refusal voice action data)))
      (cond ((look))
            ((and (ends-composition-p backend voice action)
                  (progn (end-composition backend)
                    (arrange-window backend)
                    (look))))
            ((not (answer-request action backend voice data)) :not-now)))))

(defun rendered-accessibility-act (run request)
  "Do what an assistive client asks, by the rules a person's input goes by. REQUEST is a plist of
:ACTION, :TARGET, the id of a node, and :DATA -> (:DONE EVENT...) with the events the run took, as
RENDERED-INPUT has them, or (:REFUSED REASON)."
  (ui:check-ui-thread run 'rendered-accessibility-act)
  (check-request request)
  (destructuring-bind (&key action target data) request
    (let ((backend (run-backend run)))
      (if (and (eq run (backend-run backend)) (stage-reader (backend-stage backend)))
          (multiple-value-bind (reason events)
              (take-input backend :request (lambda () (do-request backend action target data)))
            (if reason (list :refused reason) (cons :done events)))
          ;; nobody asked for a tree, or the run is over
          (list :refused :gone)))))
