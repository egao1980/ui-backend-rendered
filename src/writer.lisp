(in-package #:ui-backend-rendered)

;;; Who writes the text of a field. The text itself is a prop of the program's, or what was typed
;;; into a combobox or a file chooser; the caret, the selection and the history belong to one text,
;;; :SEEN in the view. An edit writes all of them together and then tells the program (ENTER-EDIT).
;;; A text that came another way is taken over at fixed points (ADOPT): when a commit is there,
;;; when an agent acted, when an arrow stepped.

(defvar *entering* nil
  "True while an event of the host is handled: the program can be told at once.")

(defun real-text (backend native)
  (field-value (native-kind native) (props-of backend native) (native-view native)))

(defun open-field-p (backend native)
  "True when NATIVE is a field that takes text where it stands now."
  (and native
       (member (native-kind native) +typed-kinds+)
       (mounted-p backend native)
       (native-enabled-p native)
       (loop for each = native then (native-parent each)
             while each always (native-visible-p each))
       (not (prop native :read-only))))

(defun takes-text-p (backend native)
  "True when text may be entered into NATIVE, by the rules as well."
  (and (open-field-p backend native)
       (null (ask (backend-stage backend) (list :refused :edit (native-handle native))))))

(defun history-of (native)
  "The history of NATIVE, or NIL for a field that has none."
  (cond ((not (member (native-kind native) +typed-kinds+)) nil)
        ((native-secrecy native) (setf (view native :history) nil))
        ((view native :history))
        (t (setf (view native :history) (make-history)))))

(defun end-run (native)
  "The next edit is one of its own."
  (when (view native :history)
    (setf (history-open (view native :history)) nil)))

;;; ---- the caret ----

(defun set-ends (backend native anchor caret lean)
  (setf (view native :anchor) anchor
        (view native :caret) caret
        (view native :lean) lean
        (view native :kept-x) nil
        (stage-caret-moved-p (backend-stage backend)) t))

(defun put-caret (backend native index lean &key extend anchor)
  "The caret goes to the gap before INDEX, leaning on the cluster :BEFORE or :AFTER it. The
selection begins at ANCHOR, stays where it began with EXTEND, and else is empty."
  (set-ends backend native
            (cond (anchor) (extend (values (text-ends backend native))) (t index))
            index lean)
  (end-run native))

;;; ---- telling the program ----

(defun given-props (stage native)
  "The :TEXT and :VALUE the program gave NATIVE, without what events it has not answered report."
  (destructuring-bind (&optional known heard-p given)
      (assoc native (stage-answering stage))
    (if (and known (not heard-p))
        given
        (list :text (prop native :text) :value (prop native :value)))))

(defun expect-answer (stage native &optional (given (given-props stage native)))
  "What the program sets in NATIVE from now on is its answer. GIVEN is what it had given before."
  (setf (stage-answering stage)
        (cons (list native nil given)
              (remove native (stage-answering stage) :key #'first))))

(defun taken-back-p (stage native prop)
  "True when a PROP of NIL that comes now is no word of the program about what was typed into the
combobox NATIVE: it gave none before either, and the run only takes back what the event reported."
  (destructuring-bind (&optional known heard-p given)
      (assoc native (stage-answering stage))
    (and known (not heard-p) (null (getf given prop))
         ;; the value of an option is the program's to take or to refuse
         (not (and (eq prop :value) (view native :chosen))))))

(defun deliver (backend native event value)
  "Tell the program. What it sets before the next input is its answer, also while it is told."
  (when (mounted-p backend native)
    (with-stage (backend (stage-of backend native))
      (let* ((stage (backend-stage backend)) (before (stage-answering stage)))
        (expect-answer stage native)
        ;; nobody took it: an answer to the event before it is still one
        (unless (send backend native event value)
          (setf (stage-answering stage) before))))))

(defun empty-outbox (backend)
  "Tell the program what could not be told when it happened, in whichever window that was."
  (let ((stage (backend-stage backend)))
    (loop while (stage-outbox stage)
          do (apply #'deliver backend (pop (stage-outbox stage))))))

(defun tell (backend native event value)
  "Tell the program at once, or in a turn of its own when a commit, an agent's action or a timer
is the cause: a commit is not to be changed while it is made, and what a person typed is not an
agent's."
  (if *entering*
      (deliver backend native event value)
      (let ((shared (stage-shared (backend-stage backend))))
        (setf (shared-outbox shared)
              (append (shared-outbox shared) (list (list native event value))))
        (ui:ui-run-enqueue-call (backend-run backend)
                                (lambda ()
                                  (when (eq shared (stage-shared (backend-stage backend)))
                                    (empty-outbox backend)))))))

;;; ---- writing ----

(defun set-text (backend native text)
  (case (native-kind native)
    (:combobox (setf (view native :typed) text (view native :chosen) nil)
               (changed backend native))
    (:file-chooser (setf (view native :path) text (view native :chosen) nil)
                   (changed backend native))
    (t (set-prop native :value text)
       (mark-stale backend native)))
  (setf (view native :seen) text))

(defun show-given (backend native event given)
  "What a combobox shows after EVENT gave it GIVEN: a text for :SEARCH, a value for :CHANGE. True
when that is the key of an option, which is chosen then."
  (when (eq (native-kind native) :combobox)
    (let* ((props (props-of backend native)) (change-p (eq event :change))
           (option-p (and change-p
                          (or (not (prop native :free))
                              (member given (getf props :options)
                                      :key #'option-key :test #'equal))
                          t)))
      (setf (view native :typed) (if change-p (chosen-label props) (shown given))
            (view native :chosen) option-p)
      (changed backend native)
      option-p)))

(defun write-text (backend native text anchor caret &key choice chosen-p)
  "TEXT with its selection is in NATIVE now, and the program hears of it. With CHOICE, (KEY), it is
the label of a chosen option, whose value is KEY and not the label. CHOSEN-P: it is chosen again
just now, else it is a text to search for as well."
  (set-text backend native text)
  (set-ends backend native anchor caret :before)
  (case (native-kind native)
    ;; the path is the chooser's own until it is chosen
    (:file-chooser nil)
    (:combobox
     (setf (view native :chosen) (and choice t))
     (cond ((and choice chosen-p) (tell backend native :change (first choice)))
           ;; without :FREE the program's value stays the chosen one, whatever is typed over it, and
           ;; so it does when the choice is undone
           (t (tell backend native :search text)
              (when (prop native :free)
                (tell backend native :change (if choice (first choice) text))))))
    (t (tell backend native :change text))))

(defun enter-edit (backend native what &key (inserted "") (kind what))
  "Take out what the edit WHAT does and put INSERTED there: one event and one record of KIND, none
when the text stays the same."
  (let ((text (real-text backend native)) (secret (native-secrecy native)))
    (multiple-value-bind (anchor caret) (text-ends backend native)
      (multiple-value-bind (start end) (edit-range text anchor caret what secret)
        (unless (and (= start end) (string= inserted ""))
          (let* ((new (with-range text start end inserted))
                 (after (held-gap new (+ start (length inserted)) secret))
                 (history (history-of native)))
            (cond ((string= new text) (put-caret backend native after :before))
                  (t (when history
                       (add-edit history
                                 (make-edit :kind kind :position start
                                            :removed (subseq text start end) :inserted inserted
                                            :anchor-before anchor :caret-before caret
                                            :anchor-after after :caret-after after)))
                     (write-text backend native new after after)))))))))

(defun enter-text (backend native text kind)
  "Enter TEXT, typed, pasted or committed, in place of the selection."
  (let ((text (entered-text text (eq (native-kind native) :textarea))))
    (unless (string= text "")
      (enter-edit backend native :insert :inserted text :kind kind))))

;;; ---- a text that came another way ----

(defun start-anew (native)
  "The text NATIVE gets now is of another matter than the one before: undo does not go behind it."
  (setf (view native :anew) t))

(defun adopt (backend native author &optional choice)
  "Take over the text NATIVE has now: the caret follows it, and it is a record of its own, but
for the answer of the :PROGRAM to an edit, which is a part of that. After START-ANEW there is none
at all. AUTHOR is :PROGRAM, :AGENT or :USER. CHOICE is (KEY) when an option was chosen: a record
also when its label was there before."
  (let* ((text (real-text backend native)) (seen (view native :seen))
         (stage (backend-stage backend)) (history (history-of native)))
    (setf (view native :seen) text)
    (when (and seen (or choice (string/= text seen)))
      (multiple-value-bind (anchor caret) (ends-in native (length seen))
        (let* ((secret (native-secrecy native))
               (answer-p (and (eq author :program)
                              (assoc native (stage-answering stage))))
               (new-anchor (follow-index seen text anchor secret))
               (new-caret (follow-index seen text caret secret)))
          (setf (view native :anchor) new-anchor
                (view native :caret) new-caret
                (view native :kept-x) nil)
          (when (or answer-p (not (eq author :program)))
            (setf (stage-caret-moved-p stage) t))
          (cond ((null history))
                (answer-p (amend-history history seen text new-anchor new-caret))
                (t (add-edit history (edit-between (if choice :choose :set) seen text anchor caret
                                                   new-anchor new-caret choice)))))))
    (when (view native :anew)
      (setf (view native :anew) nil
            (view native :history) nil))))

(defun adopt-commit (backend)
  "Take over what the program set in the commit that is there now. An answer it has given by now
is the whole of it when the next input comes."
  (let ((stage (backend-stage backend)))
    (dolist (each (all-stages stage))
      (loop for answering in (stage-answering each)
            do (setf (second answering) t)))
    (loop while (stage-touched stage)
          for native = (pop (stage-touched stage))
          when (mounted-p backend native)
            do (with-stage (backend (stage-of backend native))
                 (adopt backend native :program)))))

(defun end-answer (backend)
  "A new input: what the program sets from now on is no answer to the last one, if it had its say."
  (let ((stage (backend-stage backend)))
    (setf (stage-answering stage) (remove-if #'second (stage-answering stage)))))

;;; ---- for a view that takes this one's place ----

(defun field-state (backend native)
  "What the restoration record says of a field: its caret, selection and scroll in one entry, as an
entry is replaced whole; nothing of a secret."
  (unless (native-secrecy native)
    (multiple-value-bind (anchor caret) (text-ends backend native)
      (append (list :caret caret)
              (when (/= anchor caret) (list :selection (list anchor caret)))
              (unless (equal (offset native) '(0 0)) (list :scroll (offset native)))))))

(defun report-field (backend native)
  (let ((run (backend-run backend)))
    (ui:ui-report-restoration run :display
                              (list (cons (key-path run native) (field-state backend native))))))

(defun hold-ends (backend native anchor caret)
  "The caret and the other end of the selection go to the gaps of the text next to these."
  (let ((text (real-text backend native)))
    (setf (view native :anchor) (held-gap text anchor nil)
          (view native :caret) (held-gap text caret nil))))

(defun restore-field (backend native state)
  "Put NATIVE's caret and selection where STATE has them, held to the text."
  (let ((caret (getf state :caret)))
    (when (and caret (not (native-secrecy native)))
      (destructuring-bind (&optional (from caret) (to caret)) (getf state :selection)
        (hold-ends backend native from to)))))

(defun leave-field (backend native)
  "NATIVE loses the focus: its run of typing ends, and where its caret was is noted."
  (end-run native)
  (when (mounted-p backend native)
    (report-field backend native)))

(defun forget-field (backend native)
  "The mark of NATIVE came or went: nothing it kept from before outlasts that. That is its records,
what was typed and the program does not have, and where its caret was, which tells a length. What
is composed in it goes in NOTE-SECRECY."
  ;; one that is new has nothing to forget
  (when (view native :seen)
    (setf (view native :history) nil
          (view native :typed) nil (view native :path) nil (view native :chosen) nil
          (view native :anchor) 0 (view native :caret) 0 (view native :lean) nil
          (view native :kept-x) nil (view native :scroll) nil
          ;; a text that comes in the same commit is no edit of the one before
          (view native :seen) (real-text backend native)
          (stage-texts-gone-p (backend-stage backend)) t)
    (report-field backend native)))

;;; ---- in view ----

(defun line-field-p (native)
  "True for a field of one line, whose text scrolls sideways."
  (and (member (native-kind native) +text-kinds+)
       (not (eq (native-kind native) :textarea))))

(defun show-line-caret (backend native)
  "Scroll the line of NATIVE by the least that shows its caret."
  (multiple-value-bind (places room) (places-of backend native)
    (let* ((states (text-states backend native)) (width (third room))
           (limit (shift-limit places width))
           (shift (clamp (first (offset native)) 0 limit)))
      (multiple-value-bind (caret lean) (state-caret states places)
        (let ((distance (start-distance places 0 caret lean)))
          (setf (view native :scroll)
                (list (max (min shift (max 0 distance)) (text-shift places distance width))
                      (second (offset native)))))))))

(defun show-caret (backend)
  "Bring the caret of the focused field into view after an edit or a move. A line has no wheel, so
its caret is always in view."
  (let* ((stage (backend-stage backend)) (native (stage-focus stage)))
    (when (and native (native-rectangle native) (member (native-kind native) +text-kinds+))
      (cond ((line-field-p native) (show-line-caret backend native))
            ((and (stage-caret-moved-p stage) (native-viewport native))
             (scroll-into-view backend native (focus-caret backend)))))
    (setf (stage-caret-moved-p stage) nil)))

;;; ---- places ----

(defun places-of (backend native)
  "The PLACES of what NATIVE shows and the room of its text, two values. One that is not laid out
has no room and is not wrapped."
  (let* ((kind (native-kind native)) (props (props-of backend native))
         (context (backend-context backend))
         (states (append (composition-states backend native) (native-view native)))
         (room (when (native-rectangle native)
                 (text-room kind props (native-given native) (control-of backend native)
                            context))))
    (values (field-places kind props states room context) room)))

(defun forget-texts (backend)
  "Keep of what was laid out only the texts of the fields there are: when one of them went, and
otherwise now and then."
  (let* ((stage (backend-stage backend)) (context (backend-context backend))
         (composition (stage-composition stage)))
    (when (or (stage-texts-gone-p stage) (> (measures-laid-out (context-measures context)) +kept-data+))
      (setf (stage-texts-gone-p stage) nil)
      (let ((texts '()))
        (walk-stage (lambda (native)
                      (when (and (member (native-kind native) +text-kinds+)
                                 (null (native-secrecy native)))
                        (push (real-text backend native) texts)
                        (when (and composition (eq native (composition-native composition)))
                          (push (getf (composition-states backend native) :composed) texts))))
                    stage)
        (keep-texts context texts)))))
