(in-package #:ui-backend-rendered)

;;; The text runs of a field and the places of its caret among them. A field of many lines makes
;;; only the runs that are new or stand elsewhere: it keeps the others with their paragraphs.

(defstruct (run-voice (:include voice) (:copier nil))
  "The voice of a run: the PIECE of a paragraph, the BREAK that ends the line, and what it is linked
to. The runs on one line are linked and the ids last, so that only BOUNDS may change."
  id piece break before after (bounds nil))

(defstruct (text-line (:copier nil))
  "A paragraph as a field has it at one place, with the line BREAK behind it or none."
  paragraph break runs)

(defmethod print-object ((line text-line) stream)
  (print-unreadable-object (line stream :type t :identity t)))

;;; ---- making a run ----

(defun run-places (places paragraph run bounds)
  "The :BOUNDS, positions and widths of RUN in pixels, in a line whose text has the rectangle BOUNDS.
The positions are from the edge the run begins at."
  (destructuring-bind (left top width height) bounds
    (let* ((piece (run-voice-piece run)) (scale (draw-context-scale (places-context places)))
           (extents (piece-extents places piece paragraph))
           (rtl (eq (piece-direction piece) :rtl))
           ;; a run of nothing but a break stands behind the text of its line
           (behind (if (or rtl (zerop (piece-start piece))) 0 width))
           (low (reduce #'min extents :key #'first :initial-value (if extents width behind)))
           (high (reduce #'max extents :key (lambda (extent) (reduce #'+ extent)) :initial-value low)))
      (flet ((pixels (number) (* number scale)))
        (list :bounds (mapcar #'pixels (list (+ left low) top (- high low) height))
              :positions (append (loop for (x wide) in extents
                                       collect (pixels (if rtl (- high x wide) (- x low))))
                                 (when (run-voice-break run) (list (pixels (- high low)))))
              :widths (append (loop for (nil wide) in extents collect (pixels wide))
                              (when (run-voice-break run) (list 0))))))))

(defun run-properties (run places)
  "The properties of RUN in the order of the table; an empty text is told too. PLACES as RUN-PLACES
gives them, or NIL when it is out of view."
  (let ((piece (run-voice-piece run)) (break (run-voice-break run)))
    (append (list :value (concatenate 'string (piece-value piece) break))
            (when places (list :bounds (getf places :bounds)))
            (list :actions (list :scroll-into-view)
                  :character-lengths (append (piece-lengths piece)
                                             (when break (list (length break))))
                  :word-starts (piece-words piece)
                  :text-direction (access-direction (piece-direction piece)))
            (when places
              (list :character-positions (getf places :positions)
                    :character-widths (getf places :widths)))
            (when (run-voice-before run) (list :previous-on-line (run-voice-before run)))
            (when (run-voice-after run) (list :next-on-line (run-voice-after run))))))

(defun place-run (backend native run places paragraph bounds)
  "Make the node of RUN unless it has one for BOUNDS, the rectangle of the text of its line, or NIL
out of view."
  (unless (and (voice-node run) (equal bounds (run-voice-bounds run)))
    (setf (run-voice-bounds run) bounds
          (voice-node run)
          (new-node backend (run-voice-id run) (part-role (native-kind native) :run)
                    (run-properties run (and bounds (run-places places paragraph run bounds)))))))

;;; ---- the lines of a field ----

(defun line-pieces (places paragraph break)
  "The pieces of PARAGRAPH, and an empty one for BREAK when the last has no room for it."
  (let* ((pieces (pieces-of places paragraph)) (last (first (last pieces))))
    (if (and break (= (piece-count last) +most-characters+))
        (append pieces (list (make-piece :row (piece-row last) :start (piece-end last)
                                         :direction (piece-direction last))))
        pieces)))

(defun make-line (backend native places paragraph break ids)
  "The TEXT-LINE of PARAGRAPH. Its runs take IDS, those of the line that was there, as far as they
go."
  (let ((runs (loop for (piece . more) on (line-pieces places paragraph break)
                    collect (make-run-voice :native native :part :run :piece piece
                                            :break (unless more break)
                                            :id (or (pop ids) (new-id backend))))))
    (loop for (run next) on runs
          when (and next (= (piece-row (run-voice-piece run)) (piece-row (run-voice-piece next))))
            do (setf (run-voice-after run) (run-voice-id next)
                     (run-voice-before next) (run-voice-id run)))
    (make-text-line :paragraph paragraph :break break :runs runs)))

(defun line-breaks (backend native places)
  "The line break behind each paragraph of PLACES, what NATIVE shows; NIL behind the last."
  (loop with text = (field-text (native-kind native) (props-of backend native)
                                (append (composition-states backend native) (native-view native)))
        with starts = (places-starts places)
        for paragraph across (places-paragraphs places)
        for number from 1
        for end = (+ (aref starts (1- number)) (length (paragraph-source paragraph)))
        collect (when (< number (length starts)) (subseq text end (aref starts number)))))

(defun same-ends (old paragraphs breaks)
  "How many of the TEXT-LINEs OLD are also the first of the text, and how many of the others the
last, two values."
  (let* ((count (length paragraphs)) (common (min (length old) count)))
    (flet ((same-p (line number)
             (and (eq (text-line-paragraph line) (aref paragraphs number))
                  (equal (text-line-break line) (aref breaks number)))))
      (let ((above (loop for number below common
                         while (same-p (aref old number) number) count t)))
        (values above
                (loop for number from 1 to (- common above)
                      while (same-p (aref old (- (length old) number)) (- count number))
                      count t))))))

(defun renewed-lines (backend native places old)
  "The TEXT-LINEs for PLACES. Those above and below what changed are the objects in OLD; what is
between takes the ids of what was there, line for line."
  (let* ((paragraphs (places-paragraphs places)) (count (length paragraphs))
         (breaks (coerce (line-breaks backend native places) 'vector))
         (lines (make-array count)))
    (multiple-value-bind (above below) (same-ends old paragraphs breaks)
      (replace lines old :end1 above)
      (replace lines old :start1 (- count below) :start2 (- (length old) below))
      (loop for number from above below (- count below)
            for before = (when (< number (- (length old) below)) (aref old number))
            do (setf (aref lines number)
                     (make-line backend native places (aref paragraphs number) (aref breaks number)
                                (when before
                                  (mapcar #'run-voice-id (text-line-runs before)))))))
    lines))

(defun lines-of (backend native places)
  "The TEXT-LINEs of NATIVE, a field that shows PLACES."
  (let ((account (account-of native)))
    (unless (eq places (account-places account))
      (setf (account-lines account)
            (renewed-lines backend native places (account-lines account))
            (account-places account) places))
    (account-lines account)))

(defun run-voices (backend native)
  "The voices of the text of NATIVE, a field, in the order of the text. All have their text; those in
view have their places."
  (let* ((frame (frame-of backend native)) (places (text-frame-places frame)) (runs '()))
    (multiple-value-bind (first end) (lines-in-view frame)
      (loop for line across (lines-of backend native places)
            for start across (places-first-rows places)
            do (dolist (run (text-line-runs line))
                 (let ((number (+ start (piece-row (run-voice-piece run)))))
                   (place-run backend native run places (text-line-paragraph line)
                              (when (and (<= first number) (< number end))
                                (line-rectangle frame number))))
                 (push run runs))))
    (nreverse runs)))

;;; ---- places in the text ----

(defun run-place (native places index lean)
  "The caret of PLACES at INDEX as a client has it: (RUN . CHARACTERS), the characters of the run
before it."
  (let* ((which (last-at-most (places-starts places) index))
         (at (- index (aref (places-starts places) which)))
         (row (- (row-at places index lean) (aref (places-first-rows places) which)))
         (runs (remove row (text-line-runs (aref (account-lines (account-of native)) which))
                       :key (lambda (run) (piece-row (run-voice-piece run))) :test-not #'=))
         ;; between two runs of a line it is in the one it leans on
         (run (or (find-if (lambda (run)
                             (let ((start (piece-start (run-voice-piece run))))
                               (if (eq lean :before) (< start at) (<= start at))))
                           runs :from-end t)
                  (first runs))))
    (cons (run-voice-id run)
          (count-if (lambda (end) (<= end at)) (piece-ends (run-voice-piece run))))))

(defun text-selection (backend native)
  "The anchor and the caret of NATIVE, a field, for a client."
  (let ((places (places-of backend native)))
    (multiple-value-bind (anchor caret) (text-ends backend native)
      ;; what is composed shows with a caret of its own and no selection
      (let* ((composed (composition-states backend native))
             (index (if composed (state-caret composed places) caret))
             (lean (if composed :before (or (view native :lean) :after)))
             (place (run-place native places index lean)))
        (list (if (or composed (= anchor caret)) place (run-place native places anchor :after))
              place)))))

(defun place-index (native id characters)
  "The index in the text of NATIVE behind so many CHARACTERS of the run ID, and the side a caret
leans to there, two values; NIL when it has no such run. A run has no more characters than it has."
  (loop with account = (account-of native)
        for line across (account-lines account)
        for start across (places-starts (account-places account))
        for run = (find id (text-line-runs line) :key #'run-voice-id)
        when run
          return (let* ((piece (run-voice-piece run)) (ends (piece-ends piece))
                        (break (run-voice-break run)))
                   (cond ((and break (> characters (length ends)))
                          (values (+ start (piece-end piece) (length break)) :after))
                         ((or (zerop characters) (null ends))
                          (values (+ start (piece-start piece)) :after))
                         (t (values (+ start (elt ends (1- (min characters (length ends)))))
                                    :before))))))

(defun run-row (native run)
  "The number of the line of NATIVE that RUN is on."
  (loop with account = (account-of native)
        for line across (account-lines account)
        for start across (places-first-rows (account-places account))
        when (member run (text-line-runs line))
          return (+ start (piece-row (run-voice-piece run)))))
