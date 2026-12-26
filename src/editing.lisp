(in-package #:ui-backend-rendered)

;;; The editing model: a text, the two ends of its selection, and what an edit makes of them. It
;;; knows no node, no run and no drawing. An index is a gap between clusters. All segmenting goes
;;; by paragraph, so that a letter in a long text costs what its paragraph does. In a SECRET each
;;; character is a cluster and all of it is one word: no movement tells what it holds.

;;; ---- what may go in ----

(defun drawn-text (text lines-p)
  "TEXT as it is drawn, character for character: half of a surrogate pair as U+FFFD, and with no
LINES-P a line break as a space. The same object when it has none."
  (flet ((drawn (character)
           (if (and (not lines-p) (member character '(#\Newline #\Return)))
               #\Space
               (readable character))))
    (if (loop for character across text always (eql character (drawn character)))
        text
        (map 'string #'drawn text))))

(defun entered-text (text lines-p)
  "TEXT as it goes into a field, typed, pasted or committed: line ends are newlines, or with no
LINES-P one space for each run of them. Other control characters but Tab are left out, and so is
half of a surrogate pair."
  (let ((last nil))
    (with-output-to-string (out)
      (loop for character across (remove-if #'surrogate-p text)
            do (cond ((member character '(#\Newline #\Return))
                      (cond ((not lines-p)
                             (unless (member last '(#\Newline #\Return)) (write-char #\Space out)))
                            ((not (and (eql character #\Newline) (eql last #\Return)))
                             (write-char #\Newline out)))
                      (setf last character))
                     ((or (char= character #\Tab)
                          (not (eq (unicode:general-category character) :cc)))
                      (write-char character out)
                      (setf last character)))))))

;;; ---- paragraphs ----

(defun break-length (text index)
  "How many characters the line break at INDEX has; 0 when there is none."
  (flet ((at (index character)
           (and (< index (length text)) (char= (char text index) character))))
    (cond ((at index #\Newline) 1)
          ((and (at index #\Return) (at (1+ index) #\Newline)) 2)
          (t 0))))

(defun paragraph-bounds (text index)
  "The start and the end, before its line break, of the paragraph INDEX is in, two values."
  (let* ((before (position #\Newline text :end index :from-end t))
         (start (if before (1+ before) 0))
         (end (or (position #\Newline text :start index) (length text))))
    (values start (if (and (< start end) (< end (length text)) (char= (char text (1- end)) #\Return))
                      (1- end)
                      end))))

(defun paragraph-before (text start)
  "The end of the paragraph before the one that begins at START, or NIL."
  (when (plusp start)
    (nth-value 1 (paragraph-bounds text (1- start)))))

(defun segments (kind text start end)
  "The segments of KIND, :GRAPHEME or :WORD, of TEXT from START to END: (START . END) each."
  (let ((found '()))
    (unicode:map-breaks (lambda (from to) (push (cons (+ start from) (+ start to)) found))
                        (drawn-text (subseq text start end) t) :kind kind)
    (nreverse found)))

;;; ---- clusters ----

(defun cluster-around (text index)
  "The cluster (START . END) INDEX is in or before, or NIL at the end of a paragraph."
  (multiple-value-bind (start end) (paragraph-bounds text index)
    (when (< index end)
      (find-if (lambda (cluster) (< index (cdr cluster))) (segments :grapheme text start end)))))

(defun next-cluster (text index secret)
  "The gap behind the cluster or the line break after INDEX."
  (cond ((>= index (length text)) (length text))
        (secret (1+ index))
        ((plusp (break-length text index)) (+ index (break-length text index)))
        (t (cdr (cluster-around text index)))))

(defun previous-cluster (text index secret)
  "The gap before the cluster or the line break before INDEX."
  (multiple-value-bind (start end) (paragraph-bounds text index)
    (cond ((zerop index) 0)
          (secret (1- index))
          ((= index start) (paragraph-before text start))
          ((> index end) end)
          (t (car (cluster-around text (1- index)))))))

(defun held-gap (text index secret)
  "INDEX held to TEXT, or the end of the cluster it falls into."
  (let ((index (max 0 (min index (length text)))))
    (if (or secret (zerop index) (= index (length text)))
        index
        ;; inside a CR LF as well
        (let ((cluster (and (zerop (break-length text (1- index))) (cluster-around text (1- index)))))
          (cond (cluster (cdr cluster))
                ((= (break-length text (1- index)) 2) (1+ index))
                (t index))))))

(defun gap-before-mark (text index secret)
  "Where Backspace at INDEX deletes from: the last mark of a cluster goes alone, an emoji whole."
  (let ((start (previous-cluster text index secret)))
    (if (and (not secret) (< start (1- index))
             (member (unicode:general-category (readable (char text (1- index)))) '(:mn :mc :me))
             (loop for at from start below index
                   never (or (char= (char text at) +emoji-style+)
                             (unicode:extended-pictographic-p (readable (char text at))))))
        (1- index)
        start)))

;;; ---- words ----

(defun white-p (character)
  (unicode:whitespace-p (readable character)))

(defun words (text start end)
  "The words of a paragraph: its segments that are not white space."
  (remove-if (lambda (word) (loop for at from (car word) below (cdr word)
                                  always (white-p (char text at))))
             (segments :word text start end)))

(defun next-word (text index secret)
  "The start of the word after INDEX, or the end of TEXT."
  (if secret
      (length text)
      (loop with least = (1+ index)
            do (multiple-value-bind (start end) (paragraph-bounds text index)
                 (let ((word (find-if (lambda (word) (>= (car word) least)) (words text start end))))
                   (cond (word (return (car word)))
                         ((= end (length text)) (return end))))
                 (setf index (+ end (break-length text end)) least index)))))

(defun previous-word (text index secret)
  "The start of the word INDEX is in or behind, or the start of TEXT."
  (if secret
      0
      (loop with most = index
            do (multiple-value-bind (start end) (paragraph-bounds text index)
                 (let ((word (find-if (lambda (word) (< (car word) most)) (words text start end)
                                      :from-end t)))
                   (cond (word (return (car word)))
                         ((zerop start) (return 0))))
                 (setf index (paragraph-before text start) most (1+ index))))))

(defun word-at (text index secret)
  "The segment that holds the character after INDEX, white space too, as (START . END); at the end
of a paragraph its last one."
  (if secret
      (cons 0 (length text))
      (multiple-value-bind (start end) (paragraph-bounds text index)
        (let ((segments (segments :word text start end)))
          (or (find-if (lambda (segment) (< index (cdr segment))) segments)
              (first (last segments))
              (cons start start))))))

;;; ---- one edit ----

(defun edit-range (text anchor caret what secret)
  "The start and the end of what the edit WHAT takes out, two values: the selection when there is
one."
  (if (/= anchor caret)
      (values (min anchor caret) (max anchor caret))
      (ecase what
        ((:insert :cut) (values caret caret))
        (:delete-back (values (gap-before-mark text caret secret) caret))
        (:delete-forward (values caret (next-cluster text caret secret)))
        (:delete-word-back (values (previous-word text caret secret) caret))
        (:delete-word-forward (values caret (next-word text caret secret))))))

(defun with-range (text start end inserted)
  "TEXT with INSERTED in place of what is from START to END."
  (concatenate 'string (subseq text 0 start) inserted (subseq text end)))

;;; ---- a text that was set ----

(defun difference (old new)
  "Where OLD and NEW differ: the start, the end in OLD and the end in NEW, three values. NIL when
they do not."
  (let ((start (mismatch old new)))
    (when start
      (let* ((most (- (min (length old) (length new)) start))
             (common (min most (- (length old) (mismatch old new :from-end t)))))
        (values start (- (length old) common) (- (length new) common))))))

(defun follow-index (old new index secret)
  "Where a caret at INDEX of OLD goes when NEW takes its place."
  (multiple-value-bind (start old-end new-end) (difference old new)
    (held-gap new
              (cond ((or (null start) (<= index start)) index)
                    ((>= index old-end) (+ index (- new-end old-end)))
                    ((= (length old) (length new)) index)
                    (t new-end))
              secret)))
