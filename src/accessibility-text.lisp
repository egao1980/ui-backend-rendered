(in-package #:ui-backend-rendered)

;;; The lines of a text field and what is in them, from the places the field is drawn with. A
;;; paragraph keeps what is made of it here: a field that changes in one line makes one line anew.

;;; ---- clusters ----

(defun row-gaps (paragraph row)
  "The clusters of a ROW all from left to right: (START END :LTR) each."
  (let ((gaps (gaps-of paragraph)) (from (row-start row)))
    (loop for at from (last-at-most gaps from) below (length gaps)
          for gap = (aref gaps at)
          while (<= gap (row-end row))
          when (> gap from)
            collect (list from gap :ltr)
            and do (setf from gap))))

(defun row-clusters (places row paragraph)
  "The clusters of ROW in the order of the text: (START END DIRECTION) each, in PARAGRAPH."
  (if (paragraph-mixed-p paragraph)
      (map 'list (lambda (cell) (list (cell-start cell) (cell-end cell) (cell-direction cell)))
           (sort (copy-seq (cells-of places row paragraph)) #'< :key #'cell-start))
      (row-gaps paragraph row)))

(defun place-clusters (places row paragraph)
  (if (paragraph-mixed-p paragraph)
      (loop with context = (places-context places)
            for cell across (sort (copy-seq (cells-of places row paragraph)) #'< :key #'cell-start)
            for left = (snap context (cell-left cell))
            collect (list (cell-start cell) (cell-end cell)
                          left (- (snap context (cell-right cell)) left) (cell-direction cell)))
      (let ((clusters (row-gaps paragraph row)))
        (loop for (start end direction) in clusters
              for (left right)
                on (caret-offsets (places-context places) (places-look places) (row-string row)
                                  (loop for index in (cons (row-start row)
                                                           (mapcar #'second clusters))
                                        collect (- index (row-start row))))
              collect (list start end left (- right left) direction)))))

(defun placed-clusters (places row paragraph)
  "The clusters of ROW in the order of the text: (START END X WIDTH DIRECTION) each, X from the
left of its text."
  (or (row-placed row)
      (setf (row-placed row) (place-clusters places row paragraph))))

;;; ---- where the lines are ----

(defstruct (text-frame (:copier nil))
  "The lines of a field as they stand in the window: ROOM is that of its text, TOP the upper edge
of the first line, scrolled, SHIFT how far a single line is scrolled and LINE the height of one."
  places room top shift line)

(defun frame-of (backend native)
  "The TEXT-FRAME of a text field that shows."
  (multiple-value-bind (places room) (places-of backend native)
    (let ((kind (native-kind native)) (states (native-states backend native))
          (line (line-height (places-context places) (places-look places))))
      (if (eq kind :textarea)
          (make-text-frame :places places :room room :shift 0 :line line
                           :top (- (second room)
                                   (area-offset kind (props-of backend native) states room
                                                (places-context places))))
          (make-text-frame :places places :room room :shift (line-shift states places room)
                           :line line :top (second room))))))

(defun line-rectangle (frame number)
  "The rectangle of the text of line NUMBER in the window."
  (let ((places (text-frame-places frame)) (line (text-frame-line frame)))
    (multiple-value-bind (row paragraph) (row-of places number)
      (list (row-left places number (text-frame-room frame) (text-frame-shift frame))
            (+ (text-frame-top frame) (* number line))
            (row-extent places row paragraph) line))))

(defun lines-in-view (frame)
  "The first line that shows in the room of the text and the one after the last."
  (visible-rows (fourth (text-frame-room frame)) (text-frame-line frame)
                (places-row-count (text-frame-places frame))
                (- (second (text-frame-room frame)) (text-frame-top frame))))

(defun access-direction (direction)
  (if (eq direction :rtl) :right-to-left :left-to-right))

(defun line-report (frame number)
  "Line NUMBER as RENDERED-TEXT-LINES gives it."
  (let ((places (text-frame-places frame)) (rectangle (line-rectangle frame number)))
    (multiple-value-bind (row paragraph start) (row-of places number)
      (list :start (+ start (row-start row)) :end (+ start (row-end row))
            :rectangle rectangle
            :clusters (loop for (from to x width direction) in (placed-clusters places row paragraph)
                            collect (list (+ start from) (+ start to) (+ (first rectangle) x) width
                                          (access-direction direction)))))))

(defun rendered-text-lines (run key-path &optional (first 0) count)
  "The lines of the text field at KEY-PATH as they show, COUNT of them from line FIRST, by default
all: a plist of :START and :END, indices of its text without the line break, :RECTANGLE (X Y WIDTH
HEIGHT) in the window, scrolled and not clipped, and :CLUSTERS, (START END X WIDTH DIRECTION) each
in the order of the text. NIL when no text field shows there, and for a secret one."
  (ui:check-ui-thread run 'rendered-text-lines)
  (let ((backend (run-backend run)) (native (native-at run key-path)))
    (when (and native (member (native-kind native) +text-kinds+) (native-rectangle native)
               (not (native-secrecy native)))
      (let* ((frame (frame-of backend native))
             (total (places-row-count (text-frame-places frame))))
        (loop for number from first below (if count (min total (+ first count)) total)
              collect (line-report frame number))))))

;;; ---- characters ----

(defparameter +most-characters+ 255
  "The characters of one run, and the bytes of one character: AccessKit counts both in a byte.")

(defun cluster-characters (string start end direction)
  "What a client is told of the cluster from START to END of STRING: one character, or several
when it has more bytes than one can. (START END BYTES DIRECTION) each."
  (let ((from start) (bytes 0) (characters '()))
    (loop for at from start below end
          for more = (utf-8-length (char string at))
          do (when (> (+ bytes more) +most-characters+)
               (push (list from at bytes direction) characters)
               (setf from at bytes 0))
             (incf bytes more))
    (nreverse (cons (list from end bytes direction) characters))))

(defun row-characters (places row paragraph)
  (loop for (start end direction) in (row-clusters places row paragraph)
        append (cluster-characters (paragraph-string paragraph) start end direction)))

(defun character-groups (characters)
  "CHARACTERS of a line, cut where the direction changes and where a run is full. A line with none
is one empty group."
  (let ((groups '()) (group '()) (count 0))
    (dolist (character characters)
      (when (and group (or (= count +most-characters+)
                           (not (eq (fourth character) (fourth (first group))))))
        (push (nreverse group) groups)
        (setf group '() count 0))
      (push character group)
      (incf count))
    (nreverse (cons (nreverse group) groups))))

;;; ---- pieces ----

(defstruct (piece (:copier nil))
  "What one run of text has of a paragraph: a line of it, or as much as goes one way and into a
run. The indices are the paragraph's."
  (row 0 :read-only t)                  ; the number of the line in the paragraph
  (start 0 :read-only t)
  (ends #() :read-only t)               ; of its characters
  (lengths '() :read-only t)            ; of its characters, in bytes
  (words '() :read-only t)              ; the numbers of the characters that begin a word
  (value "" :read-only t)
  (direction :ltr :read-only t))

(defmethod print-object ((piece piece) stream)
  (print-unreadable-object (piece stream :type t :identity t)))

(defun make-pieces (places paragraph)
  (let ((string (paragraph-string paragraph))
        ;; the starts still to come
        (words (mapcar #'car (words (paragraph-source paragraph) 0
                                    (length (paragraph-source paragraph))))))
    (flet ((word-starts (group)
             (loop for (nil end) in group
                   for number from 0
                   when (and words (< (first words) end))
                     collect number
                     and do (loop while (and words (< (first words) end)) do (pop words)))))
      (loop for row across (paragraph-rows paragraph)
            for number from 0
            append (loop for group in (character-groups (row-characters places row paragraph))
                         for start = (if group (first (first group)) (row-start row))
                         for ends = (map 'vector #'second group)
                         collect (make-piece
                                  :row number :start start :ends ends
                                  :lengths (mapcar #'third group) :words (word-starts group)
                                  :value (subseq string start (piece-limit start ends))
                                  :direction (if group
                                                 (fourth (first group))
                                                 (paragraph-direction paragraph))))))))

(defun piece-limit (start ends)
  "The end of what begins at START and has characters that end at ENDS."
  (if (plusp (length ends)) (aref ends (1- (length ends))) start))

(defun piece-end (piece)
  (piece-limit (piece-start piece) (piece-ends piece)))

(defun piece-count (piece)
  (length (piece-ends piece)))

(defun pieces-of (places paragraph)
  "The PIECEs of PARAGRAPH, in the order of the text."
  (or (paragraph-pieces paragraph)
      (setf (paragraph-pieces paragraph) (make-pieces places paragraph))))

(defun piece-extents (places piece paragraph)
  "(X WIDTH) of each character of PIECE, X from the left of the text of its line. Of a cluster
given as several characters the first has its width."
  (let ((clusters (member (piece-start piece)
                          (placed-clusters places (aref (paragraph-rows paragraph) (piece-row piece))
                                           paragraph)
                          :key #'first)))
    (loop with start = (piece-start piece)
          for end across (piece-ends piece)
          do (loop while (<= (second (first clusters)) start) do (pop clusters))
          collect (destructuring-bind (from to x width direction) (first clusters)
                    (declare (ignore to))
                    (cond ((= from start) (list x width))
                          ((eq direction :ltr) (list (+ x width) 0))
                          (t (list x 0))))
          do (setf start end))))
