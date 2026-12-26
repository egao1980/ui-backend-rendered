(in-package #:ui-backend-rendered)

;;; The caret and the selection of a text field. None of this is an event.

(defun text-of (backend native)
  "The text the caret moves in, bullets for a secret."
  (field-text (native-kind native) (props-of backend native) (native-view native)))

(defun put-caret (native index &key extend anchor)
  "Put the caret in the gap before INDEX. The selection begins at ANCHOR, stays where it
began with EXTEND, and else is empty."
  (setf (view native :anchor) (cond (anchor) (extend (or (view native :anchor) 0)) (t index))
        (view native :caret) index))

(defun nearest-gap (context look line x)
  "The index of the gap in LINE nearest to X from its start."
  (loop with best = 0 and least = nil
        for index from 0 to (length line)
        for distance = (abs (- (caret-offset context look line index) x))
        when (or (null least) (< distance least)) do (setf best index least distance)
        finally (return best)))

(defun line-end (string start end)
  "The last gap that shows in the line from START to END of STRING: before the line break it
ends with, and where the text wraps before its last character, as the gap after that one is
the start of the next line."
  (let ((trimmed (+ start (length (string-right-trim '(#\Newline #\Return)
                                                     (subseq string start end))))))
    (if (and (= trimmed end) (< end (length string)))
        (max start (1- end))
        trimmed)))

(defun caret-at (backend native x y)
  "The index of the gap in NATIVE's text nearest to a point of the window."
  (let* ((context (backend-context backend)) (kind (native-kind native))
         (props (props-of backend native)) (states (native-states backend native))
         (control (control-of backend native))
         (look (part-look context kind props states :control))
         (string (text-of backend native)))
    (destructuring-bind (left top width height) (text-room kind props states control context)
      (declare (ignore height))
      (if (eq kind :textarea)
          (let* ((lines (text-lines context look string width))
                 (offset (area-offset kind props states (text-room kind props states control
                                                                   context)
                                      context))
                 (row (clamp (floor (+ (- y top) offset) (line-height context look))
                             0 (1- (length lines)))))
            (destructuring-bind (start end) (nth row lines)
              (+ start (nearest-gap context look
                                    (subseq string start (line-end string start end))
                                    (- x left)))))
          (nearest-gap context look string
                       (+ (- x left)
                          (text-shift context look string (getf states :caret) width)))))))

(defun caret-line (backend native)
  "The start and the end of the line the caret is in, two values. NIL when a text of lines
has no place in the window: it has no lines then."
  (let ((string (text-of backend native)))
    (cond ((not (eq (native-kind native) :textarea)) (values 0 (length string)))
          ((native-rectangle native)
           (let* ((context (backend-context backend)) (props (props-of backend native))
                  (look (part-look context :textarea props '() :control))
                  (room (text-room :textarea props '() (control-of backend native) context)))
             (destructuring-bind (start end)
                 (rest (line-of context look string (third room)
                                (nth-value 1 (text-ends backend native))))
               (values start (line-end string start end))))))))

(defun word-around (string index)
  "The start and the end of the run of like characters round INDEX, two values."
  (flet ((sort-of (character)
           (cond ((alphanumericp character) :word)
                 ((member character '(#\Space #\Tab #\Newline #\Return)) :space)
                 (t :mark))))
    (if (string= string "")
        (values 0 0)
        (let* ((at (min index (1- (length string))))
               (sort (sort-of (char string at))))
          (flet ((other-p (character) (not (eq (sort-of character) sort))))
            (values (let ((before (position-if #'other-p string :end at :from-end t)))
                      (if before (1+ before) 0))
                    (or (position-if #'other-p string :start at) (length string))))))))

(define-action (:caret) (backend native hit)
  (put-caret native (caret-at backend native (hit-x hit) (hit-y hit))
             :extend (member :shift (hit-modifiers hit)))
  (grab-pointer backend hit (lambda (x y)
                              (put-caret native (caret-at backend native x y) :extend t))))

(define-action (:select-word) (backend native hit)
  (multiple-value-bind (start end)
      (word-around (text-of backend native) (caret-at backend native (hit-x hit) (hit-y hit)))
    (put-caret native end :anchor start)))

(define-action (:select-line) (backend native hit)
  (multiple-value-bind (start end) (caret-line backend native)
    (when start (put-caret native end :anchor start))))

(define-action (:select-text) (backend native hit)
  (put-caret native (length (text-of backend native)) :anchor 0))

(define-action (:caret-left :caret-right) (backend native hit)
  (multiple-value-bind (anchor caret) (text-ends backend native)
    (let ((left (eq action :caret-left)))
      (put-caret native
                 (cond ((/= anchor caret) (if left (min anchor caret) (max anchor caret)))
                       (left (max 0 (1- caret)))
                       (t (min (length (text-of backend native)) (1+ caret))))))))

(define-action (:extend-left :extend-right) (backend native hit)
  (multiple-value-bind (anchor caret) (text-ends backend native)
    (put-caret native (if (eq action :extend-left)
                          (max 0 (1- caret))
                          (min (length (text-of backend native)) (1+ caret)))
               :anchor anchor)))

(define-action (:caret-first :caret-last :extend-first :extend-last) (backend native hit)
  (multiple-value-bind (start end) (caret-line backend native)
    (when start
      (put-caret native (if (member action '(:caret-first :extend-first)) start end)
                 :anchor (when (member action '(:extend-first :extend-last))
                           (values (text-ends backend native)))))))

(define-action (:caret-up :caret-down) (backend native hit)
  (let ((caret (focus-caret backend)))
    (when caret
      (destructuring-bind (x y width height) caret
        (declare (ignore width))
        (put-caret native
                   (caret-at backend native x
                             (+ y (/ height 2) (if (eq action :caret-up) (- height) height))))))))

(define-action (:copy) (backend native hit)
  (multiple-value-bind (anchor caret) (text-ends backend native)
    (unless (or (= anchor caret) (secret-p (props-of backend native)))
      (setf (host-clipboard-text (rendered-backend-host backend))
            (subseq (text-of backend native) (min anchor caret) (max anchor caret))))))
