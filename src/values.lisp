(in-package #:ui-backend-rendered)

(defparameter +kept-records+ 100
  "The edits of one field that can be undone.")

(defparameter +kept-characters+ 1000000
  "The characters those edits took out and put in, all together.")

(defparameter +most-paragraphs+ 100000
  "No more are laid out before all are forgotten, when nothing says which texts show.")

(defparameter +pointer-rate+ 60
  "The moves of the pointer a drawing hears in a second at most, when it does not say.")

(defparameter +half-turn+ 180
  "In degrees.")

(defparameter +emoji-style+ (code-char #xFE0F)
  "What makes a sign an emoji. Its category is that of a mark, and it is none of its own.")

(defun surrogate-p (character)
  "True for half of a surrogate pair, which is no character."
  (<= #xD800 (char-code character) #xDFFF))

(defun readable (character)
  "CHARACTER as unicode-protocol takes it and as it is drawn: U+FFFD for half of a surrogate pair."
  (if (surrogate-p character) (code-char #xFFFD) character))

(defun left-to-right-p (character)
  "True for a character before the Hebrew block: none of those goes from right to left."
  (< (char-code character) #x590))

(defun utf-8-length (character)
  "The bytes of CHARACTER in UTF-8."
  (let ((code (char-code character)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

;;; Numbers and days as typed text: what the arrows of a number and a date field step.

(defun double-p (number)
  "True when a double holds the real NUMBER, if not all its digits: it is no infinity, no NaN, and
not beyond the largest one."
  (and (= number number)
       (<= most-negative-double-float number most-positive-double-float)))

(defun parse-decimal (text)
  "The number TEXT writes, such as -12.50, as a rational, or NIL."
  (let* ((text (string-trim " " text))
         (sign (if (and (plusp (length text)) (char= (char text 0) #\-)) -1 1))
         (start (if (and (plusp (length text)) (find (char text 0) "+-")) 1 0))
         (dot (or (position #\. text) (length text)))
         (whole (subseq text (min start dot) dot))
         (part (subseq text (min (1+ dot) (length text)))))
    (when (and (every #'digit-char-p whole) (every #'digit-char-p part)
               (plusp (+ (length whole) (length part))))
      (* sign (+ (if (string= whole "") 0 (parse-integer whole))
                 (if (string= part "") 0 (/ (parse-integer part) (expt 10 (length part)))))))))

(defun decimal-text (number)
  "NUMBER as text, with no more than twelve digits after the dot and no zeros at its end."
  (let ((number (rational number)))
    (if (integerp number)
        (format nil "~D" number)
        (multiple-value-bind (whole part) (floor (round (* (abs number) (expt 10 12))) (expt 10 12))
          (string-right-trim "." (string-right-trim "0" (format nil "~:[~;-~]~D.~12,'0D" (minusp number)
                                                                whole part)))))))

;;; A day is counted from 0000-03-01, so that a leap day is the last one of its year.

(defun day-number (year month day)
  (let ((year (if (<= month 2) (1- year) year))
        (month (mod (- month 3) 12)))
    (+ (* 365 year) (floor year 4) (- (floor year 100)) (floor year 400)
       (floor (+ (* 153 month) 2) 5) (1- day))))

(defun day-text (number)
  "The day NUMBER as YYYY-MM-DD."
  (let* ((era (floor number 146097))
         (rest (mod number 146097))
         (year (floor (- rest (floor rest 1460) (- (floor rest 36524)) (floor rest 146096)) 365))
         (day (- rest (- (+ (* 365 year) (floor year 4)) (floor year 100))))
         (month (floor (+ (* 5 day) 2) 153))
         (month-number (1+ (mod (+ month 2) 12))))
    (format nil "~4,'0D-~2,'0D-~2,'0D"
            (+ year (* 400 era) (if (<= month-number 2) 1 0))
            month-number
            (1+ (- day (floor (+ (* 153 month) 2) 5))))))

(defun parse-day (text)
  "The number of the day TEXT writes as YYYY-MM-DD, or NIL when there is no such day."
  (when (and (= (length text) 10) (char= (char text 4) (char text 7) #\-))
    (flet ((part (start end)
             (parse-integer text :start start :end end :junk-allowed t)))
      (let ((year (part 0 4)) (month (part 5 7)) (day (part 8 10)))
        (when (and year month day (<= 1 month 12) (<= 1 day 31))
          (let ((number (day-number year month day)))
            ;; 2026-02-30 is not the day it counts to
            (and (string= (day-text number) text) number)))))))
