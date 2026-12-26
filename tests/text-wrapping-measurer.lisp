(in-package #:ui-backend-rendered/tests)

;;; The double of TEXT-MEASURER that also wraps: as many clusters as have room, up to the last white
;;; space among them; a word longer than a line is cut. White space hangs over the end of a line.

(defclass wrapping-measurer (bidi-measurer) ())

(defun wrapped-lines (string start end width)
  "(START . END) of each line the paragraph of STRING from START to END, its break included, takes."
  (let ((lines '()) (line start) (room width) (after-white nil))
    (loop for (from . to) in (cluster-ranges (subseq string start end))
          for at = (+ start from)
          do (cond ((unicode-protocol:whitespace-p (char string at))
                    (decf room 10)
                    (setf after-white (+ start to)))
                   (t (when (and (< room 10) (< line at))
                        (let ((break (or after-white at)))
                          (push (cons line break) lines)
                          (setf line break
                                room (- width (* 10 (length (cluster-ranges
                                                             (subseq string break at)))))
                                after-white nil)))
                      (decf room 10))))
    (nreverse (cons (cons line end) lines))))

(defmethod canvas:layout-text ((measurer wrapping-measurer) string style width)
  (if (null width)
      (call-next-method)
      (let ((base (getf style :direction :ltr)) (align (getf style :align :start)))
        (make-instance
         'bidi-layout
         :measurer measurer :string string :style style :wrap-width width
         :lines (loop for start = 0 then (1+ break)
                      for break = (position #\Newline string :start start)
                      append (loop for (from . to) in (wrapped-lines string start
                                                                     (if break
                                                                         (1+ break)
                                                                         (length string))
                                                                     width)
                                   collect (bidi-line string from to base align width))
                      while break)))))
