(in-package #:ui-backend-rendered/tests)

;;; For the tests of text input: a field with its caret written into its text, scripts of keys,
;;; and a measurer double with right-to-left runs.

;;; ---- a field and its state as one string ----

(defun string-of (&rest parts)
  "A string of PARTS: strings, characters and code points."
  (format nil "~{~A~}" (mapcar (lambda (part) (if (integerp part) (code-char part) part)) parts)))

(defun text-node (kind model &rest options)
  "A field of KIND, key \"x\", that shows the :V of MODEL and stores there what is typed. A file
chooser starts with it and keeps what is typed to itself."
  (let ((value (getf model :v)))
    (flet ((make (function required &rest arguments)
             (apply function (append required options arguments '(:key "x")))))
      (ecase kind
        (:text-input (make #'ui:text-input '("t") :value value :on-change '(:set :v)
                                                  :on-submit :sent))
        (:textarea (make #'ui:textarea '("t") :value value :on-change '(:set :v)))
        (:number-input (make #'ui:number-input '("t") :value value :on-change '(:set :v)))
        (:date-input (make #'ui:date-input '("t") :value value :on-change '(:set :v)))
        (:combobox (make #'ui:combobox (list "t" (list (ui:option "Apple" :key "apple")
                                                       (ui:option "Pear" :key "pear")))
                         :text value :on-search '(:set :v)))
        (:file-chooser (make #'ui:file-chooser '() :directory value :on-choose :chosen))))))

(defun start-nodes (nodes init &rest options)
  "A run of one window with the list of nodes NODES makes of the model, a plist."
  (apply #'start (program (lambda (model)
                            (ui:window (funcall nodes model) :key "main" :title "T"))
                          :init init :update #'set-update)
         options))

(defparameter +field+ '("main" "x"))

(defun unmarked (marked)
  "The text, the anchor and the caret of MARKED: | is the caret, ^ the other end of a selection."
  (let* ((caret (position #\| marked)) (anchor (position #\^ marked)))
    (values (remove-if (lambda (char) (find char "|^")) marked)
            (cond ((null anchor) caret) ((< anchor caret) anchor) (t (1- anchor)))
            (if (and anchor (< anchor caret)) (1- caret) caret))))

(defun marked (text selection)
  "TEXT with the ends of SELECTION, (ANCHOR . CARET), written into it."
  (destructuring-bind (anchor . caret) selection
    (with-output-to-string (out)
      (loop for index from 0 to (length text)
            do (when (and (= index anchor) (/= anchor caret)) (write-char #\^ out))
               (when (= index caret) (write-char #\| out))
               (when (< index (length text)) (write-char (char text index) out))))))

(defun start-node (node marked &rest options)
  "A run of a window with what NODE makes of the model (:V TEXT), the focus on key \"x\" and the caret
as MARKED says. The places are reached with the arrows: MARKED has no text but such whose clusters
are characters and that goes from left to right."
  (multiple-value-bind (text anchor caret) (unmarked marked)
    (let ((run (apply #'start-model node (list :v text) options)))
      (focus run +field+)
      (loop repeat anchor do (press run "ArrowRight"))
      (loop repeat (abs (- caret anchor))
            do (press run (if (> caret anchor) "Shift+ArrowRight" "Shift+ArrowLeft")))
      run)))

(defun start-text (kind marked &rest options)
  (apply #'start-node (lambda (model) (text-node kind model)) marked options))

(defun shown-text (run)
  "The text the model holds for the field."
  (getf (ui:ui-model run) :v))

(defun state-of (run &optional (text (shown-text run)))
  (marked text (core:rendered-text-selection run +field+)))

(defun caret-of (run) (cdr (core:rendered-text-selection run +field+)))
(defun caret-box (run) (core:rendered-caret-rectangle run +field+))
(defun selection-boxes (run) (core:rendered-selection-rectangles run +field+))
(defun undo-counts (run) (core:rendered-undo-counts run +field+))

;;; ---- scripts ----

(defun chord-of (character)
  "The chord of the key that types CHARACTER."
  (case character
    (#\Space "Space")
    (#\+ "Plus")
    (t (if (upper-case-p character)
           (format nil "Shift+~A" (char-downcase character))
           (string character)))))

(defun type-in (run text)
  "Each character of TEXT as a keyboard gives it: the key, then the text."
  (loop for character across text
        append (press run (chord-of character))
        append (input run :text :text (string character))))

(defun compose (run text &optional (start (length text)) (length 0))
  (input run :composition :text text :start start :length length))

(defun play (run &rest steps)
  "Each of STEPS: a string is a chord, (:type TEXT) is typed, (:enter TEXT) comes as one text,
(:compose TEXT START LENGTH) is the input method's -> the events of all of them."
  (loop for step in steps
        append (if (stringp step)
                   (press run step)
                   (destructuring-bind (what text &rest more) step
                     (ecase what
                       (:type (type-in run text))
                       (:enter (input run :text :text text))
                       (:compose (apply #'compose run text more)))))))

(defun changes (events)
  "The payloads of the :CHANGE events among EVENTS."
  (loop for (nil name . payload) in events
        when (eq name :change) collect (first payload)))

(defun calls-of (host &rest names)
  "What HOST was told, only the calls of NAMES."
  (remove-if-not (lambda (call) (member (first call) names)) (core:recording-host-calls host)))
