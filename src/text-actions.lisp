(in-package #:ui-backend-rendered)

;;; What a key and the pointer do in a text field. The arrows go by what is on the screen, words
;;; and deletions by the text. The program does not hear of a caret or a selection.

(defun lean-of (native)
  (or (view native :lean) :after))

;;; ---- by cluster and by word ----

(defun step-by-cluster (backend native way extend)
  (multiple-value-bind (anchor caret) (text-ends backend native)
    (let ((places (places-of backend native)))
      (multiple-value-bind (index lean)
          (if (or extend (= anchor caret))
              (step-caret places caret (lean-of native) way)
              (selection-edge places (min anchor caret) (max anchor caret) caret way))
        (put-caret backend native index lean :extend extend)))))

(define-action (:caret-left :caret-right) (backend native hit)
  (step-by-cluster backend native (if (eq action :caret-left) :left :right) nil))

(define-action (:extend-left :extend-right) (backend native hit)
  (step-by-cluster backend native (if (eq action :extend-left) :left :right) t))

(defun step-by-word (backend native way extend)
  (let* ((caret (nth-value 1 (text-ends backend native)))
         (places (places-of backend native)) (text (real-text backend native))
         (secret (native-secrecy native))
         (direction (row-direction places (row-at places caret :after)))
         (index (if (eq (eq way :right) (eq direction :ltr))
                    (next-word text caret secret)
                    (previous-word text caret secret))))
    (put-caret backend native index (if (= index (length text)) :before :after)
               :extend extend)))

(define-action (:word-left :word-right) (backend native hit)
  (step-by-word backend native (if (eq action :word-left) :left :right) nil))

(define-action (:extend-word-left :extend-word-right) (backend native hit)
  (step-by-word backend native (if (eq action :extend-word-left) :left :right) t))

;;; ---- to an end ----

(define-action (:caret-first :caret-last :extend-first :extend-last) (backend native hit)
  (multiple-value-bind (places room) (places-of backend native)
    ;; one that is not laid out has no lines
    (when room
      (let ((row (row-at places (nth-value 1 (text-ends backend native)) (lean-of native))))
        (multiple-value-bind (index lean)
            (if (member action '(:caret-first :extend-first))
                (values (row-start-of places row) :after)
                (row-end-of places row))
          (put-caret backend native index lean
                     :extend (member action '(:extend-first :extend-last))))))))

(define-action (:text-first :extend-text-first) (backend native hit)
  (put-caret backend native 0 :after :extend (eq action :extend-text-first)))

(define-action (:text-last :extend-text-last) (backend native hit)
  (put-caret backend native (length (real-text backend native)) :before
             :extend (eq action :extend-text-last)))

(define-action (:select-text) (backend native hit)
  (put-caret backend native (length (real-text backend native)) :before :anchor 0))

;;; ---- by line ----

(defun step-by-row (backend native count extend)
  "COUNT lines down, or up, at the X the first of such steps began at."
  (multiple-value-bind (places room) (places-of backend native)
    (when room
      (let* ((caret (nth-value 1 (text-ends backend native))) (lean (lean-of native))
             (row (row-at places caret lean))
             (next (clamp (+ row count) 0 (1- (places-row-count places))))
             (x (or (view native :kept-x)
                    (+ (row-left places row room) (caret-x places row caret lean)))))
        (unless (= next row)
          (multiple-value-bind (index lean)
              (caret-hit places next (- x (row-left places next room)))
            (put-caret backend native index lean :extend extend)
            (setf (view native :kept-x) x)))))))

(define-action (:caret-up :caret-down) (backend native hit)
  (step-by-row backend native (if (eq action :caret-up) -1 1) nil))

(define-action (:extend-up :extend-down) (backend native hit)
  (step-by-row backend native (if (eq action :extend-up) -1 1) t))

(define-action (:caret-page-up :caret-page-down :extend-page-up :extend-page-down)
    (backend native hit)
  (let ((room (native-viewport native)))
    (when room
      (let* ((look (part-look (backend-context backend) (native-kind native)
                              (props-of backend native) '() :control))
             (page (max 1 (1- (floor (fourth room) (line-height (backend-context backend) look))))))
        (step-by-row backend native
                     (if (member action '(:caret-page-up :extend-page-up)) (- page) page)
                     (member action '(:extend-page-up :extend-page-down)))))))

;;; ---- the pointer ----

(defun caret-under (backend native x y)
  "The caret at a point of the window, its index and its lean, and the start of the cluster there,
three values."
  (multiple-value-bind (places room) (places-of backend native)
    (let* ((kind (native-kind native)) (props (props-of backend native))
           (states (native-states backend native)) (context (backend-context backend))
           (area-p (eq kind :textarea))
           (row (if area-p
                    (clamp (floor (+ (- y (second room))
                                     (area-offset kind props states room context))
                                  (line-height context (part-look context kind props states
                                                                  :control)))
                           0 (1- (places-row-count places)))
                    0)))
      (caret-hit places row (- x (row-left places row room
                                           (if area-p 0 (line-shift states places room))))))))

(define-action (:caret) (backend native hit)
  ;; a line shows its start as long as it has not the focus: the press is in that
  (when (and (line-field-p native) (not (eq native (stage-focus (backend-stage backend)))))
    (setf (view native :scroll) (list 0 (second (offset native)))))
  (flet ((caret-to (x y extend)
           (multiple-value-bind (index lean) (caret-under backend native x y)
             (put-caret backend native index lean :extend extend))))
    (caret-to (hit-x hit) (hit-y hit) (member :shift (hit-modifiers hit)))
    (grab-pointer backend hit (lambda (x y) (caret-to x y t)))))

(define-action (:select-word) (backend native hit)
  (flet ((word-under (x y)
           (word-at (real-text backend native) (nth-value 2 (caret-under backend native x y))
                    (native-secrecy native))))
    (destructuring-bind (start . end) (word-under (hit-x hit) (hit-y hit))
      (put-caret backend native end :before :anchor start)
      ;; whole words from here on, the first one always among them
      (grab-pointer backend hit
                    (lambda (x y)
                      (let ((word (word-under x y)))
                        (if (< (car word) start)
                            (put-caret backend native (car word) :after :anchor end)
                            (put-caret backend native (max end (cdr word)) :before
                                       :anchor start))))))))

(define-action (:select-line) (backend native hit)
  (let* ((places (places-of backend native))
         (row (row-at places (nth-value 1 (text-ends backend native)) (lean-of native))))
    (multiple-value-bind (end lean) (row-end-of places row)
      (put-caret backend native end lean :anchor (row-start-of places row)))
    ;; a hand that shakes does not take the line back
    (grab-pointer backend hit (constantly nil))))

;;; ---- the clipboard ----

(define-action (:copy :cut) (backend native hit)
  (multiple-value-bind (anchor caret) (text-ends backend native)
    (unless (or (= anchor caret) (native-secrecy native))
      (setf (host-clipboard-text (rendered-backend-host backend))
            (drawn-text (subseq (real-text backend native) (min anchor caret) (max anchor caret)) t))
      (when (eq action :cut)
        (enter-edit backend native :cut)))))

(define-action (:paste) (backend native hit)
  (let ((text (host-clipboard-text (rendered-backend-host backend))))
    (when text
      (enter-text backend native text :paste))))

;;; ---- edits ----

(define-action (:edit) (backend native hit)
  ;; which edit the key is, is the rules' second answer; one that writes comes as a text
  (let ((what (first (first (ask (backend-stage backend) '(:edit-what ?w ?h)
                                 (append (key-facts backend *chord*)
                                         (standing-facts backend)))))))
    (case what
      ((nil))
      (:line-break (enter-text backend native (string #\Newline) :insert))
      (t (enter-edit backend native what)))))

(define-action (:undo :redo) (backend native hit)
  (let ((history (history-of backend native)))
    (when history
      (multiple-value-bind (text anchor caret)
          (funcall (if (eq action :undo) #'undo-edit #'redo-edit) history
                   (real-text backend native))
        (when text
          (let ((last (first (history-undos history))))
            (write-text backend native text anchor caret
                        :choice (and last (edit-choice last))
                        :chosen-p (eq action :redo))))))))
