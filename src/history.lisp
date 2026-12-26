(in-package #:ui-backend-rendered)

;;; What can be undone in one field. A record is a difference with the selection on both sides of
;;; it, not two texts; it fits only the text it was made in, so a text that is set in between makes
;;; its neighbours again (AMEND-HISTORY). This file knows no node either.

(defstruct (edit (:copier nil))
  "INSERTED is at POSITION in the text after, REMOVED in the one before. CHOICE is (KEY) of the
option that was chosen, or NIL for an edit of the text alone."
  (kind nil :read-only t)
  (position 0 :read-only t)
  (removed "" :read-only t)
  (inserted "" :read-only t)
  (anchor-before 0 :read-only t)
  (caret-before 0 :read-only t)
  (anchor-after 0 :read-only t)
  (caret-after 0 :read-only t)
  (choice nil :read-only t))

(defstruct (history (:copier nil))
  (undos '())                           ; the last first; the top one ends at the text shown
  (redos '())                           ; the next first; the top one begins there
  (open nil))                           ; true while the next edit may join the last

(defmethod print-object ((edit edit) stream)
  ;; what is typed is not for a log
  (print-unreadable-object (edit stream :type t) (prin1 (edit-kind edit) stream)))

(defmethod print-object ((history history) stream)
  (print-unreadable-object (history stream :type t)
    (format stream "~D/~D" (length (history-undos history)) (length (history-redos history)))))

(defun edit-end (edit)
  (+ (edit-position edit) (length (edit-inserted edit))))

(defun edit-size (edit)
  (+ (length (edit-removed edit)) (length (edit-inserted edit))))

(defun edit-between (kind old new anchor-before caret-before anchor-after caret-after
                     &optional choice)
  "The EDIT that makes NEW of OLD, or NIL when they are the same and there is no CHOICE."
  (multiple-value-bind (start old-end new-end) (difference old new)
    (when (or start choice)
      (make-edit :kind kind :position (or start 0) :choice choice
                 :removed (if start (subseq old start old-end) "")
                 :inserted (if start (subseq new start new-end) "")
                 :anchor-before anchor-before :caret-before caret-before
                 :anchor-after anchor-after :caret-after caret-after))))

(defun text-before (edit text)
  (with-range text (edit-position edit) (edit-end edit) (edit-removed edit)))

(defun text-after (edit text)
  (with-range text (edit-position edit) (+ (edit-position edit) (length (edit-removed edit)))
    (edit-inserted edit)))

;;; ---- runs ----

(defun one-run-p (last next)
  "True when NEXT goes on with LAST: typing up to the next word, or the same deletion again."
  (let ((position (edit-position next)) (start (edit-position last)) (end (edit-end last)))
    (and (eq (edit-kind last) (edit-kind next))
         (not (member (edit-kind next) '(:paste :cut :commit :set :choose)))
         (= (edit-caret-before next) (edit-anchor-before next) (edit-caret-after last))
         (<= position end)
         (>= (+ position (length (edit-removed next))) start)
         (not (and (eq (edit-kind next) :insert)
                   (< start position)
                   (white-p (char (edit-inserted last) (- position start 1)))
                   (string/= (edit-inserted next) "")
                   (not (white-p (char (edit-inserted next) 0))))))))

(defun joined (last next)
  "The one edit that LAST and NEXT, which touches it, are together."
  (let* ((start (edit-position last)) (end (edit-end last))
         (from (edit-position next)) (to (+ from (length (edit-removed next)))))
    (make-edit :kind (edit-kind last) :position (min start from)
               :removed (concatenate 'string
                                     (subseq (edit-removed next) 0 (max 0 (- start from)))
                                     (edit-removed last)
                                     (subseq (edit-removed next)
                                             (- (length (edit-removed next)) (max 0 (- to end)))))
               :inserted (concatenate 'string
                                      (subseq (edit-inserted last) 0 (max 0 (- from start)))
                                      (edit-inserted next)
                                      (subseq (edit-inserted last)
                                              (max 0 (- (min to end) start))))
               :anchor-before (edit-anchor-before last) :caret-before (edit-caret-before last)
               :anchor-after (edit-anchor-after next) :caret-after (edit-caret-after next))))

;;; ---- the history ----

(defun hold-history (history)
  "Forget the oldest edits when there are too many; the newest always stays."
  (loop for (edit . older) on (history-undos history)
        for count from 1
        sum (edit-size edit) into size
        while (or (= count 1) (and (<= count +kept-records+) (<= size +kept-characters+)))
        collect edit into kept
        finally (setf (history-undos history) kept)))

(defun add-edit (history edit)
  "EDIT was made: it can be undone, and nothing can be redone."
  (let ((last (first (history-undos history))))
    (setf (history-redos history) '())
    (if (and last (history-open history) (one-run-p last edit))
        (setf (first (history-undos history)) (joined last edit))
        (push edit (history-undos history)))
    (setf (history-open history) t)
    (hold-history history)))

(defun undo-edit (history text)
  "TEXT without the last edit, the anchor and the caret, three values, or NIL."
  (let ((edit (pop (history-undos history))))
    (when edit
      (push edit (history-redos history))
      (setf (history-open history) nil)
      (values (text-before edit text) (edit-anchor-before edit) (edit-caret-before edit)))))

(defun redo-edit (history text)
  "TEXT with the edit undone last, the anchor and the caret, three values, or NIL."
  (let ((edit (pop (history-redos history))))
    (when edit
      (push edit (history-undos history))
      (setf (history-open history) nil)
      (values (text-after edit text) (edit-anchor-after edit) (edit-caret-after edit)))))

(defun amend-history (history old new anchor caret)
  "NEW took the place of OLD, the text shown, as a part of the last edit, undo or redo: the edits
on both sides of it are made again. One that changes nothing any more goes."
  (flet ((again (edits before after anchor-before caret-before anchor-after caret-after)
           (let ((edit (edit-between (edit-kind (first edits)) before after
                                     anchor-before caret-before anchor-after caret-after
                                     (edit-choice (first edits)))))
             (if edit (cons edit (rest edits)) (rest edits)))))
    (let ((undo (first (history-undos history))) (redo (first (history-redos history))))
      (when undo
        (setf (history-undos history)
              (again (history-undos history) (text-before undo old) new
                     (edit-anchor-before undo) (edit-caret-before undo) anchor caret)))
      (when redo
        (setf (history-redos history)
              (again (history-redos history) new (text-after redo old)
                     anchor caret (edit-anchor-after redo) (edit-caret-after redo))))
      (hold-history history))))
