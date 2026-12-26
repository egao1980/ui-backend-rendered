(in-package #:ui-backend-rendered)

;;; Stubs of the slice UI4 (contract: "UI4 contract (text input)"). Each definition here is
;;; replaced by a real one in a file of its own; this file goes away with the last.

(defun not-implemented (what)
  (error "~S is not implemented" what))

;;; ---- the host ----

(defgeneric host-set-text-input (host type &key multiline)
  (:documentation "Text input is wanted from now on: TYPE is :TEXT, :NUMBER or :PASSWORD, or NIL when
no field takes text. MULTILINE is true for a field of several lines.")
  (:method (host type &key multiline)
    (declare (ignore host type multiline))
    (not-implemented 'host-set-text-input)))

(defgeneric host-cancel-composition (host)
  (:documentation "The core ended a composition by itself: the input method is to forget it.")
  (:method (host)
    (declare (ignore host))
    (not-implemented 'host-cancel-composition)))

;;; ---- the readers ----

(defun rendered-caret-rectangle (run key-path)
  "(X Y WIDTH HEIGHT) of the caret of the text field at KEY-PATH in the window, scrolling applied.
NIL when the field shows none or it is clipped away."
  (declare (ignore run key-path))
  (not-implemented 'rendered-caret-rectangle))

(defun rendered-selection-rectangles (run key-path)
  "The rectangles (X Y WIDTH HEIGHT) the selection of the text field at KEY-PATH shows in, top to
bottom and left to right; NIL for none."
  (declare (ignore run key-path))
  (not-implemented 'rendered-selection-rectangles))

(defun rendered-composition (run)
  "What the input method composes now, a plist of :KEY-PATH :TEXT :START :LENGTH, or NIL. :TEXT is
:REDACTED in a secret field."
  (declare (ignore run))
  (not-implemented 'rendered-composition))

(defun rendered-undo-counts (run key-path)
  "(UNDO . REDO), how many edits of the text field at KEY-PATH can be undone and redone. NIL when no
text field is there."
  (declare (ignore run key-path))
  (not-implemented 'rendered-undo-counts))

;;; ---- the actions ----

(define-action (:word-left :word-right :extend-word-left :extend-word-right
                :text-first :text-last :extend-text-first :extend-text-last
                :extend-up :extend-down
                :caret-page-up :caret-page-down :extend-page-up :extend-page-down
                :paste :undo :redo :input-method)
    (backend native hit)
  (not-implemented action))

(define-action (:cut) (backend native hit)
  ;; a secret is never taken out
  (unless (secret-p (props-of backend native))
    (not-implemented action)))
