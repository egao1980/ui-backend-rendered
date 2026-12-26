(in-package #:ui-backend-rendered)

;;; Stubs. Each signals "not implemented"; the solver replaces this file.
;;; The contract gives the meaning of every name.

(define-condition stub-called (error)
  ((name :initarg :name :reader stub-called-name))
  (:documentation "A stub was called. It goes with this file.")
  (:report (lambda (condition stream)
             (format stream "~(~A~): not implemented" (stub-called-name condition)))))

(defun not-implemented (name)
  (error 'stub-called :name name))

(defmacro define-stub (name lambda-list)
  "NAME as a function of LAMBDA-LIST that signals \"not implemented\"."
  `(defun ,name ,lambda-list
     (declare (ignore ,@(loop for item in lambda-list
                              unless (member item lambda-list-keywords)
                                collect (if (consp item) (first item) item))))
     (not-implemented ',name)))

;;; the backend

;;; the host

;;; a run

(define-stub rendered-input (run event))
(define-stub rendered-explain (run event))
(define-stub rendered-node-at (run x y))
(define-stub rendered-surface (run))
(define-stub rendered-focus (run))
(define-stub rendered-focus-order (run))
(define-stub rendered-hover (run))
(define-stub rendered-cursor (run))
(define-stub rendered-text-selection (run key-path))
;;; one widget
