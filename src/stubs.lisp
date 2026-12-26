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

(defmacro define-stub-generic (name lambda-list)
  "NAME as a generic function whose default method signals \"not implemented\"."
  `(defgeneric ,name ,lambda-list
     (:method ,lambda-list
       (declare (ignore ,@(set-difference lambda-list lambda-list-keywords)))
       (not-implemented ',name))))

;;; the backend

(defclass rendered-backend (ui:ui-backend) ())

(define-stub make-rendered-backend
    (&key host measurer theme scheme scale width height rules clock images))
(define-stub rendered-backend-host (backend))
(define-stub rendered-backend-measurer (backend))
(define-stub rendered-backend-theme (backend))
(define-stub rendered-backend-scheme (backend))
(define-stub rendered-backend-scale (backend))
(define-stub rendered-backend-width (backend))
(define-stub rendered-backend-height (backend))
(define-stub rendered-backend-rules (backend))

;;; the host

(defclass rendered-host () ())
(defclass recording-host (rendered-host) ())

(define-stub-generic host-capabilities (host))
(define-stub-generic host-request-redraw (host x y width height))
(define-stub-generic host-set-cursor (host shape))
(define-stub-generic host-clipboard-text (host))
(defgeneric (setf host-clipboard-text) (text host)
  (:method (text host)
    (declare (ignore text host))
    (not-implemented '(setf host-clipboard-text))))
(define-stub-generic host-scale-factor (host))
(define-stub-generic host-appearance (host))
(define-stub-generic host-theme (host))
(define-stub-generic host-place-input-method (host x y width height))
(define-stub make-recording-host (&key scale appearance theme))
(define-stub recording-host-calls (host))
(define-stub reset-recording-host (host))

;;; a run

(define-stub rendered-input (run event))
(define-stub rendered-explain (run event))
(define-stub rendered-draw-list (run &optional window))
(define-stub rendered-damage (run))
(define-stub rendered-counts (run))
(define-stub rendered-rectangle (run key-path &optional part index))
(define-stub rendered-node-at (run x y))
(define-stub rendered-window (run))
(define-stub rendered-surface (run))
(define-stub rendered-focus (run))
(define-stub rendered-focus-order (run))
(define-stub rendered-hover (run))
(define-stub rendered-cursor (run))
(define-stub rendered-text-selection (run key-path))
(define-stub rendered-scroll (run key-path))
(define-stub rendered-layout-report (run))
(define-stub rendered-snapshot (run))

;;; one widget

(defclass draw-context () ())

(define-stub make-draw-context (&key theme scheme measurer scale images))
(define-stub draw-context-theme (context))
(define-stub draw-context-scheme (context))
(define-stub draw-context-measurer (context))
(define-stub draw-context-scale (context))
(define-stub draw-context-images (context))
(define-stub-generic draw-widget (kind props states rectangle context))
(define-stub-generic widget-parts (kind props states rectangle context))
(define-stub-generic widget-size (kind props states context &optional width))
(define-stub widget-theme (kind props states &optional part))
(define-stub widget-kind (class))
