(in-package #:ui-backend-rendered/tests)

;;; What the core may depend on, and what may not stand in its sources. These cases
;;; hold from the start and must go on holding.

(defun dependency-name (dependency)
  "The system name in an ASDF dependency form, or NIL (a :require)."
  (cond ((atom dependency) (string-downcase dependency))
        ((eq (first dependency) :version) (string-downcase (second dependency)))
        ((eq (first dependency) :feature) (dependency-name (third dependency)))
        (t nil)))

(defun dependencies (name)
  (let ((system (asdf:find-system name nil)))
    (when system
      (remove nil (mapcar #'dependency-name
                          (append (asdf:system-defsystem-depends-on system)
                                  (asdf:system-depends-on system)))))))

(defun closure (name)
  "NAME and every system below it."
  (let ((seen '()))
    (labels ((walk (name)
               (unless (member name seen :test #'string=)
                 (push name seen)
                 (mapc #'walk (dependencies name)))))
      (walk name))
    seen))

(deftest-parametrize no-native-system-below
    ((system)
     ("ui-backend-rendered")
     ("ui-backend-rendered/tests"))
  (let ((below (closure system)))
    (dolist (prefix '("cl-stack-impeller" "cl-stack-sdl3" "canvas-backend-impeller"
                      "ui-backend-iup" "cl-stack-iup"))
      (ok (notany (lambda (name) (eql (search prefix name) 0)) below)
          (format nil "~A does not reach ~A" system prefix)))))

(deftest cffi-comes-with-canvas-protocol-only
  ;; canvas-protocol 0.14.0 itself reaches cffi (mime-protocol, secrets-protocol): that
  ;; is allowed. The core adds no second way.
  (ok (notany (lambda (name) (eql (search "cffi" name) 0))
              (set-difference (closure "ui-backend-rendered")
                              (closure "canvas-protocol") :test #'string=)))
  (dolist (name (dependencies "ui-backend-rendered"))
    (ok (member name '("ui-protocol" "canvas-protocol" "cl-stack-unicode" "ui-layout" "logic-protocol"
                       "logic-backend-datalog" "optimize-protocol"
                       "optimize-backend-cassowary" "theme-protocol")
                :test #'string=)
        (format nil "~A is one of the contract's dependencies" name))))

(defparameter +data-files+ '("rules" "vocabulary" "values")
  "Rules and tables, and the arithmetic of dates and typed numbers: no look in them.")

(defparameter +allowed-numbers+ '(-1 0 1 2 4 1/2 1/4 3/4 100 255 1/100000)
  "0, 1, halves, quarters, the four control heights of a field, percent, the largest
channel, and the weight of the least wish of a row.")

(defun core-sources ()
  (loop for file in (asdf:component-children (asdf:find-system "ui-backend-rendered"))
        collect (cons (asdf:component-name file) (asdf:component-pathname file))))

(defun forms-in (pathname)
  (let ((*package* (find-package '#:ui-backend-rendered))
        (*read-eval* nil))
    (with-open-file (stream pathname :external-format :utf-8)
      (loop for form = (read stream nil stream)
            until (eq form stream)
            collect form))))

(defun atoms-in (form)
  (cond ((consp form) (append (atoms-in (car form)) (atoms-in (cdr form))))
        ((and (vectorp form) (not (stringp form)))
         (loop for item across form append (atoms-in item)))
        (t (list form))))

(deftest no-look-in-the-sources
  (loop for (name . pathname) in (core-sources)
        for atoms = (atoms-in (forms-in pathname))
        unless (member name +data-files+ :test #'string=)
          do (ok (null (set-difference (remove-if-not #'numberp atoms) +allowed-numbers+))
                 (format nil "~A: no number that a theme should have given" name))
             (ok (notany (lambda (atom) (and (stringp atom) (eql (search "#" atom) 0))) atoms)
                 (format nil "~A: no colour written out" name))))

(deftest the-data-files-draw-nothing
  (loop for (name . pathname) in (core-sources)
        when (member name +data-files+ :test #'string=)
          do (ok (notany (lambda (atom)
                           (and (symbolp atom) (symbol-package atom)
                                (eq (symbol-package atom) (find-package '#:canvas-protocol))))
                         (atoms-in (forms-in pathname)))
                 (format nil "~A names nothing of canvas-protocol" name))))
