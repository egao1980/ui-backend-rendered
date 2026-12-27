(in-package #:ui-backend-rendered/tests)

;;; What this system promises in a home of its own: nothing of a window system below it, no
;;; library loaded but the ones written here, and an interface a host can read about.

(deftest-parametrize nothing-of-a-window-system-below
    ((system)
     ("ui-backend-rendered")
     ("ui-backend-rendered/tests"))
  (let ((below (closure system)))
    (ok (member "canvas-protocol" below :test #'string=) "the walk goes below the system")
    (dolist (prefix '("cl-stack-impeller" "cl-stack-sdl3" "cl-stack-accesskit"
                      "canvas-backend-impeller" "ui-backend-impeller"
                      "cl-stack-iup" "ui-backend-iup"
                      "cl-stack-webview" "ui-backend-webview"))
      (ok (notany (lambda (name) (eql (search prefix name) 0)) below)
          (format nil "~A does not reach ~A" system prefix)))))

;;; What a process with only this suite in it has loaded. In an image that has loaded something
;;; else beside it, a window for example, the case fails and is right to.

(defparameter +allowed-libraries+
  '("icu" "libicu" "cl_stack_icu" "libcl_stack_icu" ; ICU, through cl-stack-unicode
    "bcrypt")                   ; Windows' random numbers, through canvas-protocol's crypto-protocol
  "What the file name of a loaded library may start with.")

(deftest no-other-library-is-loaded
  (let ((files (loop for library in (cffi:list-foreign-libraries :loaded-only t)
                     collect (file-namestring (cffi:foreign-library-pathname library)))))
    (ok (some (lambda (file) (search "icu" file)) files) "the list has what is loaded")
    (dolist (file files)
      (ok (some (lambda (start) (eql (search start file) 0)) +allowed-libraries+)
          (format nil "~A is one of the allowed libraries" file)))))

(deftest every-export-is-described
  (let ((bare '()))
    (do-external-symbols (symbol '#:ui-backend-rendered)
      (unless (or (documentation symbol 'function)
                  (documentation symbol 'type)
                  (documentation symbol 'variable))
        (push symbol bare)))
    (ok (null bare) "each has a docstring")))
