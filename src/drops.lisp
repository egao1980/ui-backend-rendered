(in-package #:ui-backend-rendered)

;;; What a person drops from the desktop: files on the window, a text in a field.

(defvar *dropped* nil
  "The paths or the text of the drop being handled.")

(define-action (:drop-files) (backend native hit)
  (send backend native :drop *dropped*))

(define-action (:drop-text) (backend native hit)
  ;; a click there, and one text
  (let ((stage (backend-stage backend)))
    (when (stage-composition stage)
      (end-composition backend)
      (arrange-window backend))
    (act :caret backend native hit)
    (release stage)
    (set-focus backend native nil)
    (enter-text backend native *dropped* :paste)))

(defun files-facts (paths)
  (when paths (list (list :files-dropped 1))))

(defun text-facts (backend x y text)
  (unless (string= text "")
    (pointer-facts backend :drop-text (find-hit backend x y))))

(defmethod handle-event ((name (eql :drop-files)) backend &key paths &allow-other-keys)
  (let ((*dropped* paths))
    (perform backend (judge backend (files-facts paths)) nil)))

(defmethod handle-event ((name (eql :drop-text)) backend &key x y text)
  (let ((*dropped* text))
    (perform backend (judge backend (text-facts backend x y text)) (find-hit backend x y))))
