(in-package #:ui-backend-rendered)

;;; What is secret, and what a capture shows of it (#6).
;;;
;;; A node is secret when it, or a node above it, is marked :A11Y (:SECRET T); the run says
;;; so (UI:UI-NODE-SECRECY). On the screen the widgets put marks for the text a node shows or
;;; holds, and the person keeps the labels. A capture is read by agents: it is laid out and
;;; drawn from copies of the natives, which hold what an agent is told (UI:UI-TOLD-PROP) and
;;; the same few marks for everything else, so no size and no place tells a length. The
;;; screen's own natives are not touched.

(defun note-secrecy (backend)
  "Ask the run again which natives are secret, after a mark or a place in the tree changed. A text
field whose mark came or went forgets what it had."
  (let ((shared (stage-shared (backend-stage backend))) (run (backend-run backend)) (any nil)
        (drop '()))
    (when (shared-secrecy-stale-p shared)
      (dolist (root (shared-roots shared))
        (with-stage (backend (stage-of backend root))
          (let* ((stage (backend-stage backend)) (composition (stage-composition stage)))
            (walk (lambda (native)
                    (let ((secrecy (ui:ui-node-secrecy run (native-handle native)))
                          (before (native-secrecy native)))
                      (when secrecy (setf any t))
                      (unless (eq secrecy before)
                        (setf (native-secrecy native) secrecy)
                        (changed backend native)
                        (when (and (member (native-kind native) +text-kinds+)
                                   (not (and secrecy before)))
                          (forget-field backend native)
                          (when (and composition (eq native (composition-native composition)))
                            (push stage drop))))))
                  root))))
      (setf (shared-secret-p shared) any
            (shared-secrecy-stale-p shared) nil)
      ;; last: this one calls the host, which may fail
      (dolist (stage drop)
        (with-stage (backend stage) (drop-composition backend))))))

;;; ---- what a capture has in place of a prop ----

(defparameter +placing-props+
  '((:gap . (member :none :s :m :l)) (:columns . integer) (:rows . integer)
    (:width . real) (:height . real) (:min-width . real) (:min-height . real)
    (:position . real) (:ordered . (eql t)) (:anchor . t))
  "The props that say where a node stands and hold no text, each with the type of what it says.
An :ANCHOR is a key, and keys are public.")

(defparameter +choice-props+
  '(:value :selected :active :sort :page :page-count :min :max :step :kind
    :name :source :series :x-axis :y-axis :draw-list :pointer-rate)
  "The hidden props a capture draws nothing for, not even that there is something: what was
chosen or typed (a field has its marks anyway), and what picks a picture.")

(defun marked-value (name value)
  "VALUE of the hidden prop NAME with marks for its texts. One entry stands for all of a list."
  (if (consp value)
      (case name
        ((:options :pairs) (list (cons +marks+ +marks+)))
        (:tabs (list (cons (option-key (first value)) +marks+)))
        (:buttons (list (list +marks+)))
        (:columns (list (list :header +marks+)))
        (:rows (list (list +marks+ +marks+)))
        (t +marks+))
      +marks+))

(defun told-props (run native)
  "The props of the secret NATIVE as a capture draws them."
  (loop with kind = (native-kind native)
        for (name . value) in (native-props native)
        for told = (ui:ui-told-prop run (native-handle native) name value)
        for placing = (assoc name +placing-props+)
        if (eq name :a11y)
          collect (cons name '(:secret t))
        else if (or (not (eq told :redacted))
                    (and placing value (typep value (cdr placing))))
          collect (cons name value)
        ;; neither on nor off
        else if (eq name :checked)
          collect (cons name (when (member kind '(:checkbox :switch)) :mixed))
        else if (not (or (member name +choice-props+)
                         (and (eq kind :combobox) (eq name :text))))
          collect (cons name (marked-value name value))))

(defun frame-props (native props)
  "PROPS, those of the frame that stands for the secret picture NATIVE, with the size it has in the
window: what is around it stays where it is."
  (if (native-rectangle native)
      (destructuring-bind (width height) (cddr (native-rectangle native))
        (list* (cons :alt +marks+) (cons :width width) (cons :height height)
               (remove-if (lambda (prop) (member (car prop) '(:width :height))) props)))
      (acons :alt +marks+ props)))

;;; ---- the copy ----

(defun told-native (run native)
  "A copy of NATIVE for a capture, with no parent and no children yet."
  (let* ((secret (native-secrecy native)) (kind (native-kind native))
         (props (if secret (told-props run native) (native-props native)))
         (framed-p (and secret (member kind '(:chart :drawing-view)))))
    (make-native :handle (native-handle native)
                 :class (native-class native)
                 ;; an empty frame of its size stands for a chart and for a drawing
                 :kind (if framed-p :image kind)
                 :props (if framed-p (frame-props native props) props)
                 :secrecy secret
                 :tick (native-tick native)
                 ;; where the user is in a list or a text is about what is in it
                 :view (cond ((not secret) (copy-list (native-view native)))
                             ((and (native-viewport-path native) (view native :scroll))
                              (list :scroll (view native :scroll)))))))

(defun told-stage (backend)
  "A copy of the stage for a capture, not laid out. What is composed in a secret stays out of it."
  (let* ((stage (backend-stage backend)) (run (backend-run backend))
         (shared (make-instance 'shared :many (stage-many-p stage)))
         (natives (shared-natives shared)) (composition (stage-composition stage)))
    (labels ((copy (native)
               (and native
                    (let ((handle (native-handle native)))
                      (or (gethash handle natives)
                          (setf (gethash handle natives) (told-native run native))))))
             (copy-hit (hit)
               (and hit (hit-native hit) (null (native-secrecy (hit-native hit)))
                    (make-hit (copy (hit-native hit)) (hit-part hit) (hit-index hit)
                              (hit-x hit) (hit-y hit) (hit-modifiers hit)))))
      (walk-stage (lambda (native)
                    (let ((copy (copy native)))
                      (setf (native-parent copy) (copy (native-parent native))
                            (native-children copy) (mapcar #'copy (native-children native)))))
                  stage)
      (setf (shared-roots shared)
            (cond ((not (stage-many-p stage)) (mapcar #'copy (stage-roots stage)))
                  ((stage-root stage) (list (copy (stage-root stage))))))
      (let ((told (make-instance 'stage :shared shared :root (copy (stage-root stage))
                                        :width (stage-width stage) :height (stage-height stage)
                                        :scale (stage-scale stage)
                                        :context (stage-context stage)
                                        :program (stage-program stage))))
        (setf (stage-capture-p told) t
              (stage-window told) (copy (stage-window stage))
              (stage-focus told) (copy (stage-focus stage))
              (stage-focus-shown-p told) (stage-focus-shown-p stage)
              (stage-hover told) (copy-hit (stage-hover stage))
              (stage-pressed told) (copy-hit (stage-pressed stage))
              (stage-open-menu told) (copy (stage-open-menu stage))
              (stage-menu-anchor told) (copy (stage-menu-anchor stage))
              (stage-open-list told) (copy (stage-open-list stage))
              (stage-tooltip told) (copy (stage-tooltip stage)))
        (when (and composition (null (native-secrecy (composition-native composition))))
          (setf (stage-composition told)
                (make-composition :native (copy (composition-native composition))
                                  :text (composition-text composition)
                                  :start (composition-start composition)
                                  :length (composition-length composition))))
        told))))

(defun captured (entry)
  "ENTRY as a capture draws it: of a secret without the caret and the selection."
  (if (native-secrecy (entry-native entry))
      (make-entry (entry-native entry) (entry-layer entry) (entry-rectangle entry)
                  (entry-clip entry)
                  (list* :capture t
                         (loop for (name state) on (entry-states entry) by #'cddr
                               unless (member name '(:caret :lean :selection))
                                 append (list name state)))
                  (entry-tick entry) (entry-context entry) (entry-ink entry))
      entry))

(defun call-as-captured (backend function)
  "What FUNCTION answers while the stage of BACKEND is as a capture shows it. The stage itself
serves when nothing in it is secret."
  (let ((stage (backend-stage backend)))
    (if (not (stage-secret-p stage))
        (funcall function)
        (unwind-protect
             (progn
               (setf (backend-stage backend) (told-stage backend))
               (arrange-window backend)
               (setf (stage-entries (backend-stage backend))
                     (mapcar #'captured (make-entries backend)))
               (funcall function))
          (setf (backend-stage backend) stage)))))
