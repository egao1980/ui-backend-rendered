(in-package #:ui-backend-rendered/tests)

;;; What a second review found: a mark that comes or goes, a host call that fails, a window that
;;; closes while something is composed.

(defun start-marked (kind marked text secret &rest options)
  "A run and the path of a field of KIND in a container, over a button; the mark is on the MARKED of
them, :FIELD or :CONTAINER, while the model's :SECRET says so. The focus is on the field, the caret
at its end. The container is a box, or the window for a file chooser, which stands nowhere else."
  (flet ((mark (model which)
           (when (and (getf model :secret) (eq marked which)) '(:secret t))))
    (let* ((chooser-p (eq kind :file-chooser)) (path (if chooser-p +field+ +inside+))
           (run (apply #'start
                       (program (lambda (model)
                                  (let ((field (text-node kind model :a11y (mark model :field)))
                                        (button (ui:button "Press" :key "b")))
                                    (ui:window (list (if chooser-p
                                                         field
                                                         (ui:stack (list field) :key "box"
                                                                                :a11y (mark model :container)))
                                                     button)
                                               :key "main" :title "T"
                                               :a11y (when chooser-p (mark model :container)))))
                                :init (list :v text :secret secret) :update #'set-update)
                       options)))
      (focus run path)
      (press run "Ctrl+End")
      (values run path))))

(defun mark-with (run secret &optional (text nil text-p))
  "The mark changes, and with it the text the program gives, in one commit."
  (ui:ui-send (list :set :secret secret) run)
  (when text-p (ui:ui-send (list :set :v text) run))
  (ui:ui-run-step run))

(defun told-in-a-capture-p (run string)
  (tells-p (core:rendered-draw-list run nil t) string))

;;; ---- the mark goes ----

(deftest-parametrize a-composition-goes-with-the-mark
    ((kind marked) :ids ("text-input" "textarea" "number-input" "combobox" "file-chooser"
                         "text-input in a box" "textarea in a box" "number-input in a box"
                         "combobox in a box" "file-chooser in a box")
     (:text-input :field) (:textarea :field) (:number-input :field) (:combobox :field)
     (:file-chooser :field)
     (:text-input :container) (:textarea :container) (:number-input :container)
     (:combobox :container) (:file-chooser :container))
  (dolist (text '("plain" nil))
    (let* ((host (core:make-recording-host))
           (run (start-marked kind marked "12" t :host host)))
      (compose run "geheim" 1 2)
      (if text (mark-with run nil text) (mark-with run nil))
      (ok (null (core:rendered-composition run)))
      (ok (not (told-in-a-capture-p run "geheim")))
      (ok (not (tells-p (picture run) "geheim")))
      (ok (= 1 (length (calls-of host :cancel-composition))) "the input method forgets it too")
      (ok (null (press run "Tab")) "nothing was entered")
      (ok (not (told-in-a-capture-p run "geheim"))))))

(deftest-parametrize a-typed-path-goes-with-the-mark
    ((marked before) (:field t) (:container t) (:field nil) (:container nil))
  ;; either way, with another directory and with the same
  (dolist (directory '("/open" nil))
    (let ((run (start-marked :file-chooser marked "/s" before)))
      (input run :text :text "/hunter2")
      (if directory (mark-with run (not before) directory) (mark-with run (not before)))
      (ok (not (told-in-a-capture-p run "hunter")))
      (unless before (mark-with run nil))
      (ok (not (told-in-a-capture-p run "hunter")))
      (ok (member (or directory "/s") (texts (picture run)) :test #'equal)))))

(deftest-parametrize a-typed-text-goes-with-the-mark
    ((title options) ("ignored" '(:on-search :ignored)) ("nobody searches" ()))
  (testing title
    (dolist (before '(t nil))
      (let ((run (start-nodes (lambda (model)
                                (list (apply #'ui:combobox "t" (list (ui:option "Oslo" :key "oslo"))
                                             :key "x" :a11y (when (getf model :secret) '(:secret t))
                                             options)))
                              (list :secret before))))
        (focus run +field+)
        (type-in run "hunter2")
        (set-model run :secret (not before))
        (set-model run :secret nil)
        (ok (not (told-in-a-capture-p run "hunter")))))))

(deftest-parametrize no-place-tells-the-length-of-what-was-secret
    ((kind) (:text-input) (:textarea) (:combobox))
  (flet ((after (text)
           (multiple-value-bind (run path) (start-marked kind :field text t)
             (press run "Shift+ArrowLeft")
             (mark-with run nil "a new and open text, longer")
             (let ((selection (core:rendered-text-selection run path))
                   (capture (core:rendered-draw-list run nil t)))
               (focus run '("main" "b"))
               (list selection (restored run path) (core:rendered-scroll run path) capture)))))
    (let ((short (after "abc"))
          (long (after "hunter2 and a good deal more than fits in a line of it")))
      (ok (equal (first short) '(0 . 0)))
      (ok (equal short long)))))

;;; ---- a host call that fails ----

(defclass failing-host (core:recording-host)
  ((to-fail :initform '() :accessor to-fail :documentation "The calls that fail, once each.")))

(define-condition host-failure (error) ())

(defun fail-once (host call)
  (when (member call (to-fail host))
    (setf (to-fail host) (remove call (to-fail host)))
    (error 'host-failure)))

(defmethod core:host-set-text-input :before ((host failing-host) type &key multiline)
  (declare (ignore type multiline))
  (fail-once host :text-input))

(defmethod core:host-place-input-method :before ((host failing-host) x y width height)
  (declare (ignore x y width height))
  (fail-once host :input-method))

(defmethod core:host-cancel-composition :before ((host failing-host))
  (fail-once host :cancel))

(defmethod core:host-set-cursor :before ((host failing-host) shape)
  (declare (ignore shape))
  (fail-once host :cursor))

(defun make-failing-host ()
  (change-class (core:make-recording-host) 'failing-host))

(defun start-two-fields (host)
  (start-nodes (lambda (model)
                 (list (text-node :text-input model)
                       (ui:text-input "Code" :key "code" :value (getf model :code)
                                             :on-change '(:set :code) :a11y '(:secret t))))
               '(:v "ab" :code "") :host host))

(deftest a-failed-text-input-is-told-again
  (let* ((host (make-failing-host)) (run (start-two-fields host)))
    (focus run +field+)
    (setf (to-fail host) '(:text-input))
    (ok (signals (press run "Tab") 'host-failure))
    (ok (equal (second (first (last (calls-of host :text-input)))) :text))
    (input run :pointer-leave)
    (ok (equal (second (first (last (calls-of host :text-input)))) :password))
    (let ((count (length (calls-of host :text-input))))
      (input run :pointer-leave)
      (ok (= count (length (calls-of host :text-input))) "and then no more"))))

(deftest a-failed-place-is-told-again
  (let* ((host (make-failing-host)) (run (start-two-fields host)))
    (focus run +field+)
    (press run "Home")
    (core:reset-recording-host host)
    (setf (to-fail host) '(:input-method))
    (ok (signals (press run "End") 'host-failure))
    (ok (null (calls-of host :input-method)))
    (input run :pointer-leave)
    (ok (= 1 (length (calls-of host :input-method))))))

(deftest a-failed-cursor-is-told-again
  (let* ((host (make-failing-host)) (run (start-two-fields host)))
    (setf (to-fail host) '(:cursor))
    (multiple-value-bind (x y) (centre run +field+ :control)
      (ok (signals (input run :pointer-move :x x :y y) 'host-failure))
      (input run :pointer-leave)
      (input run :pointer-move :x x :y y))
    (ok (equal (calls-of host :cursor) '((:cursor :text))))))

(deftest a-failed-cancel-loses-nothing
  (let* ((host (make-failing-host)) (run (start-two-fields host)))
    (focus run +field+)
    (press run "End")
    (compose run "xyz")
    (setf (to-fail host) '(:cancel))
    (ok (signals (click run '("main" "code") :part :control) 'host-failure))
    (ui:ui-run-step run)
    (ok (equal (shown-text run) "abxyz"))
    (ok (null (core:rendered-composition run)))
    (input run :pointer-leave)
    (ok (= 1 (length (calls-of host :cancel-composition))) "made again")
    (ok (equal (shown-text run) "abxyz") "entered once")))

;;; ---- the window closes ----

(deftest a-window-that-closes-enters-what-is-composed
  (let ((run (start (program (lambda (model)
                               (ui:window (list (text-node :text-input model))
                                          :key "main" :title "T" :on-close :closed))
                             :init '(:v "ab")
                             :update (lambda (model message)
                                       (if (eq message :closed) model (set-update model message)))))))
    (focus run +field+)
    (press run "End")
    (compose run "cd")
    (ok (equal (input run :close) '((("main" "x") :change "abcd") (("main") :close))))
    (ok (null (core:rendered-composition run)))))

;;; ---- the program's next word ----

(deftest-parametrize the-program-s-next-word-shows-after-typing
    ((title options)
     ("the search is ignored" '(:on-search :ignored)) ("nobody searches" ())
     ("free text that nobody hears" '(:free t)))
  (testing title
    (flet ((begin (key)
             (let ((run (start-nodes
                         (lambda (model)
                           (list (apply #'ui:combobox "t" (list (ui:option "Apple" :key "apple")
                                                                (ui:option "Pear" :key "pear"))
                                        :key "x" :value (getf model :val) :text (getf model :v)
                                        options)))
                         '(:val "apple" :v nil))))
               (focus run +field+)
               (press run "End")
               (type-in run "hunter2")
               (ok (equal (shown-in run) "Applehunter2"))
               (set-model run (first key) (second key))
               run)))
      (ok (equal (shown-in (begin '(:val "pear"))) "Pear"))
      (ok (equal (shown-in (begin '(:v "told"))) "told")))))
