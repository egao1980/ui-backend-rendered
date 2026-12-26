(in-package #:ui-backend-rendered/tests)

;;; A field below a secret container is as secret as one that is marked itself, and one whose
;;; container is marked later becomes a secret then.

(defparameter +inside+ '("main" "box" "x"))

(defun start-inside (kind text &rest options)
  "A field of KIND with TEXT in a container that is secret while the model's :SECRET says so, over
a button; the focus on it and the caret at its start. An open field of its own is below."
  (let ((run (apply #'start-nodes
                    (lambda (model)
                      (list (ui:stack (list (text-node kind model)) :key "box"
                                      :a11y (when (getf model :secret) '(:secret t)))
                            (ui:button "Press" :key "b")
                            (ui:text-input "Open" :key "y" :value (getf model :y)
                                                  :on-change '(:set :y))))
                    (list :v text :y "" :secret t) options)))
    (focus run +inside+)
    (press run "Ctrl+Home")
    run))

(defun restored (run key-path)
  (assoc key-path (ui:ui-restoration run :display) :test #'equal))

(deftest-parametrize a-field-inside-is-told-nowhere
    ((kind) (:text-input) (:textarea) (:number-input) (:combobox))
  (let* ((host (core:make-recording-host)) (run (start-inside kind "hunter2" :host host)))
    (flet ((check (when)
             (testing when
               (flet ((quiet (what object)
                        (ok (not (tells-p object "hunter" "swordfish" "geheim")) what)))
                 (quiet "the picture" (picture run))
                 (quiet "a capture" (core:rendered-draw-list run nil t))
                 (quiet "the tree" (ui:ui-tree :run run))
                 (quiet "the layout" (core:rendered-layout-report run))
                 (quiet "the composition" (core:rendered-composition run))
                 (quiet "the restoration record" (ui:ui-restoration run :display))
                 (quiet "the host's calls" (core:recording-host-calls host))
                 (quiet "an explanation"
                        (core:rendered-explain run '(:key :chord "Ctrl+z")))))))
      (press run "Ctrl+End")
      (play run '(:type " swordfish"))
      (check "typed")
      (press run "Ctrl+a" "Ctrl+c" "Ctrl+x" "Ctrl+Insert" "Shift+Delete")
      (check "copied and cut")
      (ok (null (core:host-clipboard-text host)))
      (ok (equal (core:rendered-undo-counts run +inside+) '(0 . 0)))
      (ok (equal (second (first (calls-of host :text-input))) :password))
      (compose run "geheim" 2 3)
      (check "composed")
      (let ((composition (core:rendered-composition run)))
        (ok (equal composition
                   (list :key-path +inside+ :text :redacted :start nil :length nil))))
      (focus run '("main" "b"))
      (check "left")
      (ok (null (restored run +inside+))))))

(deftest a-chooser-in-a-secret-window
  ;; it stands only in a window itself
  (let* ((host (core:make-recording-host))
         (run (start (program (lambda (model)
                                (ui:window (list (text-node :file-chooser model))
                                           :key "main" :title "T" :a11y '(:secret t)))
                              :init '(:v "hunter2") :update #'set-update)
                     :host host)))
    (focus run +field+)
    (press run "End")
    (play run '(:type " swordfish"))
    (press run "Ctrl+a" "Ctrl+c" "Ctrl+x")
    (dolist (object (list (picture run) (core:rendered-draw-list run nil t) (ui:ui-tree :run run)
                          (ui:ui-restoration run :display) (core:recording-host-calls host)))
      (ok (not (tells-p object "hunter" "swordfish"))))
    (ok (null (core:host-clipboard-text host)))
    (ok (equal (undo-counts run) '(0 . 0)))
    (ok (equal (second (first (calls-of host :text-input))) :password))))

(deftest-parametrize words-of-a-field-inside
    ((chord start state)
     ("Ctrl+ArrowRight" 0 '(10 . 10)) ("Ctrl+Shift+ArrowLeft" 5 '(5 . 0)))
  (let ((run (start-inside :text-input "one two 3.")))
    (loop repeat start do (press run "ArrowRight"))
    (press run chord)
    (ok (equal (core:rendered-text-selection run +inside+) state))))

(deftest a-field-inside-goes-from-left-to-right
  (let ((run (start-inside :text-input (string-of 1488 1489 #\e 769)
                           :measurer (make-instance 'bidi-measurer))))
    (dolist (index '(1 2 3 4))
      (press run "ArrowRight")
      (ok (equal (core:rendered-text-selection run +inside+) (cons index index))
          "a character a step"))))

(deftest a-capture-knows-of-no-typing-inside
  (let* ((run (start-inside :textarea "")) (capture (core:rendered-draw-list run nil t)))
    (flet ((same (when) (ok (equal capture (core:rendered-draw-list run nil t)) when)))
      (play run '(:type "hunter2") "Enter" "Enter" "Enter" "Enter" "Enter" "Enter" '(:type "a"))
      (same "typed and scrolled")
      (press run "Ctrl+Shift+Home")
      (same "selected")
      (compose run "geheim" 1 2)
      (same "composed"))))

(deftest an-open-field-beside-a-secret-is-captured-as-it-is
  (let ((run (start-inside :text-input "hunter2")) (seen '()))
    (flet ((new (when)
             (let ((capture (core:rendered-draw-list run nil t)))
               (ok (not (tells-p capture "hunter")))
               (ok (not (member capture seen :test #'equal)) when)
               (push capture seen)
               capture)))
      (focus run '("main" "y"))
      (new "empty")
      (play run '(:type "plain"))
      (new "the caret at the end")
      (press run "Home")
      (new "the caret at the start")
      (press run "Shift+End")
      (new "the selection")
      (press run "End")
      (compose run "abc" 1)
      (ok (tells-p (new "what is composed") "plainabc"))
      (ok (equal (getf (core:rendered-composition run) :text) "abc") "and stays as it was"))))

;;; ---- a container that is marked later ----

(defun start-open (text &rest options)
  "As START-INSIDE, but nothing is secret yet."
  (let ((run (apply #'start-inside :text-input text options)))
    (set-model run :secret nil)
    run))

(deftest a-field-becomes-secret-through-its-container
  (let* ((host (core:make-recording-host)) (run (start-open "" :host host)))
    (play run '(:type "hunter2"))
    (ok (equal (core:rendered-undo-counts run +inside+) '(1 . 0)))
    (press run "Shift+Home")
    (focus run '("main" "b"))
    (ok (equal (rest (restored run +inside+)) '(:caret 0 :selection (7 0))))
    (focus run +inside+)
    (set-model run :secret t)
    (ok (null (rest (restored run +inside+))) "where the caret was is forgotten")
    (press run "Ctrl+c")
    (ok (null (core:host-clipboard-text host)))
    ;; nobody asks for the records in between
    (set-model run :secret nil)
    (ok (null (press run "Ctrl+z")) "the records are forgotten")
    (ok (equal (core:rendered-undo-counts run +inside+) '(0 . 0)))
    (ok (equal (mapcar #'second (calls-of host :text-input))
               '(:password :text nil :text :password :text))
        "the host is told each time")))

(deftest-parametrize no-record-brings-a-secret-back
    ((marked) (:container) (:field))
  (flet ((mark (model which)
           (when (and (getf model :secret) (eq marked which)) '(:secret t))))
    (let ((run (start-nodes (lambda (model)
                              (list (ui:stack (list (text-node :text-input model
                                                               :a11y (mark model :field)))
                                              :key "box" :a11y (mark model :container))))
                            '(:v "hunter2" :secret t))))
      (focus run +inside+)
      (press run "End")
      ;; the mark goes and another text comes in one commit
      (ui:ui-send '(:set :secret nil) run)
      (ui:ui-send '(:set :v "plain") run)
      (ui:ui-run-step run)
      (ok (equal (core:rendered-undo-counts run +inside+) '(0 . 0)))
      (ok (null (press run "Ctrl+z")))
      (ok (equal (core:rendered-text-selection run +inside+) '(0 . 0))
          "at the start: where it was tells a length")
      (play run '(:type "er"))
      (ok (equal (core:rendered-undo-counts run +inside+) '(1 . 0)) "and it has records again"))))

(deftest a-composition-becomes-secret
  (let* ((host (core:make-recording-host)) (run (start-open "ab" :host host)))
    (compose run "geheim" 1 2)
    (ok (equal (getf (core:rendered-composition run) :text) "geheim"))
    (set-model run :secret t)
    ;; as what else the field kept; what is composed from now on is a secret's
    (ok (null (core:rendered-composition run)))
    (ok (= 1 (length (calls-of host :cancel-composition))))
    (compose run "geheim" 1 2)
    (ok (eq (getf (core:rendered-composition run) :text) :redacted))
    (ok (not (tells-p (picture run) "geheim")))
    (ok (not (tells-p (core:rendered-draw-list run nil t) "geheim")))
    (ok (eq (second (first (last (calls-of host :text-input)))) :password))))

(deftest a-view-that-takes-over-a-secret
  (let ((run (start-on (make-backend)
                       (window-of (ui:stack (list (text-node :text-input '(:v "hunter2")))
                                            :key "box" :a11y '(:secret t)))
                       :restoration `((:display (,+inside+ :caret 4 :selection (1 4)))))))
    (ok (equal (core:rendered-text-selection run +inside+) '(0 . 0)))))
