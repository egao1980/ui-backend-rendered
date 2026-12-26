(in-package #:ui-backend-rendered/tests)

;;; What a client is told of a secret: any process of the machine can read the tree.

(defparameter +marks+ (string-of #x2022 #x2022 #x2022 #x2022 #x2022 #x2022 #x2022 #x2022)
  "What ui-protocol tells in place of a text.")

(defparameter +secret-numbers+
  '(:toggled :selected :numeric-value :min-numeric-value :max-numeric-value :numeric-value-step
    :level :position-in-set :size-of-set :row-count :column-count :text-selection :placeholder
    :sort-direction :keyboard-shortcut :url :scroll-x :scroll-x-max :scroll-y :scroll-y-max)
  "What a secret node and those below it never have.")

(defun printed-p (string data)
  "True when STRING is in DATA as it is printed."
  (search string (with-standard-io-syntax (prin1-to-string data))))

(defun below (tree node)
  "NODE and the nodes below it."
  (cons node (loop for child in (children-of tree node) append (below tree child))))

(defun password (text &rest options)
  (apply #'ui:text-input "t" :label "Password" :value text :key "x" :a11y '(:secret t) options))

(defun start-password (text)
  "A run with a secret field, key \"x\", that keeps what is typed, and the focus on it."
  (let ((run (start-model (lambda (model)
                            (text-node :text-input model :label "Password" :a11y '(:secret t)))
                          (list :v text))))
    (focus run +field+)
    run))

;;; ---- every kind ----

(deftest-parametrize a-secret-container-tells-nothing
    ((kind)
     (:text) (:heading) (:link) (:badge) (:code-block) (:button) (:progress) (:icon) (:image)
     (:kv-list) (:table) (:chart) (:listbox) (:tree) (:card) (:fieldset) (:details) (:tabs)
     (:menu-bar) (:alert) (:dialog) (:file-chooser) (:text-input) (:textarea) (:number-input)
     (:slider) (:checkbox) (:switch) (:select-input) (:radio-group) (:combobox))
  (flet ((told (text) (tree (start (inside-secret (telling kind text))))))
    (let* ((tree (told "hunter2")) (other (told *much*))
           (secret (if (placed-p (telling kind "x"))
                       (nodes-of tree)
                       (below tree (third (nodes-of tree))))))
      (ok (null (tree-problems tree)))
      (ok (not (printed-p "hunter" tree)))
      (ok (notany (lambda (node) (some (lambda (name) (says-p node name)) +secret-numbers+)) secret))
      (ok (equal (without '(:bounds) (nested tree)) (without '(:bounds) (nested other)))
          "nor how long it is")
      (unless (placed-p (telling kind "x"))
        (ok (access-node tree :label "Right") "what is beside it stays")
        (ok (access-node tree :label "Below"))))))

(deftest-parametrize a-secret-says-only-what-ui-protocol-tells
    ((kind)
     (:text) (:heading) (:link) (:badge) (:code-block) (:button) (:progress) (:icon) (:image)
     (:kv-list) (:table) (:chart) (:listbox) (:tree) (:card) (:fieldset) (:details) (:tabs)
     (:dialog) (:file-chooser) (:number-input) (:slider) (:checkbox) (:switch) (:select-input)
     (:radio-group) (:combobox) (:text-input) (:textarea))
  ;; marked itself, with no secret above it: of a field its caption is told, of the rest no text
  (let* ((field-p (member kind '(:number-input :slider :checkbox :switch :select-input :combobox
                                 :radio-group :text-input :textarea)))
         (tree (tree (start (window-of (telling kind "hunter2" :a11y '(:secret t))))))
         (nodes (remove (getf tree :root) (nodes-of tree) :key #'first)))
    (ok nodes)
    (ok (null (tree-problems tree)))
    (when field-p
      (ok (equal (said (first nodes) :label) "hunter2") "the caption"))
    (ok (notany (lambda (node)
                  (loop for (name value) on (third node) by #'cddr
                        thereis (and (printed-p "hunter" value) (not (and field-p (eq name :label))))))
                nodes))))

;;; ---- a secret field ----

(deftest a-secret-field
  (let* ((tree (tree (start (window-of (password "hunter2" :placeholder "Yours" :required t)))))
         (node (second (nodes-of tree))))
    (ok (equal (without '(:bounds) (nested tree))
               '(:window (:label "T")
                 (:password-input (:label "Password" :required t :actions (:focus :set-value))))))
    (ok (null (fourth node)))))

(deftest a-secret-field-does-not-tell-what-is-in-it
  (flet ((told (text) (nested (tree (start (window-of (password text)))))))
    (ok (equal (told "") (told "hunter2")))
    (ok (equal (told "x") (told *much*)) "nor by its bounds")))

(deftest what-is-done-in-a-secret-field-is-not-told
  (let* ((run (start-password "hunter2")) (client (make-client run)))
    (dolist (step '("End" "ArrowLeft" "Shift+ArrowLeft" "Ctrl+a" (:type "zq") (:compose "wv")
                    (:compose "")))
      (play run step)
      (ok (null (follow client)) (format nil "nothing of ~S" step)))
    (ok (equal (shown-text run) "zq") "it was done")))

(deftest a-client-writes-into-a-secret-field
  ;; a password manager
  (let* ((run (start-password "old"))
         (answer (ask-node run :set-value :password-input "Password" "hunter2")))
    (ok (eq (first answer) :done))
    (ok (equal (shown-text run) "hunter2"))
    (ok (not (printed-p "hunter" (tree run))))))

;;; ---- others ----

(deftest a-secret-alert-tells-its-buttons
  (let ((tree (tree (start (window-of (ui:alert "hunter2" :title "hunter2" :key "a" :a11y '(:secret t)
                                                          :buttons '(("Yes" . 1) ("No" . 0))))))))
    (ok (equal (names-of tree :button) '("Yes" "No")))
    (ok (not (printed-p "hunter" tree)))))

(deftest a-mark-that-comes-and-goes
  (let* ((run (start-model (lambda (model)
                             (ui:stack (list (ui:text "hunter2" :key "t")) :key "box"
                                       :a11y (when (getf model :secret) '(:secret t))))
                           '()))
         (client (make-client run)))
    (ok (printed-p "hunter2" (client-tree client)))
    (set-model run :secret t)
    (ok (follow client))
    (ok (not (printed-p "hunter2" (client-update client))))
    (ok (not (printed-p "hunter2" (client-tree client))) "and what the client had is replaced")
    (ok (equal (names-of (client-tree client) :label) (list +marks+)))
    (set-model run :secret nil)
    (follow client)
    (ok (printed-p "hunter2" (client-tree client)))))

(deftest a-field-that-becomes-secret
  (let* ((run (start-model (lambda (model)
                             (ui:text-input "t" :label "T" :value "hunter2" :key "x"
                                                :a11y (when (getf model :secret) '(:secret t))))
                           '()))
         (client (make-client run)))
    (ok (equal (run-values (client-tree client)) '("hunter2")))
    (set-model run :secret t)
    (follow client)
    (ok (not (printed-p "hunter2" (client-tree client))))
    (ok (access-node (client-tree client) :password-input "T"))))

(deftest a-refusal-has-no-text-in-it
  (let ((run (start (window-of (password "x")))))
    (dolist (request (list '(:action :set-value :target 2 :data ("hunter2"))
                           '(:action :replace-selected-text :target 2 :data #("hunter2"))
                           '(:action "hunter2" :target 2) '(:action :click :target "hunter2")
                           "hunter2" '(:action :click :target 2 "hunter2" 1)))
      (let ((condition (handler-case (progn (core:rendered-accessibility-act run request) nil)
                         (type-error (condition) condition))))
        (ok condition)
        (ok (not (and condition
                      (or (search "hunter" (princ-to-string condition))
                          (printed-p "hunter" (list (type-error-datum condition)
                                                    (type-error-expected-type condition)))))))))))
