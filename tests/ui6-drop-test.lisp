(in-package #:ui-backend-rendered/tests)

;;; What a person drops from the desktop. Drag and drop inside the window: surface-test,
;;; input-test.

(defun drop-program (&key (on-drop :dropped) dialog)
  "A window with a field, one that is read only and a button."
  (program (lambda (model)
             (ui:window (list* (ui:text-input "f" :key "f" :value (getf model :v "abc")
                                                  :on-change '(:set :v))
                               (ui:text-input "r" :key "r" :value "fixed" :read-only t)
                               (ui:button "B" :key "b" :on-click :b)
                               (when dialog
                                 (list (ui:dialog (list (ui:text "d")) :key "d" :title "D"))))
                        :key "main" :title "T" :on-drop on-drop))
           :update #'set-update))

(defun drop-text (run key-path text)
  (multiple-value-bind (x y) (centre run key-path)
    (input run :drop-text :x x :y y :text text)))

(deftest files-go-to-the-window
  (let ((run (start (drop-program))))
    (ok (equal (input run :drop-files :x 5 :y 5 :paths '("C:/a.txt" "C:/b c.txt"))
               '((("main") :drop ("C:/a.txt" "C:/b c.txt")))))
    (ok (equal (program-log (ui:ui-run-program run)) '((:dropped ("C:/a.txt" "C:/b c.txt"))))
        "one message with one list")
    (multiple-value-bind (x y) (centre run '("main" "b"))
      (ok (equal (input run :drop-files :x x :y y :paths '("a")) '((("main") :drop ("a"))))
          "a control under the pointer changes nothing"))
    (ok (equal (core:rendered-focus run) '("main" "f")) "the focus stays where it was")))

(deftest files-nobody-takes
  (ok (null (input (start (drop-program :on-drop nil)) :drop-files :x 5 :y 5 :paths '("a"))))
  (ok (null (input (start (drop-program)) :drop-files :x 5 :y 5 :paths '())))
  (ok (null (input (start (drop-program :dialog t)) :drop-files :x 5 :y 5 :paths '("a")))
      "the window is under a dialog"))

(deftest text-goes-into-the-field-under-it
  ;; as a click there and one text typed
  (let ((run (start (drop-program))) (typed (start (drop-program))) (field '("main" "f")))
    (click typed field)
    (input typed :text :text "xy")
    (ok (drop-text run field "xy"))
    (flet ((state (run)
             (list (core:rendered-focus run) (core:rendered-text-selection run field)
                   (core:rendered-undo-counts run field) (program-log (ui:ui-run-program run)))))
      (ok (equal (state run) (state typed)))
      (ok (equal (program-log (ui:ui-run-program run)) '((:set :v "abcxy")))))
    (press run "Ctrl+z")
    (ok (equal (first (last (program-log (ui:ui-run-program run)))) '(:set :v "abc"))
        "one undo takes it back")))

(deftest text-nobody-takes
  (let ((run (start (drop-program))))
    (ok (null (drop-text run '("main" "r") "xy")) "read only")
    (ok (null (drop-text run '("main" "b") "xy")) "a button is not clicked")
    (ok (null (input run :drop-text :x 399 :y 299 :text "xy")))
    (ok (null (drop-text run '("main" "f") "")) "no text, no message")
    (ok (equal (core:rendered-focus run) '("main" "f")) "the focus stays where it was")
    (ok (null (program-log (ui:ui-run-program run)))))
  (let ((run (start (drop-program :dialog t))))
    (ok (null (drop-text run '("main" "f") "xy")) "under a dialog")))

(deftest a-drop-that-is-none
  (let ((run (start (drop-program))))
    (dolist (event '((:drop-files :x 1 :y 1) (:drop-files :x 1 :y 1 :paths "private")
                     (:drop-files :x 1 :y 1 :paths ("private" 3)) (:drop-text :x 1 :y 1 :text 3)
                     (:drop-text :x "private" :y 1 :text "private")))
      (let ((condition (handler-case (progn (core:rendered-input run event) nil)
                         (type-error (condition) condition))))
        (ok condition)
        (ok (and condition (not (search "private" (princ-to-string condition))))
            "a path and a text are not told")))))
