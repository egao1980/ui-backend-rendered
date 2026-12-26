(in-package #:ui-backend-rendered/tests)

;;; Defects a review found, each as the case that showed it.

(defun pick-table (&rest options)
  "A program: a table of three rows whose selection the model holds under :SEL."
  (lambda (model)
    (apply #'people :key "x" :selection-mode :multiple :on-select '(:set :sel)
           (append options (list :selected (getf model :sel))))))

(defun start-model (node init &rest options)
  "A run of one window with the node NODE makes of the model, a plist."
  (apply #'start (program (lambda (model) (ui:window (list (funcall node model))
                                                     :key "main" :title "T"))
                          :init init :update #'set-update)
         options))

;;; ---- the selection of a table ----

(deftest a-table-shows-what-a-click-selects
  (let ((run (start-model (pick-table) '()))
        (reference (start-model (pick-table) '(:sel (0)))))
    (dolist (each (list run reference))
      (click each (of '("x")) :part :row :index 1))
    (ok (equal (picture run) (picture reference)) "with no :SELECTED before")
    (ok (equal (press run "ArrowDown" "Space") '((("main" "x") :select (1 2)))))))

(deftest a-table-keeps-a-selection-of-its-own
  (flet ((table (&rest options)
           (start (window-of (apply #'people :key "x" :selection-mode :multiple
                                    :on-select :s options)))))
    (let ((run (table :initial-selected '(1))))
      (ok (equal (picture run) (picture (table :selected '(1)))) ":INITIAL-SELECTED shows")
      (focus run (of '("x")))
      (ok (equal (press run "Space") '((("main" "x") :select (0 1)))))
      (ok (equal (press run "ArrowDown" "Space") '((("main" "x") :select (0))))))))
