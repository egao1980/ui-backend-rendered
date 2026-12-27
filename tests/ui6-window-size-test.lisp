(in-package #:ui-backend-rendered/tests)

;;; Found with the window half of UI6: the size of one window among several.

(deftest a-size-given-to-one-window-is-not-the-next-one-s
  ;; what a native system does when the program sets the width of a window a person has sized
  (let ((run (start-many)))
    (change run :set :gone "two")
    (core:with-rendered-window (run '("one"))
      (reinitialize-instance (ui:ui-run-backend run) :width 300 :height 200))
    (change run :set :gone nil)
    (flet ((place (key)
             (core:with-rendered-window (run (list key))
               (core:rendered-rectangle run (list key)))))
      (ok (equal (place "one") '(0 0 300 200)))
      (ok (equal (place "two") '(0 0 400 300)) "it starts as the backend was made"))))
