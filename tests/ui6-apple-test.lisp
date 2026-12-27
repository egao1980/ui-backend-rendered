(in-package #:ui-backend-rendered/tests)

;;; A Mac's keys in a text field: each does what the key beside it does elsewhere.

(defclass mac-host (platform-host) ())

(defmethod core:host-platform ((host mac-host)) :apple)

(defun started-field (class)
  (start-with (make-instance class :scale 1 :appearance :light :theme canvas:*default-theme*
                                   :abilities '())
              (window-of (ui:text-input "f" :key "f" :value "one two three"))))

(defun field-state (run host-calls)
  (list (core:rendered-text-selection run '("main" "f"))
        (core:rendered-undo-counts run '("main" "f"))
        (texts (picture run))
        host-calls))

(defun after-chords (class chords)
  "What a field shows, and the clipboard's calls, after CHORDS on a host of CLASS."
  (let* ((run (started-field class)) (host (core:rendered-backend-host (ui:ui-run-backend run))))
    (apply #'press run chords)
    (field-state run (remove :clipboard (core:recording-host-calls host)
                             :key #'first :test-not #'eq))))

(deftest-parametrize the-keys-of-a-mac
    ((mac other)
     ('("Meta+a") '("Ctrl+a"))
     ('("Meta+a" "Meta+c") '("Ctrl+a" "Ctrl+c"))
     ('("Meta+a" "Meta+x") '("Ctrl+a" "Ctrl+x"))
     ('("Meta+a" "Meta+x" "Meta+z") '("Ctrl+a" "Ctrl+x" "Ctrl+z"))
     ('("Meta+a" "Meta+x" "Meta+z" "Shift+Meta+z") '("Ctrl+a" "Ctrl+x" "Ctrl+z" "Ctrl+Shift+z"))
     ('("Meta+ArrowRight" "Alt+ArrowLeft") '("End" "Ctrl+ArrowLeft"))
     ('("Meta+ArrowRight" "Shift+Alt+ArrowLeft") '("End" "Ctrl+Shift+ArrowLeft"))
     ('("Meta+ArrowRight" "Meta+ArrowLeft" "Alt+ArrowRight") '("End" "Home" "Ctrl+ArrowRight"))
     ('("Meta+ArrowRight" "Shift+Meta+ArrowLeft") '("End" "Shift+Home"))
     ('("Meta+ArrowRight" "Alt+Backspace") '("End" "Ctrl+Backspace")))
  (ok (equal (after-chords 'mac-host mac) (after-chords 'platform-host other)))
  (ok (not (equal (after-chords 'mac-host mac) (after-chords 'mac-host '())))
      "and it does something"))

(deftest the-keys-of-a-mac-are-a-mac-s
  (ok (equal (after-chords 'platform-host '("Meta+a")) (after-chords 'platform-host '()))
      "elsewhere Meta is the system's key"))
