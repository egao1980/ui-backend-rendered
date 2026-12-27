(in-package #:ui-backend-rendered/tests)

;;; The tray: data for a host, and its events back.

(defun tray-program ()
  "A window with a button and a tray with every kind of entry. (:SET KEY VALUE) changes it."
  (program
   (lambda (model)
     (list*
      (ui:window (list (ui:button "B" :key "b" :on-click :b) (ui:text (getf model :text "t")))
                 :key "main" :title "T")
      (unless (getf model :gone)
        (list
         (ui:tray
          :key "tray" :icon "app" :tooltip (getf model :tooltip "Tip") :on-click :tray
          :visible (not (getf model :hidden)) :enabled (not (getf model :off))
          :menu (ui:menu "M"
                         (list (ui:menu-item "Quit" :key "q" :shortcut "Ctrl+q" :on-click :quit-it)
                               (ui:menu-separator :key "s1")
                               (ui:menu-item "Mute" :key "c" :kind :check
                                                    :checked (getf model :mute) :on-click :mute)
                               (ui:menu-item "One" :key "r" :kind :radio :checked t :on-click :one)
                               (ui:menu-item "Not here" :key "h" :visible nil)
                               (ui:menu "More"
                                        (list (ui:menu-item "Off" :key "o" :enabled nil
                                                                  :on-click :off))
                                        :key "sub"))
                         :key "m"))))))
   :update #'set-update))

(defun entry (kind path label &key (enabled t) checked entries)
  (list :key-path path :kind kind :label label :enabled enabled :checked checked :entries entries))

(deftest a-tray-is-accepted
  (let ((backend (make-backend)))
    (ok (ui:backend-supports-p backend 'ui:tray))
    (ok (not (getf (ui:backend-capabilities backend) :tray)) "a plain host shows none"))
  (ok (getf (ui:backend-capabilities (make-backend :host (platform-host :tray))) :tray)))

(deftest a-tray-as-data
  (let ((run (start (tray-program))))
    (ok (equal (core:rendered-trays run)
               (list (list :key-path '("tray") :tooltip "Tip" :icon "app" :enabled t :clickable t
                           :entries
                           (list (entry :button '("tray" "m" "q") "Quit")
                                 (entry :separator '("tray" "m" "s1") nil :enabled nil)
                                 (entry :checkbox '("tray" "m" "c") "Mute")
                                 (entry :checkbox '("tray" "m" "r") "One" :checked t)
                                 (entry :submenu '("tray" "m" "sub") "More"
                                        :entries (list (entry :button '("tray" "m" "sub" "o") "Off"
                                                              :enabled nil))))))))
    (ui:ui-send '(:set :mute t) run)
    (ui:ui-run-step run)
    (ok (getf (third (getf (first (core:rendered-trays run)) :entries)) :checked))
    (ui:ui-send '(:set :off t) run)
    (ui:ui-run-step run)
    (let ((tray (first (core:rendered-trays run))))
      (ok (not (getf tray :enabled)))
      (ok (notany (lambda (entry) (getf entry :enabled)) (getf tray :entries))
          "what is in a disabled tray is disabled"))
    (ui:ui-send '(:set :hidden t) run)
    (ui:ui-run-step run)
    (ok (null (core:rendered-trays run)) "a hidden tray is not shown"))
  (ok (null (core:rendered-trays (start (window-of (ui:text "t")))))))

(deftest a-tray-is-no-part-of-the-window
  (let ((run (start (tray-program))))
    (ok (equal (core:rendered-window run) '("main")))
    (ok (equal (core:rendered-focus-order run) '(("main" "b"))))
    (ok (equal (texts (picture run)) '("B" "t")))
    (ok (null (core:rendered-rectangle run '("tray"))))
    (ok (equal (names-of (tree run) :button) '("B")))
    (ok (= 2 (length (core:rendered-snapshot run))) "the snapshot has it")))

(deftest a-tray-sends-its-events
  (let ((run (start (tray-program))))
    (ok (equal (input run :tray :key-path '("tray")) '((("tray") :click))))
    (ok (equal (input run :tray :key-path '("tray" "m" "q")) '((("tray" "m" "q") :click))))
    (ok (equal (input run :tray :key-path '("tray" "m" "c")) '((("tray" "m" "c") :click))))
    (ok (equal (program-log (ui:ui-run-program run)) '(:tray :quit-it :mute)))
    (ok (not (getf (third (getf (first (core:rendered-trays run)) :entries)) :checked))
        "the program did not check it, so it is not checked")))

(deftest what-a-tray-does-not-send
  (let ((run (start (tray-program))))
    (dolist (path '(("tray" "m" "sub" "o") ("tray" "m" "s1") ("tray" "m" "sub") ("tray" "m" "h")
                    ("tray" "m" "gone") ("main" "b") ()))
      (ok (null (input run :tray :key-path path)) (format nil "~S" path)))
    (ui:ui-send '(:set :off t) run)
    (ui:ui-run-step run)
    (ok (null (input run :tray :key-path '("tray" "m" "q"))) "the tray is disabled")
    (ok (equal (program-log (ui:ui-run-program run)) '((:set :off t))))
    (ok (signals (core:rendered-input run '(:tray)) 'type-error))
    (ok (signals (core:rendered-input run '(:tray :key-path 3)) 'type-error))))

(deftest a-tray-under-a-modal-window
  ;; the menu of a tray is the system's and not under the dialog of a window
  (let ((run (start (program (lambda (model)
                               (declare (ignore model))
                               (list (ui:window (list (ui:dialog (list (ui:text "d")) :key "d"
                                                                                      :title "D"))
                                                :key "main" :title "T")
                                     (ui:tray :key "tray" :on-click :tray)))))))
    (ok (equal (input run :tray :key-path '("tray")) '((("tray") :click))))))

(deftest the-host-hears-of-a-change
  (let* ((host (platform-host :tray))
         (run (start-on (make-backend :host host) (tray-program))))
    (ok (= 1 (count :trays (notes host))) "the first tray")
    (flet ((told (key value)
             (ui:ui-send (list :set key value) run)
             (ui:ui-run-step run)
             (count :trays (notes host))))
      (ok (= 0 (told :text "other")))
      (ok (= 1 (told :tooltip "New")))
      (ok (= 0 (told :tooltip "New")))
      (ok (= 1 (told :mute t)))
      (ok (= 1 (told :hidden t)))
      (ok (= 0 (told :tooltip "Hidden")))
      (ok (= 1 (told :hidden nil)))
      (ok (= 1 (told :gone t))))))

(deftest a-host-without-a-tray-is-not-told
  (let ((host (platform-host)))
    (start-on (make-backend :host host) (tray-program))
    (ok (zerop (count :trays (notes host))))))

(deftest an-agent-clicks-in-a-tray
  (let ((run (start-on (make-backend) (tray-program) :agent-access :act)))
    (ui:ui-act '("tray" "m" "q") :click :run run)
    (ui:ui-act '("tray") :click :run run)
    (ui:ui-run-step run)
    (ok (equal (program-log (ui:ui-run-program run)) '(:quit-it :tray)))))

(deftest a-tray-alone
  ;; a program that lives in the tray has no window
  (let ((run (start (program (lambda (model)
                               (declare (ignore model))
                               (list (ui:tray :key "tray" :tooltip "Alone" :on-click :tray)))))))
    (ok (null (core:rendered-window run)))
    (ok (equal (getf (first (core:rendered-trays run)) :tooltip) "Alone"))
    (ok (equal (input run :tray :key-path '("tray")) '((("tray") :click))))))
