(in-package #:ui-backend-rendered)

;;; Trays. The core draws none: it says as data what a host is to show, and takes the choice of a
;;; person as an event.

(defun tray-entry (run native)
  "NATIVE, something in the menu of a tray, as data."
  (let ((kind (native-kind native)))
    (list :key-path (key-path run native)
          :kind (case kind
                  (:menu :submenu)
                  (:menu-separator :separator)
                  ;; no system's tray has a radio item
                  (t (if (member (prop native :kind) '(:check :radio)) :checkbox :button)))
          :label (unless (eq kind :menu-separator) (shown-prop native :label))
          :enabled (and (not (eq kind :menu-separator)) (native-enabled-p native))
          :checked (and (prop native :checked) (null (native-secrecy native)))
          :entries (tray-entries run native))))

(defun tray-entries (run native)
  (loop for child in (native-children native)
        when (and (native-visible-p child)
                  (member (native-kind child) '(:menu :menu-item :menu-separator)))
          collect (tray-entry run child)))

(defun shown-trays (backend)
  "The natives of the trays that show. A tray is a root of the program's tree."
  (remove-if-not (lambda (native)
                   (and (eq (native-kind native) :tray) (native-visible-p native)))
                 (stage-roots (backend-stage backend))))

(defun tray-data (backend)
  (loop with run = (backend-run backend)
        for tray in (shown-trays backend)
        collect (list :key-path (key-path run tray)
                      :tooltip (shown-prop tray :tooltip)
                      :icon (prop tray :icon)
                      :enabled (native-enabled-p tray)
                      :clickable (hears-p tray :click)
                      :entries (loop for menu in (native-children tray)
                                     when (and (native-visible-p menu)
                                               (eq (native-kind menu) :menu))
                                       append (tray-entries run menu)))))

(defun rendered-trays (run)
  "What a host shows as trays: a plist (:KEY-PATH :TOOLTIP :ICON :ENABLED :CLICKABLE :ENTRIES) for
each visible tray, an entry being (:KEY-PATH :KIND :LABEL :ENABLED :CHECKED :ENTRIES) with the kind
:BUTTON :CHECKBOX :SUBMENU or :SEPARATOR. Fresh data with every key each time."
  (ui:check-ui-thread run 'rendered-trays)
  (tray-data (run-backend run)))

(defun report-trays (backend)
  "Tell a host that shows trays that they are other ones than before."
  (let ((stage (backend-stage backend)) (host (rendered-backend-host backend)))
    (when (member :tray (host-capabilities host))
      (let ((trays (tray-data backend)))
        (unless (equal trays (stage-trays stage))
          (setf (stage-trays stage) trays)
          (host-trays-changed host))))))
