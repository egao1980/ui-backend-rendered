(in-package #:ui-backend-rendered)

;;; What the display tells the program's rules: the window's size, scheme and scale, and
;;; the size of a node where a CHOOSE depends on it. The report waits for its turn in the
;;; run's queue: inside a commit no choose is decided again.

(defun display-facts (backend)
  "Rows (NAME VALUE) of the display."
  (let* ((window (stage-window (backend-stage backend)))
         (rectangle (and window (native-rectangle window))))
    (append (when rectangle
              (list (list :width (floor (third rectangle)))
                    (list :height (floor (fourth rectangle)))))
            (list (list :scheme (rendered-backend-scheme backend))
                  (list :scale (rationalize (rendered-backend-scale backend)))))))

(defun chosen-node-facts (backend run)
  "Rows (KEY-PATH NAME VALUE) for the parent of each CHOOSE that depends on a size."
  (loop for choice in (ui:ui-choices :run run)
        for path = (butlast (getf choice :path))
        for native = (find-native backend (ui:ui-handle run path))
        for rectangle = (and native (native-rectangle native))
        when rectangle
          append (loop for (relation name) in (getf choice :depends)
                       for size = (case name
                                    (:width (third rectangle))
                                    (:height (fourth rectangle)))
                       when (and size (eq relation :node-fact))
                         collect (list path name (floor size)))))

(defun report-facts (backend run)
  "Tell RUN's rules the facts. A fact with the value it has does nothing there."
  (loop for (name value) in (display-facts backend)
        do (ui:ui-set-view-fact run :display name value))
  (loop for (path name value) in (chosen-node-facts backend run)
        ;; the fact before may have led to a commit without this node
        when (ui:ui-handle run path)
          do (ui:ui-set-node-fact run :display path name value)))

(defun queue-facts (backend)
  "Report the facts when the run comes to it, once however often this is called before."
  (let ((stage (backend-stage backend)) (run (backend-run backend)))
    (unless (stage-facts-queued-p stage)
      (setf (stage-facts-queued-p stage) t)
      (ui:ui-call (lambda ()
                    (setf (stage-facts-queued-p stage) nil)
                    (when (eq stage (backend-stage backend))
                      (report-facts backend run)))
                  :run run))))
