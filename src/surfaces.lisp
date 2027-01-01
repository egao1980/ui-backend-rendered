(in-package #:ui-backend-rendered)

;;; Menus, popovers, dialogs, alerts, file choosers and tooltips: their frames and rows.
;;; Where they stand in the window and the shade behind them are the run's.

;;; ---- menus ----

(define-widget (:menu-bar) (kind props states context)
  (:insets ()
    (add-insets (look-padding context (part-look context kind props states :self))
                (list 0 0 (metric context :line-width) 0)))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle)
    (let ((line (metric context :line-width)))
      (list (make-item :self nil rectangle
                       :content `((:line ,(without-top rectangle (- (fourth rectangle) line))
                                         ,(getf (part-look context kind props states :self)
                                                :border))))))))

(defun menu-list-insets (context)
  "The room round the items of an open menu."
  (frame-insets context (look context :menu)))

(define-widget (:menu) (kind props states context)
  (:size (width)
         (let ((look (part-look context kind props states :title)))
           (values (+ (text-width context look (shown (getf props :label)))
                      (inset-width (look-padding context look)))
                   (look-metric context (look context :menu-item) :height))))
  (:line () (whole-line kind props states context :title))
  (:items (rectangle)
          ;; the title of an open menu looks as if the pointer were on it
          (let* ((states (if (getf states :list) (list* :hover t states) states))
                 (look (part-look context kind props states :title)))
            (list* (unless (empty-rectangle-p rectangle)
                     (make-item :title nil rectangle
                                :look look :frame t
                                :content `((:text ,(inset rectangle
                                                          (sides-only (look-padding context look)))
                                                  ,(shown (getf props :label)) ,look))))
                   (when (getf states :list)
                     (cons (make-item :list nil (getf states :list)
                                      :look (look context :menu) :frame t :layer :float)
                           (scroll-bar-items context (getf states :list) states)))))))

(defun check-mark (context look line)
  "The mark of a checked item, in the padding at the start of LINE and clear of the text."
  (let* ((gap (metric context :line-width))
         (side (- (fourth (look-padding context look)) gap gap)))
    (destructuring-bind (x y width height) line
      (declare (ignore width))
      `(:check ,(list (+ x gap) (+ y (snap context (/ (- height side) 2))) side side)
               ,(list :mark (getf look :text) :mark-width (token context :check-stroke))))))

(define-widget (:menu-item) (kind props states context)
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (shortcut (shown (getf props :shortcut))))
      (values (+ (text-width context look (shown (getf props :label)))
                 (inset-width (look-padding context look))
                 (if (string= shortcut "")
                     0
                     (+ (metric context :gap-l)
                        (text-width context (part-look context kind props states :shortcut)
                                    shortcut))))
              (look-metric context look :height))))
  (:items (rectangle)
    (let* ((look (part-look context kind props states :self))
           (room (inset rectangle (sides-only (look-padding context look)))))
      (list (make-item :self nil rectangle
                       :look look :frame t
                       :content (append (when (getf props :checked)
                                          (list (check-mark context look rectangle)))
                                        `((:text ,room ,(shown (getf props :label)) ,look))
                                        (unless (blank-p (getf props :shortcut))
                                          `((:text ,room ,(shown (getf props :shortcut))
                                                   ,(part-look context kind props states :shortcut)
                                                   :align :end)))))))))

;;; ---- frames over the window ----

(define-widget (:popover) (kind props states context)
  (:insets () (frame-insets context (part-look context kind props states :self)))
  (:size (width) (insets-size (content-insets kind props states context)))
  (:items (rectangle)
          (list* (frame-item context kind props states rectangle)
                 (scroll-bar-items context
                                   (inset rectangle (content-insets kind props states context))
                                   states))))

(define-widget (:dialog) (kind props states context)
  (:insets ()
    (let ((look (part-look context kind props states :self)))
      (add-insets (frame-insets context look)
                  (list (title-room context kind props states :title
                                    (look-metric context look :gap))
                        0 0 0))))
  (:size (width)
    (insets-size (content-insets kind props states context)
                 (title-width context kind props states :title)))
  (:items (rectangle)
    (list* (frame-item context kind props states rectangle)
           (title-item context kind props states :title rectangle)
           (scroll-bar-items context
                             (inset rectangle (content-insets kind props states context))
                             states))))

(defun button-row (context kind props states rectangle parts)
  "PARTS, rows (PART INDEX LABEL), as buttons at the right end of the bottom of RECTANGLE."
  (let ((right (+ (first rectangle) (third rectangle)))
        (gap (metric context :gap-m)))
    (nreverse
     (loop for (part index label) in (reverse parts)
           for look = (part-look context kind props states part index)
           for (width height) = (multiple-value-list (button-size context look label))
           collect (button-item context look part index
                                (list (- right width)
                                      (- (+ (second rectangle) (fourth rectangle)) height)
                                      width height)
                                label)
           do (decf right (+ width gap))))))

(defun button-row-size (context kind props states parts)
  (let ((height 0) (total 0))
    (loop for (part index label) in parts
          do (multiple-value-bind (width tall)
                 (button-size context (part-look context kind props states part index) label)
               (incf total width)
               (setf height (max height tall))))
    (values (+ total (* (metric context :gap-m) (max 0 (1- (length parts))))) height)))

;;; ---- alert ----

(defun alert-buttons (props)
  "The buttons of an alert, (LABEL . VALUE); with none, one that closes it."
  (or (getf props :buttons) (list (list "OK"))))

(defun alert-button (props index)
  "The number of the button of an alert that has the focus, INDEX held to those there are."
  (clamp (or index 0) 0 (1- (length (alert-buttons props)))))

(defun alert-parts (props)
  (loop for (label) in (alert-buttons props)
        for index from 0
        collect (list :button index (shown label))))

(defun alert-title (props)
  (if (blank-p (getf props :title))
      (string-capitalize (getf props :kind :info))
      (shown (getf props :title))))

(define-widget (:alert) (kind props states context)
  (:insets () (frame-insets context (part-look context kind props states :self)))
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (insets (frame-insets context look))
           (room (when width (max 1 (- width (inset-width insets))))))
      (multiple-value-bind (text-width text-height)
          (text-extent context (part-look context kind props states :message)
                       (shown-of props (getf props :text)) room)
        (multiple-value-bind (buttons-width buttons-height)
            (button-row-size context kind props states (alert-parts props))
          (values (+ (inset-width insets)
                     (max (text-width context (part-look context kind props states :title)
                                      (alert-title props))
                          (snap-up context text-width) buttons-width))
                  (+ (inset-height insets)
                     (part-line context kind props states :title) (look-metric context look :gap)
                     (snap-up context text-height) (look-metric context look :message-gap)
                     (look-metric context look :gap) buttons-height))))))
  (:items (rectangle)
    (let* ((look (part-look context kind props states :self))
           (inside (inset rectangle (frame-insets context look)))
           (title (part-line context kind props states :title))
           (parts (alert-parts props))
           (message (without-top inside (+ title (look-metric context look :gap))))
           (below (+ (nth-value 1 (button-row-size context kind props states parts))
                     (look-metric context look :gap) (look-metric context look :message-gap))))
      (list* (frame-item context kind props states rectangle)
             (text-item :title nil (top-band inside title) (alert-title props)
                        (part-look context kind props states :title)
                        :color (getf look :title))
             (text-item :message nil (inset message (list 0 0 below 0))
                        (shown-of props (getf props :text))
                        (part-look context kind props states :message) :wrap t)
             (button-row context kind props states inside parts)))))

;;; ---- file chooser ----

(defun chooser-title (props)
  (if (blank-p (getf props :title))
      (string-capitalize (getf props :mode :open))
      (shown (getf props :title))))

(defun chooser-control (kind props states rectangle context)
  "The rectangle of the chooser's text field."
  (let ((look (part-look context kind props states :self)))
    (top-band (without-top (inset rectangle (frame-insets context look))
                           (+ (part-line context kind props states :title)
                              (look-metric context look :gap)))
              (control-height kind props states context))))

(defun chooser-parts ()
  '((:cancel nil "Cancel") (:choose nil "Choose")))

(define-widget (:file-chooser) (kind props states context)
  (:insets () (frame-insets context (part-look context kind props states :self)))
  (:size (width)
    (let* ((look (part-look context kind props states :self))
           (insets (frame-insets context look))
           (gap (look-metric context look :gap)))
      (multiple-value-bind (buttons-width buttons-height)
          (button-row-size context kind props states (chooser-parts))
        (values (+ (inset-width insets)
                   (max (text-width context (part-look context kind props states :title)
                                    (chooser-title props))
                        buttons-width (* 4 (metric context :control))))
                (+ (inset-height insets) (part-line context kind props states :title) gap
                   (control-height kind props states context) gap buttons-height)))))
  (:items (rectangle)
    (let* ((inside (inset rectangle
                          (frame-insets context (part-look context kind props states :self))))
           (control (chooser-control kind props states rectangle context)))
      (list* (frame-item context kind props states rectangle)
             (text-item :title nil
                        (top-band inside (part-line context kind props states :title))
                        (chooser-title props) (part-look context kind props states :title))
             (control-item kind props states context control)
             (line-text-item kind props states control context)
             (button-row context kind props states inside (chooser-parts))))))

;;; ---- tooltip ----

(defun tooltip-size (context text)
  "The width and height of a tooltip: any node may have one, so it is no kind of its own."
  (let ((insets (menu-list-insets context)) (look (look context :hint)))
    (values (+ (text-width context look text) (inset-width insets))
            (+ (line-height context look) (inset-height insets)))))

(defun draw-tooltip (context text rectangle)
  (paint-items context
               (list (make-item :self nil rectangle :look (look context :menu) :frame t)
                     (text-item :self nil (inset rectangle (menu-list-insets context))
                                text (look context :hint)))))
