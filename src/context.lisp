(in-package #:ui-backend-rendered)

;;; What a widget is drawn with: the theme's values, the grid and the measurer. The only
;;; file that reads the theme; everything else asks LOOK, TOKEN and METRIC.

(defclass measures ()
  ((kept :initform (list (make-hash-table :test 'eq) (make-hash-table :test 'eq))
     :accessor measures-kept
     :documentation "What was measured once for a value of a program, see KEPT.")
   (texts :initform (make-hash-table :test 'eq) :accessor measures-texts
          :documentation "The text of a field -> ((KEY . PLACES)...), see TEXT-PLACES.")
   (paragraphs :initform '() :accessor measures-paragraphs
               :documentation "(KEY . table of paragraphs)..., see PARAGRAPH-TABLE.")
   (laid-out :initform 0 :accessor measures-laid-out
             :documentation "The texts and paragraphs laid out since the last KEEP-TEXTS.")
   (baselines :initform (make-hash-table :test 'equal) :reader measures-baselines
              :documentation "(FAMILIES SIZE WEIGHT LEADING) -> see FONT-BASELINE.")
   (styles :initform (make-hash-table :test 'equal) :reader measures-styles
           :documentation "(COMPONENT VARIANT . STATES) -> properties and names of tokens."))
  (:documentation "What is worked out of a theme and does not depend on its colours. Two contexts
that differ in colours only have the same one, and with it the same layout."))

(defclass draw-context ()
  ((theme :initarg :theme :reader draw-context-theme
          :documentation "The CANVAS:THEME every colour, size, weight and radius comes from.")
   (scheme :initarg :scheme :reader draw-context-scheme
           :documentation ":LIGHT or :DARK.")
   (measurer :initarg :measurer :reader draw-context-measurer
             :documentation "The CANVAS:TEXT-MEASURER.")
   (scale :initarg :scale :reader draw-context-scale
          :documentation "Pixels a unit, a rational. The grid is its reciprocal.")
   (images :initarg :images :reader draw-context-images
           :documentation "NIL, or a function from an asset name to an image source or NIL.")
   (looks :initform (make-hash-table :test 'equal) :reader context-looks
          :documentation "(COMPONENT VARIANT . STATES) -> the resolved style, see LOOK.")
   (measures :initform (make-instance 'measures) :initarg :measures :reader context-measures
             :documentation "The MEASURES, those of another scheme's context as well."))
  (:documentation "What a widget is drawn with. Read-only: another theme, scheme or scale
is another context, so nothing kept in one can be out of date."))

(loop for (reader text)
        in '((draw-context-theme "The CANVAS:THEME of CONTEXT.")
             (draw-context-scheme ":LIGHT or :DARK.")
             (draw-context-measurer "The CANVAS:TEXT-MEASURER of CONTEXT.")
             (draw-context-scale "Pixels a unit: positions and sizes are whole pixels.")
             (draw-context-images
              "The function from an asset name to a source CANVAS:DRAW-IMAGE takes, or NIL."))
      do (setf (documentation reader 'function) text))

(defun make-draw-context (&key (theme canvas:*default-theme*) (scheme :light)
                            (measurer (canvas:make-fixed-measurer)) (scale 1) images)
  "A DRAW-CONTEXT. A wrong argument is a TYPE-ERROR."
  (check-type theme canvas:theme)
  (check-type scheme (member :light :dark))
  (check-type measurer canvas:text-measurer)
  (check-type scale (real (0)))
  (check-type images (or null function))
  (make-instance 'draw-context :theme theme :scheme scheme :measurer measurer
                               :scale (rational scale) :images images))

(defun colors-only-p (theme)
  "True when the two schemes of THEME differ in colours and shadows only: in nothing that has a size."
  (loop for token in (canvas:theme-tokens theme)
        always (or (member (canvas:theme-token-kind token) '(:color :shadow))
                   (equalp (canvas:theme-token-light token) (canvas:theme-token-dark token)))))

(defun context-in-scheme (context scheme)
  "CONTEXT in SCHEME. It shares the MEASURES when only colours can differ."
  (apply #'make-instance 'draw-context
         :theme (draw-context-theme context) :scheme scheme
         :measurer (draw-context-measurer context) :scale (draw-context-scale context)
         :images (draw-context-images context)
         (when (colors-only-p (draw-context-theme context))
           (list :measures (context-measures context)))))

;;; ---- measured once ----
;;; Rows, lines and a long text are values that a program replaces and does not change, so
;;; what is measured for one holds as long as the program keeps the very same object.

(defparameter +kept-data+ 100
  "Kept for at least this many values used last, and for no more than twice as many.")

(defparameter +kept-measures+ 4
  "The measures kept for one value: a text wrapped at as many widths, for example.")

(defun measures-cell (context data)
  "The list (NIL (KEY . MEASURE)...) kept for the object DATA."
  (let ((measures (context-measures context)))
    (destructuring-bind (recent older) (measures-kept measures)
      (or (gethash data recent)
          (let ((cell (or (gethash data older) (list nil))))
            (when (>= (hash-table-count recent) +kept-data+)
              (shiftf older recent (make-hash-table :test 'eq))
              (setf (measures-kept measures) (list recent older)))
            (setf (gethash data recent) cell))))))

(defun call-kept (context data key measure)
  (let* ((cell (measures-cell context data))
         (found (assoc key (rest cell) :test #'equal)))
    (cdr (or found
             (let ((new (cons key (funcall measure))))
               (setf (rest cell)
                     (cons new (subseq (rest cell) 0 (min (length (rest cell))
                                                          (1- +kept-measures+)))))
               new)))))

(defmacro kept ((context data &rest key) &body body)
  "The value of BODY, worked out once in CONTEXT for the object DATA and the values of KEY."
  `(call-kept ,context ,data (list ,@key) (lambda () ,@body)))

;;; ---- the grid ----

(defun snap (context number)
  "NUMBER on CONTEXT's grid, half up."
  (/ (floor (+ (* (rational number) (draw-context-scale context)) 1/2))
     (draw-context-scale context)))

(defun snap-up (context number)
  "The smallest multiple of the grid's step that holds NUMBER: for natural sizes."
  (/ (ceiling (* (rational number) (draw-context-scale context)))
     (draw-context-scale context)))

(defun snap-metric (context number)
  "NUMBER on the grid, but no less than one step: a line does not vanish."
  (if (zerop number)
      0
      (max (/ (draw-context-scale context)) (snap context number))))

;;; ---- the theme ----

(defun token (context name)
  "The value of the theme's token NAME, not rounded; a colour as a draw colour."
  (let ((looks (context-looks context)))
    (multiple-value-bind (kept found) (gethash name looks)
      (if found
          kept
          (setf (gethash name looks)
                (let ((value (canvas:theme-value (draw-context-theme context) name
                                                 :scheme (draw-context-scheme context))))
                  (if (typep value 'canvas:theme-color)
                      (canvas:ensure-draw-color value)
                      value)))))))

(defun metric (context name)
  "The length token NAME on the grid."
  (snap-metric context (token context name)))

(defun style-tokens (context component variant states)
  "The style of COMPONENT as the theme says it: a plist of property and name of a token."
  (let ((key (list* component variant states)) (styles (measures-styles (context-measures context))))
    (multiple-value-bind (kept found) (gethash key styles)
      (if found
          kept
          (setf (gethash key styles)
                (canvas:component-style (draw-context-theme context) component
                                        :variant variant :states states))))))

(defun look (context component &key (variant :base) states)
  "The style of COMPONENT: a plist of property and value (not of token names), kept in
CONTEXT. NIL for no component. Read-only."
  (when component
    (let ((key (list* component variant states))
          (looks (context-looks context)))
      (multiple-value-bind (kept found) (gethash key looks)
        (if found
            kept
            (setf (gethash key looks)
                  (loop for (property name) on (style-tokens context component variant states)
                          by #'cddr
                        collect property
                        collect (token context name))))))))

(defun look-metric (context look property)
  "The length PROPERTY of LOOK on the grid; 0 when LOOK has none."
  (snap-metric context (getf look property 0)))

(defun look-padding (context look)
  "(TOP RIGHT BOTTOM LEFT) of LOOK's padding on the grid."
  (if (getf look :padding)
      (loop for side in (getf look :padding) collect (snap-metric context side))
      (list 0 0 0 0)))

;;; ---- text ----

(defun look-color (context look)
  (or (getf look :text) (token context :fg)))

(defun text-style (context look &optional (color (look-color context look)) (direction :ltr))
  "The canvas text style of LOOK; what it does not say is the page's."
  (canvas:make-text-style :families (or (getf look :font) (token context :font))
                          :size (getf look :font-size (token context :text))
                          :weight (getf look :weight (token context :weight))
                          :color color
                          :line-height (getf look :leading (token context :leading))
                          :direction direction))

(defun text-font (context look)
  "What of LOOK the size of a text depends on."
  (list (or (getf look :font) (token context :font))
        (getf look :font-size (token context :text))
        (getf look :weight (token context :weight))
        (getf look :leading (token context :leading))))

(defun wrap-width (width)
  "WIDTH as a measurer takes it: in no room at all a text is not wrapped."
  (and width (plusp width) width))

(defun font-line (context look)
  "The height of a line of LOOK's text as it is set, not on the grid."
  (* (getf look :font-size (token context :text))
     (getf look :leading (token context :leading))))

(defun line-height (context look)
  "The room a line of LOOK's text takes: rounded up to the grid."
  (snap-up context (font-line context look)))

(defun font-baseline (context look)
  "How far below the top of a line of LOOK's text its baseline is; not rounded."
  (let ((key (text-font context look)) (baselines (measures-baselines (context-measures context))))
    (or (gethash key baselines)
        (setf (gethash key baselines)
              (canvas:with-text-layout (layout (draw-context-measurer context) "x"
                                               (text-style context look))
                (canvas:text-layout-baseline layout))))))

(defun line-baseline (context look top height)
  "The baseline of a line of LOOK's text that PAINT-TEXT sets in a room from TOP on, HEIGHT high."
  (+ top (snap context (/ (- height (font-line context look)) 2)) (font-baseline context look)))

(defun text-extent (context look string &optional width)
  "The width and height of STRING, wrapped at WIDTH when that is given; not rounded."
  (canvas:with-text-layout (layout (draw-context-measurer context) string
                                   (text-style context look) (wrap-width width))
    (values (canvas:text-layout-width layout) (canvas:text-layout-height layout))))

(defun text-width (context look string)
  "The width a line of STRING takes: rounded up to the grid."
  (snap-up context (text-extent context look string)))

(defun caret-offsets (context look string indices)
  "How far from the start of the line STRING the gap before each of INDICES is, on the grid."
  (if (canvas:measurer-supports-p (draw-context-measurer context) :cluster-boxes)
      (canvas:with-text-layout (layout (draw-context-measurer context) string
                                       (text-style context look))
        (loop for index in indices
              collect (snap context (first (canvas:text-index-box layout index)))))
      (loop for index in indices
            collect (snap context
                          (text-extent context look
                                       ;; the whole line is the same object, measured already
                                       (if (= index (length string))
                                           string
                                           (subseq string 0 index)))))))

(defun caret-offset (context look string index)
  (first (caret-offsets context look string (list index))))
