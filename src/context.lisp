(in-package #:ui-backend-rendered)

;;; What a widget is drawn with: the theme's values, the grid and the measurer. The only
;;; file that reads the theme; everything else asks LOOK, TOKEN and METRIC.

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
          :documentation "(COMPONENT VARIANT . STATES) -> the resolved style, see LOOK."))
  (:documentation "What a widget is drawn with. Read-only: another theme, scheme or scale
is another context, so nothing kept in one can be out of date."))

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
  (let ((value (canvas:theme-value (draw-context-theme context) name
                                   :scheme (draw-context-scheme context))))
    (if (typep value 'canvas:theme-color)
        (canvas:ensure-draw-color value)
        value)))

(defun metric (context name)
  "The length token NAME on the grid."
  (snap-metric context (token context name)))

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
                  (loop for (property name)
                          on (canvas:component-style (draw-context-theme context) component
                                                     :variant variant :states states)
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

(defun text-style (context look &optional (color (look-color context look)))
  "The canvas text style of LOOK; what it does not say is the page's."
  (canvas:make-text-style :families (or (getf look :font) (token context :font))
                          :size (getf look :font-size (token context :text))
                          :weight (getf look :weight (token context :weight))
                          :color color
                          :line-height (getf look :leading (token context :leading))))

(defun font-line (context look)
  "The height of a line of LOOK's text as it is set, not on the grid."
  (* (getf look :font-size (token context :text))
     (getf look :leading (token context :leading))))

(defun line-height (context look)
  "The room a line of LOOK's text takes: rounded up to the grid."
  (snap-up context (font-line context look)))

(defun text-extent (context look string &optional width)
  "The width and height of STRING, wrapped at WIDTH when that is given; not rounded."
  (canvas:with-text-layout (layout (draw-context-measurer context) string
                                   (text-style context look) width)
    (values (canvas:text-layout-width layout) (canvas:text-layout-height layout))))

(defun text-width (context look string)
  "The width a line of STRING takes: rounded up to the grid."
  (snap-up context (text-extent context look string)))

(defun text-lines (context look string width)
  "The lines of STRING wrapped at WIDTH (NIL: only at line ends), (START END) each."
  (canvas:with-text-layout (layout (draw-context-measurer context) string
                                   (text-style context look) width)
    (loop for line in (canvas:text-layout-lines layout)
          collect (list (getf line :start) (getf line :end)))))

(defun caret-offset (context look string index)
  "How far from the start of the line STRING the gap before INDEX is, on the grid."
  (snap context
        (if (canvas:measurer-supports-p (draw-context-measurer context) :cluster-boxes)
            (canvas:with-text-layout (layout (draw-context-measurer context) string
                                             (text-style context look))
              (first (canvas:text-index-box layout index)))
            (text-extent context look (subseq string 0 index)))))
