(in-package #:ui-backend-rendered/tests)

;;; The look comes from the theme object and from nowhere else.

(defparameter +node-classes+
  '(ui:window ui:text ui:button ui:stack ui:grid ui:card ui:details ui:fieldset ui:tabs
    ui:code-block ui:kv-list ui:badge ui:table ui:form ui:text-input ui:textarea
    ui:number-input ui:date-input ui:checkbox ui:select-input ui:submit-button ui:chart
    ui:menu-bar ui:menu ui:menu-item ui:menu-separator ui:dialog ui:alert ui:file-chooser
    ui:tray ui:drawing-view ui:collection ui:heading ui:separator ui:progress ui:image
    ui:icon ui:link ui:item-list ui:toolbar ui:status-bar ui:scroll ui:split ui:slider
    ui:switch ui:radio-group ui:popover ui:option ui:listbox ui:tree ui:tree-item
    ui:combobox))

(deftest the-table-of-widgets
  (let ((table (core:rendered-widgets))
        (theme canvas:*default-theme*))
    (dolist (class +node-classes+)
      (ok (assoc (intern (symbol-name class) :keyword) table)
          (format nil "~(~A~) has a row" class)))
    (ok (= (length table) (length (remove-duplicates table :key #'first))) "one row a class")
    (loop for (kind support . parts) in table
          do (ok (member support '(:drawn :partial :refused)))
             (loop for (part component) in parts
                   do (ok (or (null component)
                              (member component (canvas:theme-components theme)))
                          (format nil "~(~A ~A~): a component of the theme" kind part))))))

(deftest the-components-are-theme-protocols
  ;; cl-stack#1391: every backend reads one table; how far a widget is drawn is said here
  (ok (equal (theme-protocol:theme-widgets)
             (loop for (kind nil . parts) in (core:rendered-widgets) collect (cons kind parts)))))

(deftest-parametrize a-class-has-a-kind
    ((class expected)
     ('ui:button :button)
     ('ui:date-input :date-input)
     ('ui:tree-item :tree-item)
     ('canvas:form :form)
     ('canvas:table :table)
     ('standard-object nil))
  (ok (eq (core:widget-kind class) expected)))

(deftest-parametrize a-node-is-mapped-to-the-theme
    ((title kind props states part component variant theme-states)
     ("button" :button '(:label "Go") '() :self :button :base '())
     ("hovered" :button '(:label "Go") '(:hover t) :self :button :base '(:hover))
     ("held" :button '(:label "Go") '(:hover t :pressed t) :self :button :base
      '(:hover :pressed))
     ("focused by key" :button '(:label "Go") '(:focused t) :self :button :base '(:focused))
     ("disabled by an ancestor" :button '(:label "Go") '(:disabled t :hover t) :self
      :button :base '(:disabled :hover))
     ("disabled itself" :button '(:label "Go" :enabled nil) '() :self
      :button :base '(:disabled))
     ("busy is no state of the theme" :button '(:label "Go") '(:busy t) :self :button :base '())
     ("in a toolbar" :button '(:label "Go") '(:toolbar t) :self :toolbar-button :base '())
     ("submit button" :submit-button '(:label "Go") '() :self :button :primary '())
     ("badge" :badge '(:text "x" :status :warn) '() :self :badge :warn '())
     ("neutral badge" :badge '(:text "x" :status :neutral) '() :self :badge :base '())
     ("heading" :heading '(:text "x" :level 3) '() :self :heading :h3 '())
     ("checked box" :checkbox '(:checked t) '() :box :checkbox :base '(:selected))
     ("mixed box" :checkbox '(:checked :mixed) '() :box :checkbox :base '(:selected))
     ("chosen radio" :radio-group '(:options (("a" . "A") ("b" . "B")) :value "b") '()
      '(:box 1) :radio :base '(:selected))
     ("the other one" :radio-group '(:options (("a" . "A") ("b" . "B")) :value "b") '()
      '(:box 0) :radio :base '())
     ("invalid field" :text-input '(:error "Bad") '(:focused t) :control :field :base
      '(:focused :invalid))
     ("its hint" :text-input '(:error "Bad") '() :hint :hint :error '())
     ("a description" :text-input '(:description "Why") '() :hint :hint :base '())
     ("read-only field" :text-input '(:read-only t) '() :control :field :base '(:read-only))
     ("textarea" :textarea '() '() :control :field :multi-line '())
     ("select" :select-input '() '() :control :field :select '())
     ("active tab" :tabs '(:tabs (("a" . "A") ("b" . "B")) :active "b") '() '(:tab 1)
      :tab :base '(:selected))
     ("hovered tab" :tabs '(:tabs (("a" . "A") ("b" . "B")) :active "b")
      '(:hover (:tab 0)) '(:tab 0) :tab :base '(:hover))
     ("selected row" :table '(:selected (1)) '() '(:row 1) :table-row :base '(:selected))
     ("sorted header" :table '(:sort "-age" :columns ((:header "Age" :name "age"))) '()
      '(:header 0) :table-header :base '(:selected))
     ("resizable divider" :split '(:on-change :x) '() :divider :divider :resizable '())
     ("fixed divider" :split '() '() :divider :divider :base '())
     ("error alert" :alert '(:kind :error) '() :self :alert :error '())
     ("first alert button" :alert '(:buttons (("Yes" . :y) ("No" . :n))) '() '(:button 0)
      :button :primary '())
     ("second alert button" :alert '(:buttons (("Yes" . :y) ("No" . :n))) '() '(:button 1)
      :button :base '())
     ("scroll bar" :scroll '() '() :scroll-thumb nil :base '()))
  (testing title
    (multiple-value-bind (its-component its-variant its-states)
        (core:widget-theme kind props states part)
      (ok (eq its-component component))
      (ok (eq its-variant variant))
      (ok (null (set-exclusive-or its-states theme-states))))))

(defparameter +programs+ '(:counter :form :todo :browser :windows :clock :catalog
                           :vocabulary :selection))

(defun gallery-run (name &rest options)
  "A started run of gallery program NAME; a node the core refuses is a placeholder."
  (handler-bind ((ui:ui-unsupported-node
                   (lambda (c) (invoke-restart (find-restart 'ui:use-placeholder c)))))
    (start-on (apply #'make-backend options) (gallery:gallery-program name)
              :agent-access :act)))

(defun token-values (kind scheme)
  (loop for token in (canvas:theme-tokens canvas:*default-theme*)
        for value = (token (canvas:theme-token-name token) :scheme scheme)
        when (eq (canvas:theme-token-kind token) kind)
          collect value))

(defun colors-in (draw-list)
  (let ((found '()))
    (labels ((walk (form)
               (cond ((atom form))
                     ((eq (first form) :rgba) (pushnew form found :test #'equal))
                     (t (loop for rest on form while (consp rest) do (walk (car rest)))))))
      (walk draw-list))
    found))

(defun allowed-colors (scheme)
  "Every token's colour, its shadows', and each at the placeholder's opacity."
  (let ((colors (append (mapcar #'canvas:ensure-draw-color (token-values :color scheme))
                        (loop for shadows in (token-values :shadow scheme)
                              append (loop for shadow in shadows
                                           collect (canvas:ensure-draw-color
                                                    (canvas:theme-shadow-color shadow)))))))
    (append colors
            (loop for (nil r g b a) in colors
                  collect (list :rgba r g b (* a (token :placeholder-opacity)))))))

(deftest-parametrize every-value-is-a-tokens
    ((name scheme) :rows (loop for name in +programs+
                               append (list (list name :light) (list name :dark))))
  (testing (format nil "~(~A, ~A~)" name scheme)
    (let ((draw-list (picture (gallery-run name :scheme scheme))))
      (ok (canvas:validate-draw-list draw-list) "a valid draw list")
      (ok (texts draw-list) "it shows something")
      (ok (null (set-difference (colors-in draw-list) (allowed-colors scheme) :test #'equal))
          "colours")
      (let ((styles (mapcar #'fifth (ops :text draw-list))))
        (ok (subsetp (mapcar (lambda (style) (getf style :size)) styles)
                     (token-values :length scheme))
            "font sizes")
        (ok (subsetp (mapcar (lambda (style) (getf style :weight)) styles)
                     (token-values :weight scheme))
            "font weights"))
      (let* ((radii (token-values :length scheme))
             (reach (list 0 (- (/ (token :line-width) 2)) (token :focus-ring)
                          (+ (token :focus-offset) (/ (token :focus-width) 2)))))
        (ok (loop for (nil nil nil width height corners) in (ops :rounded-rect draw-list)
                  always (loop for radius in corners
                               always (or (= radius (/ (min width height) 2))
                                          (loop for grown in reach
                                                  thereis (member (- radius grown) radii)))))
            "radii: a token's, grown or shrunk by a line, or half the shorter side")))))

(deftest a-derived-theme-changes-the-picture
  (let* ((theme (canvas:derive-theme
                 canvas:*default-theme*
                 :tokens (list (canvas:make-theme-token :control :length 40)
                               (canvas:make-theme-token :text :length 20)
                               (canvas:make-theme-token
                                :raised :color (canvas:make-theme-color 1 2 3)))))
         (context (core:make-draw-context :theme theme)))
    (ok (equal (multiple-value-list (core:widget-size :button '(:label "Go") '() context))
               '(46 40))
        "the size")
    (ok (member '(:rgba 1 2 3 1)
                (colors-in (core:draw-widget :button '(:label "Go") '() '(0 0 46 40) context))
                :test #'equal)
        "the colour")
    (let ((run (start (window-of (ui:button "Go" :key "go")) :theme theme)))
      (ok (equal (core:rendered-rectangle run '("main" "go")) '(20 20 46 40))
          "and the layout of a run"))))
