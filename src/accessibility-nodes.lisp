(in-package #:ui-backend-rendered)

;;; What one native tells a client: its role, its name, its states and what can be asked of it. The
;;; parts of it that are nodes of their own are in accessibility-parts.lisp.

(defstruct (reader (:copier nil))
  "What the clients of a run were told. A run has one from the first question on."
  (last-id 0)
  (answers 0)                           ; how many trees and updates were given
  (token nil)                           ; of the last one
  (root nil) (focus nil)                ; of the tree a client has now, two ids
  (nodes (make-hash-table))             ; and its nodes: id -> node
  (host-told-p nil)                     ; true when the host was told since the last question
  ;; what the focus can reach, as the stage has it, and as a table
  (order '()) (focusable (make-hash-table :test 'eq)))

(defstruct (account (:copier nil))
  "What a native keeps for the clients from one question to the next."
  (id nil)
  (parts nil)                           ; a table (PART . KEY) -> id, NIL until it has one
  (sign nil)                            ; what VOICE was made from
  (voice nil)
  (places nil) (lines #()))             ; of a text field, and the TEXT-LINEs made from them

(defstruct (voice (:copier nil))
  "A node of the tree with what it is of: PART INDEX of NATIVE, as for a HIT. INSIDE has the
voices below it, and in place of the voice of a native the native."
  native part index node inside)

(defmethod print-object ((reader reader) stream)
  (print-unreadable-object (reader stream :type t :identity t)))

(defmethod print-object ((account account) stream)
  (print-unreadable-object (account stream :type t :identity t)))

(defmethod print-object ((voice voice) stream)
  (print-unreadable-object (voice stream :type t :identity t)))

;;; ---- ids ----

(defun reader-of (backend)
  (let ((stage (backend-stage backend)))
    (or (stage-reader stage) (setf (stage-reader stage) (make-reader)))))

(defun account-of (native)
  (or (native-account native) (setf (native-account native) (make-account))))

(defun new-id (backend)
  (incf (reader-last-id (reader-of backend))))

(defun native-id (backend native)
  (let ((account (account-of native)))
    (or (account-id account) (setf (account-id account) (new-id backend)))))

(defun part-id (backend native part key)
  "The id of the PART of NATIVE that goes by KEY."
  (let* ((account (account-of native)) (name (cons part key))
         (parts (or (account-parts account)
                    (setf (account-parts account) (make-hash-table :test 'equal)))))
    (or (gethash name parts) (setf (gethash name parts) (new-id backend)))))

(defun voice-id (voice)
  (first (voice-node voice)))

(defun inside-id (backend inside)
  (if (voice-p inside) (voice-id inside) (native-id backend inside)))

;;; ---- making a node ----

(defun in-order (properties)
  "PROPERTIES as a node has them: in the order of the table, without a name or a text that is empty
and without a flag that does not hold."
  (loop for (name type) in +accessible-properties+
        for value = (getf properties name properties)
        unless (or (eq value properties) (equal value "")
                   (and (null value) (not (eq type 'boolean))))
          collect name and collect value))

(defun new-node (backend id role properties &optional children)
  "The one place a node of the tree is made."
  (count-one backend :accessibility)
  (list id role properties children))

(defun new-voice (backend id role properties &key native (part :self) index inside)
  (make-voice :native native :part part :index index :inside inside
              :node (new-node backend id role properties
                              (loop for each in inside collect (inside-id backend each)))))

(defun part-role (kind part)
  (third (find-if (lambda (row) (and (eq (first row) kind) (eq (second row) part)))
                  +accessible-parts+)))

(defun part-voice (backend native part index properties &key (key index) inside)
  "The voice of a part of NATIVE. KEY is what it goes by when that is not its number."
  (new-voice backend (part-id backend native part key) (part-role (native-kind native) part)
             (in-order properties)
             :native native :part part :index index :inside inside))

(defun pixels (backend rectangle)
  (let ((scale (rendered-backend-scale backend)))
    (loop for number in rectangle collect (* (rational number) scale))))

;;; ---- names ----

(defun a11y (native name)
  (getf (ui:node-a11y (native-node native)) name))

(defun secret-name (backend native)
  "The name of a secret as ui-protocol tells it, or marks. That it has none, or an empty text, is
not told."
  (let* ((node (native-node native))
         (name (if (eq (native-secrecy native) :own)
                   (ui:node-name node)
                   (getf (ui:ui-told-prop (backend-run backend) (native-handle native)
                                          :a11y (ui:node-a11y node))
                         :label))))
    (if (blank-p name) +marks+ name)))

(defun joined-names (backend native)
  "The names below NATIVE, joined by a space: of a node with none those below it."
  (labels ((names (native)
             (loop for child in (shown-children native)
                   unless (a11y child :hidden)
                     append (let ((name (told-name backend child)))
                              (if name (list name) (names child))))))
    (let ((names (names native)))
      (and names (format nil "~{~A~^ ~}" names)))))

(defun told-name (backend native)
  "The name of NATIVE for a client, or NIL."
  (cond ((native-secrecy native) (secret-name backend native))
        ((ui:node-name (native-node native)))
        ((a11y native :merge) (joined-names backend native))))

(defun description (native name)
  "The error, the description and the tooltip of NATIVE, one a line, none said twice."
  (let ((texts (remove-duplicates
                (loop for text in (list (prop native :error) (prop native :description)
                                        (a11y native :description) (prop native :tooltip))
                      unless (or (blank-p text) (equal (shown text) name)) collect (shown text))
                :test #'equal :from-end t)))
    (format nil "~{~A~^~%~}" texts)))

;;; ---- roles ----

(defun secret-field-p (native)
  "True for a secret a person types: a client is told that there is one, and nothing in it."
  (and (native-secrecy native) (member (native-kind native) +text-kinds+)
       (not (eq (native-kind native) :file-chooser))))

(defun told-role (native name)
  (let* ((kind (native-kind native))
         (role (or (second (or (assoc kind +accessible-kinds+)
                               (assoc (ui:node-role (native-node native)) +accessible-roles+)))
                   :group)))
    (cond ((secret-field-p native) :password-input)
          ;; a menu of no bar has no title
          ((and (eq kind :menu) (float-p native)) :menu)
          ((and (eq role :group) (null name)) :generic-container)
          (t role))))

;;; ---- what scrolls ----

(defun scroll-limits (native)
  "How far what NATIVE scrolls can move to the right and down, two values."
  (if (scrolls-p native)
      (destructuring-bind (width height) (cddr (native-viewport native))
        (values (if (line-field-p native) 0 (offset-limit width (first (native-extent native))))
                (offset-limit height (second (native-extent native)))))
      (values 0 0)))

(defun scroll-properties (backend native)
  "What a client is told of what NATIVE scrolls, in pixels."
  (multiple-value-bind (right down) (scroll-limits native)
    (destructuring-bind (x y) (offset native)
      (let ((scale (rendered-backend-scale backend)))
        (append (when (or (plusp right) (plusp down)) (list :clips-children t))
                (when (plusp right)
                  (list :scroll-x (* x scale) :scroll-x-min 0 :scroll-x-max (* right scale)))
                (when (plusp down)
                  (list :scroll-y (* y scale) :scroll-y-min 0 :scroll-y-max (* down scale))))))))

(defun in-the-back-p (backend native)
  "True for a surface with another one on top of it: what it scrolls stands still, for a person too."
  (let ((stage (backend-stage backend)))
    (and (member native (stage-surfaces stage)) (not (eq native (stage-top stage))))))

(defun scroll-actions (backend native)
  (multiple-value-bind (right down) (scroll-limits native)
    (unless (in-the-back-p backend native)
      (append (when (plusp down) '(:scroll-up :scroll-down))
              (when (plusp right) '(:scroll-left :scroll-right))
              (when (or (plusp right) (plusp down)) '(:set-scroll-offset))))))

(defun scrolled-p (native)
  "True when NATIVE is in something that can scroll."
  (loop for inner = native then outer
        for outer = (and (not (float-p inner)) (native-parent inner))
        while outer
        thereis (and (scrolls-p outer)
                     (or (scrolled-by-p inner outer) (eq (native-kind outer) :menu)))))

(defun list-scrolls-p (native)
  "True when what NATIVE scrolls is a list of its own over the window, a node below it."
  (case (native-kind native)
    ((:select-input :combobox) t)
    (:menu (not (float-p native)))))

;;; ---- what a client can ask ----

(defparameter +taken-actions+
  '(((:button :submit-button :link :menu-item) :self (:click :focus))
    ((:checkbox :switch) :self (:click :focus))
    ((:radio-group :listbox :tree :table :tabs :alert :file-chooser) :self (:focus))
    ((:select-input :details :menu) :self (:click :focus :expand :collapse))
    ((:slider) :self (:focus :increment :decrement :set-value))
    ((:text-input :textarea) :self
     (:focus :set-value :replace-selected-text :set-text-selection))
    ((:number-input) :self
     (:focus :increment :decrement :set-value :replace-selected-text :set-text-selection))
    ((:date-input) :self (:focus :increment :decrement :set-text-selection))
    ((:combobox) :self (:click :focus :expand :collapse :set-value :replace-selected-text
                        :set-text-selection))
    ((:option) :self (:click))
    ((:tree-item) :self (:click :expand :collapse))
    ((:radio-group :select-input) :option (:click))
    ((:tabs) :tab (:click))
    ((:table) :header (:click))
    ((:table) :row (:click))
    ((:table) :previous (:click))
    ((:table) :next (:click))
    ((:split) :divider (:focus :increment :decrement :set-value))
    ((:alert) :button (:click))
    ((:file-chooser) :control (:set-value :replace-selected-text :set-text-selection))
    ((:file-chooser) :cancel (:click))
    ((:file-chooser) :choose (:click)))
  "(KINDS PART ACTIONS): what a part of a widget takes at one time or another, in the order of the
table of actions. Scrolling and a context menu are apart from it.")

(defparameter +secret-field-actions+ '(:focus :set-value)
  "What is taken of them by a secret field.")

(defparameter +changing-actions+
  '(:click :expand :increment :decrement :set-value :replace-selected-text)
  "What a read-only node does not take: it would change it, or open what does.")

(defun taken-actions (native part)
  (let ((actions (third (find-if (lambda (row)
                                   (and (member (native-kind native) (first row))
                                        (eq (second row) part)))
                                 +taken-actions+))))
    (if (secret-field-p native)
        (remove-if-not (lambda (action) (member action +secret-field-actions+)) actions)
        actions)))

(defun focusable-p (backend native)
  "True when the focus can go to NATIVE now."
  (let ((reader (reader-of backend)) (order (stage-order (backend-stage backend))))
    (unless (eq order (reader-order reader))
      (setf (reader-order reader) order)
      (clrhash (reader-focusable reader))
      (dolist (each order) (setf (gethash each (reader-focusable reader)) t)))
    (gethash native (reader-focusable reader))))

(defun offered-actions (backend native part &key (expanded :neither) off (scrolled (scrolled-p native)))
  "The :ACTIONS of a part of NATIVE. EXPANDED is its state, :NEITHER for what does not open. OFF
is true for a part that is not enabled itself."
  (let ((enabled (and (not off) (native-enabled-p native))) (self (eq part :self)))
    (append (when enabled
              (remove-if (lambda (action)
                           (or (and (prop native :read-only) (member action +changing-actions+))
                               (case action
                                 (:focus (not (focusable-p backend native)))
                                 (:expand (not (null expanded)))
                                 (:collapse (not (eq expanded t))))))
                         (taken-actions native part)))
            (when (and enabled self)
              (let ((menu (menu-of backend native)))
                (append (when (and menu (native-enabled-p menu)) '(:show-context-menu))
                        (unless (or (native-secrecy native) (list-scrolls-p native))
                          (scroll-actions backend native)))))
            (when scrolled '(:scroll-into-view)))))

;;; ---- the node of a native ----

(defun menu-open-p (backend native)
  (and (member native (open-menus (backend-stage backend))) (native-list native) t))

(defun expanded-state (backend native)
  "T or NIL for a native that opens and closes, else :NEITHER. A secret field does not tell."
  (if (secret-field-p native)
      :neither
      (case (native-kind native)
        (:details (and (prop native :open) t))
        ((:select-input :combobox) (eq native (stage-open-list (backend-stage backend))))
        (:menu (if (float-p native) :neither (menu-open-p backend native)))
        (:tree-item (if (opens-p native) (and (prop native :expanded) t) :neither))
        (t :neither))))

(defun popup-of (native)
  (unless (secret-field-p native)
    (case (native-kind native)
      ((:select-input :combobox) :listbox)
      (:menu (unless (float-p native) :menu)))))

(defun live-of (native)
  (let ((live (or (a11y native :live)
                  (and (eq (ui:node-role (native-node native)) :status) :polite))))
    (and (member live '(:polite :assertive)) live)))

(defun shared-properties (backend native role name rectangle &key (scrolled (scrolled-p native)))
  "What nodes of every kind say, NATIVE standing in RECTANGLE. Of a secret nothing that comes from
what the program or the person put into it."
  (flet ((flag (name) (and (prop native name) t)))
    (let ((expanded (expanded-state backend native)))
      (append (list (if (eq role :label) :value :label) name
                    :bounds (pixels backend rectangle)
                    :disabled (not (native-enabled-p native))
                    :read-only (flag :read-only) :required (flag :required) :busy (flag :busy)
                    :modal (and (modal-p native) t)
                    :live (live-of native)
                    :has-popup (popup-of native)
                    :actions (offered-actions backend native :self :expanded expanded
                                                                   :scrolled scrolled))
              (unless (eq expanded :neither) (list :expanded expanded))
              (unless (native-secrecy native)
                (append (list :description (description native name)
                              :tooltip (shown (prop native :tooltip))
                              :invalid (unless (blank-p (prop native :error)) :true))
                        (unless (list-scrolls-p native)
                          (scroll-properties backend native))))))))

(defun numbers (value low high step)
  "The numbers of a widget. What no double holds is left out: a host has no such number."
  (flet ((told (number) (and number (double-p number) number)))
    (list :numeric-value (told value) :min-numeric-value (told low) :max-numeric-value (told high)
          :numeric-value-step (told step))))

(defun toggled (checked)
  (case checked ((nil) :false) ((t) :true) (t :mixed)))

(defgeneric own-properties (kind backend native props)
  (:documentation "What a widget of KIND says of itself besides SHARED-PROPERTIES, a plist. It is
not asked of a secret.")
  (:method (kind backend native props)
    (declare (ignore kind backend native props))
    '()))

(defmacro define-properties (kinds (backend native props) &body body)
  "The OWN-PROPERTIES of widgets of KINDS."
  `(progn
     ,@(loop for kind in kinds
             collect `(defmethod own-properties ((kind (eql ,kind)) ,backend ,native ,props)
                        (declare (ignorable ,backend ,native ,props))
                        ,@body))))

(define-properties (:link) (backend native props)
  (list :url (shown (getf props :href))))

(define-properties (:heading) (backend native props)
  (list :level (1- (or (getf props :level) 1))))

(define-properties (:checkbox :switch) (backend native props)
  (list :toggled (toggled (getf props :checked))))

(define-properties (:menu-item) (backend native props)
  (list :keyboard-shortcut (shown (getf props :shortcut))
        :toggled (when (member (ui:node-role (native-node native))
                               '(:menuitemcheckbox :menuitemradio))
                   (toggled (getf props :checked)))))

(define-properties (:slider) (backend native props)
  (let ((low (or (getf props :min) 0)))
    (numbers (or (getf props :value) low) low (or (getf props :max) 100) (or (getf props :step) 1))))

(define-properties (:progress) (backend native props)
  (when (getf props :value)
    (numbers (getf props :value) 0 (or (getf props :max) 1) nil)))

(define-properties (:toolbar) (backend native props)
  (list :orientation :horizontal))

(define-properties (:item-list :collection) (backend native props)
  (list :size-of-set (max (or (getf props :total) 0) (length (told-children native)))))

(define-properties (:listbox) (backend native props)
  (list :size-of-set (all-rows :listbox props)
        :multiselectable (eq (selection-mode native) :multiple)))

(define-properties (:tree) (backend native props)
  (list :size-of-set (nth-value 1 (placed-children native)) ; each open item counts its own
        :multiselectable (eq (selection-mode native) :multiple)))

(define-properties (:radio-group) (backend native props)
  (list :size-of-set (length (getf props :options))))

(define-properties (:tabs) (backend native props)
  (list :size-of-set (length (getf props :tabs))))

(define-properties (:table) (backend native props)
  (let ((rows (length (getf props :rows))))
    (list :size-of-set rows :row-count (1+ rows) :column-count (length (getf props :columns))
          :multiselectable (eq (selection-mode native) :multiple))))

(define-properties (:select-input) (backend native props)
  (list :value (field-value :select-input props '())
        :placeholder (shown (getf props :placeholder))))

(define-properties (:text-input :textarea :date-input :combobox) (backend native props)
  (list :placeholder (shown (getf props :placeholder))
        :text-selection (text-selection backend native)))

(define-properties (:number-input) (backend native props)
  (append (numbers (parse-decimal (shown (getf props :value))) (getf props :min) (getf props :max)
                   (or (getf props :step) 1))
          (list :placeholder (shown (getf props :placeholder))
                :text-selection (text-selection backend native))))

;;; ---- what is below it ----

(defun told-p (native)
  "True when a client is told of NATIVE, when it is told of what NATIVE is in."
  (and (native-rectangle native) (not (a11y native :hidden))))

(defun told-children (native)
  "The natives in the flow of NATIVE that a client is told of. What is merged into a name is none
of them."
  (unless (a11y native :merge)
    (remove-if-not #'told-p (flow-children native))))

(defun hidden-inside-p (native)
  "True when NATIVE is hidden from clients, or what it is in is."
  (loop for each = native then (native-parent each)
        while each thereis (a11y each :hidden)))

(defun told-floats (native)
  "The floats in what NATIVE, a surface, shows that a client is told of, those in front last."
  (stable-sort (remove-if (lambda (float) (or (not (told-p float)) (hidden-inside-p float)))
                          (shown-floats native))
               #'< :key #'surface-order))

(defun front-surface (backend)
  "The surface that shows alone: the modal one in front, or the window when there is none."
  (let ((window (stage-window (backend-stage backend))))
    (or (find-if #'modal-p (told-floats window) :from-end t) window)))

(defun menu-over (backend)
  "The menu of a bar, in a list, that is open while a modal surface shows. A bar is right in the
window, so the menu is no part of the surface: it is on top, and until it closes the surface does
nothing."
  (let ((menu (first (open-menus (backend-stage backend)))))
    (when (and menu (not (float-p menu)) (told-p menu) (not (hidden-inside-p menu)))
      (list menu))))

(defun natives-inside (backend native)
  "The natives right below NATIVE in the tree. What shows alone, the window or the modal surface in
front of it, has its floats as well, and the context menu that is open. The window behind a modal
surface has that one, and a menu that is open over it."
  (let* ((stage (backend-stage backend)) (menu (first (open-menus stage)))
         (window (stage-window stage))
         (front (when (or (eq native window) (modal-p native)) (front-surface backend))))
    (cond ((eq native front)
           (append (told-children native) (told-floats native)
                   (when (and menu (float-p menu) (native-list menu)) (list menu))))
          ((eq native window) (cons front (menu-over backend)))
          (t (told-children native)))))

(defun active-part (backend native)
  "The part of NATIVE the keys are on, (PART INDEX), or NIL for all of it."
  (cond ((eq native (stage-open-list (backend-stage backend)))
         (list :option (view native :option)))
        ((eq (native-kind native) :split) (list :divider nil))
        ((eq (native-kind native) :file-chooser) (list (or (view native :button) :control) nil))
        (t (let ((part (cursor-part backend native)))
             (and (consp part) part)))))

(defun find-part (part index inside)
  "The voice of PART INDEX among the voices INSIDE a native and below those."
  (loop for voice in inside
        thereis (and (voice-p voice)
                     (if (and (eq (voice-part voice) part) (eql (voice-index voice) index))
                         voice
                         (find-part part index (voice-inside voice))))))

(defun active-descendant (backend native inside)
  "The id of the part of NATIVE the keys are on, when that is one of the nodes INSIDE it."
  (destructuring-bind (&optional part index) (active-part backend native)
    (let ((voice (and part (find-part part index inside))))
      (and voice (voice-id voice)))))

(defun standing-place (native)
  "Where the node of NATIVE stands: a context menu is its list."
  (if (and (eq (native-kind native) :menu) (float-p native))
      (native-list native)
      (native-rectangle native)))

(defun speak (backend native natives)
  "The voice of NATIVE with NATIVES right below it."
  (let* ((name (told-name backend native)) (role (told-role native name))
         (kind (native-kind native)) (props (props-of backend native))
         (secret (native-secrecy native))
         (inside (if secret
                     (secret-voices backend native props natives)
                     (voices-inside kind backend native props natives))))
    (new-voice backend (native-id backend native) role
               (in-order (append (unless secret (own-properties kind backend native props))
                                 ;; the row of a secret list would tell which one is chosen
                                 (when (or (not secret) (eq kind :alert))
                                   (list :active-descendant
                                         (active-descendant backend native inside)))
                                 (shared-properties backend native role name
                                                    (standing-place native))))
               :native native :inside inside)))
