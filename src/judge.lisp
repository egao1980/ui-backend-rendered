(in-package #:ui-backend-rendered)

;;; Asking the rules. The tree's facts are kept in the stage's program and brought up to
;;; date by their difference; the focus, a grab and the event come as assumptions.

(defun open-menus (stage)
  "The menus whose lists show, the outermost first."
  (let ((menus '()))
    (loop for native = (stage-open-menu stage) then (ancestor native '(:menu))
          while native do (push native menus))
    menus))

(defun menu-of (backend native)
  "The menu the :CONTEXT-MENU of NATIVE names: a child of its window, or NIL."
  (let ((key (prop native :context-menu)) (window (ancestor native '(:window))))
    (when (and key window)
      (find-if (lambda (child)
                 (and (eq (native-kind child) :menu)
                      (equal (ui:ui-handle-key (backend-run backend) (native-handle child))
                             key)))
               (native-children window)))))

(defun scrolls-p (native)
  "True when what NATIVE scrolls does not fit."
  (and (native-viewport native) (native-extent native)
       (some (lambda (size extent) (plusp (offset-limit size extent)))
             (cddr (native-viewport native)) (native-extent native))))

(defun resizable-p (native)
  "True for a split whose divider can be moved."
  (and (eq (native-kind native) :split)
       (or (prop native :on-change) (prop native :initial-position))
       t))

(defun native-facts (backend native position)
  "What the rules know about NATIVE, as the head of the rules' file lists it."
  (let ((stage (backend-stage backend))
        (handle (native-handle native)) (kind (native-kind native))
        (menu (menu-of backend native))
        (chord (host-chord (rendered-backend-host backend) (prop native :shortcut))))
    (flet ((when-true (test relation) (when test (list (list relation handle)))))
      (append
       (list (list :node handle kind) (list :position handle position))
       (when (native-parent native)
         (list (list :child (native-handle (native-parent native)) handle)))
       (when-true (prop native :enabled t) :enabled)
       (when-true (native-visible-p native) :visible)
       (when-true (eq native (stage-window stage)) :current)
       (when-true (and (eq kind :details) (prop native :open)) :expanded)
       (when-true (member native (open-menus stage)) :open)
       (when-true (eq native (stage-open-list stage)) :list-open)
       (when-true (and (eq kind :dialog) (modal-p native)) :modal-node)
       (case kind
         (:dialog (list (list :dismiss handle (or (prop native :dismiss) :request))))
         (:popover (list (list :dismiss handle (or (prop native :dismiss) :any)))))
       (when chord (list (list :shortcut handle chord)))
       (when-true (scrolls-p native) :scrollable)
       (when-true (native-strip native) :wide-strip)
       (loop for event in (case kind (:drawing-view '(:key :pointer)) (:window '(:drop :drop-text)))
             when (hears-p native event) collect (list :hears handle event))
       (when-true (prop native :read-only) :read-only)
       (when-true (resizable-p native) :resizable)
       (when menu (list (list :context-menu handle (native-handle menu))))
       (when-true (prop native :drag) :draggable)
       (when-true (and (prop native :on-drop) (not (eq kind :window))) :drop-target)))))

(defun tree-facts (backend)
  "The facts of the windows the stage is for, and of the trays. Rows are not among them: the widget
they are in is."
  (let ((stage (backend-stage backend)) (position 0) (facts '()))
    (labels ((add (native)
               (setf facts (nconc (native-facts backend native (incf position)) facts))
               (unless (member (native-kind native) +row-kinds+)
                 (mapc #'add (native-children native)))))
      (dolist (root (stage-roots stage))
        (when (in-stage-p stage root) (add root))))
    (loop for (kind chord) in (stage-subscriptions stage)
          when (eq kind :shortcut)
            do (push (list :subscribed (host-chord (rendered-backend-host backend) chord)) facts))
    facts))

(defun update-facts (backend)
  "Tell the program what came and what went. True when something did."
  (let* ((stage (backend-stage backend))
         (old (stage-facts stage)) (new (make-hash-table :test 'equal)) (came '()) (went '()))
    (dolist (fact (tree-facts backend))
      (setf (gethash fact new) t)
      (unless (gethash fact old) (push fact came)))
    (loop for fact being the hash-keys of old
          unless (gethash fact new) do (push fact went))
    (when (or came went)
      (logic:update (stage-program stage) :assert came :retract went)
      (setf (stage-facts stage) new)
      t)))

(defun ask (stage pattern &optional assume)
  "The answers to PATTERN: lists of the values of its variables, in their order."
  (loop for answer in (logic:query (stage-program stage) pattern :assume assume)
        collect (mapcar #'cdr answer)))

(defun judge-tree (backend)
  "Bring up to date which surface is on top and what the focus can reach."
  (let ((stage (backend-stage backend)))
    (when (update-facts backend)
      (count-one backend :programs)
      (flet ((natives (handles)
               (loop for handle in handles collect (find-native backend handle))))
        (setf (stage-top stage)
              (first (natives (mapcar #'first (ask stage '(:top ?h)))))
              (stage-surfaces stage)
              (natives (mapcar #'first (ask stage '(:is-surface ?h))))
              (stage-order stage)
              (natives (mapcar #'second (sort (ask stage '(:focus-order ?n ?h)) #'<
                                              :key #'first))))))))

;;; ---- one event ----

(defun cursor-off-p (backend native)
  "True when the row or option the keys are on in NATIVE is not for taking."
  (let ((index (cond ((eq native (stage-open-list (backend-stage backend)))
                      (view native :option))
                     ((member (native-kind native) '(:listbox :tree))
                      (current-row backend native)))))
    (and index (row-barred-p backend native index))))

(defun standing-facts (backend)
  "What changes too often to be kept in the program: the focus, its cursor, what is composed, and
what holds the pointer."
  (let* ((stage (backend-stage backend)) (focus (stage-focus stage)) (grab (stage-grab stage))
         (dragging (stage-dragging stage)) (composition (stage-composition stage)))
    (append (when focus (list (list :focus (native-handle focus))))
            (when (and focus (cursor-off-p backend focus))
              (list (list :cursor-off (native-handle focus))))
            (when composition
              (list (list :composing (native-handle (composition-native composition)))))
            (when grab
              (list (list :captured (native-handle (grab-native grab)) (grab-part grab))))
            (when dragging
              (list (list :captured (native-handle (row-widget dragging)) :drag))))))

(defun unshifted (chord)
  "CHORD without Shift, when that is its first modifier."
  (if (eql (mismatch "Shift+" chord) (length "Shift+"))
      (subseq chord (length "Shift+"))
      chord))

(defun plain-chord-p (chord)
  "True when CHORD would type a character."
  (let ((key (unshifted chord)))
    (or (= (length key) 1) (string= key "Space"))))

(defun meant-chord (host chord)
  "The chord of the rules' tables that CHORD stands for on HOST."
  (or (and (eq (host-platform host) :apple)
           (second (assoc chord +apple-keys+ :test #'equal)))
      chord))

(defun key-facts (backend chord)
  (let ((focus (stage-focus (backend-stage backend)))
        (meant (meant-chord (rendered-backend-host backend) chord)))
    (append (list (list :key meant))
            (unless (equal meant chord) (list (list :pressed chord)))
            (when (plain-chord-p chord) (list (list :plain 1)))
            (when (and focus (member (native-kind focus) '(:listbox :tree)))
              (let ((row (current-row backend focus)))
                (when row (row-facts backend (row-native focus row))))))))

(defun row-facts (backend row)
  "What the rules are told of ROW, the native of one or NIL, for an event about it."
  (when (and row (native-enabled-p row))
    (let ((handle (native-handle row)))
      (cons (list :row (native-handle (row-widget row)) handle)
            (loop for (name has) in `((:context-menu ,(menu-of backend row))
                                      (:drag ,(prop row :drag))
                                      (:on-drop ,(prop row :on-drop)))
                  when has collect (list :row-has handle name))))))

(defun pointer-facts (backend gesture hit)
  (when hit
    (let* ((native (hit-native hit)) (handle (native-handle native)))
      (append (list (list :pointer gesture (hit-part hit) handle))
              (when (and (member (hit-part hit) '(:row :option :toggle))
                         (row-barred-p backend native (hit-index hit)))
                (list (list :pointed-off handle)))
              (when (member gesture '(:context :drag :drop))
                (row-facts backend (hit-row hit)))))))

(defun judge (backend facts)
  "The intent of the lowest rank for the event FACTS state: (RANK ACTION HANDLE) or NIL. Of
two of one rank the first in logic-protocol's order is taken, always the same."
  (let ((stage (backend-stage backend)) (best nil))
    (when facts
      (count-one backend :programs)
      (dolist (intent (ask stage '(:intent ?r ?a ?h) (append facts (standing-facts backend))) best)
        (when (or (null best) (< (first intent) (first best)))
          (setf best intent))))))

(defun reasons (backend facts intent target)
  "RENDERED-EXPLAIN's plist for INTENT, or for none with the native TARGET."
  (let* ((stage (backend-stage backend)) (program (stage-program stage))
         (assume (append facts (standing-facts backend))))
    (flet ((proof (fact) (logic:explain program fact :assume assume))
           (holds (fact) (logic:holds-p program fact :assume assume)))
      (if intent
          (destructuring-bind (rank action handle) intent
            (list :intent (list rank action
                                (path-of (backend-run backend) (find-native backend handle)))
                  :proof (proof (cons :intent intent))))
          (list :intent nil
                :blocked
                (loop for (name fact) in (append
                                          (when target
                                            (let ((handle (native-handle target)))
                                              `((:off (:off ,handle)) (:hidden (:hidden ,handle))
                                                (:read-only (:read-only ,handle)) (:row-off (:row-off ,handle)))))
                                          '((:modal (:modal 1))))
                      when (holds fact) collect (list name (proof fact))))))))
