(in-package #:ui-backend-rendered/tests)

;;; For the tests of the accessibility tree: reading a tree, a client that keeps one by its updates,
;;; and the rules every tree keeps.

;;; ---- a node and a tree ----

(defun tree (run) (core:rendered-accessibility-tree run))
(defun nodes-of (tree) (getf tree :nodes))
(defun node-with (tree id) (find id (nodes-of tree) :key #'first))
(defun role-of (node) (second node))
(defun said (node name) (getf (third node) name))
(defun says-p (node name) (loop for (each) on (third node) by #'cddr thereis (eq each name)))
(defun name-of (node) (or (said node :label) (said node :value)))

(defun access-node (tree role &optional name)
  "The first node of TREE with ROLE, of those called NAME when it is given."
  (find-if (lambda (node)
             (and (eq (role-of node) role) (or (null name) (equal (name-of node) name))))
           (nodes-of tree)))

(defun children-of (tree node) (mapcar (lambda (id) (node-with tree id)) (fourth node)))

(defun names-of (tree role)
  "The names of the nodes with ROLE, in the order of the tree."
  (loop for node in (nodes-of tree) when (eq (role-of node) role) collect (name-of node)))

(defun focused-node (tree)
  "What a client is told has the focus: the active descendant of the node that has it, or the node."
  (let ((node (node-with tree (getf tree :focus))))
    (or (node-with tree (said node :active-descendant)) node)))

(defun nested (tree)
  "TREE as (ROLE PROPERTIES CHILD...), with the number of a node in the order of the tree, the root
being 1, in place of its id: the form of the trees written by hand and of the frozen ones."
  (labels ((number-of (id) (1+ (position id (nodes-of tree) :key #'first)))
           (place (place) (cons (number-of (car place)) (cdr place)))
           (form (id)
             (destructuring-bind (role properties children) (rest (node-with tree id))
               (list* role
                      (loop for (name value) on properties by #'cddr
                            collect name
                            collect (case name
                                      ((:active-descendant :previous-on-line :next-on-line)
                                       (number-of value))
                                      (:text-selection (mapcar #'place value))
                                      (t value)))
                      (mapcar #'form children)))))
    (and (getf tree :root) (form (getf tree :root)))))

(defun without (names form)
  "FORM, a nested tree, without the properties NAMES."
  (destructuring-bind (role properties &rest children) form
    (list* role
           (loop for (name value) on properties by #'cddr
                 unless (member name names) collect name and collect value)
           (mapcar (lambda (child) (without names child)) children))))

(defun shape (tree)
  "TREE as (ROLE NAME CHILD...)."
  (labels ((form (node) (list* (role-of node) (name-of node)
                               (mapcar #'form (children-of tree node)))))
    (form (node-with tree (getf tree :root)))))

;;; ---- a client ----

(defun reached (tree)
  "The nodes of TREE that are its root or below it, in the order of the tree."
  (let ((table (make-hash-table)) (found '()))
    (dolist (node (nodes-of tree)) (setf (gethash (first node) table) node))
    (labels ((visit (id)
               (let ((node (gethash id table))) (push node found) (mapc #'visit (fourth node)))))
      (when (getf tree :root) (visit (getf tree :root))))
    (nreverse found)))

(defun apply-update (tree update)
  "What a client that has TREE has after UPDATE, as AccessKit applies one."
  (if (null update)
      tree
      (let* ((new (mapcar #'first (nodes-of update)))
             (merged (list :token (getf update :token) :root (getf update :root)
                           :focus (getf update :focus)
                           :nodes (append (nodes-of update)
                                          (remove-if (lambda (node) (member (first node) new))
                                                     (nodes-of tree))))))
        (setf (getf merged :nodes) (reached merged))
        merged)))

(defclass client ()
  ((run :initarg :run :reader client-run)
   (tree :accessor client-tree)
   (last-update :initform nil :accessor client-update :documentation "What FOLLOW got last.")))

(defmethod initialize-instance :after ((client client) &key)
  (setf (client-tree client) (tree (client-run client))))

(defun make-client (run) (make-instance 'client :run run))

(defun follow (client)
  "Ask for what changed and keep it -> the changed nodes."
  (let ((update (core:rendered-accessibility-update (client-run client)
                                                    (getf (client-tree client) :token))))
    (setf (client-update client) update
          (client-tree client) (apply-update (client-tree client) update))
    (nodes-of update)))

;;; ---- requests ----

(defun ask-for (run action target &optional (data nil data-p))
  "The request ACTION on TARGET, a node or an id, then the batch -> the answer."
  (prog1 (core:rendered-accessibility-act
          run (list* :action action :target (if (consp target) (first target) target)
                     (and data-p (list :data data))))
    (ui:ui-run-step run)))

(defun ask-node (run action role name &rest data)
  "The same of the node with ROLE called NAME."
  (apply #'ask-for run action (access-node (tree run) role name) data))

;;; ---- what every tree keeps ----

(defun utf-8-length (string)
  (loop for character across string
        for code = (char-code character)
        sum (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(defun ordered-p (names table)
  "True when NAMES are of TABLE, each once at most and in its order."
  (let ((places (mapcar (lambda (name) (position name table :key #'first)) names)))
    (and (notany #'null places) (or (null places) (apply #'< places)))))

(defun wrong (&rest cases)
  "The names of CASES, a plist of a name and whether it is wrong, that are."
  (loop for (name wrong-p) on cases by #'cddr when wrong-p collect name))

(defun run-problems (node)
  "What is wrong with NODE, a text run."
  (let* ((lengths (said node :character-lengths)) (count (length lengths))
         (starts (said node :word-starts)))
    (wrong :lengths (/= (reduce #'+ lengths) (utf-8-length (said node :value)))
           :a-length (notevery (lambda (length) (<= 1 length 255)) lengths)
           :too-long (> count 255)
           :word-starts (not (and (or (null starts) (apply #'< starts))
                                  (every (lambda (start) (< start count)) starts)))
           :places (and (says-p node :bounds)
                        (not (= count (length (said node :character-positions))
                                (length (said node :character-widths)))))
           :direction (not (says-p node :text-direction))
           :children (fourth node))))

(defun known-roles (words)
  (append (mapcar #'second (getf words :roles)) (mapcar #'second (getf words :classes))
          (mapcar #'third (getf words :parts)) '(:generic-container :password-input)))

(defun node-problems (table node words)
  "What is wrong with NODE by the tables WORDS. TABLE has the nodes of its tree by their ids."
  (destructuring-bind (id role properties children) node
    (let ((names (loop for (name) on properties by #'cddr collect name))
          (actions (said node :actions)))
      (append
       (wrong :id (not (typep id '(integer 1 18446744073709551615)))
              :role (not (member role (known-roles words)))
              :order (not (ordered-p names (getf words :properties)))
              :actions (or (and (says-p node :actions) (null actions))
                           (not (ordered-p actions (getf words :actions))))
              :a-child (notevery (lambda (child) (gethash child table)) children)
              :named-label (and (eq role :label) (says-p node :label))
              :named-container (and (eq role :generic-container) (says-p node :label))
              :disabled (and (said node :disabled) (set-difference actions '(:scroll-into-view)))
              :password (and (eq role :password-input)
                             (or children (says-p node :value) (says-p node :text-selection))))
       (loop for (name value) on properties by #'cddr
             for type = (second (assoc name (getf words :properties)))
             unless (and type (typep value type)) collect name)
       (loop for name in '(:active-descendant :previous-on-line :next-on-line)
             when (and (says-p node name) (not (gethash (said node name) table))) collect name)
       (loop for (run . index) in (said node :text-selection)
             for place = (and (member run children) (gethash run table))
             unless (and place (eq (role-of place) :text-run)
                         (<= 0 index (length (said place :character-lengths))))
               collect :text-selection)
       (when (eq role :text-run) (run-problems node))))))

(defun tree-problems (tree)
  "What is wrong with TREE, (ID PROBLEM...) for each node with something wrong; NIL for a good one."
  (let* ((words (core:rendered-accessibility-words)) (nodes (nodes-of tree))
         (ids (mapcar #'first nodes)) (table (make-hash-table))
         (children (loop for node in nodes append (fourth node))))
    (dolist (node nodes) (setf (gethash (first node) table) node))
    (append
     (unless (= (length ids) (hash-table-count table)) '((:tree :an-id-twice)))
     (unless (= (length children) (length (remove-duplicates children))) '((:tree :a-child-twice)))
     (unless (equal nodes (reached tree)) '((:tree :not-in-order)))
     (unless (gethash (getf tree :focus) table) '((:tree :no-focus)))
     (loop for node in nodes
           for problems = (node-problems table node words)
           when problems collect (cons (first node) problems)))))
