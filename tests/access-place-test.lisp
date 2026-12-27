(in-package #:ui-backend-rendered/tests)

;;; The accessibility tree of a run: where a node is, what has the focus, what is not there, ids,
;;; and how much is made.

(defun numbered-options (count)
  (loop for i below count collect (ui:option (format nil "o~D" i) :key i)))

(defun scaled (rectangle scale) (mapcar (lambda (number) (* number scale)) rectangle))

(defun ids-of (tree role)
  "The ids of the nodes with ROLE and their names."
  (loop for node in (nodes-of tree) when (eq (role-of node) role)
        collect (cons (name-of node) (first node))))

;;; ---- bounds ----

(deftest-parametrize bounds-are-in-pixels ((scale) (1) (3/2) (2))
  (let* ((run (start (window-of (ui:button "B" :key "b") (letters-tree)) :scale scale)) (tree (tree run)))
    (ok (equal (said (access-node tree :window) :bounds) (scaled '(0 0 400 300) scale)))
    (ok (equal (said (access-node tree :button "B") :bounds)
               (scaled (core:rendered-rectangle run '("main" "b")) scale)))
    (ok (equal (said (access-node tree :tree-item "C") :bounds)
               (scaled (core:rendered-rectangle run '("main" "l") :row 2) scale)))))

(deftest what-is-scrolled-away-is-there
  (let* ((run (start (window-of (ui:button "First" :key "a")
                                (ui:stack (loop for i below 30 collect (ui:text (format nil "~D" i)))
                                          :key "c")
                                (ui:button "Last" :key "z"))))
         (tree (tree run)) (window (access-node tree :window))
         (last (access-node tree :button "Last")))
    (ok (said window :clips-children))
    (ok (eql (said window :scroll-y) 0))
    (ok (eql (said window :scroll-y-min) 0))
    (ok (> (second (said last :bounds)) 300) "below the window")
    (ok (member :scroll-into-view (said last :actions)))
    (input run :wheel :x 200 :y 150 :dx 0 :dy 10000)
    (let* ((tree (tree run)) (window (access-node tree :window)))
      (ok (plusp (said window :scroll-y-max)))
      (ok (= (said window :scroll-y) (said window :scroll-y-max)))
      (ok (minusp (second (said (access-node tree :button "First") :bounds))) "not clipped")
      (ok (<= (second (said (access-node tree :button "Last") :bounds)) 300)))))

;;; ---- the focus ----

(defun focus-name (run) (let ((node (focused-node (tree run)))) (list (role-of node) (name-of node))))

(deftest the-focus-is-the-cores
  (let ((run (start (window-of (ui:button "A" :key "a") (ui:button "B" :key "b")))))
    (ok (equal (focus-name run) '(:button "A")))
    (press run "Tab")
    (ok (equal (focus-name run) '(:button "B")))))

(deftest with-nothing-to-focus-it-is-the-window
  (let ((tree (tree (start (window-of (ui:text "a" :key "a"))))))
    (ok (eql (getf tree :focus) (getf tree :root)))))

(deftest-parametrize the-focus-is-on-the-part
    ((node keys before after)
     ((ui:listbox (numbered-options 3) :key "x" :label "L") '("ArrowDown")
      '(:list-box-option "o0") '(:list-box-option "o1"))
     ((letters-tree) '("ArrowDown") '(:tree-item "A") '(:tree-item "B"))
     ((ui:tabs '(("one" . "One") ("two" . "Two")) :key "x") '("ArrowRight")
      '(:tab "One") '(:tab "Two"))
     ((ui:radio-group "g" '("a" "b") :legend "G" :key "x" :initial-value "a") '("ArrowDown")
      '(:radio-button "a") '(:radio-button "b"))
     ((ui:split (list (ui:text "l") (ui:text "r")) :key "x" :initial-position 40) '()
      '(:splitter nil) '(:splitter nil))
     ((ui:alert "Sure?" :title "T" :key "x" :buttons '(("Yes" . 1) ("No" . 0))) '("Tab")
      '(:button "Yes") '(:button "No"))
     ((table-of-people :selection-mode :single) '("ArrowDown") '(:row "Ada, 36") '(:row "Bob, 41")))
  (let ((run (start (window-of node))))
    (ok (equal (focus-name run) before))
    (let ((id (first (focused-node (tree run)))))
      (apply #'press run keys)
      (ok (equal (focus-name run) after))
      (ok (eq (null keys) (eql id (first (focused-node (tree run))))) "another node"))))

(deftest the-row-with-the-focus-of-a-table
  (let ((run (start (window-of (table-of-people :selection-mode :single)))))
    (press run "ArrowDown")
    (ok (eql (said (focused-node (tree run)) :row-index) 2))))

;;; ---- what a client does not see ----

(deftest a-modal-surface-is-alone
  (let* ((run (start-nodes (lambda (model)
                             (list* (ui:button "Below" :key "b")
                                    (and (getf model :open)
                                         (list (ui:dialog (list (ui:button "In" :key "i"))
                                                          :key "d" :title "Dlg")))))
                           '(:open nil)))
         (below (access-node (tree run) :button "Below")))
    (set-model run :open t)
    (let ((tree (tree run)))
      (ok (equal (shape tree) '(:window "T" (:dialog "Dlg" (:button "In")))))
      (ok (said (access-node tree :dialog) :modal))
      (ok (equal (name-of (focused-node tree)) "In")))
    (set-model run :open nil)
    (ok (eql (first (access-node (tree run) :button "Below")) (first below))
        "what was below it is the same node")))

(deftest a-dialog-that-is-not-modal
  (ok (equal (shape (tree (start (window-of (ui:button "Below" :key "b")
                                            (ui:dialog (list (ui:button "In" :key "i"))
                                                       :key "d" :title "Dlg" :modal nil)))))
             '(:window "T" (:button "Below") (:dialog "Dlg" (:button "In"))))))

(deftest-parametrize what-is-hidden-is-not-there
    ((node) ((ui:text "gone" :a11y '(:hidden t))) ((ui:text "gone" :visible nil))
     ((ui:stack (list (ui:text "gone")) :a11y '(:hidden t))))
  (ok (equal (shape (tree (start (window-of node (ui:text "here")))))
             '(:window "T" (:label "here")))))

(deftest what-is-closed-is-not-there
  (let ((run (start (window-of (ui:details "More" (list (ui:text "inner")) :key "d" :initial-open nil)
                               (file-menu)))))
    (ok (null (access-node (tree run) :label "inner")))
    (ok (null (access-node (tree run) :menu)))
    (click run '("main" "d") :part :summary)
    (ok (access-node (tree run) :label "inner"))))

(deftest a-context-menu-is-there-while-it-is-open
  (let ((run (start (window-of (ui:button "Info" :key "b" :context-menu "cm")
                               (ui:menu "Info" (list (ui:menu-item "Copy" :key "c" :on-click :copy))
                                        :key "cm")))))
    (ok (equal (shape (tree run)) '(:window "T" (:button "Info"))))
    (click run '("main" "b") :button :right)
    (ok (equal (shape (tree run)) '(:window "T" (:button "Info") (:menu "Info" (:menu-item "Copy")))))
    (ok (equal (focus-name run) '(:menu-item "Copy")))))

;;; ---- rows ----

(deftest rows-in-view-and-one-beyond
  (let ((run (start (window-of (ui:listbox (numbered-options 1000) :key "x" :label "L")))))
    (flet ((places () (mapcar (lambda (node) (said node :position-in-set))
                              (remove :list-box-option (nodes-of (tree run)) :key #'role-of
                                                                             :test-not #'eq))))
      ;; the rows are 24 high, from 43 to 279
      (ok (equal (places) (loop for i to 10 collect i)))
      (ok (eql (said (access-node (tree run) :list-box) :size-of-set) 1000))
      (input run :wheel :x 200 :y 150 :dx 0 :dy 1200)
      (let ((places (places)))
        (ok (plusp (first places)))
        (ok (equal places (loop for i from (first places) to (car (last places)) collect i)))
        (ok (<= 10 (length places) 13))))))

;;; ---- ids ----

(deftest a-row-is-its-key
  (let ((run (start-model (lambda (model)
                            (ui:listbox (loop for key in (getf model :keys)
                                              collect (ui:option key :key key))
                                        :key "x" :label "L"))
                          '(:keys ("a" "b" "c"))))
        (before '()) (after '()))
    (flet ((id (name ids) (cdr (assoc name ids :test #'equal))))
      (setf before (ids-of (tree run) :list-box-option))
      (set-model run :keys '("c" "new" "a"))
      (setf after (ids-of (tree run) :list-box-option))
      (ok (equal (mapcar #'car after) '("c" "new" "a")))
      (ok (eql (id "c" after) (id "c" before)))
      (ok (eql (id "a" after) (id "a" before)))
      (ok (not (rassoc (id "new" after) before)) "an id is not used again")
      (set-model run :keys '("other"))
      (ok (not (rassoc (id "other" (ids-of (tree run) :list-box-option))
                       (append before after)))))))

(deftest a-node-keeps-its-id
  (let* ((run (start-model (lambda (model) (ui:button (getf model :text) :key "x"))
                           '(:text "One")))
         (id (first (access-node (tree run) :button))))
    (set-model run :text "Two")
    (ok (eql (first (access-node (tree run) :button "Two")) id))))

(deftest ids-do-not-depend-on-when-they-are-asked-for
  (flet ((told (early)
           (let ((run (start (window-of (letters-tree) (file-menu)))))
             (when early (tree run))
             (press run "ArrowDown")
             (nested (tree run)))))
    (ok (equal (told t) (told nil)))))

;;; ---- how much is made ----

(defun made (run) (getf (core:rendered-counts run) :accessibility))

(deftest nothing-is-made-until-it-is-asked-for
  (let* ((host (core:make-recording-host))
         (run (start (gallery:gallery-program :counter) :host host)))
    (dotimes (i 3) (press run "Space"))
    (ok (eql (made run) 0))
    (ok (null (calls-of host :accessibility)))
    (tree run)
    (ok (eql (made run) 4))))

(deftest the-tree-of-a-long-table
  (let ((run (start (window-of (ui:table (loop for i below 10000 collect (list i (* i i)))
                                         (list (canvas:column "N" #'first :name "n")
                                               (canvas:column "Square" #'second :name "s"))
                                         :key "t" :caption "Squares")))))
    (let ((tree (tree run)))
      (ok (eql (said (access-node tree :table) :row-count) 10001))
      (ok (< (made run) 60)))))

(deftest-parametrize there-is-no-tree-on-another-thread
    ((call) (#'core:rendered-accessibility-tree)
     ((lambda (run) (core:rendered-accessibility-update run 1)))
     ((lambda (run) (core:rendered-accessibility-act run '(:action :click :target 1))))
     ((lambda (run) (core:rendered-text-lines run '("main" "t")))))
  (let ((run (start (window-of (ui:text-input "t" :key "t")))))
    ;; an error that leaves the thread would end the process
    (ok (eq (bt:join-thread (bt:make-thread (lambda ()
                                              (handler-case (funcall call run)
                                                (error (condition) (type-of condition))))))
            'ui:ui-wrong-thread))))
