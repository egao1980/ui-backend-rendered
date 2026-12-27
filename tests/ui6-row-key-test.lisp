(in-package #:ui-backend-rendered/tests)

;;; A table with :ROW-KEY (ui-protocol 0.21.0): for a client a row is its record, wherever it stands.
;;; Without keys a row is its place, as before.

(defun start-people (&rest options)
  "A table of the model's :ROWS, by name when it has none, each record named by its name."
  (start (program (lambda (model)
                    (ui:window (list (apply #'ui:table (getf model :rows '(("Ada" 36) ("Bob" 25) ("Cid" 41)))
                                            (list (canvas:column "Name" #'first :name "n")
                                                  (canvas:column "Age" #'second :name "a"))
                                            :key "t" options))
                               :key "main" :title "T"))
                  :update #'set-update)))

(defun row-ids (tree)
  "(NAME ID ID-OF-CELL...) for each row of data in TREE, in their order."
  (loop for node in (children-of tree (access-node tree :table))
        when (and (eq (role-of node) :row) (name-of node))
          collect (list* (name-of node) (first node) (mapcar #'first (children-of tree node)))))

(defun give-rows (run &rest rows)
  (ui:ui-send (list :set :rows rows) run)
  (ui:ui-run-step run))

(defun ids-of-row (rows name) (rest (assoc name rows :test #'equal)))

(deftest a-row-keeps-its-identity
  (let* ((run (start-people :row-key #'first)) (client (make-client run))
         (before (row-ids (client-tree client))))
    (give-rows run '("Bob" 25) '("Ada" 36) '("Cid" 41))
    (follow client)
    (let ((after (row-ids (client-tree client))))
      (ok (equal (mapcar #'first after) '("Bob, 25" "Ada, 36" "Cid, 41")))
      (dolist (name '("Ada, 36" "Bob, 25" "Cid, 41"))
        (ok (equal (ids-of-row after name) (ids-of-row before name)) name)))
    (ok (same-as-asked-p client))
    (ok (null (tree-problems (tree run))))))

(deftest a-record-that-changes-goes-and-comes
  (let* ((run (start-people :row-key #'first)) (before (row-ids (tree run))))
    (give-rows run '("Ada" 37) '("Cid" 41) '("Dan" 1))
    (let ((after (row-ids (tree run))))
      (ok (equal (ids-of-row after "Ada, 37") (ids-of-row before "Ada, 36")) "another age, the same record")
      (ok (equal (ids-of-row after "Cid, 41") (ids-of-row before "Cid, 41")))
      (ok (not (member (first (ids-of-row after "Dan, 1")) (mapcar #'second before)))
          "a new record is no old one"))))

(deftest a-client-means-the-record
  (let* ((run (start-people :row-key #'first :selection-mode :single :on-select :chosen))
         (ada (first (ids-of-row (row-ids (tree run)) "Ada, 36"))))
    (give-rows run '("Bob" 25) '("Cid" 41) '("Ada" 36))
    (ask-for run :click ada)
    (ok (equal (last (program-log (ui:ui-run-program run))) '((:chosen ("Ada")))))))

(deftest the-current-row-stays-with-its-record
  (let ((run (start-people :row-key #'first :selection-mode :single)))
    (press run "ArrowDown")
    (let ((current (name-of (focused-node (tree run)))))
      (ok (equal current "Bob, 25"))
      (give-rows run '("Bob" 25) '("Cid" 41) '("Ada" 36))
      (ok (equal (name-of (focused-node (tree run))) current)))))

(deftest without-keys-a-row-is-its-place
  (let* ((run (start-people)) (before (row-ids (tree run))))
    (give-rows run '("Bob" 25) '("Ada" 36) '("Cid" 41))
    (ok (equal (mapcar #'rest (row-ids (tree run))) (mapcar #'rest before)))))
