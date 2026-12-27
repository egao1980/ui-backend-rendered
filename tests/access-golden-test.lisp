(in-package #:ui-backend-rendered/tests)

;;; The accessibility tree of every gallery program, frozen in access-goldens.sexp: as it starts and
;;; after its agent script, at scale 1. An entry is (NAME MOMENT TREE), a tree as NESTED has it.

(defun gallery-trees (name)
  "((NAME :START TREE) (NAME :END TREE)) of the gallery program NAME."
  (call-with-placeholders
   (lambda ()
     (let ((run (start-on (make-backend :width 640 :height 480) (gallery:gallery-program name)
                          :agent-access :act)))
       (flet ((entry (moment) (list name moment (nested (tree run)))))
         (let ((start (entry :start)))
           (dolist (step (gallery:gallery-agent-script name)) (script-step run step nil))
           (list start (entry :end))))))))

(defun access-goldens-path ()
  (asdf:system-relative-pathname "ui-backend-impeller" "tests/core/access-goldens.sexp"))

(defun read-access-goldens ()
  (with-open-file (in (access-goldens-path) :external-format :utf-8)
    (with-standard-io-syntax
        (let ((*read-eval* nil)) (loop for entry = (read in nil) while entry collect entry)))))

(defun print-tree (tree out indentation)
  "TREE with one node a line, so that a diff names the nodes that changed."
  (destructuring-bind (role properties &rest children) tree
    (format out "~%~v@T(~S ~S" indentation role properties)
    (dolist (child children) (print-tree child out (1+ indentation)))
    (write-string ")" out)))

(defun write-access-goldens ()
  "Write access-goldens.sexp again from what the core tells now, and return its path. No test calls
this. Use it after a wanted change, then read the file's diff: each line in it is a change a person
with a screen reader hears."
  ;; made before the printer is set up, which some of the programs use too
  (let ((entries (mapcan #'gallery-trees (probe-names))))
    (with-open-file (out (access-goldens-path) :direction :output :if-exists :supersede
                                               :external-format :utf-8)
      (with-standard-io-syntax
          (let ((*print-case* :downcase) (*print-readably* nil))
            (format out ";;; Written by WRITE-ACCESS-GOLDENS in access-golden-test.lisp, which says what this is.")
            (loop for (name moment tree) in entries
                  do (format out "~%(~S ~S" name moment)
                     (print-tree tree out 1)
                     (write-string ")" out))
            (terpri out)))))
  (access-goldens-path))

(defun tree-difference (golden tree)
  "NIL when TREE is GOLDEN, else the first two nodes that differ, in the order of the tree."
  (cond ((equal golden tree) nil)
        ((or (null golden) (null tree)
             (not (equal (subseq golden 0 2) (subseq tree 0 2)))
             (/= (length golden) (length tree)))
         (flet ((node (tree) (list (first tree) (second tree) (length (cddr tree)) :children)))
           (list :frozen (node golden) :now (node tree))))
        (t (some #'tree-difference (cddr golden) (cddr tree)))))

(deftest the-trees-of-the-gallery-are-as-frozen
  (let ((goldens (read-access-goldens)))
    (ok (equal (mapcar #'first goldens) (loop for name in (probe-names) collect name collect name))
        "every program is there, in order")
    (dolist (name (probe-names))
      (loop for (nil moment tree) in (gallery-trees name)
            for golden = (find-if (lambda (entry) (and (eq (first entry) name) (eq (second entry) moment)))
                                  goldens)
            for difference = (tree-difference (third golden) tree)
            do (ok (null difference) (format nil "~A at the ~(~A~)~@[: ~S~]" name moment difference))))))
