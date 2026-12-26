(in-package #:ui-backend-rendered)

;;; What an assistive client reads of a run and asks of it, as data. The contract is "UI5 contract,
;;; the core (accessibility as data)" in cl-stack's docs/capabilities/ui.md.

(defun not-implemented (name)
  (error "~S is not implemented" name))

(defun rendered-accessibility-tree (run)
  "The accessibility tree of the window shown: a plist of :TOKEN, :ROOT and :FOCUS, two ids, and
:NODES, (ID ROLE PROPERTIES CHILDREN) each, a parent before its children. With no window the
root, the focus and the nodes are NIL. The next change is told to the host once."
  (declare (ignore run))
  (not-implemented 'rendered-accessibility-tree))

(defun rendered-accessibility-update (run token)
  "What changed since the answer that had TOKEN, in the form of RENDERED-ACCESSIBILITY-TREE with
only the nodes that are new or not as they were; NIL when nothing did. With a token that is not
the last one it is the whole tree. The next change is told to the host once."
  (declare (ignore run token))
  (not-implemented 'rendered-accessibility-update))

(defun rendered-accessibility-act (run request)
  "Do what an assistive client asks, by the rules a person's input goes by. REQUEST is a plist of
:ACTION, :TARGET, the id of a node, and :DATA -> (:DONE EVENT...) with the events the run took, as
RENDERED-INPUT has them, or (:REFUSED REASON)."
  (declare (ignore run request))
  (not-implemented 'rendered-accessibility-act))

(defun rendered-text-lines (run key-path &optional (first 0) count)
  "The lines of the text field at KEY-PATH as they show, COUNT of them from line FIRST, by default
all: a plist of :START and :END, indices of its text without the line break, :RECTANGLE (X Y WIDTH
HEIGHT) in the window, scrolled and not clipped, and :CLUSTERS, (START END X WIDTH DIRECTION) each
in the order of the text. NIL when no text field shows there, and for a secret one."
  (declare (ignore run key-path first count))
  (not-implemented 'rendered-text-lines))
