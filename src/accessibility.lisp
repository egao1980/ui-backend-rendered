(in-package #:ui-backend-rendered)

;;; What an assistive client reads of a run and asks of it, as data. The contract is "UI5 contract,
;;; the core (accessibility as data)" in cl-stack's docs/capabilities/ui.md.

(defun sign-of (backend native natives name)
  "What the voice of NATIVE depends on, with NATIVES right below it: the same as it was means the
same voice. What a pointer does to a widget is not in it."
  (let ((menu (menu-of backend native)) (stage (backend-stage backend)))
    (list (native-tick native) (native-node native) (backend-context backend) name natives
          (native-rectangle native) (native-viewport native) (native-extent native)
          (native-list native) (native-strip native) (native-given native)
          (native-secrecy native) (native-enabled-p native) (focusable-p backend native)
          (scrolled-p native) (in-the-back-p backend native) (and menu (native-enabled-p menu))
          (expanded-state backend native) (open-list-p backend native)
          ;; a line shows its start without the focus
          (and (line-field-p native) (eq native (stage-focus stage)))
          (composition-states backend native)
          ;; it is changed in place
          (copy-list (native-view native)))))

(defun voice-of (backend native)
  "The voice of NATIVE, the one it had when nothing it depends on changed."
  (let* ((account (account-of native)) (natives (natives-inside backend native))
         (sign (sign-of backend native natives (told-name backend native))))
    (unless (equal sign (account-sign account))
      (setf (account-voice account) (speak backend native natives)
            (account-sign account) sign))
    (account-voice account)))

(defun window-voices (backend)
  "The voices of the window shown, in the order of the tree; none when there is no window."
  (let ((window (stage-window (backend-stage backend))) (voices '()))
    (labels ((add (inside)
               (let ((voice (if (voice-p inside) inside (voice-of backend inside))))
                 (push voice voices)
                 (mapc #'add (voice-inside voice)))))
      (when (and window (native-rectangle window))
        (add window)))
    (nreverse voices)))

(defun keep-answer (reader root focus nodes news)
  "The tree of ROOT, FOCUS and the table NODES is the one the clients have now -> the answer that
gives them NEWS."
  (setf (reader-root reader) root
        (reader-focus reader) focus
        (reader-nodes reader) nodes
        ;; compared by EQ: a token of another run is not this one
        (reader-token reader) (list :answer (incf (reader-answers reader))))
  (list :token (reader-token reader) :root root :focus focus :nodes news))

(defun answer-clients (run changes-only-p)
  "The tree of RUN, or with CHANGES-ONLY-P what is new in it since the last answer, NIL when nothing
is."
  (let* ((backend (run-backend run)) (reader (reader-of backend)) (table (make-hash-table))
         (nodes (when (eq run (backend-run backend))
                  (mapcar #'voice-node (window-voices backend))))
         (root (first (first nodes))) (focused (stage-focus (backend-stage backend))))
    (loop for node in nodes do (setf (gethash (first node) table) node))
    (let* ((id (and focused (native-id backend focused)))
           (focus (if (gethash id table) id root)))
      (setf (reader-host-told-p reader) nil)
      (if changes-only-p
          (let ((news (remove-if (lambda (node)
                                   (equal node (gethash (first node) (reader-nodes reader))))
                                 nodes)))
            (when (or news (not (eql root (reader-root reader)))
                      (not (eql focus (reader-focus reader))))
              (keep-answer reader root focus table news)))
          (keep-answer reader root focus table nodes)))))

(defun tell-clients (backend)
  "Tell the host that there may be something new, once until a client asks again."
  (let* ((stage (backend-stage backend)) (reader (stage-reader stage)))
    (when (and reader (not (reader-host-told-p reader)) (not (stage-capture-p stage)))
      (setf (reader-host-told-p reader) t)
      (host-accessibility-changed (rendered-backend-host backend)))))

(defun rendered-accessibility-tree (run)
  "The accessibility tree of the window shown: a plist of :TOKEN, :ROOT and :FOCUS, two ids, and
:NODES, (ID ROLE PROPERTIES CHILDREN) each, a parent before its children. With no window the
root, the focus and the nodes are NIL. The next change is told to the host once."
  (ui:check-ui-thread run 'rendered-accessibility-tree)
  (answer-clients run nil))

(defun rendered-accessibility-update (run token)
  "What changed since the answer that had TOKEN, in the form of RENDERED-ACCESSIBILITY-TREE with
only the nodes that are new or not as they were; NIL when nothing did. With a token that is not
the last one it is the whole tree. The next change is told to the host once."
  (ui:check-ui-thread run 'rendered-accessibility-update)
  (let ((reader (stage-reader (backend-stage (run-backend run)))))
    (answer-clients run (and token reader (eq token (reader-token reader))))))
