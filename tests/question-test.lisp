(in-package #:ui-backend-rendered/tests)

;;; An alert that asks something else begins at its first button, and what was pressed before a
;;; host drew the question is no answer to it. The program gives all its questions one key.

(defclass asking () ()
  (:documentation "The model is a plist: :NUMBER, the question asked, :LOG, the answers as (NUMBER
VALUE), newest first, and :STATUS, a text beside the alert."))

(defmethod ui:ui-init ((p asking))
  (list :number 1 :log '() :status ""))

(defmethod ui:ui-update ((p asking) model message)
  (destructuring-bind (&key number log status) model
    (destructuring-bind (kind &optional value) message
      (flet ((model (&key (number number) (log log) (status status))
               (list :number number :log log :status status)))
        (ecase kind
          (:answer (model :number (1+ number) :log (cons (list number value) log)))
          (:close (model :log (cons (list number :close) log)))
          (:next (model :number (1+ number)))
          (:status (model :status value)))))))

(defmethod ui:ui-view ((p asking) model)
  (list (ui:window (list (ui:text (getf model :status) :key "status")
                         ;; the third and the fourth in the same words
                         (ui:alert (format nil "Remove ~A?"
                                           (if (eql 4 (getf model :number)) 3 (getf model :number)))
                                   :key "alert" :title "Remove?"
                                   ;; fresh and equal at each redraw
                                   :buttons (list (cons "No" (list :answer :no))
                                                  (cons "Yes" (list :answer :yes)))
                                   :on-close (list :close)))
                   :key "main" :title "Asking")))

(defun start-asking ()
  "A run whose first question a host has drawn."
  (let ((run (start-on (make-backend) (make-instance 'asking) :agent-access :act)))
    (picture run)
    run))

(defun answers (run)
  (reverse (getf (ui:ui-model run) :log)))

(defun tell (run message)
  (ui:ui-send message run)
  (ui:ui-run-step run))

(defun key (run chord &optional (action :press))
  "A key press the program has not handled yet."
  (core:rendered-input run (list :key :chord chord :action action)))

(deftest another-question-begins-at-the-first-button
  (testing "after an answer"
    (let ((run (start-asking)))
      (press run "ArrowRight" "Enter")
      (picture run)
      (press run "Enter")
      (ok (equal '((1 :yes) (2 :no)) (answers run)))))
  (testing "when somebody else answered"
    (let ((run (start-asking)))
      (press run "ArrowRight")
      (ui:ui-act '("main" "alert") :dismiss :value "No" :run run)
      (ui:ui-run-step run)
      (picture run)
      (press run "Enter")
      (ok (equal '((1 :no) (2 :no)) (answers run)))))
  (testing "when the program asks something else"
    (let ((run (start-asking)))
      (press run "ArrowRight")
      (tell run '(:next))
      (picture run)
      (press run "Enter")
      (ok (equal '((2 :no)) (answers run)))))
  (testing "the next one in the same words"
    (let ((run (start-asking)))
      (tell run '(:next))
      (tell run '(:next))
      (picture run)
      (press run "ArrowRight" "Enter")
      (ok (core:rendered-damage run) "a host has something to draw")
      (picture run)
      (press run "Enter")
      (ok (equal '((3 :yes) (4 :no)) (answers run))))))

(deftest a-redraw-leaves-the-choice
  (let ((run (start-asking)))
    (press run "ArrowRight")
    (dolist (status '("one" "two"))
      (tell run (list :status status))
      (picture run))
    (press run "Enter")
    (ok (equal '((1 :yes)) (answers run))))
  (testing "and one that was not drawn yet takes nothing away"
    (let ((run (start-asking)))
      (press run "ArrowRight")
      (tell run '(:status "one"))
      (press run "Enter")
      (ok (equal '((1 :yes)) (answers run))))))

(deftest an-old-press-is-no-answer
  (testing "Enter twice before the program handled the first"
    (let ((run (start-asking)))
      (key run "Enter")
      (ok (null (key run "Enter")))
      (ui:ui-run-step run)
      (ok (equal '((1 :no)) (answers run)))))
  (testing "any key before the next question was drawn"
    (let ((run (start-asking)))
      (press run "Enter")
      (ok (null (press run "Enter" "ArrowRight" "Escape")))
      (picture run)
      (press run "Enter")
      (ok (equal '((1 :no) (2 :no)) (answers run)))))
  (testing "a picture for an agent is not seen by the person"
    (let ((run (start-asking)))
      (press run "Enter")
      (core:rendered-draw-list run nil t)
      (ok (null (press run "Enter")))))
  (testing "a click that began on the last question"
    (let ((run (start-asking)))
      (multiple-value-bind (x y) (centre run '("main" "alert") :button 1)
        (input run :pointer-down :x x :y y :button :left)
        (tell run '(:next))
        (picture run)
        (ok (null (input run :pointer-up :x x :y y :button :left)))
        (ok (equal '(("main" "alert") :button "Yes")
                   (first (click-at run x y)))))))
  (testing "Enter held down"
    (let ((run (start-asking)))
      (ok (null (key run "Enter" :repeat)))))
  (testing "an alert that is new"
    (let ((run (start (program (lambda (model)
                                 (list (ui:window
                                        (list (ui:button "Ask" :key "ask" :on-click '(:set :ask t))
                                              (when (getf model :ask)
                                                (ui:alert "Sure?" :key "alert"
                                                                  :buttons '(("Yes" . :yes)))))
                                        :key "main" :title "T")))
                               :update #'set-update))))
      (picture run)
      (press run "Enter")
      (ok (equal '("main" "alert") (core:rendered-surface run)))
      (ok (null (press run "Enter")))
      (picture run)
      (ok (press run "Enter")))))

(deftest a-kept-question-can-be-answered-again
  (let ((run (start-asking)))
    (press run "ArrowRight")
    (key run "Escape")
    (core:rendered-damage run)
    (ui:ui-run-step run)
    (ok (core:rendered-damage run) "a host has something to draw")
    (picture run)
    (press run "Enter")
    (ok (equal '((1 :close) (1 :no)) (answers run)))))
