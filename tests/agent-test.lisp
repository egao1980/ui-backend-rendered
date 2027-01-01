(in-package #:ui-backend-rendered/tests)

;;; Agent access, the reasons of an intent, the clocks, the host, making a backend, and
;;; the thread everything belongs to.

(deftest capabilities
  (let ((capabilities (ui:backend-capabilities (core:make-rendered-backend))))
    (ok (eq (getf capabilities :multiple-windows) t))
    (ok (eq (getf capabilities :capture :none) :none) "the native system's")
    (ok (null (getf capabilities :tray)))
    (ok (null (getf capabilities :native-alert)))
    (ok (null (getf capabilities :raw-html)))))

(defun controls ()
  (program
   (lambda (model)
     (ui:window
      (list (ui:button "Go" :on-click :go :key "go")
            (ui:checkbox "news" :label "News" :checked (getf model :news)
                                :on-change '(:set :news) :key "news")
            (ui:text-input "name" :label "Name" :value (getf model :name)
                                  :on-change '(:set :name) :key "name")
            (ui:select-input "color" '(("a" . "Red") ("b" . "Blue")) :value (getf model :color)
                                     :on-change '(:set :color) :key "color")
            (ui:slider "level" :value (getf model :level 0) :min 0 :max 10
                               :on-change '(:set :level) :key "level")
            (ui:details "More" (list (ui:text "Hidden" :key "h")) :open (getf model :more)
                        :on-toggle '(:set :more) :key "more")
            (ui:tabs '(("list" . "List") ("about" . "About")) :active (getf model :tab "list")
                     :on-select '(:set :tab) :key "tabs" :content (ui:text "pane" :key "pane"))
            (people :on-sort '(:set :sort) :sort (getf model :sort) :on-activate '(:picked)
                    :on-page '(:page) :page 1 :page-size 2))
      :key "main" :title "T"))
   :update #'set-update))

(defun act-on-both (make key-path action &optional (value nil value-p))
  "The same UI-ACT on this backend and on the headless one -> (values same-p program):
same report, same messages, same native tree."
  (let* ((program (funcall make))
         (reference-program (funcall make))
         (run (start-on (make-backend) program :agent-access :act))
         (reference (headless:make-headless-ui reference-program :agent-access :act)))
    (flet ((act (run)
             (if value-p
                 (ui:ui-act key-path action :value value :run run)
                 (ui:ui-act key-path action :run run))))
      (values (and (equal (act run) (act reference))
                   (equal (program-log program) (program-log reference-program))
                   (equal (core:rendered-snapshot run) (headless:ui-snapshot reference)))
              program))))

(deftest-parametrize an-agent-action
    ((title make key-path action value expected-log)
     ("click" #'controls '("main" "go") :click nil '(:go))
     ("check" #'controls '("main" "news") :change t '((:set :news t)))
     ("type" #'controls '("main" "name") :change "Ada" '((:set :name "Ada")))
     ("choose an option" #'controls '("main" "color") :change "b" '((:set :color "b")))
     ("slide" #'controls '("main" "level") :change 7 '((:set :level 7)))
     ("open a details" #'controls '("main" "more") :toggle t '((:set :more t)))
     ("select a tab" #'controls '("main" "tabs") :select "about" '((:set :tab "about")))
     ("sort" #'controls '("main" "people") :sort "-name" '((:set :sort "-name")))
     ("page" #'controls '("main" "people") :page 2 '((:page 2)))
     ("activate a row" #'controls '("main" "people") :activate 1 '((:picked 1)))
     ("a menu item, its menu closed" #'surfaces '("main" "bar" "file" "about") :click nil
      '((:set :show :dialog)))
     ("dismiss an alert with a button" (lambda () (surfaces :alert))
      '("main" "confirm") :dismiss "No" '((:set :show :no)))
     ("close an alert" (lambda () (surfaces :alert))
      '("main" "confirm") :close nil '((:set :show :closed)))
     ("close a dialog" (lambda () (surfaces :dialog))
      '("main" "about-dialog") :close nil '((:set :show nil)))
     ("choose files" (lambda () (surfaces :chooser))
      '("main" "chooser") :choose '("/tmp/a.lisp" "/tmp/b.asd")
      '((:chosen ("/tmp/a.lisp" "/tmp/b.asd"))))
     ("cancel the chooser" (lambda () (surfaces :chooser))
      '("main" "chooser") :cancel nil '((:set :show nil))))
  (testing title
    (multiple-value-bind (same program)
        (if value
            (act-on-both make key-path action value)
            (act-on-both make key-path action))
      (ok same "as on the headless backend")
      (ok (equal (program-log program) expected-log)))))

(deftest an-agent-action-shows
  (let ((run (start-on (make-backend :height 600) (controls) :agent-access :act)))
    (ui:ui-act '("main" "name") :change :value "Ada" :run run)
    (ok (shows-p run "Ada"))
    (ui:ui-act '("main" "more") :toggle :value t :run run)
    (ok (shows-p run "Hidden"))
    (ui:ui-act '("main" "go") :focus :run run)
    (ok (equal (core:rendered-focus run) '("main" "go")))
    (ok (member (canvas:ensure-draw-color (token :accent)) (colors-in (picture run))
                :test #'equal)
        "a focus an agent moved is shown")))

(deftest a-node-by-its-place
  (let ((run (start (controls))))
    (multiple-value-bind (x y) (centre run '("main" "go"))
      (ok (equal (core:rendered-node-at run x y) '("main" "go"))))
    (ok (null (core:rendered-node-at run -5 -5)))))

(deftest a-secret-stays-secret
  (let* ((host (core:make-recording-host))
         (run (start (window-of (ui:text-input "p" :label "P" :value "hunter2" :key "p"
                                                  :a11y '(:secret t)))
                     :host host)))
    (ok (not (shows-p run "hunter2")))
    (ok (member (make-string 7 :initial-element (code-char #x2022)) (texts (picture run))
                :test #'equal)
        "seven bullets")
    (press run "Ctrl+a" "Ctrl+c")
    (ok (null (core:host-clipboard-text host)) "it is not copied")
    (ok (eq (getf (first (getf (first (ui:ui-tree :run run)) :children)) :value) :redacted))))

(deftest why-an-event-does-what-it-does
  (let ((run (start (surfaces))))
    (let ((answer (core:rendered-explain run '(:key :chord "Enter"))))
      (ok (equal (getf answer :intent) '(20 :click ("main" "go"))))
      (ok (getf answer :proof) "with its proof"))
    (ok (equal (core:rendered-focus run) '("main" "go")) "asking does nothing")
    (press run "Tab")
    (ok (eq (second (getf (core:rendered-explain run '(:key :chord "q")) :intent)) :edit)
        "a letter in a field: an intent that has no effect before UI4"))
  (let ((run (start (window-of (ui:button "Go" :key "x" :enabled nil)))))
    (multiple-value-bind (x y) (centre run '("main" "x"))
      (let ((answer (core:rendered-explain run (list :pointer-down :x x :y y :button :left
                                                                   :clicks 1))))
        (ok (null (getf answer :intent)))
        (ok (assoc :off (getf answer :blocked)) "because it is disabled")))))

(defun ticker ()
  "Ticks: N, one more each second."
  (program (lambda (n)
             (ui:window (list (ui:text (format nil "Ticks: ~D" n) :key "ticks"))
                        :key "main" :title "Ticker"))
           :init 0
           :update (lambda (n message)
                     (if (and (consp message) (eq (first message) :tick)) (1+ n) n))
           :subscriptions (lambda (n)
                            (declare (ignore n))
                            (list (ui:every 1 :tick)))))

(deftest the-virtual-clock
  (let* ((run (start (ticker)))
         (backend (ui:ui-run-backend run)))
    (ok (eql (ui:backend-clock backend) 0) "starts at 0")
    (ok (ui:backend-wait backend run 5))
    (ok (= (ui:backend-clock backend) 1) "the next timer due, the clock at its due time")
    (ui:ui-run-step run)
    (ok (shows-p run "Ticks: 1"))
    (ok (null (ui:backend-wait backend run 1/2)) "nothing due: the time passes")
    (ok (= (ui:backend-clock backend) 3/2))
    (ok (ui:ui-wait-for '(:name "Ticks: 4") :run run :timeout 60))
    (ok (= (ui:backend-clock backend) 4))))

(deftest the-real-clock
  (let* ((backend (core:make-rendered-backend))
         (run (start-on backend (window-of (ui:text "a"))))
         (before (ui:backend-clock backend))
         (fired nil))
    (ui:backend-schedule backend 1/20 (lambda () (setf fired t)))
    (ok (ui:backend-wait backend run 5) "a timer due ends the wait early")
    (ok fired)
    (ok (<= 1/25 (- (ui:backend-clock backend) before) 2) "seconds of real time")))

(deftest a-cancelled-timer
  (let* ((run (start (window-of (ui:text "a"))))
         (backend (ui:ui-run-backend run))
         (fired nil))
    (ui:backend-cancel-scheduled
     backend (ui:backend-schedule backend 1 (lambda () (setf fired t))))
    (ok (null (ui:backend-wait backend run 10)))
    (ok (null fired))))

(deftest subscribed-keys
  (let* ((program (program (lambda (model)
                             (declare (ignore model))
                             (ui:window (list (ui:button "Go" :key "go")) :key "main" :title "T"))
                           :subscriptions (lambda (model)
                                            (declare (ignore model))
                                            (list (ui:shortcut "Ctrl+k" :palette)))))
         (run (start program)))
    (press run "Ctrl+k")
    (ok (equal (program-log program) '(:palette)))))

(deftest a-plain-host-has-answers
  (let ((host (make-instance 'core:rendered-host)))
    (ok (eql (core:host-scale-factor host) 1))
    (ok (eq (core:host-appearance host) :light))
    (ok (eq (core:host-theme host) canvas:*default-theme*))
    (ok (null (core:host-clipboard-text host)))
    (ok (null (core:host-capabilities host)) "it has none of the optional abilities")
    (core:host-request-redraw host 0 0 1 1)
    (core:host-set-cursor host :text)
    (core:host-place-input-method host 0 0 1 1)))

(deftest a-host-that-records
  (let ((host (core:make-recording-host :scale 2 :appearance :dark)))
    (ok (subsetp '(:redraw :cursor :clipboard :input-method) (core:host-capabilities host)))
    (let ((backend (make-backend :host host)))
      (ok (eql (core:rendered-backend-scale backend) 2) "scale and scheme are the host's")
      (ok (eq (core:rendered-backend-scheme backend) :dark))
      (let ((run (start-on backend (window-of (ui:button "Go" :key "go")
                                              (ui:text-input "t" :key "t" :value "")))))
        (core:reset-recording-host host)
        (press run "Tab")
        (ok (find :redraw (core:recording-host-calls host) :key #'first))
        (ok (equal (find :input-method (core:recording-host-calls host) :key #'first)
                   '(:input-method 30 129/2 1 39/2))
            "the caret's rectangle")
        (ui:backend-clipboard-write backend "copied")
        (ok (equal (core:host-clipboard-text host) "copied"))
        (ok (equal (ui:backend-clipboard-read backend) "copied"))
        (input run :appearance :appearance :light)
        (ok (eq (core:rendered-backend-scheme backend) :light))))))

(deftest making-a-backend
  (let ((backend (core:make-rendered-backend)))
    (ok (typep backend 'core:rendered-backend))
    (ok (typep backend 'ui:ui-backend))
    (ok (typep (core:rendered-backend-host backend) 'core:rendered-host))
    (ok (eq (core:rendered-backend-theme backend) canvas:*default-theme*))
    (ok (eq (core:rendered-backend-scheme backend) :light))
    (ok (eql (core:rendered-backend-scale backend) 1)))
  (dolist (options '((:width 0) (:height -1) (:width "80") (:scale 0) (:scheme :sepia)
                     (:clock :sometimes) (:theme :dark)))
    (ok (signals (apply #'core:make-rendered-backend options) 'type-error)
        (format nil "~S" options))))

(deftest a-rule-logic-protocol-rejects
  (let ((rules (append (list '(bogus rule)) (core:rendered-rules)))
        (dropped 0))
    (ok (signals (core:make-rendered-backend :rules rules) 'logic:logic-syntax-error))
    (let ((run (start-on (handler-bind ((logic:logic-syntax-error
                                          (lambda (c)
                                            (incf dropped)
                                            (invoke-restart (find-restart 'logic:drop-rule c)))))
                           (make-backend :rules rules))
                         (surfaces))))
      (ok (= dropped 1))
      (ok (equal (press run "Enter") '((("main" "go") :click))) "DROP-RULE goes on without it"))))

(deftest a-program-extends-the-rules
  ;; F2 clicks the focused button
  (let ((run (start (surfaces)
                    :rules (append (core:rendered-rules)
                                   '((logic:rule (:intent 12 :click ?h)
                                      :- (:key "F2") (:focus ?h) (:node ?h :button)))))))
    (ok (equal (press run "F2") '((("main" "go") :click))))))

(deftest-parametrize ui-thread-only
    ((name call)
     ('core:rendered-input (lambda (run) (core:rendered-input run '(:key :chord "Tab"))))
     ('core:rendered-explain (lambda (run) (core:rendered-explain run '(:key :chord "Tab"))))
     ('core:rendered-draw-list #'core:rendered-draw-list)
     ('core:rendered-damage #'core:rendered-damage)
     ('core:rendered-counts #'core:rendered-counts)
     ('core:rendered-rectangle (lambda (run) (core:rendered-rectangle run '("main"))))
     ('core:rendered-node-at (lambda (run) (core:rendered-node-at run 1 1)))
     ('core:rendered-window #'core:rendered-window)
     ('core:rendered-surface #'core:rendered-surface)
     ('core:rendered-focus #'core:rendered-focus)
     ('core:rendered-focus-order #'core:rendered-focus-order)
     ('core:rendered-hover #'core:rendered-hover)
     ('core:rendered-cursor #'core:rendered-cursor)
     ('core:rendered-text-selection
      (lambda (run) (core:rendered-text-selection run '("main" "q"))))
     ('core:rendered-scroll (lambda (run) (core:rendered-scroll run '("main"))))
     ('core:rendered-layout-report #'core:rendered-layout-report)
     ('core:rendered-snapshot #'core:rendered-snapshot))
  (let* ((run (start (surfaces)))
         (outcome (threads:join-thread
                   (threads:make-thread
                    (lambda ()
                      (handler-case (progn (funcall call run) :returned)
                        (ui:ui-wrong-thread (c) (ui:ui-error-operation c))))
                    :name "not the ui thread"))))
    (ok (eq outcome name) "UI-WRONG-THREAD names the function")
    (ok (equal (core:rendered-focus run) '("main" "go")) "and nothing happened")))
