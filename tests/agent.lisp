(in-package #:ui-backend-webview/tests)

;;; The UA hand-over: every gallery program driven by its agent script against
;;; the headless reference, BACKEND-PERFORM, BACKEND-WAIT, any-thread calls,
;;; injected events, capture.

(defun act-or-skip (run key-path action value value-p)
  "UI-ACT, taking SKIP-ACTION when the step is refused. => :DONE or :REFUSED."
  (let ((refused nil))
    (handler-bind ((ui:ui-not-actionable
                     (lambda (condition)
                       (let ((restart (find-restart 'ui:skip-action condition)))
                         (when restart
                           (setf refused t)
                           (invoke-restart restart))))))
      (if value-p
          (ui:ui-act key-path action :value value :run run)
          (ui:ui-act key-path action :run run)))
    (if refused :refused :done)))

(defun agent-step (run step &key headless)
  "One step of a gallery agent script on RUN. => :DONE or :REFUSED."
  (ecase (first step)
    (:act (destructuring-bind (key-path action &optional (value nil value-p)) (rest step)
            (if headless
                (act-or-skip run key-path action value value-p)
                (within-deadline (act-or-skip run key-path action value value-p)))))
    (:fire (if headless
               (progn (apply #'hl:ui-fire run (rest step)) (hl:ui-step run))
               (within-deadline (apply #'wv:webview-inject run (rest step))))
     :done)
    (:advance (when headless (hl:ui-advance run (second step)))
     :done)))

(defun probe (name &key (mode :browser))
  "Drive NAME by its agent script on the webview backend (MODE) and on headless.
=> steps after which the two agent trees were the same, steps, refused steps."
  (let ((script (gal:gallery-agent-script name))
        (reference (hl:make-headless-ui (gal:gallery-program name) :agent-access :act))
        (matched 0) (refused 0))
    (unwind-protect
         (with-gallery-run (run backend name :mode mode)
           (ok (same-tree-p run reference) "the same tree before the first step")
           (dolist (step script)
             (let ((ours (agent-step run step))
                   (theirs (agent-step reference step :headless t)))
               (when (eq ours :refused) (incf refused))
               (cond ((not (eq ours theirs)))
                     ((not (ui:ui-run-live-p reference))
                      (when (wait-until (lambda () (not (ui:ui-run-live-p run))))
                        (incf matched))
                      (return))
                     ((same-tree-p run reference) (incf matched))))))
      (when (ui:ui-run-live-p reference) (ui:ui-stop reference)))
    (values matched (length script) refused)))

(deftest agent-script-probe-test
  (let ((total 0) (total-matched 0) (total-refused 0))
    (dolist (name (gal:gallery-names))
      (testing (format nil "~(~A~)" name)
        (multiple-value-bind (matched steps refused) (probe name)
          (incf total steps)
          (incf total-matched matched)
          (incf total-refused refused)
          (ok (= matched steps)
              (format nil "~(~A~): ~D of ~D steps give the headless tree (~D refused, skipped)"
                      name matched steps refused)))))
    (format t "~&agent-script probes: ~D of ~D steps, ~D refused and skipped~%"
            total-matched total total-refused)
    (ok (= total-matched total))
    (ok (= total-refused 1) "the counter's first step (a disabled button) is the one refusal")))

(defun page-shows-p (page predicate)
  "Read frames until PREDICATE is true of the page."
  (wait-until (lambda ()
                (loop while (next-frame page :timeout 0.05))
                (funcall predicate))))

(deftest perform-test
  (testing "an agent's change is in the page before the program hears of it"
    (with-gallery-run (run backend :form)
      (with-page (page backend)
        (flet ((control (key) (control-of (path-element page run (list "main" "profile" key))))
               (act (key value)
                 (within-deadline (ui:ui-act (list "main" "profile" key) :change :value value :run run))))
          (ok (equal (attr (control "name") "value") ""))
          (let ((before (page-commit page)))
            (act "name" "Ada")
            (ok (page-shows-p page (lambda () (equal (attr (control "name") "value") "Ada")))
                "a text input's value")
            (ok (> (page-commit page) before) "it came as a commit frame"))
          (act "age" "36")
          (ok (page-shows-p page (lambda () (equal (attr (control "age") "value") "36"))))
          (ok (null (attr (control "news") "checked")))
          (act "news" t)
          (ok (page-shows-p page (lambda () (attr (control "news") "checked"))) "a checkbox")
          (act "color" "green")
          (ok (page-shows-p page
                            (lambda ()
                              (let ((selected (find-if (lambda (option) (attr option "selected"))
                                                       (tagged (control "color") "option"))))
                                (and selected (equal (attr selected "value") "green")))))
              "a select")
          (ok (page-current-p page))
          (within-deadline (ui:ui-act '("main" "profile") :submit :run run))
          (ok (page-shows-p page (lambda ()
                                   (equal (text (path-element page run '("main" "status")))
                                          "Saved Ada, 36, on, green")))
              "the program got each value")))))
  (testing "details and tabs follow an agent too"
    (with-gallery-run (run backend :browser)
      (with-page (page backend)
        (ok (null (attr (path-element page run '("main" "more")) "open")))
        (within-deadline (ui:ui-act '("main" "more") :toggle :value t :run run))
        (ok (page-shows-p page (lambda () (attr (path-element page run '("main" "more")) "open"))))
        (within-deadline (ui:ui-act '("main" "tabs") :select :value "about" :run run))
        (ok (page-shows-p page (lambda () (path-element page run '("main" "tabs" "about-text")))))
        (ok (page-current-p page)))))
  (testing "a refused action changes nothing in the page"
    (with-gallery-run (run backend :counter)
      (with-page (page backend)
        (ok (signals (within-deadline (ui:ui-act '("main" "dec") :click :run run))
                     'ui:ui-not-actionable))
        (ok (no-frame-p page))
        (ok (eql (wv:webview-backend-commit backend) 1))))))

(deftest focus-test
  (testing "BACKEND-FOCUS is a focus event on the stream: the element id, no swap"
    (with-gallery-run (run backend :form)
      (with-page (page backend)
        (let ((name (handle-of run '("main" "profile" "name"))))
          (within-deadline (ui:ui-act '("main" "profile" "name") :focus :run run))
          (let ((event (next-event page)))
            (ok (equal (first event) "focus"))
            (ok (equal (third event) (ui-id name))))
          (ok (no-frame-p page))
          (ok (eql (wv:webview-backend-commit backend) 1) "focus is not a commit"))))))

(deftest backend-wait-test
  (testing "UI-WAIT-FOR on the UI thread lets real time pass: timers fire inside BACKEND-WAIT"
    ;; A run driven by hand (the run engine, no RUN-UI): the thread that makes
    ;; it is its UI thread, nothing steps the run but UI-WAIT-FOR itself, and
    ;; its owner calls BACKEND-STOP (RUN-UI does that for its own runs).
    ;; The assertions are made here, on the test's thread, from what it returns.
    (let ((backend (wv:make-webview-backend :mode :browser :open nil))
          (name (format nil "webview-test-~D" (incf *run-counter*))))
      (destructuring-bind (&key url ui-thread-p found seconds timed-out live)
          (within-deadline
            (let ((run (ui:make-ui-run (gal:gallery-program :clock) backend :name name :agent-access :act)))
              (unwind-protect
                   (progn
                     (ui:ui-run-start run)
                     (let ((start (get-internal-real-time)))
                       (list :url (wv:webview-backend-url backend)
                             :ui-thread-p (ui:backend-ui-thread-p backend)
                             :found (ui:ui-wait-for '(:name "2") :run run :timeout 10)
                             :seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)
                             :timed-out (handler-case (ui:ui-wait-for '(:name "never") :run run :timeout 0.3)
                                          (ui:ui-wait-timeout () t))
                             :live (ui:ui-run-live-p run))))
                (ignore-errors (ui:ui-stop run))
                (ui:backend-stop backend)
                (ui:backend-stop backend))))
        (ok url "UI-RUN-START started the server")
        (ok ui-thread-p)
        (ok (equal found '(("main" "ticks"))))
        (ok (>= seconds 1) "two ticks of a one-second timer took real time")
        (ok (eq timed-out t) "UI-WAIT-TIMEOUT when the time passes first")
        (ok live "the run goes on after a timeout"))
      (ok (null (wv:webview-backend-url backend)) "BACKEND-STOP (twice: it is idempotent) stopped the server")))
  (testing "from another thread"
    (with-gallery-run (run backend :clock)
      (ok (equal (within-deadline (ui:ui-wait-for '(:name "1") :run run :timeout 10))
                 '(("main" "ticks"))))
      (ok (signals (within-deadline (ui:ui-wait-for '(:name "never") :run run :timeout 0.3))
                   'ui:ui-wait-timeout)))))

(deftest any-thread-test
  (with-gallery-run (run backend :counter)
    (with-page (page backend)
      (testing "BACKEND-CALL: a function from another thread runs on the UI thread"
        (ok (not (ui:backend-ui-thread-p backend)) "the test's thread is not the UI thread")
        (ok (within-deadline (ui:ui-call (lambda () (ui:backend-ui-thread-p backend)) :run run :wait t)))
        (ok (eql (within-deadline (ui:ui-call (lambda () 42) :run run :wait t)) 42)))
      (testing "BACKEND-WAKE: the UI thread does not sleep on queued work"
        (let ((start (get-internal-real-time)))
          (within-deadline
            ;; one deadline around all: its own polling is not what is measured
            (dotimes (i 20)
              (ui:ui-call (lambda () i) :run run :wait t)))
          (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 2)
              "20 calls in under 2 s")))
      (testing "a message sent from another thread is a commit and a frame"
        (ui:ui-send :inc run)
        (ok (equal (second (next-frame page)) "2"))
        (ok (equal (text (path-element page run '("main" "count"))) "Count: 1"))))))

(deftest inject-test
  (testing "platform events with no page form are injected"
    (let ((reference (hl:make-headless-ui (gal:gallery-program :windows) :agent-access :act)))
      (unwind-protect
           (with-gallery-run (run backend :windows)
             (dolist (event '((("main") :resize 800 600)
                              (("main") :focus t)
                              (("main") :drop ("/tmp/x.txt"))))
               (ok (eq (within-deadline (apply #'wv:webview-inject run event)) t)
                   (format nil "~S" event))
               (apply #'hl:ui-fire reference event)
               (hl:ui-step reference)
               (ok (same-tree-p run reference))))
        (ui:ui-stop reference))))
  (testing "application events take the key path NIL"
    (let ((reference (hl:make-headless-ui (gal:gallery-program :clock) :agent-access :act)))
      (unwind-protect
           (with-gallery-run (run backend :clock)
             (within-deadline (ui:ui-act '("main" "toggle") :click :run run))
             (ui:ui-act '("main" "toggle") :click :run reference)
             (ok (eq (within-deadline (wv:webview-inject run nil :appearance :dark)) t))
             (ok (eq (within-deadline (wv:webview-inject run nil :shortcut "Ctrl+s")) t))
             (hl:ui-fire reference nil :appearance :dark)
             (hl:ui-fire reference nil :shortcut "Ctrl+s")
             (hl:ui-step reference)
             (ok (equal (getf (ui:ui-tree :run reference :root '("main" "theme")) :name) "dark"))
             (ok (wait-until
                  (lambda ()
                    (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "theme"))) :name)
                           "dark"))))
             (ok (wait-until
                  (lambda ()
                    (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "saved"))) :name)
                           (getf (ui:ui-tree :run reference :root '("main" "saved")) :name))))))
        (ui:ui-stop reference))))
  (testing "a key path with no mounted node"
    (with-gallery-run (run backend :counter)
      (let ((condition (handler-case (within-deadline (wv:webview-inject run '("main" "nope") :resize 1 1))
                         (ui:ui-not-actionable (c) c))))
        (ok (typep condition 'ui:ui-not-actionable))
        (when (typep condition 'ui:ui-not-actionable)
          (ok (eq (ui:ui-error-reason condition) :missing))
          (ok (equal (ui:ui-error-key-path condition) '("main" "nope")))))
      (ok (ui:ui-run-live-p run)))))

(deftest capture-test
  (testing "the :browser mode has no capture"
    (with-gallery-run (run backend :counter)
      (ok (null (getf (ui:backend-capabilities backend) :capture)))
      (let ((condition (handler-case (within-deadline (ui:ui-capture '("main") :run run))
                         (ui:ui-not-actionable (c) c))))
        (ok (typep condition 'ui:ui-not-actionable))
        (when (typep condition 'ui:ui-not-actionable)
          (ok (eq (ui:ui-error-reason condition) :unsupported)))))))
