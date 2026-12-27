(in-package #:ui-backend-webview/tests)

;;; Opt-in: the page in a real engine (headless Chrome, Chromium or Edge through
;;; browser-protocol). It is the only suite that runs htmx and the static
;;; script. Set UI_BACKEND_WEBVIEW_BROWSER_TESTS (not empty, not 0).

(defun env-set-p (name)
  (let ((value (uiop:getenv name)))
    (and value (string/= value "") (string/= value "0"))))

(defun browser-tests-p ()
  (env-set-p "UI_BACKEND_WEBVIEW_BROWSER_TESTS"))

(defparameter +browser-skip+
  "set UI_BACKEND_WEBVIEW_BROWSER_TESTS=1 to run the page in headless Chrome or Edge")

(defun js (browser format-control &rest arguments)
  (stack-browser:eval-js browser (apply #'format nil format-control arguments)))

(defun js-eventually (browser expected format-control &rest arguments)
  "True as soon as the expression evaluates to EXPECTED (EQUAL)."
  (wait-until (lambda () (equal (apply #'js browser format-control arguments) expected))))

(defmacro with-browser-page ((browser backend) &body body)
  "A headless browser on BACKEND's open URL, with a listener that records CSP
violations in window.__violations. The browser is closed whatever happens."
  `(stack-browser:with-browser (,browser :timeout *timeout*)
     (stack-browser:navigate ,browser (wv:webview-open-url ,backend))
     (js ,browser "window.__violations = []; document.addEventListener('securitypolicyviolation', function (e) { window.__violations.push(e.violatedDirective); }); true")
     ,@body))

(deftest browser-click-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-gallery-run (run backend :counter)
        (with-browser-page (browser backend)
          (let ((inc (handle-of run '("main" "inc")))
                (count (handle-of run '("main" "count")))
                (dec (handle-of run '("main" "dec"))))
            (ok (equal (js browser "location.href") (wv:webview-backend-url backend))
                "the gate redirected to the document URL: no token in the address")
            (ok (equal (js browser "document.getElementById('ui-~D').textContent" count) "Count: 0"))
            (ok (eql (js browser "document.querySelectorAll('script:not([src])').length") 0))
            (stack-browser:click browser :selector (format nil "#ui-~D" inc))
            (ok (js-eventually browser "Count: 1" "document.getElementById('ui-~D').textContent" count)
                "the script posted the click and htmx swapped the frame in")
            (ok (js-eventually browser nil "document.getElementById('ui-~D').disabled" dec))
            (ok (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "count"))) :name)
                       "Count: 1"))
            (stack-browser:click browser :selector (format nil "#ui-~D" dec))
            (ok (js-eventually browser "Count: 0" "document.getElementById('ui-~D').textContent" count))
            (ok (eql (js browser "window.__violations.length") 0) "no CSP violation"))))))

(deftest browser-open-url-once-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      ;; :OPEN T: a second use of the open URL would end the session (#1), so the
      ;; browser must ask for it once, a reload included
      (call-with-url-opener
       (constantly t)
       (lambda ()
         (with-gallery-run (run backend :counter :backend (wv:make-webview-backend :mode :browser :open t))
           (with-browser-page (browser backend)
             (let ((inc (handle-of run '("main" "inc")))
                   (count (handle-of run '("main" "count"))))
               (stack-browser:click browser :selector (format nil "#ui-~D" inc))
               (ok (js-eventually browser "Count: 1" "document.getElementById('ui-~D').textContent" count))
               (js browser "location.reload(); true")
               (ok (js-eventually browser "Count: 1" "(document.getElementById('ui-~D') || {}).textContent" count)
                   "the page is there after a reload"))))))))

(deftest browser-typing-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-gallery-run (run backend :form)
        (with-browser-page (browser backend)
          (let ((name (handle-of run '("main" "profile" "name")))
                (form (handle-of run '("main" "profile")))
                (status (handle-of run '("main" "status"))))
            (testing "typing reaches the program and does not replace the input being typed into"
              (js browser "var e = document.querySelector('#ui-~D input'); e.__mark = 1; e.focus(); e.value = 'Ada'; e.dispatchEvent(new Event('input', {bubbles: true})); true" name)
              (ok (wait-until
                   (lambda ()
                     (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "profile" "name"))) :value)
                            "Ada"))))
              (ok (eql (js browser "document.querySelector('#ui-~D input').__mark" name) 1)
                  "the same element: an echo is not swapped")
              (ok (equal (js browser "document.querySelector('#ui-~D input').value" name) "Ada")))
            (testing "an agent's change shows in the control"
              (within-deadline (ui:ui-act '("main" "profile" "name") :change :value "Grace" :run run))
              (ok (js-eventually browser "Grace" "document.querySelector('#ui-~D input').value" name)))
            (testing "an agent's :focus moves the keyboard focus"
              (let ((age (handle-of run '("main" "profile" "age"))))
                (within-deadline (ui:ui-act '("main" "profile" "age") :focus :run run))
                (ok (js-eventually browser t
                                   "document.activeElement === document.querySelector('#ui-~D input')" age))))
            (testing "submitting the form posts its fields"
              (js browser "document.getElementById('ui-~D').requestSubmit(); true" form)
              (ok (js-eventually browser "Saved Grace, , NIL, red"
                                 "document.getElementById('ui-~D').textContent" status)))
            (ok (eql (js browser "window.__violations.length") 0) "no CSP violation"))))))

(deftest browser-secret-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'secrets-demo))
        (with-browser-page (browser backend)
          (flet ((security (key)
                   (js browser "getComputedStyle(document.querySelector('#ui-~D textarea')).getPropertyValue('-webkit-text-security')"
                       (handle-of run (list "main" key)))))
            (ok (equal (security "a") "disc") "a secret textarea draws marks")
            (ok (equal (security "open") "none") "another one does not")
            (ok (eql (js browser "window.__violations.length") 0) "no CSP violation"))))))

(deftest browser-reports-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-gallery-run (run backend :clock)
        (with-browser-page (browser backend)
          (testing "a keyboard shortcut is reported as an application event"
            (let ((before (getf (within-deadline (ui:ui-tree :run run :root '("main" "saved"))) :name)))
              (ok (equal before "0"))
              (js browser "document.dispatchEvent(new KeyboardEvent('keydown', {key: 's', ctrlKey: true, bubbles: true})); true")
              (ok (wait-until
                   (lambda ()
                     (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "saved"))) :name)
                            "1"))))))
          (testing "timer commits arrive as frames with nobody clicking"
            (let ((ticks (handle-of run '("main" "ticks"))))
              (ok (wait-until
                   (lambda ()
                     (let ((shown (js browser "document.getElementById('ui-~D').textContent" ticks)))
                       (and (stringp shown) (>= (parse-integer shown) 2))))))))
          (ok (eql (js browser "window.__violations.length") 0) "no CSP violation")))))

(deftest browser-gallery-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (dolist (name (gal:gallery-names))
        (testing (format nil "~(~A~): after its agent script every node of the tree is in the live DOM" name)
          (with-gallery-run (run backend name)
            (with-browser-page (browser backend)
              (dolist (step (gal:gallery-agent-script name))
                (when (ui:ui-run-live-p run)
                  (agent-step run step)))
              (when (ui:ui-run-live-p run)
                (let ((nodes (tree-nodes (agent-tree run))))
                  (ok (every (lambda (node)
                               (js-eventually browser t "document.getElementById('ui-~D') !== null"
                                              (handle-of run (getf node :path))))
                             nodes))
                  (ok (js-eventually browser (princ-to-string (wv:webview-backend-commit backend))
                                     "document.getElementById('ui-0').getAttribute('data-ui-commit')")
                      "the page is at the run's commit: the script keeps data-ui-commit current"))
                (ok (eql (js browser "window.__violations.length") 0) "no CSP violation"))))))))
