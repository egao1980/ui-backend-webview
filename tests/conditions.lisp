(in-package #:ui-backend-webview/tests)

;;; Conditions and restarts: a mode that cannot be shown.

(deftest condition-classes-test
  (testing "GIVEN: the classes, their readers and reports"
    (let ((condition (make-condition 'wv:webview-mode-unavailable :mode :helper :reason :runtime-missing)))
      (ok (typep condition 'wv:webview-error))
      (ok (typep condition 'ui:ui-error))
      (ok (typep condition 'error))
      (ok (eq (wv:webview-error-mode condition) :helper))
      (ok (eq (wv:webview-error-reason condition) :runtime-missing))
      (ok (null (wv:webview-error-cause condition)))
      (ok (equal (princ-to-string condition)
                 "ui-backend-webview: the :HELPER mode is not available (runtime-missing)")))))

(defun window-modes-loaded-p ()
  (member :helper (wv:webview-modes)))

(deftest mode-unavailable-test
  (if (window-modes-loaded-p)
      (skip "ui-backend-webview/window is loaded: the window modes are available")
      (progn
        (testing "unhandled: RUN-UI signals it and nothing is left running"
          (let* ((backend (wv:make-webview-backend :mode :helper :open nil))
                 (name (format nil "webview-test-~D" (incf *run-counter*)))
                 (condition (handler-case
                                (within-deadline
                                  (ui:run-ui (gal:gallery-program :counter) :backend backend :name name))
                              (wv:webview-mode-unavailable (c) c))))
            (ok (typep condition 'wv:webview-mode-unavailable))
            (when (typep condition 'wv:webview-mode-unavailable)
              (ok (eq (wv:webview-error-mode condition) :helper))
              (ok (eq (wv:webview-error-reason condition) :not-loaded)
                  "the system ui-backend-webview/window is not loaded"))
            (ok (null (wv:webview-backend-url backend)) "no server was started")))
        (testing "USE-BROWSER shows the run in the browser mode instead"
          (let ((backend (wv:make-webview-backend :mode :helper :open nil))
                (seen nil))
            (with-gallery-run (run b :counter
                               :backend backend
                               :on-unavailable (lambda (condition)
                                                 (push (list (wv:webview-error-mode condition)
                                                             (wv:webview-error-reason condition)
                                                             (and (find-restart 'wv:use-browser condition) t)
                                                             (and (find-restart 'use-value condition) t))
                                                       seen)
                                                 (invoke-restart (find-restart 'wv:use-browser condition))))
              (ok (equal seen '((:helper :not-loaded t t)))
                  "signalled once, with USE-BROWSER and USE-VALUE")
              (ok (eq (wv:webview-backend-mode backend) :browser) "the backend says what it became")
              (with-page (page backend)
                (fire page (handle-of run '("main" "inc")) "click")
                (ok (next-frame page))
                (ok (equal (text (path-element page run '("main" "count"))) "Count: 1"))))))
        (testing "USE-VALUE takes another mode, and asks again when that one is unavailable too"
          (let ((backend (wv:make-webview-backend :mode :helper :open nil))
                (seen nil))
            (with-gallery-run (run b :counter
                               :backend backend
                               :on-unavailable (lambda (condition)
                                                 (push (wv:webview-error-mode condition) seen)
                                                 (invoke-restart (find-restart 'use-value condition)
                                                                 (if (eq (wv:webview-error-mode condition) :helper)
                                                                     :in-process
                                                                     :browser))))
              (ok (equal (reverse seen) '(:helper :in-process)))
              (ok (eq (wv:webview-backend-mode backend) :browser))
              (ok (wv:webview-backend-url backend))))))))
