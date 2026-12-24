(in-package #:ui-backend-webview/tests)

;;; Opt-in: real windows. Set CL_STACK_WEBVIEW_WINDOW_TESTS (not empty, not 0),
;;; the variable cl-stack-webview's own window tests use. The tests load
;;; ui-backend-webview/window themselves: the test system does not depend on
;;; it, so the rest of the suite needs no native library. Every window is
;;; closed by the run fixture (UI-STOP in an UNWIND-PROTECT), also on failure.

(defun window-tests-p ()
  (env-set-p "CL_STACK_WEBVIEW_WINDOW_TESTS"))

(defparameter +window-skip+
  "set CL_STACK_WEBVIEW_WINDOW_TESTS=1 to open real windows")

(defun load-window-modes ()
  (asdf:load-system "ui-backend-webview/window"))

(defun image-size (image)
  "Width and height of an image-protocol image (the system comes with the window modes)."
  (values (uiop:symbol-call :image-protocol :image-width image)
          (uiop:symbol-call :image-protocol :image-height image)))

(defun window-probe (mode)
  "The checks one window mode has to pass."
  (testing "the mode is available once the window system is loaded"
    (ok (member mode (wv:webview-modes))))
  (testing "the window takes the one-time token, and the run is driven by the agent script"
    (with-gallery-run (run backend :counter :mode mode)
      (ok (eq (wv:webview-backend-mode backend) mode))
      (ok (wait-until (lambda () (eql (wv:webview-backend-views backend) 1)))
          "the window loaded the page and holds its commit stream")
      (ok (eq (act-or-skip-within-deadline run '("main" "dec") :click) :refused))
      (ok (eq (act-or-skip-within-deadline run '("main" "inc") :click) :done))
      (ok (equal (getf (within-deadline (ui:ui-tree :run run :root '("main" "count"))) :name) "Count: 1"))
      (testing "UI-CAPTURE gives an image of the window"
        (ok (getf (ui:backend-capabilities backend) :capture))
        (let ((image (within-deadline (ui:ui-capture '("main") :run run))))
          (ok (uiop:symbol-call :image-protocol :image-p image))
          (multiple-value-bind (width height) (image-size image)
            (ok (and (integerp width) (> width 100)))
            (ok (and (integerp height) (> height 100))))))))
  (testing "every gallery program by its agent script"
    (let ((total 0) (total-matched 0))
      (dolist (name (gal:gallery-names))
        (multiple-value-bind (matched steps) (probe name :mode mode)
          (incf total steps)
          (incf total-matched matched)
          (ok (= matched steps) (format nil "~(~A~): ~D of ~D" name matched steps))))
      (format t "~&~(~A~) window probes: ~D of ~D steps~%" mode total-matched total)
      (ok (= total-matched total)))))

(defun act-or-skip-within-deadline (run key-path action)
  (within-deadline (act-or-skip run key-path action nil nil)))

(deftest helper-window-test
  (if (not (window-tests-p))
      (skip +window-skip+)
      (progn
        (load-window-modes)
        (window-probe :helper))))

(deftest in-process-window-test
  (cond ((not (window-tests-p)) (skip +window-skip+))
        ((uiop:os-macosx-p)
         (skip "the :in-process mode needs the initial thread on macOS, which the test runner does not give"))
        (t (load-window-modes)
           (window-probe :in-process))))

(deftest missing-runtime-test
  (cond ((not (window-tests-p)) (skip +window-skip+))
        ((not (uiop:os-windows-p))
         (skip "only Windows has a separate web engine runtime (WebView2) that can be missing"))
        (t
         (load-window-modes)
         ;; a directory that exists and holds no WebView2 runtime
         (let ((empty (uiop:ensure-directory-pathname
                       (merge-pathnames (format nil "ui-webview-no-runtime-~D/" (get-universal-time))
                                        (uiop:temporary-directory))))
               (seen nil))
           (ensure-directories-exist empty)
           (unwind-protect
                (dolist (mode '(:helper :in-process))
                  (testing (format nil "~(~A~): no window, a condition, and the browser mode on request" mode)
                    (setf seen nil)
                    (let ((backend (wv:make-webview-backend :mode mode :open nil :runtime-directory empty)))
                      (with-gallery-run (run b :counter
                                             :backend backend
                                             :on-unavailable
                                             (lambda (condition)
                                               (push (list (wv:webview-error-mode condition)
                                                           (wv:webview-error-reason condition)
                                                           (and (wv:webview-error-cause condition) t)
                                                           (and (find-restart 'wv:use-browser condition) t))
                                                     seen)
                                               (invoke-restart (find-restart 'wv:use-browser condition))))
                        (ok (equal seen (list (list mode :runtime-missing t t)))
                            "WEBVIEW-MODE-UNAVAILABLE, reason :RUNTIME-MISSING, the binding's condition as the cause")
                        (ok (eq (wv:webview-backend-mode backend) :browser))
                        (ok (eql (wv:webview-backend-views backend) 0) "no window took the page")
                        (with-page (page backend)
                          (ok (page-element page (handle-of run '("main" "inc")))
                              "the token is still good: the page is there for a browser"))))))
             (uiop:delete-empty-directory empty))))))
