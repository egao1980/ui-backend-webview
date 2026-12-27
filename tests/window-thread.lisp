(in-package #:ui-backend-webview/tests)

;;; Which threads can make the windows of the :IN-PROCESS mode (#32): on Linux one
;;; thread for the life of the process. The test with windows is opt-in, as those of
;;; window.lisp.

(defun show-in-process-and-stop ()
  "Run the counter with :IN-PROCESS on this thread and stop it once its window has the page.
When the mode is refused, go on with :HELPER.
=> a list: whether a window took the page, the mode in the end, and the refusals (mode,
reason, whether there is a cause)."
  (let* ((backend (wv:make-webview-backend :mode :in-process :open nil))
         (name (format nil "webview-thread-~D" (incf *run-counter*)))
         (shown nil)
         (seen '())
         (watcher (bt:make-thread
                   (lambda ()
                     (setf shown (wait-until (lambda () (eql (wv:webview-backend-views backend) 1))))
                     (let ((run (ui:find-ui-run name)))
                       (when run (ui:ui-stop run))))
                   :name "webview-test watcher")))
    (handler-bind ((wv:webview-mode-unavailable
                     (lambda (condition)
                       (push (list (wv:webview-error-mode condition)
                                   (wv:webview-error-reason condition)
                                   (and (wv:webview-error-cause condition) t))
                             seen)
                       (when (eq (wv:webview-error-mode condition) :in-process)
                         (invoke-restart (find-restart 'use-value condition) :helper)))))
      (ui:run-ui (gal:gallery-program :counter) :backend backend :name name))
    (bt:join-thread watcher)
    (list shown (wv:webview-backend-mode backend) (reverse seen))))

(defun on-new-thread (function)
  "The value of FUNCTION, called on a new thread, or the error it signalled."
  (bt:join-thread
   (bt:make-thread (lambda () (handler-case (funcall function) (error (e) e)))
                   :name "webview-test another thread")))

(deftest in-process-threads-test
  (cond ((not (window-tests-p)) (skip +window-skip+))
        ((uiop:os-macosx-p)
         (skip "the :in-process mode needs the initial thread on macOS, which the test runner does not give"))
        (t
         (load-window-modes)
         (testing "two runs in a row on one thread"
           (dotimes (i 2)
             (ok (equal (on-window-thread #'show-in-process-and-stop) '(t :in-process ())))))
         (testing "then a run on another thread"
           (let ((result (on-new-thread #'show-in-process-and-stop)))
             (if (uiop:featurep :linux)
                 (ok (equal result '(t :helper ((:in-process :wrong-thread t))))
                     "on Linux the reason is :WRONG-THREAD, and USE-VALUE shows it in the helper")
                 (ok (equal result '(t :in-process ())))))))))

(defun window-thread-error (function &rest keys)
  "The report of the error ON-WINDOW-THREAD signals for FUNCTION, or NIL."
  (handler-case (progn (apply #'on-window-thread function keys) nil)
    (error (e) (princ-to-string e))))

(deftest kept-window-thread-test
  (testing "it is one thread, and an error in a run does not end it"
    (let* ((*window-thread* nil)
           (first-thread (on-window-thread #'bt:current-thread)))
      (ok (equal (window-thread-error (lambda () (error "broken"))) "broken"))
      (ok (eq first-thread (on-window-thread #'bt:current-thread)))
      (bt:destroy-thread first-thread)))
  (testing "a run that ends the thread is told, to it and to the next"
    (let ((*window-thread* nil))
      (ok (search "without returning" (window-thread-error (lambda () (abort)))))
      (wait-until (lambda () (not (bt:thread-alive-p (window-thread-thread *window-thread*)))))
      (ok (search "is gone" (window-thread-error (constantly t))))))
  (testing "a run that does not end is told, to it and to the next"
    (let* ((*window-thread* nil)
           (hold (bt:make-semaphore)))
      (ok (search "did not end in"
                  (window-thread-error (lambda () (bt:wait-on-semaphore hold)) :timeout 0.1)))
      (ok (search "did not take the run" (window-thread-error (constantly t) :start-timeout 0.1)))
      (bt:signal-semaphore hold)
      (ok (eql 7 (on-window-thread (constantly 7))) "and it goes on once the run has ended")
      (bt:destroy-thread (window-thread-thread *window-thread*)))))
