(in-package #:ui-backend-webview)

;;; Mode selection and the :BROWSER mode. The window modes are methods on the
;;; same generic functions in the system ui-backend-webview/window.

(defun read-mode ()
  (format *query-io* "~&Mode (:browser, :helper or :in-process): ")
  (finish-output *query-io*)
  (list (read *query-io*)))

(defun signal-mode-unavailable (backend mode reason cause)
  "Signal WEBVIEW-MODE-UNAVAILABLE. Returns after a restart gave BACKEND another
mode: USE-BROWSER, or USE-VALUE with a mode (the caller asks again)."
  (restart-case (error 'webview-mode-unavailable
                       :mode mode :reason reason :cause cause
                       :message (format nil "the ~(~S~) mode is not available: ~(~A~)~@[ (~A)~]"
                                        mode reason cause))
    (use-browser ()
      :report "Show the run in the system browser (the :browser mode)."
      (setf (slot-value backend 'mode) :browser))
    (use-value (mode)
      :report "Use another mode."
      :interactive read-mode
      (check-type mode webview-mode)
      (setf (slot-value backend 'mode) mode))))

(defun claim-mode (backend)
  "The mode the run gets: BACKEND's, or the one a restart chose. Signals
WEBVIEW-MODE-UNAVAILABLE while the mode cannot show the run; nothing was
started when it does."
  (loop
    (let ((mode (webview-backend-mode backend)))
      (multiple-value-bind (reason cause) (mode-claim mode backend)
        (unless reason (return mode))
        (signal-mode-unavailable backend mode reason cause)))))

;;; ---- the Lisp-thread loop (:browser, :helper) ----

(defmethod mode-run-loop (mode (backend webview-backend) run)
  (declare (ignore mode))
  (loop while (and (ui:ui-run-live-p run) (not (backend-quit-p backend)))
        do (ui:ui-run-step run)
           (when (and (ui:ui-run-live-p run) (not (backend-quit-p backend)))
             (ui:ui-run-wait run))))

(defmethod mode-quit (mode (backend webview-backend))
  (declare (ignore mode))
  ;; the flag is set; an empty call ends the loop's wait
  (let ((run (backend-run backend)))
    (when (and run (ui:ui-run-live-p run))
      (ui:ui-run-enqueue-call run (lambda () nil)))))

;;; ---- :browser ----

(defmethod mode-loaded-p ((mode (eql :browser)))
  t)

(defmethod mode-claim ((mode (eql :browser)) backend)
  (declare (ignore backend))
  nil)

(defun browser-command (url)
  "The command that opens URL in the system browser."
  (or #+(or windows win32) (list "rundll32" "url.dll,FileProtocolHandler" url)
      #+darwin (list "open" url)
      (list "xdg-open" url)))

(defun open-system-browser (url)
  "Open URL in the system browser through process-protocol. The opener gets the
open URL as its argument: there is no other way to hand a URL to a browser."
  (restart-case
      (handler-case (process:launch (browser-command url))
        (error (cause)
          (error 'webview-error
                 :message (format nil "the system browser could not be opened: ~A" cause))))
    (continue ()
      :report "Go on without a browser; (webview-open-url backend) is the URL to open."
      nil)))

(defmethod mode-open ((mode (eql :browser)) backend run)
  (declare (ignore run))
  (let ((open (backend-open backend)))
    (cond ((functionp open) (funcall open (webview-open-url backend)))
          (open (open-system-browser (webview-open-url backend)))))
  nil)
