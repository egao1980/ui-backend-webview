(in-package #:ui-backend-webview)

;;; The window modes, on cl-stack-webview: methods on the core's mode hook
;;; (src/backend.lisp). Loading this file is what makes them available.
;;;
;;;   :helper      cl-stack-webview's helper executable in its own process. The
;;;                run keeps the Lisp-thread loop. The helper gets the document
;;;                URL in its arguments and the one-time token on its standard
;;;                input; the backend talks to it in lines (title, size,
;;;                capture) and closes its standard input at BACKEND-STOP.
;;;   :in-process  a webview in this image. The webview's loop owns the thread
;;;                that called RUN-UI; BACKEND-WAKE is WEBVIEW-DISPATCH.
;;;
;;; Both ask the binding for the web engine before anything is started, so a
;;; missing runtime is WEBVIEW-MODE-UNAVAILABLE with no server and no window.

(defparameter +helper-ready-seconds+ 30
  "How long the helper may take to open its window.")
(defparameter +helper-reply-seconds+ 15
  "How long the helper may take to answer a command.")
(defparameter +helper-exit-seconds+ 5
  "How long the helper may take to exit after its standard input closed.")

;;; ---- shared ----

(defun runtime-directory (backend)
  "The :RUNTIME-DIRECTORY of BACKEND as the binding takes it (a string), or NIL:
the installed runtime."
  (let ((directory (backend-runtime-directory backend)))
    (and directory (cl-stack-pathlib:as-namestring directory))))

(defun runtime-problem (backend)
  "NIL when the binding's library is loaded and the web engine is there; else
the reason and the binding's condition. Opens no window."
  (handler-case
      (cond ((null (cl-stack-webview:native-library-path))
             (values :library-missing nil))
            (t (cl-stack-webview:runtime-version :directory (runtime-directory backend))
               nil))
    (cl-stack-webview:webview-runtime-missing (condition)
      (values :runtime-missing condition))
    (cl-stack-webview:webview-library-missing (condition)
      (values :library-missing condition))))

(defun first-window (backend)
  "UI thread: the entry of the first window node, or NIL."
  (find-if (lambda (entry) (typep (entry-node entry) 'ui:window))
           (entry-child-entries backend (find-entry backend 0))))

(defun window-geometry (backend)
  "UI thread: title, width and height of the first window node (each may be NIL)."
  (let ((window (first-window backend)))
    (if window
        (values (entry-prop window :title) (entry-prop window :width) (entry-prop window :height))
        (values nil nil nil))))

(defun png-image (octets)
  (image-protocol:decode-image octets :format :png))

(defun window-closed (backend)
  "Any thread: the user closed the window. A window node that reports close
gets the event; a run without one ends."
  (let ((run (backend-run backend)))
    (when (and run (ui:ui-run-live-p run))
      (ui:ui-run-enqueue-call
       run
       (lambda ()
         (let ((window (first-window backend)))
           (if (and window (member "close" (listed-kinds window) :test #'string=))
               (ui:ui-dispatch run (entry-handle window) :close)
               (ui:ui-stop run))))))))

;;; ---- :helper ----

(defstruct (helper (:constructor make-helper (process)))
  process
  (lock (bt:make-lock "ui-backend-webview helper"))
  (condition (bt:make-condition-variable :name "ui-backend-webview helper"))
  (ready nil)                           ; the ready line came
  (ended nil)                           ; its standard output ended
  (closing nil)                         ; the backend is closing it
  (replies '())                         ; reply lines, oldest first
  (reader nil))

(defmethod mode-loaded-p ((mode (eql :helper)))
  t)

(defmethod mode-capture-p ((mode (eql :helper)))
  (and (member :capture (cl-stack-webview:webview-features)) t))

(defmethod mode-claim ((mode (eql :helper)) backend)
  (multiple-value-bind (reason cause) (runtime-problem backend)
    (if reason
        (values reason cause)
        (handler-case (progn (cl-stack-webview:helper-executable) nil)
          (cl-stack-webview:webview-library-missing (condition)
            (values :library-missing condition))))))

(defun read-helper (backend helper)
  "The helper's reader thread: its lines until its standard output ends."
  (let ((out (process:process-stdout (helper-process helper)))
        (closed nil))
    (unwind-protect
         (handler-case
             (loop for line = (read-line out nil)
                   while line
                   do (let ((line (string-right-trim '(#\Return #\Space) line)))
                        (bt:with-lock-held ((helper-lock helper))
                          (cond ((and (>= (length line) 5) (string= "ready" line :end2 5))
                                 (setf (helper-ready helper) t))
                                ((string= line "closed") (setf closed t))
                                (t (setf (helper-replies helper)
                                         (append (helper-replies helper) (list line)))))
                          (bt:condition-notify (helper-condition helper)))))
           (stream-error () nil))
      (bt:with-lock-held ((helper-lock helper))
        (setf (helper-ended helper) t)
        (bt:condition-notify (helper-condition helper)))
      ;; the window went away and the backend did not ask for it
      (unless (helper-closing helper)
        (when (or closed (helper-ready helper))
          (window-closed backend))))))

(defun wait-helper (helper seconds predicate)
  "Wait up to SECONDS until PREDICATE (called with the lock held) is true or the
helper ended. => PREDICATE's value."
  (let ((deadline (+ (now) seconds)))
    (bt:with-lock-held ((helper-lock helper))
      (loop
        (let ((value (funcall predicate)))
          (when (or value (helper-ended helper) (>= (now) deadline))
            (return value)))
        (bt:condition-wait (helper-condition helper) (helper-lock helper)
                           :timeout (max 0.01 (min 0.5 (- deadline (now)))))))))

(defun helper-send (helper control &rest arguments)
  "Write one command line to the helper."
  (let ((in (process:process-stdin (helper-process helper))))
    (apply #'format in control arguments)
    (write-char #\Newline in)
    (finish-output in)))

(defun helper-reply (helper prefix seconds)
  "Take the next reply that starts with PREFIX (or with error), or NIL."
  (flet ((starts (prefix line)
           (and (>= (length line) (length prefix)) (string= prefix line :end2 (length prefix)))))
    (wait-helper helper seconds
                 (lambda ()
                   (let ((line (find-if (lambda (line) (or (starts prefix line) (starts "error" line)))
                                        (helper-replies helper))))
                     (when line
                       (setf (helper-replies helper) (remove line (helper-replies helper) :count 1))
                       line))))))

(defun stop-helper (helper)
  "Close the helper's standard input (it closes its window and exits), wait,
and kill it when it does not go. Idempotent."
  (let ((process (helper-process helper)))
    (setf (helper-closing helper) t)
    (ignore-errors (close (process:process-stdin process)))
    (unless (wait-helper helper +helper-exit-seconds+ (lambda () (helper-ended helper)))
      (ignore-errors (process:process-kill process :force t)))
    (let ((reader (helper-reader helper)))
      (when (and reader (not (eq reader (bt:current-thread))) (bt:thread-alive-p reader))
        (wait-helper helper +helper-exit-seconds+ (lambda () (helper-ended helper)))))
    (ignore-errors (process:process-wait process :timeout +helper-exit-seconds+))
    nil))

(defmethod mode-open ((mode (eql :helper)) backend run)
  (declare (ignore run))
  (let* ((directory (runtime-directory backend))
         (command (cl-stack-webview:helper-command (webview-backend-url backend)
                                                   :title "ui"
                                                   :token-field htmx:+default-token-name+
                                                   :token-stdin t
                                                   :debug (backend-debug-p backend)))
         (process (handler-case
                      (if directory
                          (process:launch command :env (list (cons "CL_STACK_WEBVIEW_RUNTIME" directory)))
                          (process:launch command))
                    (error (condition)
                      (return-from mode-open (values :helper-failed condition)))))
         (helper (make-helper process)))
    (setf (backend-surface backend) helper
          (helper-reader helper) (bt:make-thread (lambda () (read-helper backend helper))
                                                 :name "ui-backend-webview helper"))
    ;; the token: the first line of its standard input, never an argument
    (handler-case (helper-send helper "~A" (backend-token backend))
      (stream-error () nil))
    (cond ((wait-helper helper +helper-ready-seconds+ (lambda () (helper-ready helper)))
           nil)
          (t
           (stop-helper helper)
           (setf (backend-surface backend) nil)
           (let ((code (process:process-exit-code process)))
             (values (if (eql code 3) :runtime-missing :helper-failed)
                     (make-condition 'webview-error
                                     :message (format nil "the helper did not open its window~@[ (exit code ~D)~]"
                                                      code))))))))

(defmethod mode-painted ((mode (eql :helper)) backend)
  (let ((helper (backend-surface backend)))
    (when (helper-p helper)
      (multiple-value-bind (title width height) (window-geometry backend)
        (handler-case
            (progn
              (when title (helper-send helper "title ~A" (remove #\Newline (remove #\Return (show title)))))
              (when (and (integerp width) (integerp height))
                (helper-send helper "size ~D ~D" width height)))
          (stream-error () nil))))))

(defmethod mode-close ((mode (eql :helper)) backend)
  (let ((helper (shiftf (backend-surface backend) nil)))
    (when (helper-p helper) (stop-helper helper))))

(defmethod mode-capture ((mode (eql :helper)) backend handle)
  ;; the whole window, whatever the handle
  (declare (ignore handle))
  (let ((helper (backend-surface backend)))
    (cl-stack-pathlib:with-temp-file (file :prefix "ui-backend-webview-" :suffix ".png")
      (helper-send helper "capture ~A" (cl-stack-pathlib:as-namestring file))
      (let ((reply (helper-reply helper "ok capture" +helper-reply-seconds+)))
        (unless (and reply (string= "ok" reply :end2 2))
          (error 'webview-error
                 :message (format nil "the helper did not capture its window~@[: ~A~]" reply))))
      (png-image (cl-stack-pathlib:read-bytes file)))))

;;; ---- :in-process ----

(defstruct (in-process (:constructor make-in-process (webview)))
  webview
  (wake-lock (bt:make-lock "ui-backend-webview wake"))
  (wake-pending nil))

(defmethod mode-loaded-p ((mode (eql :in-process)))
  t)

(defmethod mode-capture-p ((mode (eql :in-process)))
  (and (member :capture (cl-stack-webview:webview-features)) t))

(defmethod mode-requires-main-thread-p ((mode (eql :in-process)))
  ;; AppKit: the initial thread, always
  (or #+darwin t nil))

(defmethod mode-claim ((mode (eql :in-process)) backend)
  (runtime-problem backend))

(defmethod mode-open ((mode (eql :in-process)) backend run)
  (declare (ignore run))
  ;; the calling thread, the run's UI thread, becomes the webview's
  (handler-case
      (let ((cl-stack-webview:*runtime-directory* (runtime-directory backend)))
        (setf (backend-surface backend)
              (make-in-process (cl-stack-webview:make-webview :url (webview-open-url backend)
                                                              :title "ui"
                                                              :debug (backend-debug-p backend))))
        nil)
    (cl-stack-webview:webview-runtime-missing (condition)
      (values :runtime-missing condition))
    (cl-stack-webview:webview-library-missing (condition)
      (values :library-missing condition))
    (cl-stack-webview:webview-wrong-thread (condition)
      ;; not a thread of the backend's own instead: the program runs on the thread
      ;; that called RUN-UI, with the bindings it has there
      (values :wrong-thread condition))
    (cl-stack-webview:webview-error (condition)
      (values :window-failed condition))))

(defmethod mode-painted ((mode (eql :in-process)) backend)
  (let ((surface (backend-surface backend)))
    (when (in-process-p surface)
      (multiple-value-bind (title width height) (window-geometry backend)
        (let ((webview (in-process-webview surface)))
          (when title (cl-stack-webview:webview-set-title webview (show title)))
          (when (and (integerp width) (integerp height))
            (cl-stack-webview:webview-set-size webview width height)))))))

(defun step-in-process (backend run surface)
  "A dispatched thunk: one batch of RUN, then leave the loop when the run ended."
  (bt:with-lock-held ((in-process-wake-lock surface))
    (setf (in-process-wake-pending surface) nil))
  (when (and (ui:ui-run-live-p run) (not (backend-quit-p backend)))
    (ui:ui-run-step run))
  (unless (and (ui:ui-run-live-p run) (not (backend-quit-p backend)))
    (cl-stack-webview:webview-terminate (in-process-webview surface))))

(defmethod mode-wake ((mode (eql :in-process)) backend run)
  (let ((surface (backend-surface backend)))
    (when (in-process-p surface)
      (when (bt:with-lock-held ((in-process-wake-lock surface))
              (and (not (in-process-wake-pending surface))
                   (setf (in-process-wake-pending surface) t)))
        (handler-case
            (cl-stack-webview:webview-dispatch (in-process-webview surface)
                                               (lambda () (step-in-process backend run surface)))
          ;; the window is gone: nothing left to wake
          (cl-stack-webview:webview-error () nil))))))

(defmethod mode-run-loop ((mode (eql :in-process)) (backend webview-backend) run)
  (let* ((surface (backend-surface backend))
         (webview (in-process-webview surface)))
    ;; what was queued before the loop
    (mode-wake mode backend run)
    (cl-stack-webview:webview-run webview)
    ;; the user closed the window: the run ends with it
    (when (and (ui:ui-run-live-p run) (not (backend-quit-p backend)))
      (ui:ui-stop run))))

(defmethod mode-quit ((mode (eql :in-process)) (backend webview-backend))
  (let ((surface (backend-surface backend)))
    (when (in-process-p surface)
      (cl-stack-webview:webview-terminate (in-process-webview surface)))))

(defmethod mode-close ((mode (eql :in-process)) backend)
  (let ((surface (shiftf (backend-surface backend) nil)))
    (when (in-process-p surface)
      (cl-stack-webview:webview-destroy (in-process-webview surface)))))

(defmethod mode-capture ((mode (eql :in-process)) backend handle)
  ;; the whole window, whatever the handle
  (declare (ignore handle))
  (png-image (cl-stack-webview:webview-capture (in-process-webview (backend-surface backend)))))
