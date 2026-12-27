(in-package #:ui-backend-webview)

;;; Lifecycle, threads, timers and services: the backend generic functions that
;;; are not ops.

;;; ---- start and stop ----

(defmethod ui:backend-start ((backend webview-backend) run)
  ;; the mode first: when it is unavailable and nobody handles the condition,
  ;; no server and no window is left behind
  (loop
    (let ((mode (claim-mode backend))
          (opened nil)
          (reason nil)
          (cause nil))
      (setf (backend-run backend) run
            (backend-quit-p backend) nil
            (backend-painted-p backend) nil
            (backend-surface backend) nil)
      (reset-entries backend)
      (bt:with-lock-held ((backend-lock backend))
        (setf (backend-commit-number backend) 0
              (backend-snapshot backend) nil (backend-session-ended-p backend) nil))
      (unwind-protect
           (progn
             (start-timers backend)
             (start-server backend)
             (setf (values reason cause) (mode-open mode backend run))
             (setf opened (not reason)))
        (unless opened
          (mode-close mode backend)
          (stop-server backend)
          (stop-timers backend)))
      (when opened (return backend))
      (signal-mode-unavailable backend mode reason cause))))

(defmethod ui:backend-stop ((backend webview-backend))
  (mode-close (webview-backend-mode backend) backend)
  (stop-server backend)
  (stop-timers backend)
  backend)

;;; ---- the loop and its threads ----

(defmethod ui:backend-run-loop ((backend webview-backend) run)
  (ui:with-toolkit-float-traps ()
    (mode-run-loop (webview-backend-mode backend) backend run)))

(defmethod ui:backend-quit ((backend webview-backend))
  (setf (backend-quit-p backend) t)
  (mode-quit (webview-backend-mode backend) backend))

(defmethod ui:backend-call ((backend webview-backend) thunk)
  ;; UI-RUN-ENQUEUE-CALL calls BACKEND-WAKE, which is the mode's hop
  (ui:ui-run-enqueue-call (backend-run backend) thunk))

(defmethod ui:backend-wake ((backend webview-backend) run)
  (mode-wake (webview-backend-mode backend) backend run))

(defmethod ui:backend-ui-thread-p ((backend webview-backend))
  (let ((run (backend-run backend)))
    (and run (eq (bt:current-thread) (ui:ui-run-ui-thread run)))))

(defmethod ui:backend-requires-main-thread-p ((backend webview-backend))
  (mode-requires-main-thread-p (webview-backend-mode backend)))

;;; ---- what the backend can do ----

(defmethod ui:backend-supports-p ((backend webview-backend) class)
  ;; every node has a page form; tray, alert, file chooser, dialog and menus
  ;; are rendered in the page. Only a chart and a drawing need somebody to
  ;; draw them.
  (cond ((subtypep class 'canvas:chart) (and canvas:*chart-backend* t))
        ((subtypep class 'ui:drawing-view) (and canvas:*drawing-backend* t))
        (t t)))

(defmethod ui:backend-capabilities ((backend webview-backend))
  ;; :CHARTS is the answer of the chart backend in use on this thread. A run
  ;; asks on its UI thread, which is where the pages are rendered.
  (append (list :raw-html t :tooltip t :context-menu t :popover t :drag-and-drop t :text-selection t)
          (when (mode-capture-p (webview-backend-mode backend))
            (list :capture t))
          (when canvas:*chart-backend*
            (list :charts (canvas:chart-backend-capabilities canvas:*chart-backend*)))))

(defun secret-shown-p (backend)
  "UI thread: is a secret node mounted?"
  (labels ((below (entry)
             (or (ui:ui-node-secrecy (backend-run backend) (entry-handle entry))
                 (some #'below (entry-child-entries backend entry)))))
    (and (below (find-entry backend 0)) t)))

(defmethod ui:backend-capture ((backend webview-backend) handle)
  ;; the picture is of the whole window as the page draws it, with the captions of
  ;; the secret fields and one mark for each letter typed: none is taken
  (flet ((refuse (reason)
           (error 'ui:ui-not-actionable :run (backend-run backend) :key-path nil
                                        :action :capture :reason reason)))
    (let ((mode (webview-backend-mode backend)))
      (cond ((secret-shown-p backend) (refuse :secret))
            ((mode-capture-p mode) (mode-capture mode backend handle))
            (t (refuse :unsupported))))))

(defmethod ui:backend-subscribe ((backend webview-backend) subscription)
  ;; a page reports every application event and shortcut; the run drops what
  ;; nothing subscribed to
  subscription)

(defmethod ui:backend-unsubscribe ((backend webview-backend) subscription)
  subscription)

;;; ---- timers ----
;;;
;;; The backend's own real-time timers: one thread sleeps until the next one is
;;; due and queues its thunk for the UI thread. No event-protocol loop has to be
;;; bound, and the same code serves the Lisp-thread loop, a webview's loop and a
;;; hand-driven run.

(defstruct (timer (:constructor make-timer (due thunk)))
  (due 0 :type real)
  thunk
  (live t))

(defun now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun fire-timer (backend timer)
  (let ((run (backend-run backend)))
    (when (and run (ui:ui-run-live-p run))
      (ui:ui-run-enqueue-call run (lambda ()
                                    ;; cancelled after it came due: not run
                                    (when (shiftf (timer-live timer) nil)
                                      (funcall (timer-thunk timer))))))))

(defun run-timers (backend)
  (let ((lock (backend-timer-lock backend)))
    (loop
      (let ((due '()))
        (bt:with-lock-held (lock)
          (when (backend-timers-stopped-p backend) (return))
          (let* ((next (first (backend-timers backend)))
                 (wait (and next (- (timer-due next) (now)))))
            (cond ((null next)
                   (bt:condition-wait (backend-timer-condition backend) lock :timeout 1))
                  ((plusp wait)
                   (bt:condition-wait (backend-timer-condition backend) lock :timeout wait))
                  (t (loop while (and (backend-timers backend)
                                      (<= (timer-due (first (backend-timers backend))) (now)))
                           do (push (pop (backend-timers backend)) due))))))
        (dolist (timer (nreverse due))
          (fire-timer backend timer))))))

(defun start-timers (backend)
  (bt:with-lock-held ((backend-timer-lock backend))
    (setf (backend-timers backend) '()
          (backend-timers-stopped-p backend) nil)
    (unless (backend-timer-thread backend)
      (setf (backend-timer-thread backend)
            (bt:make-thread (lambda () (run-timers backend)) :name "ui-backend-webview timers")))))

(defun stop-timers (backend)
  (let ((thread nil))
    (bt:with-lock-held ((backend-timer-lock backend))
      (setf (backend-timers-stopped-p backend) t
            (backend-timers backend) '()
            thread (shiftf (backend-timer-thread backend) nil))
      (bt:condition-notify (backend-timer-condition backend)))
    (when (and thread (not (eq thread (bt:current-thread))))
      (bt:join-thread thread))))

(defmethod ui:backend-schedule ((backend webview-backend) seconds thunk)
  (let ((timer (make-timer (+ (now) (max 0 seconds)) thunk)))
    (bt:with-lock-held ((backend-timer-lock backend))
      (setf (backend-timers backend)
            (merge 'list (list timer) (backend-timers backend) #'< :key #'timer-due))
      (bt:condition-notify (backend-timer-condition backend)))
    timer))

(defmethod ui:backend-cancel-scheduled ((backend webview-backend) token)
  (when (timer-p token)
    (setf (timer-live token) nil)
    (bt:with-lock-held ((backend-timer-lock backend))
      (setf (backend-timers backend) (remove token (backend-timers backend)))))
  nil)

;;; BACKEND-WAIT is ui-protocol's default, (UI-RUN-WAIT RUN SECONDS): real time
;;; passes, and a due timer's queued thunk ends the wait.

;;; ---- injection ----

(defun webview-inject (run key-path event &rest payload)
  "Report a platform event the page cannot report (a drop) or that a test wants to
fake: hop to RUN's UI thread and call UI-DISPATCH. KEY-PATH NIL is the
application (:APPEARANCE, :SCALE, :SHORTCUT). A key path with no mounted node
signals UI-NOT-ACTIONABLE with reason :MISSING, in the caller (restart
USE-VALUE: another key path). => T."
  (loop
    (when (ui:ui-call (lambda ()
                        (let ((handle (if key-path (ui:ui-handle run key-path) 0)))
                          (when handle
                            (apply #'ui:ui-dispatch run handle event payload)
                            t)))
                      :run run :wait t)
      (return t))
    (restart-case (error 'ui:ui-not-actionable :run run :key-path key-path :action event
                                               :reason :missing :payload payload)
      (use-value (path)
        :report "Inject the event at another key path."
        :interactive (lambda ()
                       (format *query-io* "~&Key path (a list): ")
                       (finish-output *query-io*)
                       (list (read *query-io*)))
        (setf key-path path)))))
