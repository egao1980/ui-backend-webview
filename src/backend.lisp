(in-package #:ui-backend-webview)

;;; The backend object, its readers and the mode hook.
;;;
;;; Who owns what:
;;;   UI thread only   the run, the entries (the shadow tree), the dirty marks,
;;;                    the surface (what a window mode holds)
;;;   under LOCK       the server, the transport, the port, the token, the commit
;;;                    number, the snapshot (the #ui-0 element of the last
;;;                    commit: an html-protocol tree, never changed after it is
;;;                    published), the stream mailboxes
;;;   under TIMER-LOCK the timers
;;; Server threads read only what is under LOCK and reach the run with
;;; UI-RUN-ENQUEUE-CALL.

(deftype webview-mode () '(member :browser :helper :in-process))

(defparameter +prefix+ "/ui/"
  "The path prefix of the server's routes; the document is at the prefix itself.")

(defclass webview-backend (ui:ui-backend)
  ((mode :initarg :mode :reader webview-backend-mode)
   (requested-port :initarg :port :initform 0 :reader backend-requested-port)
   (open :initarg :open :initform t :reader backend-open)
   (debug :initarg :debug :initform nil :reader backend-debug-p)
   (runtime-directory :initarg :runtime-directory :initform nil :reader backend-runtime-directory)
   ;; UI thread only
   (run :initform nil :accessor backend-run)
   (entries :initform (make-hash-table) :reader backend-entries)
   (dirty :initform '() :accessor backend-dirty)
   (answered-alerts :initform '() :accessor backend-answered-alerts) ; handles, until the commit
   (unsettled :initform '() :accessor backend-unsettled)
   (touched :initform '() :accessor backend-touched)
   (surface :initform nil :accessor backend-surface)
   (painted :initform nil :accessor backend-painted-p)
   (told-dead-handlers :initform nil :accessor backend-told-dead-handlers-p)
   ;; under LOCK
   (lock :initform (bt:make-lock "ui-backend-webview") :reader backend-lock)
   (server :initform nil :accessor backend-server)
   (transport :initform nil :accessor backend-transport)
   (port :initform nil :accessor backend-port)
   (token :initform nil :accessor backend-token)
   (event-path :initform nil :accessor backend-event-path)
   (resolver :initform nil :accessor backend-resolver)
   (commit :initform 0 :accessor backend-commit-number)
   (snapshot :initform nil :accessor backend-snapshot)
   (streams :initform '() :accessor backend-streams)
   (session-ended :initform nil :accessor backend-session-ended-p)
   ;; text fields (text.lisp): how many pages there were, how many requests, and
   ;; what the UI thread waits for a page to do
   (page-count :initform 0 :accessor backend-page-count)
   (early-events :initform '() :accessor backend-early-events) ; ((page . event) ...), oldest first
   (serial :initform 0 :accessor backend-serial)
   (question-count :initform 0 :accessor backend-question-count)
   (question :initform nil :accessor backend-question)
   (answered :initform (bt:make-condition-variable :name "ui-backend-webview answer")
             :reader backend-answered)
   (published :initform (bt:make-condition-variable :name "ui-backend-webview commit")
              :reader backend-published)
   ;; any thread
   (quit :initform nil :accessor backend-quit-p)
   ;; under TIMER-LOCK
   (timer-lock :initform (bt:make-lock "ui-backend-webview timers") :reader backend-timer-lock)
   (timer-condition :initform (bt:make-condition-variable :name "ui-backend-webview timers")
                    :reader backend-timer-condition)
   (timers :initform '() :accessor backend-timers)
   (timer-thread :initform nil :accessor backend-timer-thread)
   (timers-stopped :initform nil :accessor backend-timers-stopped-p))
  (:documentation "A ui-protocol backend that shows a run as canvas HTML over a
loopback HTTP server: in the system browser, in a helper window or in a webview
that owns the calling thread. Made by MAKE-WEBVIEW-BACKEND."))

(defmethod print-object ((backend webview-backend) stream)
  ;; never the token: the open URL is a secret
  (print-unreadable-object (backend stream :type t :identity t)
    (format stream "~S~@[ port ~D~]" (webview-backend-mode backend) (backend-port backend))))

(defun make-webview-backend (&key (mode :helper) (port 0) (open t) debug runtime-directory)
  "A backend for one run. MODE is :BROWSER, :HELPER or :IN-PROCESS; PORT is 0 (any
free port) to 65535; the address is always 127.0.0.1. OPEN: T shows the run
(the system browser in :BROWSER), NIL opens nothing, a function is called once
with the open URL in place of the system browser. DEBUG turns on the engine's
developer tools in the window modes; RUNTIME-DIRECTORY is passed to the binding."
  (check-type mode webview-mode)
  (check-type port (integer 0 65535))
  (check-type open (or boolean function))
  (check-type runtime-directory (or null string pathname))
  (make-instance 'webview-backend :mode mode :port port :open open :debug (and debug t)
                                  :runtime-directory runtime-directory))

;;; ---- readers (any thread) ----

(defgeneric webview-backend-port (backend)
  (:documentation "The bound port while the run is started, else NIL.")
  (:method ((backend webview-backend))
    (backend-port backend)))

(defgeneric webview-backend-url (backend)
  (:documentation "http://127.0.0.1:<port>/ui/ while the run is started, else NIL.")
  (:method ((backend webview-backend))
    (let ((port (backend-port backend)))
      (and port (format nil "http://127.0.0.1:~D~A" port +prefix+)))))

(defgeneric webview-open-url (backend)
  (:documentation "The document URL plus the one-time token, or NIL. A secret.")
  (:method ((backend webview-backend))
    (bt:with-lock-held ((backend-lock backend))
      (let ((port (backend-port backend)) (token (backend-token backend)))
        (and port token
             (htmx:htmx-token-url (format nil "http://127.0.0.1:~D~A" port +prefix+) token))))))

(defgeneric webview-backend-commit (backend)
  (:documentation "The number of the last commit; 0 before the first paint.")
  (:method ((backend webview-backend))
    (backend-commit-number backend)))

(defgeneric webview-backend-views (backend)
  (:documentation "How many commit streams are open (pages showing the run).")
  (:method ((backend webview-backend))
    (bt:with-lock-held ((backend-lock backend))
      (length (backend-streams backend)))))

;;; ---- the mode hook ----
;;;
;;; A mode is a keyword; each generic function below has EQL methods. The core
;;; has those of :BROWSER (modes.lisp); the system ui-backend-webview/window
;;; adds those of :HELPER and :IN-PROCESS in this package. Defaults are the
;;; Lisp-thread loop and \"nothing to do\".

(defgeneric mode-loaded-p (mode)
  (:documentation "True when this image holds the code of MODE.")
  (:method (mode) (declare (ignore mode)) nil))

(defgeneric mode-claim (mode backend)
  (:documentation "First thing in BACKEND-START, before the server: can MODE show the
run here? => NIL, or the reason (a WEBVIEW-ERROR-REASON) and the cause. Opens no
window and leaves nothing behind.")
  (:method (mode backend) (declare (ignore mode backend)) (values :not-loaded nil)))

(defgeneric mode-open (mode backend run)
  (:documentation "UI thread, the server is up: show the run (open the browser, start
the helper, make the window). => NIL, or the reason and the cause when it
failed; the server is then stopped and WEBVIEW-MODE-UNAVAILABLE signalled.")
  (:method (mode backend run) (declare (ignore mode backend run)) nil))

(defgeneric mode-painted (mode backend)
  (:documentation "UI thread, right after the first commit: the tree is known (the
window modes take title and size from the first window node).")
  (:method (mode backend) (declare (ignore mode backend)) nil))

(defgeneric mode-close (mode backend)
  (:documentation "BACKEND-STOP: close what MODE-OPEN opened. Idempotent.")
  (:method (mode backend) (declare (ignore mode backend)) nil))

(defgeneric mode-run-loop (mode backend run)
  (:documentation "BACKEND-RUN-LOOP of MODE. Default: the Lisp-thread loop."))

(defgeneric mode-wake (mode backend run)
  (:documentation "BACKEND-WAKE of MODE. Default: nothing, the Lisp-thread loop blocks
in UI-RUN-WAIT, which the queue wakes.")
  (:method (mode backend run) (declare (ignore mode backend run)) nil))

(defgeneric mode-quit (mode backend)
  (:documentation "Any thread: make MODE-RUN-LOOP return."))

(defgeneric mode-capture-p (mode)
  (:documentation "True when MODE has the :CAPTURE capability.")
  (:method (mode) (declare (ignore mode)) nil))

(defgeneric mode-capture (mode backend handle)
  (:documentation "UI thread: an image-protocol image of the window."))

(defgeneric mode-requires-main-thread-p (mode)
  (:method (mode) (declare (ignore mode)) nil))

(defun webview-modes ()
  "The modes this image can show: (:BROWSER), plus :HELPER and :IN-PROCESS once the
system ui-backend-webview/window is loaded."
  (remove-if-not #'mode-loaded-p (list :browser :helper :in-process)))
