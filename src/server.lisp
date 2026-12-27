(in-package #:ui-backend-webview)

;;; The loopback server: rpc-backend-htmx's canvas transport as it is (token
;;; gate, CSP, asset route, statuses) and three handlers.
;;;
;;;   ui-document  the index: the first paint, one canvas page
;;;   ui-event     POST only, answers 204: what a page reports
;;;   ui-frames    the commit stream (SSE)
;;;
;;; The transport takes handlers by name, so they are global functions. The
;;; document and event handlers find their backend in *BACKEND*, bound around
;;; the application; the stream handler runs outside that binding and looks its
;;; transport up in the table of started backends.

(defparameter +script+ "ui-webview.js")

(defparameter +first-paint-seconds+ 5
  "How long a document request waits for the first commit.")
(defparameter +keepalive-seconds+ 1
  "The longest a stream is silent: a comment goes out, which is also how a page
that went away is noticed.")

(defparameter +open-url-seconds+ 120
  "How long the open URL is good for when the system browser gets it: a browser
that has to start first makes it in this time.")

(defvar *backend* nil
  "The backend a request is for.")

(defvar *started-lock* (bt:make-lock "ui-backend-webview started"))
(defvar *started* '()
  "(transport . backend) of every started backend, under *STARTED-LOCK*.")

(defun transport-backend (transport)
  (bt:with-lock-held (*started-lock*)
    (cdr (assoc transport *started*))))

;;; ---- the static script ----

(defun script-pathname ()
  (asdf:system-relative-pathname "ui-backend-webview" "assets/ui-webview.js"))

(defun script-payloads ()
  "The payload table the static script holds, as (kind field...) lists, read from
its one line `const UI_EVENT_PAYLOADS = {...};`."
  (let ((prefix "const UI_EVENT_PAYLOADS = "))
    (with-open-file (in (script-pathname) :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (let* ((text (string-trim '(#\Space #\Tab #\Return) line))
                      (start (and (> (length text) (length prefix))
                                  (string= prefix text :end2 (length prefix))
                                  (length prefix))))
                 (when start
                   (let ((object (json:decode (string-right-trim ";" (subseq text start)))))
                     (return (loop for kind being the hash-keys of object using (hash-value fields)
                                   collect (cons kind (coerce fields 'list)))))))))))

(defun check-script-payloads ()
  "An error when the static script's table is not WEBVIEW-EVENT-PAYLOADS: the two
are one contract in two files."
  (let ((script (script-payloads))
        (table (webview-event-payloads)))
    (unless (and (= (length script) (length table))
                 (every (lambda (row) (equal (cdr (assoc (first row) script :test #'string=)) (rest row)))
                        table)
                 (every (lambda (row) (assoc (first row) script :test #'string=)) table))
      (error 'webview-error
             :message (format nil "the payload table of ~A is not (webview-event-payloads)" +script+)))
    t))

(check-script-payloads)

(canvas:register-asset +script+ :system "ui-backend-webview" :file "assets/ui-webview.js"
                                :content-type "text/javascript" :license "MIT")

;;; ---- handlers ----

(defun page-number (string)
  "STRING as a commit number, or NIL."
  (and (stringp string)
       (<= 1 (length string) 15)
       (every #'digit-char-p string)
       (parse-integer string)))

(defun ui-document ()
  "The index: the document of the current commit. Waits for the first paint."
  (let* ((backend *backend*)
         (lock (backend-lock backend))
         (deadline (+ (get-internal-real-time) (* +first-paint-seconds+ internal-time-units-per-second))))
    (multiple-value-bind (commit snapshot page)
        (bt:with-lock-held (lock)
          (loop while (and (zerop (backend-commit-number backend))
                           (< (get-internal-real-time) deadline))
                do (bt:condition-wait (backend-published backend) lock :timeout 0.1))
          (values (backend-commit-number backend) (backend-snapshot backend) (incf (backend-page-count backend))))
      (list (tag "div" (list :hx-ext "sse"
                             :sse-connect (canvas:canvas-url 'ui-frames :commit commit :page page)
                             :sse-swap "commit,focus,text,layout"
                             :hx-swap "none"
                             "data-ui-text" (canvas:canvas-url 'ui-text)
                             "data-ui-sizes"
                             (canvas:canvas-url 'ui-sizes)
                             "data-ui-page" (princ-to-string page)))
            (application-root (or snapshot (application-element '())) commit (backend-event-path backend))))))

(defun next-serial (backend)
  (bt:with-lock-held ((backend-lock backend)) (incf (backend-serial backend))))

(defun enqueue-report (backend function)
  "Server thread: FUNCTION, with the number of this request, on the UI thread."
  (let ((run (backend-run backend))
        (serial (next-serial backend)))
    (when (and run (ui:ui-run-live-p run))
      (ui:ui-run-enqueue-call run (lambda () (funcall function serial))))))

(defun ui-event (&key (handle nil handle-p) (event nil event-p) (commit nil commit-p)
                   (value nil value-p) (index nil index-p) (width nil width-p) (height nil height-p)
                   (mode nil mode-p) (start nil start-p) (count nil count-p)
                   (position nil position-p) (child nil child-p))
  "What a page reports. Checks the request against the payload table (a 400 for
one the static script never sends), queues it for the UI thread and answers
204: a server thread never waits for a run."
  (declare (ignore handle-p event-p commit-p))
  (let ((backend *backend*)
        (fields (loop for (name value given) in `(("value" ,value ,value-p) ("index" ,index ,index-p)
                                                  ("width" ,width ,width-p) ("height" ,height ,height-p)
                                                  ("mode" ,mode ,mode-p) ("start" ,start ,start-p)
                                                  ("count" ,count ,count-p) ("position" ,position ,position-p)
                                                  ("child" ,child ,child-p))
                      when given collect (cons name value))))
    (multiple-value-bind (handle kind arguments) (decode-event handle event commit fields)
      (enqueue-report backend
                      (lambda (serial)
                        (deliver-event backend handle kind arguments (page-number commit) serial))))
    nil))

(defun ui-text (&key page commit fields (answer nil answer-p) (action nil action-p))
  "What the page numbered PAGE tells of its text FIELDS (text.lisp): the static
script's word about the page, no event of a user. With ANSWER, the number of a
question, it is what became of it, no field when the page did not do ACTION. A 400
for a request the static script never sends, a 204 otherwise."
  (let* ((backend *backend*)
         (page (decimal-field page "page"))
         (commit (decimal-field commit "commit"))
         (fields (text-fields fields))
         (id (and answer-p (decimal-field answer "answer"))))
    (unless (and (eq answer-p action-p)
                 (or (not action-p) (member action '("insert" "select") :test #'equal)))
      (bad-request "action is not insert or select"))
    (if answer-p
        (let ((answer (make-answer commit (next-serial backend) fields)))
          (unless (take-answer backend id answer)
            (enqueue-report backend
                            (lambda (serial)
                              (declare (ignore serial))
                              (hear-late-answer backend page action answer)))))
        (enqueue-report backend (lambda (serial) (hear-texts backend page commit serial fields))))
    nil))

(defun ui-sizes (&key page handle width height given sizes)
  "What the page numbered PAGE measured of the container HANDLE and its children
(sizes.lisp). A 400 for a request the static script never sends, a 204 otherwise."
  (let ((backend *backend*)
        (page (decimal-field page "page"))
        (handle (decimal-field handle "handle"))
        (width (pixels-field width "width"))
        (height (pixels-field height "height"))
        (given (equal given "1"))
        (sizes (sizes-field sizes)))
    (enqueue-report backend (lambda (serial)
                              (declare (ignore serial))
                              (hear-sizes backend page handle width height given sizes)))
    nil))

(defun ui-frames (stream &key commit page)
  "The commit stream of one page: sends what the page's mailbox gets until the
backend stops or the page goes away."
  (let ((backend (transport-backend (rpc:rpc-stream-transport stream))))
    (when backend
      (let* ((last-id (getf (htmx:htmx-message-metadata htmx:*htmx-request*) :last-event-id))
             (box (open-mailbox backend (if last-id (page-number last-id) (page-number commit)) (page-number page))))
        (unwind-protect
             (handler-case
                 (loop
                   (multiple-value-bind (events closed) (take-events backend box +keepalive-seconds+)
                     (dolist (event events) (rpc:rpc-send stream event))
                     (when closed (return))
                     (unless events (htmx:htmx-stream-keepalive stream))))
               ;; the page went away
               (stream-error () nil))
          (close-mailbox backend box))))))

;;; ---- start and stop ----

(defun url-in-process-list-p (backend)
  "True when the open URL goes to a program as its argument, where every user of
the machine can read it."
  (and (eq (webview-backend-mode backend) :browser)
       (eq (backend-open backend) t)))

(defun end-session (backend)
  "The open URL was used twice: somebody else read it. The gate lets nobody in any
more; close the pages that are open."
  (bt:with-lock-held ((backend-lock backend))
    (setf (backend-session-ended-p backend) t))
  (close-streams backend)
  (warn "ui-backend-webview: the open URL was used twice, so somebody else may have read it. ~
The pages of this run are closed; start the run again."))

(defun start-server (backend)
  "Bind the server and publish port, token and routes. The mode was claimed."
  (let* ((token (secrets:token-urlsafe 32))
         (transport (htmx-canvas:make-canvas-htmx-transport
                     :prefix +prefix+ :index 'ui-document :token token
                     :token-lifetime
                     (and (url-in-process-list-p backend) +open-url-seconds+)
                     :on-token-replay
                     (lambda () (end-session backend))
                     :page-title "ui" :page-keys t :page-scripts (list (list t +script+))))
         (handlers (htmx:make-htmx-handlers 'ui-document
                                            '(ui-event :mode :notify :methods (:post))
                                            '(ui-text :mode :notify :methods (:post))
                                            '(ui-sizes :mode :notify :methods (:post))
                                            '(ui-frames :mode :call-stream)))
         (application (htmx:htmx-app transport handlers))
         (resolver (htmx-canvas:make-htmx-resolver transport handlers))
         (event-path (let ((canvas:*canvas-resolver* resolver))
                       (canvas:canvas-url 'ui-event))))
    (bt:with-lock-held (*started-lock*)
      (push (cons transport backend) *started*))
    (let ((server nil))
      (unwind-protect
           (progn
             (setf server (server:serve (lambda (env)
                                          (let ((*backend* backend))
                                            (funcall application env)))
                                        :host "127.0.0.1"
                                        :port (backend-requested-port backend)
                                        :log nil))
             (bt:with-lock-held ((backend-lock backend))
               (setf (backend-transport backend) transport
                     (backend-resolver backend) resolver
                     (backend-event-path backend) event-path
                     (backend-token backend) token
                     (backend-server backend) server
                     (backend-port backend) (server:server-port server)))
             (setf server nil))
        (when server
          (server:stop server)
          (forget-transport transport))))
    backend))

(defun forget-transport (transport)
  (bt:with-lock-held (*started-lock*)
    (setf *started* (remove transport *started* :key #'car))))

(defun stop-server (backend)
  "Close the streams and the server. Idempotent."
  (let (server transport)
    (bt:with-lock-held ((backend-lock backend))
      (setf server (shiftf (backend-server backend) nil)
            transport (shiftf (backend-transport backend) nil)
            (backend-port backend) nil
            (backend-token backend) nil))
    (close-streams backend)
    (when transport (forget-transport transport))
    (when server (server:stop server))
    backend))
