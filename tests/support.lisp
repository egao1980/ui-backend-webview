(in-package #:ui-backend-webview/tests)

;;; Test support: a run on its own thread, and a page-like client.
;;;
;;; The client is what a browser with the static script would be: it gets the
;;; document through the token gate, keeps the cookie, reads the commit stream,
;;; applies each frame's out-of-band swaps to its copy of the document, and
;;; posts events with the fields of the payload table. It knows nothing about
;;; the backend but what the document and WEBVIEW-EVENT-PAYLOADS say.

(defparameter *timeout* 20
  "Seconds any wait on a socket, a thread or a run may take.")

;;; What tells when it is there is waited for on a semaphore. WAIT-UNTIL is for
;;; what tells nobody (a run's end, a browser's page): on Windows one look later
;;; costs 30 ms, two ticks of the system's timer (#8).

(defun wait-until (predicate &key (timeout *timeout*) (interval 0.02))
  "True as soon as PREDICATE returns true; NIL after TIMEOUT seconds."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop
      (let ((value (funcall predicate)))
        (when value (return value)))
      (when (> (get-internal-real-time) deadline) (return nil))
      (sleep interval))))

(defun call-with-deadline (function &key (timeout *timeout*))
  "Call FUNCTION on a new thread and return its values. An error it signals is
signalled here; when it is not back in TIMEOUT seconds the thread is destroyed
and that is an error. For calls that block on a run (UI-ACT, UI-WAIT-FOR,
UI-CAPTURE, WEBVIEW-INJECT)."
  (let* ((done (bt:make-semaphore)) (values nil) (failure nil)
         (thread (bt:make-thread
                  (lambda ()
                    (handler-case (setf values (multiple-value-list (funcall function)))
                      (error (e) (setf failure e)))
                    (bt:signal-semaphore done))
                  :name "deadline")))
    (unless (bt:wait-on-semaphore done :timeout timeout)
      (bt:destroy-thread thread)
      (error "no answer in ~D s" timeout))
    (when failure (error failure))
    (values-list values)))

(defmacro within-deadline (&body body)
  `(call-with-deadline (lambda () ,@body)))

;;; ---- HTTP ----

(defvar *http-backend* nil)

(defun http-backend ()
  (or *http-backend*
      (progn
        (setf http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
        (setf *http-backend* (http-backend-async:make-async-backend)))))

(defun make-client ()
  "A client with its own cookie jar that follows no redirect."
  (http:make-http-client (http-backend) :cookie-jar (http:ensure-cookie-jar nil)
                                        :max-redirects 0 :timeout *timeout*))

(defun body-string (response)
  (let ((body (http:response-body response)))
    (etypecase body
      (null "")
      (string body)
      (vector (encoding-protocol:decode-utf-8-lenient (coerce body '(vector (unsigned-byte 8))))))))

(defun request (client method url &rest keys)
  "=> status, body string, response."
  (let ((response (http:send (http-backend) client (apply #'http:make-http-request :method method :url url keys))))
    (values (http:response-status response) (body-string response) response)))

(defun origin (backend)
  "http://127.0.0.1:<port> of BACKEND, from its URL."
  (let* ((url (wv:webview-backend-url backend))
         (slash (position #\/ url :start (length "http://"))))
    (subseq url 0 slash)))

;;; ---- a run on its own thread ----

(defvar *run-counter* 0)

(defstruct window-thread
  "The one thread that makes the windows of this process, and what it is to do."
  thread
  (lock (bt:make-lock "window jobs"))
  (wake (bt:make-semaphore))
  (jobs '()))

(defvar *window-thread* nil
  "The kept WINDOW-THREAD, from the first :IN-PROCESS run on Linux on.")

(defun start-window-thread ()
  (let ((kept (make-window-thread)))
    (setf (window-thread-thread kept)
          (bt:make-thread
           (lambda ()
             (loop
               (bt:wait-on-semaphore (window-thread-wake kept))
               (funcall (bt:with-lock-held ((window-thread-lock kept))
                          (pop (window-thread-jobs kept))))))
           :name "webview-test windows"))
    kept))

(defun on-window-thread (function &key (start-timeout *timeout*) (timeout (* 6 *timeout*)))
  "The value of FUNCTION, called on the one thread that makes the windows of this process.
WebKitGTK belongs to the thread that first used it, for the life of the process, so a
lost thread cannot be replaced. An error of FUNCTION is signalled here, and so is a
thread that is gone, that is busy for START-TIMEOUT seconds, that FUNCTION left without
returning, or on which FUNCTION takes longer than TIMEOUT."
  (let* ((kept (or *window-thread* (setf *window-thread* (start-window-thread))))
         (started (bt:make-semaphore))
         (done (bt:make-semaphore))
         (outcome :left)
         (value nil)
         (job (lambda ()
                (bt:signal-semaphore started)
                (unwind-protect
                     (handler-case (setf value (funcall function)
                                         outcome :returned)
                       (error (e) (setf value e
                                        outcome :failed)))
                  (bt:signal-semaphore done)))))
    (unless (bt:thread-alive-p (window-thread-thread kept))
      (error "the window thread is gone: a run before this one ended it"))
    (bt:with-lock-held ((window-thread-lock kept))
      (setf (window-thread-jobs kept) (append (window-thread-jobs kept) (list job))))
    (bt:signal-semaphore (window-thread-wake kept))
    (unless (bt:wait-on-semaphore started :timeout start-timeout)
      ;; not taken yet: it must not run later, when nobody waits for it
      (bt:with-lock-held ((window-thread-lock kept))
        (setf (window-thread-jobs kept) (substitute (constantly nil) job (window-thread-jobs kept))))
      (error "the window thread did not take the run in ~D s: a run before this one did not end" start-timeout))
    (unless (bt:wait-on-semaphore done :timeout timeout)
      (error "the run on the window thread did not end in ~D s" timeout))
    (ecase outcome
      (:returned value)
      (:failed (error value))
      (:left (error "the run left the window thread without returning, and ended it")))))

(defun call-with-webview-run (program function &key (mode :browser) backend (agent-access :act) on-unavailable)
  "Run PROGRAM on a WEBVIEW-BACKEND (MODE, :OPEN NIL unless BACKEND is given) on a
new thread, call FUNCTION with the run and the backend, and stop the run
whatever happens. An error on the run's thread is signalled here: at once when
the run does not start, after FUNCTION otherwise. ON-UNAVAILABLE, a function
of the condition, handles WEBVIEW-MODE-UNAVAILABLE on the run's thread (with
HANDLER-BIND: it sees the restarts)."
  (let* ((backend (or backend (wv:make-webview-backend :mode mode :open nil)))
         (name (format nil "webview-test-~D" (incf *run-counter*)))
         (failure nil)
         (thread (bt:make-thread
                  (lambda ()
                    (handler-case
                        (funcall (if (and (uiop:featurep :linux)
                                          (eq (wv:webview-backend-mode backend) :in-process))
                                     #'on-window-thread
                                     #'funcall)
                                 (lambda ()
                                   (handler-bind ((wv:webview-mode-unavailable
                                                    (lambda (condition)
                                                      (when on-unavailable (funcall on-unavailable condition)))))
                                     (ui:run-ui program :backend backend :name name :agent-access agent-access))))
                      (error (e) (setf failure e))))
                  :name name)))
    (multiple-value-prog1
        (unwind-protect
             (progn
               (unless (wait-until (lambda () (or failure (and (ui:find-ui-run name) (wv:webview-backend-url backend)))))
                 (error "the run ~A did not start in ~D s" name *timeout*))
               (when failure (error failure))
               (funcall function (ui:find-ui-run name) backend))
          (let ((run (ui:find-ui-run name)))
            (when (and run (bt:thread-alive-p thread)) (ignore-errors (ui:ui-stop run))))
          (unless (wait-until (lambda () (not (bt:thread-alive-p thread))))
            (bt:destroy-thread thread)
            (error "the run ~A did not stop in ~D s" name *timeout*)))
      (when failure (error "the run's thread failed: ~A" failure)))))

(defmacro with-webview-run ((run backend program &rest keys) &body body)
  `(call-with-webview-run ,program (lambda (,run ,backend) (declare (ignorable ,run ,backend)) ,@body) ,@keys))

(defmacro with-gallery-run ((run backend name &rest keys) &body body)
  `(with-webview-run (,run ,backend (gal:gallery-program ,name) ,@keys) ,@body))

;;; ---- HTML ----

(defun parse-html (string)
  (html:parse string))

(defun by-id (root id)
  "The element with ID at or under ROOT (a document or an element), or NIL."
  (if (and (html:html-element-p root) (equal (html:element-attr root "id") id))
      root
      (first (html:select root (format nil "#~A" id)))))

(defun attr (element name)
  (html:element-attr element name))

(defun text (element)
  (html:element-text element))

(defun outer-html (element)
  (html:serialize (html:make-html-document :children (list element))))

(defun element-children (element)
  (remove-if-not #'html:html-element-p (html:html-element-children element)))

(defun descendants (element &optional (test (constantly t)))
  "The elements under ELEMENT (not ELEMENT itself) that satisfy TEST, in document order."
  (let ((found nil))
    (labels ((walk (e)
               (dolist (child (element-children e))
                 (when (funcall test child) (push child found))
                 (walk child))))
      (walk element))
    (nreverse found)))

(defun tagged (element tag)
  (descendants element (lambda (e) (string= (html:html-element-name e) tag))))

(defun copy-element (element &key (attributes (html:html-element-attributes element))
                                  (children (html:html-element-children element)))
  (html:make-html-element (html:html-element-name element) :attributes attributes :children children))

(defun with-attr (element name value)
  "ELEMENT with attribute NAME set to VALUE, or without it when VALUE is NIL."
  (let ((rest (remove name (html:html-element-attributes element) :key #'car :test #'string=)))
    (copy-element element :attributes (if value (append rest (list (cons name value))) rest))))

(defun map-element (function element)
  "A copy of ELEMENT where FUNCTION replaced each element it returns a new one for
(FUNCTION returns NIL to keep going down)."
  (or (funcall function element)
      (copy-element element
                    :children (mapcar (lambda (child)
                                        (if (html:html-element-p child) (map-element function child) child))
                                      (html:html-element-children element)))))

(defun replace-by-id (root id new)
  (map-element (lambda (e) (and (equal (attr e "id") id) new)) root))

(defun ui-id (handle)
  (format nil "ui-~D" handle))

;;; ---- the page ----

(defstruct page
  backend client
  app                ; the #ui-0 element as the page shows it now
  head               ; the document's <head>
  response-headers   ; of the document
  commit             ; the last commit number seen
  event-url stream-url
  text-url
  sizes-url
  number
  (frames nil)       ; every frame read, newest first: (type id data)
  reader stream thread
  (lock (bt:make-lock "page"))
  (queue nil)
  (arrived (bt:make-semaphore))      ; a signal for each event put into QUEUE
  (stream-error nil))

(defun pass-gate (backend client)
  "Spend BACKEND's one-time token with CLIENT. => status."
  (values (request client :get (wv:webview-open-url backend))))

(defun fetch-document (backend client)
  "=> the parsed document, the status, the response."
  (multiple-value-bind (status body response) (request client :get (wv:webview-backend-url backend))
    (values (and (= status 200) (parse-html body)) status response)))

(defun open-page (backend &key (stream t) client)
  "A page on BACKEND: through the gate (unless CLIENT, which is past it, is given),
the document, and (STREAM) the commit stream."
  (let ((client (or client
                    (let ((new (make-client)))
                      (pass-gate backend new)
                      new))))
    (multiple-value-bind (document status response) (fetch-document backend client)
      (unless document (error "the document answered ~D" status))
      (let* ((app (or (by-id document "ui-0") (error "the document has no #ui-0")))
             (connect (or (first (descendants (first (html:select document "body"))
                                              (lambda (e) (attr e "sse-connect"))))
                          (error "the document has no sse-connect element")))
             (page (make-page :backend backend :client client :app app
                              :head (first (html:select document "head"))
                              :response-headers (http:response-headers response)
                              :commit (parse-integer (attr app "data-ui-commit"))
                              :event-url (format nil "~A~A" (origin backend) (attr app "data-ui-event"))
                              :stream-url (format nil "~A~A" (origin backend) (attr connect "sse-connect"))
                              :text-url
                              (format nil "~A~A" (origin backend) (attr connect "data-ui-text"))
                              :sizes-url
                              (format nil "~A~A" (origin backend) (attr connect "data-ui-sizes"))
                              :number
                              (attr connect "data-ui-page"))))
        (when stream (connect-stream page))
        page))))

(defun connect-stream (page &key last-event-id (url (page-stream-url page)))
  "Open the commit stream (as htmx's SSE extension does) and read it on a thread."
  (let* ((response (http:send (http-backend) (page-client page)
                              (http:make-http-request
                               :method :get :url url :want-stream t
                               :headers (append '(("Accept" . "text/event-stream"))
                                                (and last-event-id
                                                     `(("Last-Event-ID" . ,(princ-to-string last-event-id))))))))
         (stream (http:response-body response))
         (reader (sse:make-sse-reader stream)))
    (unless (= (http:response-status response) 200)
      (error "the stream answered ~D" (http:response-status response)))
    (setf (page-stream page) stream
          (page-reader page) reader
          (page-thread page)
          (bt:make-thread
           (lambda ()
             (handler-case
                 (loop for event = (sse:read-sse-event reader)
                       while event
                       do (progn
                            (bt:with-lock-held ((page-lock page))
                              (setf (page-queue page)
                                    (append (page-queue page)
                                            (list (list (sse:sse-event-type event)
                                                        (sse:sse-event-id event)
                                                        (sse:sse-event-data event))))))
                            (bt:signal-semaphore (page-arrived page))))
               (error (e) (setf (page-stream-error page) e))))
           :name "page stream"))
    page))

(defun close-page (page)
  (when (page-stream page)
    (ignore-errors (close (page-stream page) :abort t))
    (setf (page-stream page) nil))
  (when (page-thread page)
    (unless (wait-until (lambda () (not (bt:thread-alive-p (page-thread page)))) :timeout 5)
      (bt:destroy-thread (page-thread page)))
    (setf (page-thread page) nil)))

(defmacro with-page ((page backend &rest keys) &body body)
  `(let ((,page (open-page ,backend ,@keys)))
     (unwind-protect (progn ,@body) (close-page ,page))))

(defun frame-elements (data)
  "The top-level elements of a frame's data."
  (remove-if-not #'html:html-element-p (html:html-document-children (parse-html data))))

(defun apply-frame (page data)
  "Do the frame's out-of-band swaps on the page's copy, as htmx would."
  (dolist (element (frame-elements data))
    (let ((id (attr element "id")))
      (unless (equal (attr element "hx-swap-oob") "outerHTML")
        (error "a frame element is not an outerHTML swap: ~A" (outer-html (copy-element element :children nil))))
      (unless (by-id (page-app page) id)
        (error "a frame swaps #~A, which the page does not have" id))
      (setf (page-app page) (replace-by-id (page-app page) id (with-attr element "hx-swap-oob" nil))))))

(defun next-event (page &key (timeout *timeout*))
  "The next event of the stream as (type id data), applied to the page when it is
a commit frame; NIL when none came in TIMEOUT seconds."
  (let ((event (when (bt:wait-on-semaphore (page-arrived page) :timeout timeout)
                 (bt:with-lock-held ((page-lock page)) (pop (page-queue page))))))
    (when event
      (push event (page-frames page))
      (when (equal (first event) "commit")
        (apply-frame page (third event))
        (setf (page-commit page) (parse-integer (second event)))))
    event))

(defun next-frame (page &key (timeout *timeout*))
  "The next commit frame (skipping other events), or NIL."
  (loop for event = (next-event page :timeout timeout)
        while event
        when (equal (first event) "commit") return event))

(defun no-frame-p (page &key (seconds 0.5))
  "True when no commit frame comes for SECONDS."
  (null (next-frame page :timeout seconds)))

(defun sync-page (page run)
  "Read frames until the page is at the run's commit. => true when it got there.
Events posted before are dispatched and their commit is made first: a step takes
all that is queued and renders before it returns."
  (on-ui run (lambda () (ui:ui-run-step run)))
  (let ((backend (page-backend page)))
    (loop until (= (page-commit page) (wv:webview-backend-commit backend))
          always (next-frame page))))

(defun page-element (page handle)
  (by-id (page-app page) (ui-id handle)))

(defun on-ui (run function)
  "Call FUNCTION on RUN's UI thread and return its values; an error when the
thread does not get to it in *TIMEOUT* seconds."
  (let ((done (bt:make-semaphore)) (values nil))
    (ui:ui-call (lambda ()
                  (setf values (multiple-value-list (funcall function)))
                  (bt:signal-semaphore done))
                :run run)
    (unless (bt:wait-on-semaphore done :timeout *timeout*)
      (error "the UI thread did not answer in ~D s" *timeout*))
    (values-list values)))

(defun handle-of (run key-path)
  "The handle mounted at KEY-PATH (asked on the UI thread)."
  (on-ui run (lambda () (ui:ui-handle run key-path))))

(defun path-element (page run key-path)
  (page-element page (handle-of run key-path)))

(defun reported-kinds (element)
  "The event kinds ELEMENT's data-ui-events lists."
  (let ((value (and element (attr element "data-ui-events"))))
    (and value (uiop:split-string value :separator " "))))

(defun post-event (page handle kind &rest fields)
  "POST one event as the static script does: handle, event, commit and FIELDS (a
plist of field name and string). => the status."
  (values (request (page-client page) :post (page-event-url page)
                   :headers '(("HX-Request" . "true"))
                   :form-data (append `(("handle" . ,(princ-to-string handle))
                                        ("event" . ,kind)
                                        ("commit" . ,(princ-to-string (page-commit page))))
                                      (loop for (name value) on fields by #'cddr
                                            collect (cons (string-downcase name) value))))))

(defun fire (page handle kind &rest fields)
  "What the static script does for a user's action on the node HANDLE: nothing
(:NOT-REPORTED) unless its element lists KIND; otherwise the POST with exactly
the payload table's fields for KIND. => the status or :NOT-REPORTED."
  (let ((row (assoc kind (wv:webview-event-payloads) :test #'string=)))
    (unless row (error "~S is not in the payload table" kind))
    (unless (equal (sort (copy-list (rest row)) #'string<)
                   (sort (loop for (name) on fields by #'cddr collect (string-downcase name)) #'string<))
      (error "~S takes the fields ~S, not ~S" kind (rest row) fields))
    (if (or (eql handle 0) (member kind (reported-kinds (page-element page handle)) :test #'string=))
        (apply #'post-event page handle kind fields)
        :not-reported)))

;;; What the browser itself does to a control before the script reports it.

(defun control-of (element)
  "The input, select or textarea of a node's element (the element itself or the first inside)."
  (flet ((control-p (e) (member (html:html-element-name e) '("input" "select" "textarea") :test #'string=)))
    (if (control-p element) element (first (descendants element #'control-p)))))

(defun type-into (page handle value)
  "Set the control of node HANDLE to VALUE in the page's copy, as typing or picking
does: an input's value, a checkbox's checked state (VALUE true or NIL), a
select's selected option."
  (let* ((element (or (page-element page handle) (error "no element for handle ~D" handle)))
         (control (or (control-of element) (error "the element of handle ~D has no control" handle)))
         (name (html:html-element-name control))
         (new (cond ((and (string= name "input") (equal (attr control "type") "checkbox"))
                     (with-attr control "checked" (and value "")))
                    ((string= name "select")
                     (map-element (lambda (e)
                                    (and (string= (html:html-element-name e) "option")
                                         (with-attr e "selected" (and (equal (attr e "value") value) ""))))
                                  control))
                    ((string= name "textarea") (copy-element control :children (list value)))
                    (t (with-attr control "value" value)))))
    (setf (page-app page)
          (map-element (lambda (e) (and (eq e control) new)) (page-app page)))
    new))

(defun toggle-details (page handle open)
  "Open or close the <details> of node HANDLE in the page's copy, as a click on
its summary does before the toggle event fires."
  (let ((element (or (page-element page handle) (error "no element for handle ~D" handle))))
    (setf (page-app page)
          (replace-by-id (page-app page) (ui-id handle) (with-attr element "open" (and open ""))))))

(defun form-json (page handle)
  "The fields of the form HANDLE as the script sends them: a JSON object of name
and value, in document order; an unchecked checkbox is left out."
  (let ((object (make-hash-table :test 'equal)) (names nil))
    (dolist (control (descendants (page-element page handle)
                                  (lambda (e) (and (member (html:html-element-name e) '("input" "select" "textarea")
                                                           :test #'string=)
                                                   (attr e "name")))))
      (let ((name (attr control "name")) (tag (html:html-element-name control)))
        (cond ((and (string= tag "input") (equal (attr control "type") "checkbox"))
               (when (attr control "checked")
                 (push name names)
                 (setf (gethash name object) (or (attr control "value") "on"))))
              ((string= tag "select")
               (let* ((options (tagged control "option"))
                      (selected (or (find-if (lambda (o) (attr o "selected")) options) (first options))))
                 (push name names)
                 (setf (gethash name object) (if selected (or (attr selected "value") (text selected)) ""))))
              ((string= tag "textarea")
               (push name names)
               (setf (gethash name object) (text control)))
              (t (push name names)
                 (setf (gethash name object) (or (attr control "value") ""))))))
    (with-output-to-string (out)
      (write-char #\{ out)
      (loop for name in (nreverse names) for first = t then nil
            do (unless first (write-char #\, out))
               (json:encode name :stream out)
               (write-char #\: out)
               (json:encode (gethash name object) :stream out))
      (write-char #\} out))))

;;; ---- the headless reference ----

(defun snapshot-node (snapshot key-path)
  "The (class key props children) entry at KEY-PATH in a headless snapshot."
  (let ((nodes snapshot) (found nil))
    (dolist (key key-path found)
      (setf found (or (find key nodes :key #'second :test #'equal)
                      (error "no ~S in the snapshot" key))
            nodes (fourth found)))))

(defun snapshot-prop (snapshot key-path prop)
  (cdr (assoc prop (third (snapshot-node snapshot key-path)))))
