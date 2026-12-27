(in-package #:ui-backend-webview/tests)

;;; The loopback server: address, token gate, CSP, the static script, the event route.

(defparameter +event-payloads+
  '(("click") ("change" "value") ("submit" "value") ("toggle" "value")
    ("select" "index") ("sort" "value") ("page" "value") ("activate" "index")
    ("choose" "value") ("cancel") ("close") ("button" "index")
    ("pick" "value" "mode") ("search" "value") ("range" "start" "count") ("open" "value") ("drop" "value" "position" "child")
    ("resize" "width" "height") ("focus" "value")
    ("app-appearance" "value") ("app-scale" "value") ("shortcut" "value"))
  "The locked payload table: event kind, then the fields sent besides handle, event and commit.")

(defun header (headers name)
  (gethash name headers))

(defun starts-with (prefix string)
  (and (>= (length string) (length prefix)) (string= prefix string :end2 (length prefix))))

(deftest backend-before-start-test
  (let ((backend (wv:make-webview-backend :mode :browser :open nil)))
    (ok (typep backend 'wv:webview-backend))
    (ok (typep backend 'ui:ui-backend))
    (ok (eq (wv:webview-backend-mode backend) :browser))
    (ok (null (wv:webview-backend-url backend)) "no URL before the run starts")
    (ok (null (wv:webview-backend-port backend)))
    (ok (null (wv:webview-open-url backend)))
    (ok (eql (wv:webview-backend-commit backend) 0))
    (ok (eq (wv:webview-backend-mode (wv:make-webview-backend :open nil)) :helper)
        "the default mode is :helper")
    (ok (signals (wv:make-webview-backend :mode :tab) 'type-error))
    (ok (signals (wv:make-webview-backend :mode :browser :port 70000) 'type-error))
    (ok (member :browser (wv:webview-modes)))
    (ok (subsetp (wv:webview-modes) '(:in-process :helper :browser)))))

(deftest loopback-address-test
  (with-gallery-run (run backend :counter)
    (let ((port (wv:webview-backend-port backend))
          (url (wv:webview-backend-url backend)))
      (ok (typep port '(integer 1 65535)) "port 0 was asked for; the bound port is reported")
      (ok (equal url (format nil "http://127.0.0.1:~D/ui/" port)))
      (ok (starts-with (format nil "~A?" url) (wv:webview-open-url backend))
          "the open URL is the document URL plus the one-time token")
      (ok (>= (- (length (wv:webview-open-url backend)) (length url)) 32))
      (ok (eq (ui:ui-run-backend run) backend)))))

(deftest token-gate-test
  (with-gallery-run (run backend :counter)
    (let ((url (wv:webview-backend-url backend))
          (open-url (wv:webview-open-url backend))
          (client (make-client)))
      (testing "nothing is served without the cookie"
        (let ((stranger (make-client)))
          (ok (eql (request stranger :get url) 403))
          (ok (eql (request stranger :get (format nil "~A~A"
                                                  (subseq open-url 0 (1+ (position #\= open-url :from-end t)))
                                                  (make-string 43 :initial-element #\a)))
                   403)
              "a wrong token")))
      (testing "the token is good once"
        (ok (eql (pass-gate backend client) 303) "a redirect that sets the cookie")
        (multiple-value-bind (document status) (fetch-document backend client)
          (ok (eql status 200))
          (ok (by-id document "ui-0")))
        (let ((late (make-client)))
          (ok (eql (request late :get open-url) 403) "spent")
          (ok (eql (request late :get url) 403))))
      (testing "the event route and the stream are behind the gate too"
        (with-page (page backend :stream nil :client client)
          (let ((stranger (make-client)))
            (ok (eql (request stranger :post (page-event-url page)
                                       :form-data '(("handle" . "3") ("event" . "click") ("commit" . "1")))
                     403))
            (ok (eql (request stranger :get (page-stream-url page)) 403)))))
      (testing "the token is not in the document"
        (multiple-value-bind (status body) (request client :get url)
          (let ((token (subseq open-url (1+ (position #\= open-url :from-end t)))))
            (ok (eql status 200))
            (ok (>= (length token) 32))
            (ok (null (search token body)))))))))

;;; #15: the gate's cookie is SameSite=Strict, and a page on another port of
;;; 127.0.0.1 is the same site: the browser sends the cookie with its form.
(deftest event-route-refuses-another-origin-test
  (with-gallery-run (run backend :counter)
    (with-page (page backend :stream nil)
      (flet ((post (&rest headers)
               (values (request (page-client page) :post (page-event-url page)
                                                   :headers headers
                                                   :form-data '(("handle" . "3") ("event" . "click") ("commit" . "1"))))))
        (ok (eql (post '("Sec-Fetch-Site" . "same-site") '("Origin" . "http://127.0.0.1:1")) 403)
            "another local port")
        (ok (eql (post '("Origin" . "http://127.0.0.1:1")) 403) "without Fetch Metadata")
        (ok (eql (post '("Sec-Fetch-Site" . "same-origin") (cons "Origin" (origin backend))) 204)
            "the page itself")))))

(deftest csp-test
  (dolist (name (gal:gallery-names))
    (testing (format nil "~(~A~)" name)
      (with-gallery-run (run backend name)
        (let ((client (make-client)))
          (pass-gate backend client)
          (multiple-value-bind (document status response) (fetch-document backend client)
            (ok (eql status 200))
            (let ((csp (header (http:response-headers response) "content-security-policy")))
              (ok (stringp csp))
              (ok (search "default-src 'self'" csp))
              (ok (search "script-src 'self'" csp))
              (ok (search "frame-ancestors 'none'" csp))
              (ok (null (search "unsafe-inline" csp)))
              (ok (null (search "unsafe-eval" csp))))
            (ok (null (canvas:csp-violations document))
                "no inline script, style attribute or event-handler attribute")
            (ok (every (lambda (script) (starts-with "/" (or (attr script "src") "")))
                       (html:select document "script"))
                "every script is a same-origin file")))))))

(defun script-urls (page)
  (mapcar (lambda (script) (attr script "src")) (html:select (page-head page) "script")))

(defun ends-with (suffix string)
  (and (>= (length string) (length suffix))
       (string= suffix string :start2 (- (length string) (length suffix)))))

(defun script-payload-table (source)
  "The table the static script holds: the JSON object of its line
`const UI_EVENT_PAYLOADS = {...};` as an alist of kind and field list."
  (let* ((marker "const UI_EVENT_PAYLOADS = ")
         (start (or (search marker source) (error "the script has no UI_EVENT_PAYLOADS line")))
         (end (position #\Newline source :start start))
         (line (string-right-trim '(#\Return #\Space #\;) (subseq source (+ start (length marker)) end)))
         (object (json:decode line))
         (table nil))
    (maphash (lambda (kind fields) (push (cons kind (coerce fields 'list)) table)) object)
    table))

(defun same-table-p (a b)
  (flet ((norm (table) (sort (copy-list table) #'string< :key #'first)))
    (equal (norm a) (norm b))))

(deftest event-payloads-test
  (ok (equal (wv:webview-event-payloads) +event-payloads+))
  (ok (not (eq (wv:webview-event-payloads) (wv:webview-event-payloads))) "a fresh list each call"))

(deftest static-script-test
  (with-gallery-run (run backend :counter)
    (with-page (page backend :stream nil)
      (let* ((urls (script-urls page))
             (own (remove-if-not (lambda (url) (ends-with "/ui-webview.js" url)) urls)))
        (ok (= (length own) 1) "the page loads the one static script")
        (ok (= (length urls) 4) "htmx, its SSE extension, canvas-keys.js and the static script; nothing else")
        (multiple-value-bind (status source response)
            (request (page-client page) :get (format nil "~A~A" (origin backend) (first own)))
          (ok (eql status 200))
          (ok (search "javascript" (or (header (http:response-headers response) "content-type") "")))
          (ok (same-table-p (script-payload-table source) (wv:webview-event-payloads))
              "the script's table is WEBVIEW-EVENT-PAYLOADS")
          (ok (null (search "eval(" source)))
          (ok (null (search "new Function" source)))
          (ok (null (search "innerHTML" source)) "htmx does the swaps, not the script"))
        (ok (eql (request (make-client) :get (format nil "~A~A" (origin backend) (first own))) 403)
            "the script is behind the gate")))))

(deftest event-route-test
  (with-gallery-run (run backend :counter)
    (with-page (page backend)
      (let ((inc (handle-of run '("main" "inc")))
            (dec (handle-of run '("main" "dec"))))
        (testing "a well-formed event is a 204"
          (ok (eql (post-event page inc "click") 204))
          (ok (next-frame page)))
        (testing "requests the static script never sends are refused"
          (ok (eql (post-event page inc "hover") 400) "an unknown kind")
          (ok (eql (post-event page inc "click" :value "x") 400) "a field the kind does not take")
          (ok (eql (post-event page inc "change") 400) "a field the kind takes is missing")
          (ok (eql (post-event page "three" "click") 400) "a handle that is not a number")
          (ok (eql (post-event page inc "click" :bogus "1") 400) "an unknown field")
          (ok (eql (post-event page inc "shortcut" :value "Ctrl+s") 400) "an app event on a node")
          (ok (eql (post-event page 0 "click") 400) "a node event on the app")
          (ok (eql (request (page-client page) :get (page-event-url page)) 405))
          (ok (eql (request (page-client page) :post (page-event-url page)
                            :form-data `(("handle" . ,(princ-to-string inc)) ("event" . "click")))
                   400)
              "no commit number"))
        (testing "an event the page could not have sent is dropped"
          (let ((commit (wv:webview-backend-commit backend)))
            (ok (eql (post-event page 987654 "click") 204) "a handle that is not mounted")
            (ok (eql (post-event page dec "change" :value "x") 204) "a kind the node does not list")
            (ok (no-frame-p page))
            (ok (eql (wv:webview-backend-commit backend) commit))))
        (testing "none of it stopped the run"
          (ok (eql (post-event page inc "click") 204))
          (ok (next-frame page))
          (ok (equal (text (path-element page run '("main" "count"))) "Count: 2")))))))

(deftest stop-test
  (let ((seen-url nil) (seen-backend nil) (seen-page nil))
    (with-gallery-run (run backend :counter)
      (setf seen-url (wv:webview-backend-url backend)
            seen-backend backend
            seen-page (open-page backend)))
    (unwind-protect
         (progn
           (ok (null (wv:webview-backend-url seen-backend)) "no URL after the run stopped")
           (ok (null (wv:webview-backend-port seen-backend)))
           (ok (wait-until (lambda () (not (bt:thread-alive-p (page-thread seen-page)))))
               "the stream ended")
           (ok (signals (request (make-client) :get seen-url) 'error) "nothing listens any more"))
      (close-page seen-page))))

(deftest open-function-test
  (let* ((opened nil)
         (backend (wv:make-webview-backend :mode :browser :open (lambda (url) (push url opened)))))
    (with-gallery-run (run b :counter :backend backend)
      (ok (wait-until (lambda () opened)))
      (ok (equal opened (list (wv:webview-open-url backend)))
          "an :open function is called once, with the open URL, in place of the system browser")
      (let ((client (make-client)))
        (ok (eql (request client :get (first opened)) 303))
        (ok (eql (request client :get (wv:webview-backend-url backend)) 200))))))

(defun call-with-url-opener (opener function)
  "Call FUNCTION while OPEN-URL gives every URL to OPENER, on every thread: no
browser starts."
  (let ((old process:*url-opener*))
    (setf process:*url-opener* opener)
    (unwind-protect (funcall function)
      (setf process:*url-opener* old))))

;;; #1: with :OPEN T the open URL is an argument of the opener, in the process list.
(deftest open-url-in-the-process-list-test
  (let ((opened '()))
    (call-with-url-opener
     (lambda (url) (push url opened))
     (lambda ()
       (testing "the browser comes first, somebody else later: both are out"
         (with-gallery-run (run b :counter :backend (wv:make-webview-backend :mode :browser :open t))
           (ok (wait-until (lambda () opened)))
           (ok (equal opened (list (wv:webview-open-url b))) "the opener got the open URL, once")
           (let ((url (wv:webview-backend-url b)))
             (with-page (page b)
               (ok (eql (request (page-client page) :get url) 200))
               (ok (wait-until (lambda () (eql 1 (wv:webview-backend-views b)))))
               (ok (eql (request (make-client) :get (first opened)) 403) "the second gets nothing")
               (ok (eql (request (page-client page) :get url) 403) "the session is over")
               (ok (eql (request (page-client page) :post (page-event-url page)
                                                    :form-data '(("handle" . "3") ("event" . "click") ("commit" . "1")))
                        403))
               (ok (wait-until (lambda () (not (bt:thread-alive-p (page-thread page)))))
                   "the open stream was closed")
               (ok (eql 0 (wv:webview-backend-views b)))))))
       (testing "a new run starts clean"
         (with-gallery-run (run b :counter :backend (wv:make-webview-backend :mode :browser :open t))
           (with-page (page b)
             (fire page (handle-of run '("main" "inc")) "click")
             (ok (next-frame page)))))))))

(deftest open-url-twice-without-an-opener-test
  (with-gallery-run (run b :counter)
    (with-page (page b)
      (ok (eql (request (make-client) :get (wv:webview-open-url b)) 403))
      (ok (eql (request (page-client page) :get (wv:webview-backend-url b)) 200)
          "with :OPEN NIL nobody else saw the URL: a second use is refused, the page stays"))))
