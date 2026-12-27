(in-package #:ui-backend-webview)

;;; The event payloads (brief: "Events"). One table says, for each event kind
;;; a page reports, the fields the POST carries besides handle, event and
;;; commit. The static script holds the same table (checked when the system
;;; loads, see server.lisp). This file also decodes a request as far as the kind
;;; alone says; what depends on the node is decoded on the UI thread (events in
;;; frames.lisp).

(defparameter +event-payloads+
  '(("click") ("change" "value") ("submit" "value") ("toggle" "value")
    ("select" "index") ("sort" "value") ("page" "value") ("activate" "index")
    ("choose" "value") ("cancel") ("close") ("button" "index")
    ("pick" "value" "mode") ("search" "value") ("range" "start" "count")
    ("open" "value") ("drop" "value" "position" "child")
    ("resize" "width" "height") ("focus" "value")
    ("app-appearance" "value") ("app-scale" "value") ("shortcut" "value"))
  "Event kind, then the fields sent besides handle, event and commit.")

(defun webview-event-payloads ()
  "The payload table as a fresh list of (kind field...) strings."
  (mapcar #'copy-list +event-payloads+))

(defparameter +event-keywords+
  '(("click" . :click) ("change" . :change) ("submit" . :submit) ("toggle" . :toggle)
    ("select" . :select) ("sort" . :sort) ("page" . :page) ("activate" . :activate)
    ("choose" . :choose) ("cancel" . :cancel) ("close" . :close) ("button" . :button)
    ("pick" . :select) ("search" . :search) ("range" . :range) ("open" . :open) ("drop" . :drop)
    ("resize" . :resize) ("focus" . :focus)
    ("app-appearance" . :appearance) ("app-scale" . :scale) ("shortcut" . :shortcut))
  "Event kind -> the event UI-DISPATCH gets. A combobox's pick is a :CHANGE.")

(defparameter +application-kinds+ '("app-appearance" "app-scale" "shortcut")
  "The kinds of handle 0, the application.")

(defparameter +handler-kinds+
  '((:on-click . "click") (:on-change . "change") (:on-submit . "submit")
    (:on-toggle . "toggle") (:on-select . "select") (:on-sort . "sort")
    (:on-page . "page") (:on-activate . "activate") (:on-choose . "choose")
    (:on-cancel . "cancel") (:on-close . "close") (:on-resize . "resize")
    (:on-focus . "focus") (:on-search . "search") (:on-range . "range")
    (:on-open . "open") (:on-drop . "drop"))
  "Handler prop -> the event kind a node with that handler reports (HANDLER-KIND
has the exceptions); an alert's :BUTTONS give the kind button.")

(defun event-keyword (kind)
  (cdr (assoc kind +event-keywords+ :test #'string=)))

(defun application-kind-p (kind)
  (and (member kind +application-kinds+ :test #'string=) t))

(defun kind-in-p (kind &rest kinds)
  (and (member kind kinds :test #'string=) t))

;;; ---- decoding a request (server thread) ----

(defun bad-request (control &rest arguments)
  "Signal the transport's 400: a request the static script never sends."
  (error 'htmx:htmx-bad-request :message (apply #'format nil control arguments)))

(defun decimal-field (value name)
  "VALUE, a string of digits, as an integer; a 400 otherwise."
  (if (and (stringp value) (<= 1 (length value) 15) (every #'digit-char-p value))
      (parse-integer value)
      (bad-request "~A is not a number" name)))

(defun boolean-field (value name)
  (cond ((equal value "true") t)
        ((equal value "false") nil)
        (t (bad-request "~A is not true or false" name))))

(defun json-field (value name)
  "VALUE decoded as JSON; a 400 when it is not JSON."
  (unless (stringp value) (bad-request "~A is not JSON" name))
  (handler-case (json:decode value)
    (json:json-error () (bad-request "~A is not JSON" name))))

(defun strings-field (value name)
  "VALUE, a JSON array of strings, as a list."
  (let ((decoded (json-field value name)))
    (if (and (vectorp decoded) (not (stringp decoded)) (every #'stringp decoded))
        (coerce decoded 'list)
        (bad-request "~A is not an array of strings" name))))

(defun number-field (value name)
  "VALUE, a JSON number, as a positive real."
  (let ((decoded (json-field value name)))
    (if (and (realp decoded) (plusp decoded))
        decoded
        (bad-request "~A is not a positive number" name))))

(defun rows-field (value name)
  "VALUE, a JSON array of numbers of rows (handles, or indices of a table's)."
  (let ((rows (json-field value name)))
    (unless (and (vectorp rows) (not (stringp rows))
                 (every (lambda (row) (typep row '(integer 0))) rows))
      (bad-request "~A is not an array of row numbers" name))
    (coerce rows 'list)))

(defun choice-field (value name choices)
  "The keyword of CHOICES whose name in lower case VALUE is."
  (or (find value choices :test #'equal :key #'string-downcase)
      (bad-request "~A is not one of ~{~(~A~)~^, ~}" name choices)))

(defun decode-event (handle event commit fields)
  "Check one request of the event route against the payload table. FIELDS is an
alist of the fields that came (name . value). => the handle, the kind, and the
arguments as far as the kind alone decides them (a list). Signals the
transport's 400 for a request the static script never sends: an unknown kind,
a missing or extra field, a handle or commit that is not a number, a node kind
on handle 0, an application kind on a node."
  (let ((row (assoc event +event-payloads+ :test #'equal)))
    (unless (and (stringp event) row)
      (bad-request "unknown event kind"))
    (unless (and (= (length fields) (length (rest row)))
                 (every (lambda (name) (assoc name fields :test #'string=)) (rest row)))
      (bad-request "~A takes the fields (~{~A~^ ~})" event (rest row)))
    (let ((handle (decimal-field handle "handle")))
      (decimal-field commit "commit")
      (unless (eq (zerop handle) (application-kind-p event))
        (bad-request "~A is not an event of handle ~D" event handle))
      (flet ((field (name) (cdr (assoc name fields :test #'string=))))
        (values
         handle
         event
         (cond ((kind-in-p event "click" "cancel" "close") '())
               ((kind-in-p event "change" "submit" "sort" "shortcut" "search")
                (let ((value (field "value")))
                  (unless (stringp value) (bad-request "value is not a string"))
                  (list value)))
               ((kind-in-p event "toggle" "focus") (list (boolean-field (field "value") "value")))
               ((kind-in-p event "select" "button" "activate")
                (list (decimal-field (field "index") "index")))
               ((kind-in-p event "page" "open") (list (decimal-field (field "value") "value")))
               ((kind-in-p event "pick")
                (list (rows-field (field "value") "value")
                      (choice-field (field "mode") "mode" '(:set :toggle))))
               ((kind-in-p event "range")
                (list (decimal-field (field "start") "start") (decimal-field (field "count") "count")))
               ((kind-in-p event "drop")
                (list (decimal-field (field "value") "value")
                      (choice-field (field "position") "position" '(:before :after :on))
                      (decimal-field (field "child") "child")))
               ((kind-in-p event "choose") (list (strings-field (field "value") "value")))
               ((kind-in-p event "resize")
                (list (decimal-field (field "width") "width") (decimal-field (field "height") "height")))
               ((kind-in-p event "app-appearance")
                (let ((value (field "value")))
                  (list (cond ((equal value "dark") :dark)
                              ((equal value "light") :light)
                              (t (bad-request "value is not dark or light"))))))
               ((kind-in-p event "app-scale") (list (number-field (field "value") "value")))))))))
