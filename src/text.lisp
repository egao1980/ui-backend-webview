(in-package #:ui-backend-webview)

;;; The caret and the selection of text fields (#22). The browser has them: the
;;; static script tells what a field shows and where its caret is whenever that
;;; changes (the route UI-TEXT, server.lisp), and does an agent's :SELECT-TEXT and
;;; :INSERT-TEXT itself, on the text that is there. The UI thread waits for its
;;; answer. The browser counts UTF-16 units; from here on it is Lisp characters.
;;;
;;; A page's reports come one at a time and in order, but the answer to a question
;;; overtakes those that wait in the run's queue. So each has a serial number: a
;;; report of a field from before the last one heard says nothing, and a :CHANGE
;;; from before an insert is dropped, because the insert's text holds it.

(defparameter +answer-seconds+ 3
  "How long the UI thread waits for a page to do what an agent asked of a field.")

;;; ---- UTF-16 units and characters ----

(defun character-units (character)
  (if (> (char-code character) #xFFFF) 2 1))

(defun units-at (text index)
  "The UTF-16 units of TEXT before the character INDEX."
  (loop for i below (min index (length text)) sum (character-units (char text i))))

(defun index-at (text units)
  "The index of the character of TEXT behind UNITS UTF-16 units, NIL past the end."
  (loop with left = units
        for i from 0
        do (cond ((<= left 0) (return i))
                 ((= i (length text)) (return nil))
                 (t (decf left (character-units (char text i)))))))

;;; ---- what a field shows ----

(defun text-entry-p (entry)
  (typep (entry-node entry) '(or ui:text-input ui:textarea)))

(defun page-mailbox (backend page)
  "Lock held: the mailbox of the open PAGE, or NIL."
  (find page (backend-streams backend) :key #'mailbox-page))

(defmethod ui:backend-text-selection ((backend webview-backend) handle)
  (let* ((entry (find-entry backend handle))
         (shown (and entry (entry-shown entry))))
    (when (and shown
               (bt:with-lock-held ((backend-lock backend))
                 (page-mailbox backend (shown-page shown))))
      (values (shown-text shown) (shown-anchor shown) (shown-caret shown)))))

(defun note-value (backend entry value)
  "UI thread: the next commit shows VALUE in the text field ENTRY. The page leaves
the caret where it was, as far as the text goes, and tells of it then; what it
tells of an earlier commit no longer counts. A secret's value goes to no page."
  (let ((shown (entry-shown entry)))
    (unless (or (null shown) (entry-secret-p entry) (equal value (entry-prop entry :value)))
      (let* ((text (if value (show value) ""))
             (length (length text)))
        (setf (entry-shown entry)
              (make-shown text (min length (shown-anchor shown)) (min length (shown-caret shown))
                          (shown-page shown) (shown-serial shown))
              (entry-value-from entry) (1+ (backend-commit-number backend)))))))

(defun hear-texts (backend page commit serial fields)
  "UI thread: PAGE, which showed COMMIT, told of its text FIELDS (lists of handle,
text, anchor and caret)."
  (loop for (handle text anchor caret) in fields
        for entry = (find-entry backend handle)
        do (when (and entry (text-entry-p entry)
                      (>= commit (entry-value-from entry))
                      (or (null (entry-shown entry))
                          (> serial (shown-serial (entry-shown entry)))))
             (setf (entry-shown entry) (make-shown text anchor caret page serial)))))

;;; ---- asking a page ----

(defun text-event (question action handle arguments)
  "The SSE event that asks a page: a JSON array, no markup."
  (sse:make-sse-event :event "text"
                      :data (json:encode (apply #'vector (question-id question) action handle arguments))))

(defun ask-page (backend page action handle &rest arguments)
  "UI thread: PAGE is to do ACTION to its text field HANDLE. => the ANSWER, or NIL
when there was none in +ANSWER-SECONDS+ or the page has gone."
  (let ((lock (backend-lock backend))
        (deadline (+ (get-internal-real-time) (* +answer-seconds+ internal-time-units-per-second))))
    (bt:with-lock-held (lock)
      (let ((question (make-question (incf (backend-question-count backend)))))
        (setf (backend-question backend) question)
        (post-event backend (text-event question action handle arguments) page)
        (loop for left = (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)
              until (or (question-answer question) (<= left 0) (not (page-mailbox backend page)))
              do (bt:condition-wait (backend-answered backend) lock :timeout (float left)))
        (setf (backend-question backend) nil)
        (question-answer question)))))

(defun take-answer (backend id answer)
  "Any thread: ANSWER is for the question ID. => true when somebody waits for it."
  (bt:with-lock-held ((backend-lock backend))
    (let ((question (backend-question backend)))
      (when (and question (= id (question-id question)))
        (setf (question-answer question) answer)
        (bt:condition-notify (backend-answered backend))
        t))))

(defun perform-in-page (backend entry action payload)
  "UI thread, an agent's :SELECT-TEXT or :INSERT-TEXT on the text field ENTRY."
  (let* ((run (backend-run backend))
         (handle (entry-handle entry))
         (shown (entry-shown entry))
         (answer (and shown
                      (if (eq action :insert-text)
                          (ask-page backend (shown-page shown) "insert" handle (first payload))
                          (ask-page backend (shown-page shown) "select" handle
                                    (units-at (shown-text shown) (first payload))
                                    (units-at (shown-text shown) (second payload)))))))
    (unless (and answer (answer-fields answer))
      (error 'ui:ui-not-actionable :run run :key-path (key-path backend entry) :action action
                                   :reason (if answer :composing :unanswered)))
    (hear-texts backend (shown-page shown) (answer-commit answer) (answer-serial answer) (answer-fields answer))
    (when (eq action :insert-text)
      (setf (entry-inserted-at entry) (answer-serial answer))
      (let ((text (second (first (answer-fields answer)))))
        ;; the page shows it already, as it shows what a person types
        (unless (entry-secret-p entry) (echo backend entry :value text))
        (ui:ui-dispatch run handle :change text)))))

(defun hear-late-answer (backend page action answer)
  "UI thread: ANSWER came when nobody waited for it any more. What was inserted is
in the page: it is a change like any other."
  (hear-texts backend page (answer-commit answer) (answer-serial answer) (answer-fields answer))
  (when (string= action "insert")
    (loop for (handle text) in (answer-fields answer)
          do (deliver-event backend handle "change" (list text) (answer-commit answer) (answer-serial answer)))))

;;; ---- decoding a report (server thread) ----

(defun text-fields (value)
  "VALUE, a JSON array of [handle, text, anchor, caret], as lists, the places in Lisp
characters. The 400 for anything else quotes nothing of it."
  (let ((fields (json-field value "fields")))
    (flet ((refuse () (bad-request "fields is not an array of text fields")))
      (unless (and (vectorp fields) (not (stringp fields))) (refuse))
      (loop for field across fields
            collect (progn
                      (unless (and (vectorp field) (not (stringp field)) (= (length field) 4)
                                   (typep (aref field 0) '(integer 1))
                                   (stringp (aref field 1))
                                   (typep (aref field 2) '(integer 0))
                                   (typep (aref field 3) '(integer 0)))
                        (refuse))
                      (let ((text (aref field 1)))
                        (list (aref field 0) text
                              (or (index-at text (aref field 2)) (refuse))
                              (or (index-at text (aref field 3)) (refuse)))))))))
