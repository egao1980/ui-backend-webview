(in-package #:ui-backend-webview)

;;; Commits, frames and the streams' mailboxes; the page's events on the UI
;;; thread; an agent's action.
;;;
;;; Under the backend's lock, in one critical section: the commit number, the
;;; snapshot, the frame put into every mailbox, and a stream's registration.
;;; So for each stream: where it started (the document at N, or a full frame at
;;; N) plus its frames in order is the snapshot at its last id, ids consecutive.
;;; The UI thread never writes to a socket: a stream's own thread sends what
;;; its mailbox holds (server.lisp).

(defstruct (mailbox (:constructor make-mailbox ()))
  (events '() :type list)
  (condition (bt:make-condition-variable :name "ui-backend-webview stream"))
  (closed nil))

(defun post-event (backend event)
  "Lock held: put EVENT into every mailbox."
  (dolist (box (backend-streams backend))
    (setf (mailbox-events box) (append (mailbox-events box) (list event)))
    (bt:condition-notify (mailbox-condition box))))

(defun commit-event (number elements)
  "The frame of commit NUMBER: each of ELEMENTS as an out-of-band outerHTML swap."
  (canvas:fragment-event "commit"
                         (mapcar (lambda (element) (with-attributes element "hx-swap-oob" "outerHTML"))
                                 elements)
                         :id (princ-to-string number)))

(defun open-mailbox (backend seen)
  "Register a stream whose page shows commit SEEN (an integer, or NIL when it did
not say). A page that is not at the current commit gets one full frame first.
A stream that comes after the server was stopped is closed at once."
  (let ((box (make-mailbox)))
    (bt:with-lock-held ((backend-lock backend))
      (let ((commit (backend-commit-number backend))
            (snapshot (backend-snapshot backend)))
        (cond ((or (null (backend-server backend)) (backend-session-ended-p backend))
               (setf (mailbox-closed box) t))
              (t
               (when (and snapshot (plusp commit) (not (eql seen commit)))
                 (push (commit-event commit (list (application-root snapshot commit (backend-event-path backend))))
                       (mailbox-events box)))
               (push box (backend-streams backend))))))
    box))

(defun close-mailbox (backend box)
  (bt:with-lock-held ((backend-lock backend))
    (setf (backend-streams backend) (remove box (backend-streams backend)))))

(defun take-events (backend box seconds)
  "Wait up to SECONDS for events in BOX. => the events in order, and true when
the backend closed the stream."
  (bt:with-lock-held ((backend-lock backend))
    (unless (or (mailbox-events box) (mailbox-closed box))
      (bt:condition-wait (mailbox-condition box) (backend-lock backend) :timeout seconds))
    (values (shiftf (mailbox-events box) '()) (mailbox-closed box))))

(defun close-streams (backend)
  (bt:with-lock-held ((backend-lock backend))
    (dolist (box (backend-streams backend))
      (setf (mailbox-closed box) t)
      (bt:condition-notify (mailbox-condition box)))
    (setf (backend-streams backend) '())))

;;; ---- commit ----

(defun publish (backend root changed)
  "Make ROOT (the element of handle 0) the snapshot. CHANGED, the top-most
entries whose element changed, in tree order, become one numbered frame; none:
no number."
  (let ((event-path (backend-event-path backend)))
    (bt:with-lock-held ((backend-lock backend))
      (setf (backend-snapshot backend) root)
      (when changed
        (let ((number (incf (backend-commit-number backend))))
          (post-event backend
                      (commit-event number
                                    (mapcar (lambda (entry)
                                              (if (zerop (entry-handle entry))
                                                  (application-root (entry-html entry) number event-path)
                                                  (entry-html entry)))
                                            changed)))
          (bt:condition-notify (backend-published backend)))))))

(defun flush (backend)
  "UI thread: turn the marks of the ops into at most one frame."
  (let* ((handles (shiftf (backend-dirty backend) '()))
         (tops (top-most backend handles))
         (shown (mapcar (lambda (entry) (and (entry-html entry) (element-html (entry-html entry)))) tops)))
    (dolist (handle handles)
      (let ((entry (find-entry backend handle)))
        (when entry (invalidate backend entry))))
    (dolist (entry tops)
      (ask-secrecy backend entry))
    (let ((root (entry-element backend (find-entry backend 0))))
      (publish backend root
               (loop for entry in tops
                     for old in shown
                     unless (and old (string= old (element-html (entry-element backend entry))))
                       collect entry)))))

(defmethod ui:backend-commit ((backend webview-backend))
  (flush backend)
  (unless (backend-painted-p backend)
    (setf (backend-painted-p backend) t)
    (mode-painted (webview-backend-mode backend) backend)))

;;; ---- echo ----

(defun echo (backend entry prop value)
  "UI thread: the user put VALUE into ENTRY's control. Keep it for later renders
of an enclosing swap and republish the snapshot (a reload shows it); no frame,
because the page already shows it. Never called with a secret's value."
  (when (backend-dirty backend) (flush backend))
  (setf (entry-prop entry prop) value)
  (invalidate backend entry)
  (let ((root (entry-element backend (find-entry backend 0))))
    (bt:with-lock-held ((backend-lock backend))
      (setf (backend-snapshot backend) root))))

(defun show-change (backend entry prop value)
  "UI thread: put VALUE into ENTRY's props and mark it, so the next FLUSH shows
it in the page (an agent's action; a tab the user picked)."
  (setf (entry-prop entry prop) value)
  (mark backend (entry-handle entry)))

;;; ---- the page's events, on the UI thread ----

(defun form-fields (backend entry)
  "The fields under the form ENTRY, in tree order: their entries, by name."
  (let ((fields '()))
    (labels ((walk (entry)
               (dolist (child (entry-child-entries backend entry))
                 (let ((name (entry-prop child :name)))
                   (when (and (input-entry-p child) (stringp name)
                              (not (assoc name fields :test #'string=)))
                     (push (cons name child) fields)))
                 (walk child))))
      (walk entry))
    (nreverse fields)))

(defun own-field-value (field)
  "What a read-only FIELD gives to its form, whatever the page says: => its value
as the page sends one (NIL: left out), and true; NIL and NIL for a field a person
can fill in. A field without a value gives what an empty control sends; a select
gives nothing, its page would send an option nobody chose."
  (if (entry-prop field :read-only)
      (let ((node (entry-node field))
            (value (entry-prop field :value)))
        (values (cond ((typep node 'ui:checkbox)
                       (and (entry-prop field :checked) (show (or value "on"))))
                      (value (show value))
                      ((typep node 'ui:select-input) nil)
                      (t ""))
                t))
      (values nil nil)))

(defun form-plist (backend entry json)
  "The plist of the form's own fields in tree order from the page's JSON object:
a field the object leaves out (an unchecked checkbox) is left out. => the
plist, and true when JSON was an object."
  (let ((object (handler-case (json:decode json)
                  (json:json-error () nil))))
    (if (hash-table-p object)
        (values (loop for (name . field) in (form-fields backend entry)
                      for (value found) = (multiple-value-bind (own own-p) (own-field-value field)
                                            (if own-p
                                                (list own (and own t))
                                                (multiple-value-list (gethash name object))))
                      ;; the page is not told what a secret checkbox stands for
                      for kept = (and (entry-secret-p field) (typep (entry-node field) 'ui:checkbox)
                                      (entry-prop field :value))
                      when found
                        append (list (intern (string-upcase name) :keyword)
                                     (cond (kept (show kept))
                                           ((stringp value) value)
                                           (t (show value)))))
                t)
        (values nil nil))))

(defun event-payload (backend entry kind arguments)
  "What UI-DISPATCH gets for KIND on ENTRY's node, the echo written first.
=> the payload (a list), and true unless the event is to be dropped."
  (let ((node (entry-node entry))
        (value (first arguments)))
    (cond ((kind-in-p kind "change")
           (flet ((change (prop value)
                    (cond ((entry-secret-p entry))
                          ;; typed before the read-only mark, whose frame took it out of the control
                          ((entry-prop entry :read-only)
                           (show-change backend entry prop value)
                           (flush backend))
                          (t (echo backend entry prop value)))
                    (values (list value) t)))
             (cond ((not (typep node 'ui:checkbox)) (change :value value))
                   ((equal value "true") (change :checked t))
                   ((equal value "false") (change :checked nil))
                   (t (values nil nil)))))
          ((kind-in-p kind "submit")
           (if (typep node 'ui:form)
               (multiple-value-bind (plist ok) (form-plist backend entry value)
                 (values (list plist) ok))
               (values (list value) t)))
          ((kind-in-p kind "toggle")
           (when (typep node 'ui:details) (echo backend entry :open value))
           (values (list value) t))
          ((kind-in-p kind "select")
           (let ((tab (nth value (entry-prop entry :tabs))))
             (cond (tab (show-change backend entry :active (car tab))
                        (values (list (car tab)) t))
                   (t (values nil nil)))))
          ((kind-in-p kind "button")
           (let ((button (nth value (entry-prop entry :buttons))))
             (if button (values (list (car button)) t) (values nil nil))))
          (t (values arguments t)))))

(defun deliver-event (backend handle kind arguments commit)
  "UI thread, between batches' ops: one event of a page that showed COMMIT. An
event for a handle that is not mounted, or of a kind its node does not list now,
is dropped. The run is told when a change was made before the page had the read-only
mark: it refuses every other one."
  (let ((run (backend-run backend)))
    (when (and run (ui:ui-run-live-p run))
      (if (zerop handle)
          (apply #'ui:ui-dispatch run 0 (event-keyword kind) arguments)
          (let ((entry (find-entry backend handle)))
            (when (and entry
                       (entry-attached-p backend entry)
                       (member kind (listed-kinds entry commit) :test #'string=))
              (multiple-value-bind (payload ok) (event-payload backend entry kind arguments)
                (when ok
                  (let ((ui:*ui-display-commit* (and (entry-prop entry :read-only)
                                                     (< commit (entry-marked-at entry))
                                                     (entry-editable-in entry))))
                    (apply #'ui:ui-dispatch run handle (event-keyword kind) payload))))))))))

;;; ---- an agent's action, focus ----

(defmethod ui:backend-perform ((backend webview-backend) handle action payload)
  ;; the value goes into the page first, as a commit of its own: ui-protocol's
  ;; echo emits no op for it. A secret goes to the program only.
  (let ((entry (find-entry backend handle)))
    (when entry
      (let ((node (entry-node entry))
            (value (first payload)))
        (flet ((put (prop value)
                 (show-change backend entry prop value)
                 (flush backend)))
          (case action
            (:change (cond ((entry-secret-p entry))
                           ((typep node 'ui:checkbox) (put :checked (and value t)))
                           ((input-entry-p entry) (put :value value))))
            (:toggle (when (typep node 'ui:details)
                       (put :open (if payload (and value t) (not (entry-prop entry :open))))))
            (:select (when (typep node 'ui:tabs) (put :active value))))))))
  (call-next-method))

(defmethod ui:backend-focus ((backend webview-backend) handle)
  ;; focus is not page state: an event of its own, no commit
  (bt:with-lock-held ((backend-lock backend))
    (post-event backend (canvas:fragment-event "focus" (format nil "ui-~D" handle))))
  handle)
