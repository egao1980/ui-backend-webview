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

(defstruct (mailbox (:constructor make-mailbox (&optional page)))
  page                                  ; the number the document gave the page
  (events '() :type list)
  (condition (bt:make-condition-variable :name "ui-backend-webview stream"))
  (closed nil))

;;; What the UI thread asks of a page (text.lisp), and what came back: the FIELDS
;;; the page then showed, none when it did not do it.
(defstruct (question (:constructor make-question (id))) id (answer nil))
(defstruct (answer (:constructor make-answer (commit serial fields))) commit serial fields)

(defmethod print-object ((answer answer) stream)
  ;; no fields: one can be a secret's
  (print-unreadable-object (answer stream :type t :identity t)))

(defun post-event (backend event &optional page)
  "Lock held: put EVENT into every mailbox, or into that of PAGE alone."
  (dolist (box (backend-streams backend))
    (when (or (null page) (eql page (mailbox-page box)))
      (setf (mailbox-events box) (append (mailbox-events box) (list event)))
      (bt:condition-notify (mailbox-condition box)))))

(defun commit-event (number elements)
  "The frame of commit NUMBER: each of ELEMENTS as an out-of-band outerHTML swap."
  (canvas:fragment-event "commit"
                         (mapcar (lambda (element) (with-attributes element "hx-swap-oob" "outerHTML"))
                                 elements)
                         :id (princ-to-string number)))

(defun open-mailbox (backend seen &optional page)
  "Register a stream whose page shows commit SEEN (an integer, or NIL when it did
not say). A page that is not at the current commit gets one full frame first.
A stream that comes after the server was stopped is closed at once."
  (let ((box (make-mailbox page)))
    (bt:with-lock-held ((backend-lock backend))
      (let ((commit (backend-commit-number backend))
            (snapshot (backend-snapshot backend)))
        (cond ((or (null (backend-server backend)) (backend-session-ended-p backend))
               (setf (mailbox-closed box) t))
              (t
               (when (and snapshot (plusp commit) (not (eql seen commit)))
                 (push (commit-event commit (list (application-root snapshot commit (backend-event-path backend))))
                       (mailbox-events box)))
               (when page
                 (loop for (for . event) in (backend-early-events backend)
                       when (eql for page) collect event into events
                       finally (setf (mailbox-events box) (append (mailbox-events box) events)))
                 (setf (backend-early-events backend)
                       (remove page (backend-early-events backend) :key #'car)))
               (push box (backend-streams backend))))))
    box))

(defun close-mailbox (backend box)
  (bt:with-lock-held ((backend-lock backend))
    (setf (backend-streams backend) (remove box (backend-streams backend)))
    ;; nobody waits for a page that has gone
    (bt:condition-notify (backend-answered backend))))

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
  (settle-owned backend)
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
                       collect entry)))
    (dolist (handle handles)
      (let ((entry (find-entry backend handle)))
        (when (and entry (entry-layouts entry))
          ;; it tells the program sizes: not in the middle of a commit
          (ui:ui-run-enqueue-call (backend-run backend)
                                  (lambda ()
                                    (when (eq entry (find-entry backend handle))
                                      (lay-out-again (entry-node entry) backend entry)))))))))

(defun note-answer (backend entry message)
  "UI thread: MESSAGE, an answer to the alert ENTRY, is queued. Until the program has handled it,
that is until the commit of this batch, there is no other."
  (when (and message (typep (entry-node entry) 'ui:alert))
    (setf (entry-answered entry) t)
    (pushnew (entry-handle entry) (backend-answered-alerts backend))))

(defun ask-answered (backend)
  "UI thread, at a commit: an alert that is still there after an answer asks anew."
  (dolist (handle (shiftf (backend-answered-alerts backend) '()))
    (let ((entry (find-entry backend handle)))
      (when (and entry (entry-answered entry))
        (ask-anew backend entry)))))

(defun no-answer-p (entry kind commit)
  "True when KIND answers the alert ENTRY and the page, which showed COMMIT, did not show this
question, or it was answered already."
  (and (typep (entry-node entry) 'ui:alert)
       (kind-in-p kind "button" "close")
       (or (entry-answered entry) (< commit (entry-asked entry)))))

(defmethod ui:backend-commit ((backend webview-backend))
  (ask-answered backend)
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
  "The entries of the fields a submit of the form ENTRY can carry, in tree order, as
(keyword . entry): UI-FORM-FIELDS, asked for the entry in place of the value. Which
checkboxes are on is for the page to say, so each is in it. So is a combobox, which
the rule leaves to the view: it counts as a text input. Of one name, the first field:
the page sends one value for a name."
  (let ((fields '()))
    (loop for (name field)
            on (ui:ui-form-fields
                entry
                :class (lambda (entry)
                         (let ((node (entry-node entry)))
                           (if (typep node 'ui:combobox) 'ui:text-input (class-of node))))
                :prop (lambda (entry prop)
                        (ecase prop
                          (:name (entry-prop entry :name))
                          (:checked t)
                          (:value entry)))
                :children (lambda (entry) (entry-child-entries backend entry)))
          by #'cddr
          do (unless (assoc name fields)
               (push (cons name field) fields)))
    (nreverse fields)))

(defun own-field-value (field)
  "What a read-only FIELD gives to its form, whatever the page says: => its value
as the page sends one (NIL: left out), and true; NIL and NIL for a field a person
can fill in. A field without a value gives what an empty control sends; a select
gives nothing, its page would send an option nobody chose."
  (let ((node (entry-node field))
        (value (entry-prop field :value)))
    (if (or (entry-prop field :read-only) (typep node 'ui:combobox))
        (values (cond ((typep node '(or ui:checkbox ui:switch))
                       (and (entry-prop field :checked) (show (or value "on"))))
                      (value (show value))
                      ((typep node '(or ui:select-input ui:radio-group)) nil)
                      (t ""))
                t)
        (values nil nil))))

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
                                                (multiple-value-list (gethash (entry-prop field :name) object))))
                      ;; the page is not told what a secret checkbox stands for
                      for kept = (and (entry-secret-p field) (typep (entry-node field) '(or ui:checkbox ui:switch))
                                      (entry-prop field :value))
                      when found
                        append (list name
                                     (cond (kept (show kept))
                                           ((stringp value) value)
                                           (t (show value)))))
                t)
        (values nil nil))))

(defun slider-number (entry string)
  "STRING, the value of a range control, as a number of the kinds the slider
ENTRY has, within its bounds; NIL when it is none."
  (let* ((bounds (list (or (entry-prop entry :min) 0) (or (entry-prop entry :max) 100)))
         (number (handler-case (json:decode string)
                   (json:json-error () nil))))
    (when (realp number)
      (when (and (floatp number)
                 (every #'rationalp (remove nil (list* (entry-prop entry :step) (entry-prop entry :value) bounds))))
        (setf number (rationalize number)))
      (max (first bounds) (min (second bounds) number)))))

(defun changed-value (entry string)
  "What a change to STRING, the page's, makes of ENTRY's node: => the prop, its
value, and true unless STRING is nothing the node can have."
  (typecase (entry-node entry)
    ((or ui:checkbox ui:switch)
     (values :checked (equal string "true") (member string '("true" "false") :test #'equal)))
    (ui:slider
     (let ((number (slider-number entry string)))
       (values :value number number)))
    (ui:split
     (let ((position (ignore-errors (parse-integer string))))
       (values :position position (typep position '(integer 1 99)))))
    (ui:radio-group
     (values :value string (assoc string (entry-prop entry :options) :test #'equal)))
    (t (values :value string t))))

(defun usable-p (backend entry &optional within)
  "True when a person can use ENTRY's node now: it is mounted, and it and what it is
in, up to the entry WITHIN (NIL: the application), are enabled and visible, no
closed tree item among what it is in."
  (loop for at = entry then (entry-above backend at)
        until (or (null at) (eq at within) (zerop (entry-handle at)))
        always (and (entry-prop at :enabled)
                    (entry-prop at :visible)
                    (or (eq at entry)
                        (not (typep (entry-node at) 'ui:tree-item))
                        (entry-prop at :expanded)))
        finally (return (and at (or (null within) (eq at within))))))

(defun row-key-of (backend entry row)
  "The selection key of ROW, a number of a page: of the row of that index in a
table, of the mounted row with that handle in another collection ENTRY. => the
key, and true when ENTRY has such a row and a person can use it."
  (if (typep (entry-node entry) 'ui:table)
      (values row (and (assoc row (entry-prop entry :rows)) t))
      (let ((item (find-entry backend row)))
        (cond ((not (and item
                         (typep (entry-node item) '(or ui:option ui:tree-item))
                         (usable-p backend item entry)))
               (values nil nil))
              ((typep (entry-node entry) 'ui:tree) (values (key-path backend item entry) t))
              (t (values (entry-key backend item) t))))))

(defun picked-keys (backend entry rows mode)
  "The selection a gesture on ROWS makes of ENTRY's: the ROWS alone at :SET, each
of them taken out or added at the end at :TOGGLE. => the keys, and true unless it
is no gesture on this list: a row it does not have, one that is disabled, one
named twice, or more than its selection mode allows."
  (let* ((multiple (eq (entry-prop entry :selection-mode) :multiple))
         (keys (if (or multiple (and (eq mode :set) (null (rest rows))))
                   (loop for row in rows
                         for (key ok) = (multiple-value-list (row-key-of backend entry row))
                         unless ok return :refused
                         collect key)
                   :refused))
         (selected (entry-prop entry :selected)))
    (cond ((or (eq keys :refused)
               (/= (length rows) (length (remove-duplicates rows))))
           (values nil nil))
          ((eq mode :set) (values keys t))
          (t (values (append (remove-if (lambda (key) (member key keys :test #'equal)) selected)
                             (remove-if (lambda (key) (member key selected :test #'equal)) keys))
                     t)))))

(defun choose-option (backend entry option)
  "UI thread: OPTION, an entry of a row of the combobox ENTRY, or any text where
that may be the value, is chosen: => the value."
  (let ((value (if (entry-p option) (entry-key backend option) option)))
    (setf (entry-prop entry :text) (if (entry-p option) (entry-prop option :label) option))
    (show-change backend entry :value value)
    value))

(defparameter +most-rows+ 1000
  "The most rows a page is given at one request.")

(defun range-payload (entry start count)
  "The payload of a :RANGE of COUNT rows from START on, cut at the end of ENTRY's
collection and at +MOST-ROWS+, and true unless there is no such row."
  (let ((total (entry-prop entry :total)))
    (if (and (integerp total) (< start total) (plusp count))
        (values (list start (min count (- total start) +most-rows+)) t)
        (values nil nil))))

(defun opened-at (backend menu handle)
  "The payload of an :OPEN of the context menu MENU at the node HANDLE, and true
unless that node has another menu, or none, or cannot be used."
  (let ((at (find-entry backend handle)))
    (if (and at
             (usable-p backend at)
             (eql (context-menu-handle backend at) (entry-handle menu)))
        (values (list (key-path backend at)) t)
        (values nil nil))))

(defun drop-payload (backend entry source position child)
  "The payload of a :DROP on ENTRY's node of the node with the handle SOURCE, at
POSITION of the child with the handle CHILD (0: the node itself). => the payload,
and true unless there is nothing to drag or no such child. What may be dropped
where is for the run's rules."
  (let* ((from (find-entry backend source))
         (payload (and from (usable-p backend from) (entry-prop from :drag)))
         (at (and (plusp child) (find-entry backend child))))
    (if (and payload
             (if (zerop child)
                 (eq position :on)
                 (and at (eq (entry-above backend at) entry) (usable-p backend at))))
        (values (list payload position (and at (entry-key backend at))) t)
        (values nil nil))))

(defun event-payload (backend entry kind arguments)
  "What UI-DISPATCH gets for KIND on ENTRY's node, the echo written first.
=> the payload (a list), and true unless the event is to be dropped."
  (let ((node (entry-node entry))
        (value (first arguments)))
    (flet ((show-now (prop value)
             (show-change backend entry prop value)
             (flush backend)))
      (cond ((kind-in-p kind "change")
             (multiple-value-bind (prop value ok) (changed-value entry value)
               (cond ((not ok) (values nil nil))
                     (t (cond ((entry-secret-p entry))
                              ;; typed before the read-only mark, whose frame took it out of the control
                              ((entry-prop entry :read-only) (show-now prop value))
                              (t (echo backend entry prop value)))
                        (values (list value) t)))))
            ((kind-in-p kind "submit")
             (if (typep node 'ui:form)
                 (multiple-value-bind (plist ok) (form-plist backend entry value)
                   (values (list plist) ok))
                 (values (list value) t)))
            ((kind-in-p kind "toggle")
             (typecase node
               (ui:details (echo backend entry :open value))
               (ui:tree-item (show-now :expanded value)))
             (values (list value) t))
            ((kind-in-p kind "select")
             (let ((tab (nth value (entry-prop entry :tabs))))
               (cond (tab (show-change backend entry :active (car tab))
                          (values (list (car tab)) t))
                     (t (values nil nil)))))
            ((kind-in-p kind "pick")
             (if (typep node 'ui:combobox)
                 (multiple-value-bind (key ok)
                     (if (and (eq (second arguments) :set) (= (length value) 1))
                         (row-key-of backend entry (first value))
                         (values nil nil))
                   (when ok
                     (choose-option backend entry (find-entry backend (first value)))
                     (flush backend))
                   (values (list key) ok))
                 (multiple-value-bind (keys ok) (picked-keys backend entry value (second arguments))
                   (when ok (show-now :selected keys))
                   (values (list keys) ok))))
            ((kind-in-p kind "search")
             (unless (entry-secret-p entry) (echo backend entry :text value))
             (values (list value) t))
            ((kind-in-p kind "activate")
             (multiple-value-bind (key ok) (row-key-of backend entry value)
               (values (list key) ok)))
            ((kind-in-p kind "range") (apply #'range-payload entry arguments))
            ((kind-in-p kind "open") (opened-at backend entry value))
            ((kind-in-p kind "drop")
             (apply #'drop-payload backend entry arguments))
            ((kind-in-p kind "button")
             (let ((button (nth value (entry-prop entry :buttons))))
               (if button (values (list (car button)) t) (values nil nil))))
            (t (values arguments t))))))

(defparameter +first-rows+ 20
  "How many rows a tree item is asked for when it is opened and has none.")

(defun dispatch-page-event (backend entry kind arguments commit)
  "UI thread: give the run the event KIND of ENTRY's node, from a page that showed
COMMIT, and what follows from it. A selection the run's rules refuse is taken
back in the page."
  (let* ((run (backend-run backend))
         (handle (entry-handle entry))
         (node (entry-node entry))
         (combobox (typep node 'ui:combobox))
         (lazy (and (kind-in-p kind "toggle") (first arguments) (lazy-item-p entry)))
         (before (loop for prop in '(:selected :text :value) collect prop collect (entry-prop entry prop))))
    (multiple-value-bind (payload ok) (event-payload backend entry kind arguments)
      (when ok
        (multiple-value-bind (message state)
            ;; the run refuses a change of a read-only field, but for one made
            ;; before the page had the mark
            (let ((ui:*ui-display-commit* (and (entry-prop entry :read-only)
                                               (< commit (entry-marked-at entry))
                                               (entry-editable-in entry)))
                  ;; so that the rules about (:drop EVENT SOURCE POSITION) judge it
                  (ui:*ui-drop-source* (and (kind-in-p kind "drop") (first arguments))))
              (apply #'ui:ui-dispatch run handle
                     (if (and combobox (kind-in-p kind "pick")) :change (event-keyword kind))
                     payload))
          (when (kind-in-p kind "button" "close") (note-answer backend entry message))
          (when (and (kind-in-p kind "pick") (null message) (null state)
                     (or (not combobox) (entry-prop entry :on-change) (owned-props node)))
            (if combobox
                (progn (setf (entry-prop entry :text) (getf before :text))
                  (show-change backend entry :value (getf before :value)))
                (show-change backend entry :selected (getf before :selected)))
            (flush backend)))
        (when (and combobox (kind-in-p kind "search") (entry-prop entry :free))
          (unless (entry-secret-p entry) (echo backend entry :value (first payload)))
          (ui:ui-dispatch run handle :change (first payload)))
        (when lazy
          (ui:ui-dispatch run handle :range 0
                          (min +first-rows+ (or (entry-prop entry :total) +first-rows+))))))))

(defun deliver-event (backend handle kind arguments commit serial)
  "UI thread, between batches' ops: one event of a page that showed COMMIT, the
request SERIAL. An event for a handle that is not mounted, or of a kind its node
does not list now, is dropped, and so is a change that an agent's insert into the
same field overtook: the text of the insert holds it."
  (let ((run (backend-run backend)))
    (when (and run (ui:ui-run-live-p run))
      (if (zerop handle)
          (apply #'ui:ui-dispatch run 0 (event-keyword kind) arguments)
          (let ((entry (find-entry backend handle)))
            (when (and entry
                       (usable-p backend entry)
                       (not (no-answer-p entry kind commit))
                       (member kind (listed-kinds entry commit) :test #'string=)
                       (not (and (kind-in-p kind "change") (< serial (entry-inserted-at entry)))))
              (dispatch-page-event backend entry kind arguments commit)))))))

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
            ((:select-text :insert-text)
             (return-from ui:backend-perform (perform-in-page backend entry action payload)))
            (:change (cond ((entry-secret-p entry))
                           ((typep node 'ui:combobox)
                            (choose-option backend entry (or (child-with-key backend entry value) value))
                            (flush backend))
                           ((typep node '(or ui:checkbox ui:switch)) (put :checked (and value t)))
                           ((typep node 'ui:split) (put :position value))
                           ((input-entry-p entry) (progn
                                                    (when (text-entry-p entry) (note-value backend entry value))
                                                    (put :value value)))))
            (:search (unless (entry-secret-p entry) (put :text value)))
            (:toggle (let ((prop (typecase node (ui:details :open) (ui:tree-item :expanded))))
                       (when prop
                         (put prop (if payload (and value t) (not (entry-prop entry prop)))))))
            (:select (cond ((typep node 'ui:tabs) (put :active value))
                           ((typep node '(or ui:listbox ui:tree ui:table)) (put :selected value)))))))))
  (let ((message (call-next-method))
        (entry (find-entry backend handle)))
    (when (and entry (member action '(:dismiss :close)))
      (note-answer backend entry message))
    message))

(defmethod ui:backend-focus ((backend webview-backend) handle)
  ;; focus is not page state: an event of its own, no commit
  (bt:with-lock-held ((backend-lock backend))
    (post-event backend (canvas:fragment-event "focus" (format nil "ui-~D" handle))))
  handle)
