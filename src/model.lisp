(in-package #:ui-backend-webview)

;;; The shadow tree: one entry per mounted handle. UI thread only.
;;;
;;; The five ops edit entries and mark handles; they render nothing, do no I/O
;;; and never call UI-DISPATCH. FLUSH (frames.lisp) turns the marks into one
;;; frame.
;;;
;;; Invariant: outside FLUSH and ECHO, the cached element (HTML) of every entry
;;; attached to handle 0 is the element the published snapshot holds for it.
;;; An entry that was never published has no cached element.

(defstruct (shown (:constructor make-shown (text anchor caret page serial)))
  "What a text field shows on the page numbered PAGE: its text, a secret's too, and
the places of its selection in Lisp characters."
  text anchor caret page serial)

(defmethod print-object ((shown shown) stream)
  ;; no text: it can be a secret's
  (print-unreadable-object (shown stream :type t :identity t)))

(defstruct (entry (:constructor make-entry (handle node props)))
  (handle 0 :type integer :read-only t)
  node                                  ; the tree's node, as the last op gave it
  (props '() :type list)                ; alist; a user's value is written here (ECHO)
  (parent nil :type (or null integer))
  (children '() :type list)             ; handles, in order
  (secret-p t)                          ; true until ASK-SECRECY asked the run
  (marked-at 0 :type integer)           ; the commit that shows the :READ-ONLY mark
  (editable-in nil :type (or null integer)) ; the last commit of the run before it
  ;; a text field, as a page told it last (text.lisp)
  (shown nil)
  (value-from 0 :type integer)          ; the commit that shows the program's last value
  (inserted-at 0 :type integer)         ; the serial number of an agent's last insert
  ;; a container laid out by constraints: what each page has (constrained.lisp)
  (layouts '() :type list)
  (asked 0 :type integer)               ; an alert: the commit that shows its question anew
  (answered nil)                        ; and true from an answer to the end of its batch
  (drawing nil)                         ; the picture of a drawing (drawing.lisp)
  (html nil))                           ; the cached element of this subtree

(defun find-entry (backend handle)
  (values (gethash handle (backend-entries backend))))

(defun entry-prop (entry prop)
  (cdr (assoc prop (entry-props entry))))

(defun (setf entry-prop) (value entry prop)
  "Set PROP in ENTRY's props without touching the list an op gave."
  (setf (entry-props entry)
        (if (assoc prop (entry-props entry))
            (mapcar (lambda (cell) (if (eq (car cell) prop) (cons prop value) cell))
                    (entry-props entry))
            (append (entry-props entry) (list (cons prop value)))))
  value)

(defun entry-a11y (entry field)
  (getf (entry-prop entry :a11y) field))

(defun entry-child-entries (backend entry)
  (loop for handle in (entry-children entry)
        for child = (find-entry backend handle)
        when child collect child))

(defun entry-above (backend entry)
  "The entry ENTRY is in, or NIL."
  (and (entry-parent entry) (find-entry backend (entry-parent entry))))

(defun entry-key (backend entry)
  (ui:ui-handle-key (backend-run backend) (entry-handle entry)))

(defun key-path (backend entry &optional from)
  "UI thread: the keys from below the entry FROM (NIL: the application) to ENTRY."
  (loop with keys = '()
        for at = entry then (entry-above backend at)
        until (or (null at) (zerop (entry-handle at)) (eq at from))
        do (push (entry-key backend at) keys)
        finally (return keys)))

(defun child-with-key (backend entry key &optional (type t))
  "The child of ENTRY with KEY whose node is of TYPE, or NIL."
  (find-if (lambda (child)
             (and (typep (entry-node child) type)
                  (equal (entry-key backend child) key)))
           (entry-child-entries backend entry)))

(defun reported-prop (node event)
  "=> the prop EVENT reports of NODE, and the :INITIAL- prop that starts it."
  (let ((row (and (typep node 'ui:ui-node)
                  (assoc event (ui:ui-reported-props (class-name (class-of node)))))))
    (values (second row) (third row))))

(defun owned-props (node)
  "The props of NODE that are the view's, not the model's."
  (and (typep node 'ui:ui-node) (ui:node-owned-props node)))

(defun settle-owned (backend)
  "UI thread: what a view-owned prop of a new node shows: what the display's
restoration record has for it, else the initial value the tree gives."
  (dolist (handle (shiftf (backend-unsettled backend) '()))
    (let ((entry (find-entry backend handle)))
      (when (and entry (entry-attached-p backend entry))
        (loop for (prop value) on (handler-case (ui:ui-node-state (key-path backend entry)
                                                                  :run (backend-run backend))
                                    ;; a hidden node, or one an agent may not see
                                    (ui:ui-not-actionable () '()))
              by #'cddr
              unless (eq value :redacted)
                do (setf (entry-prop entry prop) value))))))

(defun mark (backend handle)
  (pushnew handle (backend-dirty backend)))

(defun ask-anew (backend entry)
  "UI thread: the question of the alert ENTRY changed, or was answered. The next commit shows it
as another one: the page goes to its first button, and an answer of a page without that commit
is none."
  (setf (entry-answered entry) nil
        (entry-asked entry) (1+ (backend-commit-number backend)))
  (mark backend (entry-handle entry)))

(defun entry-path (backend entry)
  "The child positions from handle 0 down to ENTRY, or :DETACHED."
  (let ((path '()))
    (loop
      (when (zerop (entry-handle entry)) (return path))
      (let ((parent (and (entry-parent entry) (find-entry backend (entry-parent entry)))))
        (unless parent (return :detached))
        (push (or (position (entry-handle entry) (entry-children parent)) 0) path)
        (setf entry parent)))))

(defun entry-attached-p (backend entry)
  (listp (entry-path backend entry)))

(defun path< (a b)
  (loop
    (cond ((null a) (return (and b t)))
          ((null b) (return nil))
          ((< (first a) (first b)) (return t))
          ((> (first a) (first b)) (return nil)))
    (pop a)
    (pop b)))

(defun top-most (backend handles)
  "The entries of HANDLES that are attached and have no other of HANDLES above
them, in tree order."
  (flet ((under-marked-p (entry)
           (loop for handle = (entry-parent entry) then (entry-parent parent)
                 for parent = (and handle (find-entry backend handle))
                 while parent
                 thereis (member handle handles))))
    (let ((tops '()))
      (dolist (handle (remove-duplicates handles))
        (let* ((entry (find-entry backend handle))
               (path (and entry (entry-path backend entry))))
          (when (and entry (listp path) (not (under-marked-p entry)))
            (push (cons path entry) tops))))
      (mapcar #'cdr (sort tops #'path< :key #'car)))))

(defun forget-below (backend entry)
  "Drop the cached elements of everything below ENTRY."
  (dolist (child (entry-child-entries backend entry))
    (setf (entry-html child) nil)
    (forget-below backend child)))

(defun invalidate (backend entry)
  "Drop the cached element of ENTRY, of its children (what a child shows can
depend on its parent's :A11Y :MERGE, its rows and its selection; the rows of a
tree on everything above them) and of everything above it."
  (if (typep (entry-node entry) '(or ui:tree ui:tree-item))
      (forget-below backend entry)
      (dolist (child (entry-child-entries backend entry))
        (setf (entry-html child) nil)))
  (loop while entry
        do (setf (entry-html entry) nil)
           (setf entry (entry-above backend entry))))

(defun ask-secrecy (backend entry)
  "UI thread: ask the run whether ENTRY and each node below it is secret, itself or
through a node above it, and drop the markup of those whose answer changed: a
mark on a container, or a move, concerns everything below."
  (let ((secret-p (and (ui:ui-node-secrecy (backend-run backend) (entry-handle entry)) t)))
    (unless (eq secret-p (entry-secret-p entry))
      (setf (entry-secret-p entry) secret-p)
      (invalidate backend entry))
    (dolist (child (entry-child-entries backend entry))
      (ask-secrecy backend child))))

(defun reset-entries (backend)
  "A fresh tree: handle 0, the application, alone and marked."
  (clrhash (backend-entries backend))
  (setf (gethash 0 (backend-entries backend)) (make-entry 0 nil '())
        (backend-unsettled backend) '()
        (backend-dirty backend) (list 0)))

;;; ---- the five ops ----

(defmethod ui:backend-create ((backend webview-backend) handle node props)
  (let ((entry (make-entry handle node (copy-alist props))))
    (setf (entry-drawing entry) (draw backend entry))
    (tell-dead-handlers backend entry)
    (setf (gethash handle (backend-entries backend)) entry)
    (dolist (prop (owned-props node))
      (loop for event in '(:change :toggle :select)
            do (multiple-value-bind (reported initial) (reported-prop node event)
                 (when (eq reported prop)
                   (setf (entry-prop entry prop) (entry-prop entry initial)))))
      (pushnew handle (backend-unsettled backend))))
  handle)

(defmethod ui:backend-set ((backend webview-backend) handle prop value node)
  (let ((entry (find-entry backend handle)))
    (when entry
      ;; first: when it cannot be drawn, nothing has changed
      (let ((drawing (draw backend entry prop value)))
        (when drawing (setf (entry-drawing entry) drawing)))
      (when (and (eq prop :read-only) value (not (entry-prop entry :read-only)))
        ;; the run is at the commit whose ops these are
        (setf (entry-marked-at entry) (1+ (backend-commit-number backend))
              (entry-editable-in entry) (1- (ui:ui-run-commit (backend-run backend)))))
      (when (and (eq prop :value) (text-entry-p entry))
        (note-value backend entry value))
      (setf (entry-node entry) node
            (entry-prop entry prop) value)
      (tell-dead-handlers backend entry)
      (when (and (eq prop :value) (typep node 'ui:combobox))
        ;; the text of the option chosen before; the program's own comes after
        (setf (entry-prop entry :text) nil))
      (mark backend handle))))

(defmethod ui:backend-set :after ((backend webview-backend) handle prop value (node ui:alert))
  (declare (ignore value))
  (let ((entry (find-entry backend handle)))
    (when (and entry (member prop '(:text :title :kind :buttons)))
      (ask-anew backend entry))))

(defun detach (backend entry)
  (let ((parent (and (entry-parent entry) (find-entry backend (entry-parent entry)))))
    (when parent
      (note-menu backend parent entry)
      (setf (entry-children parent) (remove (entry-handle entry) (entry-children parent)))
      (mark backend (entry-handle parent)))
    (setf (entry-parent entry) nil)))

(defun note-menu (backend parent entry)
  "A menu came into the window PARENT or left it: which nodes of the window have a
context menu is another answer now."
  (when (and (typep (entry-node entry) 'ui:menu) (typep (entry-node parent) 'ui:window))
    (forget-below backend parent)))

(defmethod ui:backend-insert ((backend webview-backend) parent handle index)
  (let ((entry (find-entry backend handle))
        (into (find-entry backend parent)))
    (when (and entry into)
      (detach backend entry)
      (let* ((children (entry-children into))
             (index (max 0 (min (or index (length children)) (length children)))))
        (setf (entry-children into) (append (subseq children 0 index) (list handle) (subseq children index))
              (entry-parent entry) parent))
      (note-menu backend into entry)
      (mark backend parent))))

(defmethod ui:backend-remove ((backend webview-backend) parent handle)
  (declare (ignore parent))
  (let ((entry (find-entry backend handle)))
    (when entry (detach backend entry))))

(defmethod ui:backend-destroy ((backend webview-backend) handle)
  (let ((entry (find-entry backend handle)))
    (when (and entry (plusp handle))
      (detach backend entry)
      (labels ((drop (entry)
                 (dolist (child (entry-child-entries backend entry))
                   (when (eql (entry-parent child) (entry-handle entry)) (drop child)))
                 (remhash (entry-handle entry) (backend-entries backend))))
        (drop entry)))))
