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

(defstruct (entry (:constructor make-entry (handle node props)))
  (handle 0 :type integer :read-only t)
  node                                  ; the tree's node, as the last op gave it
  (props '() :type list)                ; alist; a user's value is written here (ECHO)
  (parent nil :type (or null integer))
  (children '() :type list)             ; handles, in order
  (secret-p t)                          ; true until ASK-SECRECY asked the run
  (marked-at 0 :type integer)           ; the commit that shows the :READ-ONLY mark
  (editable-in nil :type (or null integer)) ; the last commit of the run before it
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

(defun mark (backend handle)
  (pushnew handle (backend-dirty backend)))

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

(defun invalidate (backend entry)
  "Drop the cached element of ENTRY, of its children (what a child shows can
depend on its parent's :A11Y :MERGE) and of everything above it."
  (dolist (child (entry-child-entries backend entry))
    (setf (entry-html child) nil))
  (loop while entry
        do (setf (entry-html entry) nil)
           (setf entry (and (entry-parent entry) (find-entry backend (entry-parent entry))))))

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
        (backend-dirty backend) (list 0)))

;;; ---- the five ops ----

(defmethod ui:backend-create ((backend webview-backend) handle node props)
  (setf (gethash handle (backend-entries backend)) (make-entry handle node (copy-alist props)))
  handle)

(defmethod ui:backend-set ((backend webview-backend) handle prop value node)
  (let ((entry (find-entry backend handle)))
    (when entry
      (when (and (eq prop :read-only) value (not (entry-prop entry :read-only)))
        ;; the run is at the commit whose ops these are
        (setf (entry-marked-at entry) (1+ (backend-commit-number backend))
              (entry-editable-in entry) (1- (ui:ui-run-commit (backend-run backend)))))
      (setf (entry-node entry) node
            (entry-prop entry prop) value)
      (mark backend handle))))

(defun detach (backend entry)
  (let ((parent (and (entry-parent entry) (find-entry backend (entry-parent entry)))))
    (when parent
      (setf (entry-children parent) (remove (entry-handle entry) (entry-children parent)))
      (mark backend (entry-handle parent)))
    (setf (entry-parent entry) nil)))

(defmethod ui:backend-insert ((backend webview-backend) parent handle index)
  (let ((entry (find-entry backend handle))
        (into (find-entry backend parent)))
    (when (and entry into)
      (detach backend entry)
      (let* ((children (entry-children into))
             (index (max 0 (min (or index (length children)) (length children)))))
        (setf (entry-children into) (append (subseq children 0 index) (list handle) (subseq children index))
              (entry-parent entry) parent))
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
