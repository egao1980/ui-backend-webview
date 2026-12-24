(in-package #:ui-backend-webview)

;;; Contract stubs: the public names exist and signal. The implementation
;;; replaces this file. Contract: cl-stack docs/capabilities/ui.md, "U1 contract
;;; (ui-backend-webview 0.1.0)"; the Rove tests under tests/ are the spec.

(defun not-implemented (name)
  (error "contract stub: ~(~A~) is not implemented" name))

(defclass webview-backend (stack-ui:ui-backend)
  ((mode :initarg :mode :reader webview-backend-mode))
  (:documentation "A ui-protocol backend that shows a run as canvas HTML over a
loopback HTTP server: in the system browser, in a helper window or in a webview
that owns the calling thread. Made by MAKE-WEBVIEW-BACKEND."))

(defun make-webview-backend (&key (mode :helper) (port 0) (open t) debug runtime-directory)
  (declare (ignore mode port open debug runtime-directory))
  (not-implemented 'make-webview-backend))

(defun webview-modes ()
  (not-implemented 'webview-modes))

(defgeneric webview-backend-port (backend)
  (:method ((backend webview-backend))
    (not-implemented 'webview-backend-port)))

(defgeneric webview-backend-url (backend)
  (:method ((backend webview-backend))
    (not-implemented 'webview-backend-url)))

(defgeneric webview-open-url (backend)
  (:method ((backend webview-backend))
    (not-implemented 'webview-open-url)))

(defgeneric webview-backend-commit (backend)
  (:method ((backend webview-backend))
    (not-implemented 'webview-backend-commit)))

(defgeneric webview-backend-views (backend)
  (:method ((backend webview-backend))
    (not-implemented 'webview-backend-views)))

(defun webview-event-payloads ()
  (not-implemented 'webview-event-payloads))

(defun webview-inject (run key-path event &rest payload)
  (declare (ignore run key-path event payload))
  (not-implemented 'webview-inject))
