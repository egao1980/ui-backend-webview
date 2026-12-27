(in-package #:ui-backend-webview)

;;; Conditions (cl-stack docs/capabilities/ui.md, "U1 contract": Conditions and
;;; restarts). GIVEN: the classes, their readers and their reports.

(define-condition webview-error (stack-ui:ui-error) ()
  (:documentation "Base of this backend's conditions. A STACK-UI:UI-ERROR, so the
run passes it on as it is (no UI-BACKEND-ERROR around it)."))

(define-condition webview-mode-unavailable (webview-error)
  ((mode :initarg :mode :reader webview-error-mode)
   (reason :initarg :reason :reader webview-error-reason)
   (cause :initarg :cause :initform nil :reader webview-error-cause))
  (:documentation "BACKEND-START cannot show the run in MODE. REASON is :NOT-LOADED
(the system ui-backend-webview/window is not loaded), :LIBRARY-MISSING,
:RUNTIME-MISSING (the platform's web engine), :HELPER-FAILED or, in process,
:WINDOW-FAILED or :WRONG-THREAD (on Linux another thread of this process has made a
window before); CAUSE is the binding's condition, or NIL. Restarts: USE-BROWSER,
USE-VALUE (another mode).")
  (:report (lambda (c stream)
             (format stream "ui-backend-webview: the ~S mode is not available (~(~A~))~@[: ~A~]"
                     (webview-error-mode c) (webview-error-reason c) (webview-error-cause c)))))
