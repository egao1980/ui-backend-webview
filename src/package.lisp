(defpackage #:ui-backend-webview
  (:nicknames #:stack-ui-webview)
  (:use #:cl)
  (:local-nicknames (#:ui #:stack-ui)
                    (#:canvas #:canvas-protocol)
                    (#:html #:html-protocol)
                    (#:htmx #:rpc-backend-htmx)
                    (#:htmx-canvas #:rpc-backend-htmx/canvas)
                    (#:rpc #:rpc-protocol)
                    (#:sse #:sse-protocol)
                    (#:server #:http-server-protocol)
                    (#:secrets #:secrets-protocol)
                    (#:json #:json-protocol)
                    (#:process #:process-protocol)
                    (#:bt #:bordeaux-threads))
  (:documentation "The webview backend of ui-protocol (slice U1).
Contract: cl-stack docs/capabilities/ui.md, \"U1 contract (ui-backend-webview 0.1.0)\".")
  (:export
   ;; the backend
   #:webview-backend
   #:make-webview-backend
   #:webview-backend-mode
   #:webview-backend-port
   #:webview-backend-url
   #:webview-open-url
   #:webview-backend-commit
   #:webview-backend-views
   #:webview-modes
   ;; events
   #:webview-event-payloads
   #:webview-inject
   ;; conditions and restarts
   #:webview-error
   #:webview-mode-unavailable
   #:webview-error-mode
   #:webview-error-reason
   #:webview-error-cause
   #:use-browser))
