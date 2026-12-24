(defsystem "ui-backend-webview"
  :version "0.0.1"
  :description "ui-protocol backend: canvas HTML in a system webview, a helper window or the browser, over rpc-backend-htmx on loopback"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "ui-backend-webview/tests"))))

(defsystem "ui-backend-webview/tests"
  :depends-on ("ui-backend-webview" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
