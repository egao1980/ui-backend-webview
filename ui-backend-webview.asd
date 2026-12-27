(defsystem "ui-backend-webview"
  :version "0.10.1"
  :description "ui-protocol backend: canvas HTML in a system webview, a helper window or the browser, over rpc-backend-htmx on loopback"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; The core: transport, :browser mode, every backend generic function. No
  ;; native library. The window modes are "ui-backend-webview/window".
  :depends-on ((:version "ui-protocol" "0.27.1")
               (:version "canvas-protocol" "0.21.0")
               (:version "html-protocol" "0.7.1")
               (:version "rpc-protocol" "0.4.0")
               (:version "rpc-backend-htmx" "0.12.0")
               "rpc-backend-htmx/canvas"
               (:version "sse-protocol" "0.2.0")
               (:version "http-server-protocol" "0.9.0")
               ;; 0.6.4: SERVER-PORT is the bound port after (serve :port 0)
               (:version "http-server-backend-hunchentoot" "0.6.4")
               (:version "secrets-protocol" "0.4.0")
               (:version "crypto-backend-ironclad" "0.6.0")
               (:version "json-protocol" "0.22.0")
               (:version "process-protocol" "0.19.0")
               (:version "process-backend-uiop" "0.6.0")
               "bordeaux-threads")
  :serial t
  :components ((:static-file "assets/ui-webview.js")
               (:module "src"
                :serial t
                :components ((:file "package")
                             (:file "conditions")
                             (:file "payloads")
                             (:file "backend")
                             (:file "model")
                             (:file "render")
                             (:file "drawing")
                             (:file "vocabulary")
                             (:file "frames")
                             (:file "text")
                             (:file "sizes")
                             (:file "server")
                             (:file "modes")
                             (:file "loop"))))
  :in-order-to ((test-op (test-op "ui-backend-webview/tests"))))

(defsystem "ui-backend-webview/window"
  :description "ui-backend-webview window modes: :in-process and :helper on cl-stack-webview"
  :depends-on ("ui-backend-webview"
               (:version "cl-stack-webview" "0.12.0.3")
               (:version "image-protocol" "0.4.0")
               (:version "image-backend-lisp" "0.1.0")
               (:version "cl-stack-pathlib" "0.25.2"))
  :serial t
  :pathname "window"
  :components ((:file "window")))

(defsystem "ui-backend-webview/layout"
  :description "ui-layout's constrained container in a page"
  :depends-on ("ui-backend-webview"
               ;; 0.5.0: the version it was tested on
               (:version "ui-layout" "0.5.0")
               ;; the report of a layout that cannot hold
               "log-protocol")
  :pathname "src"
  :components ((:file "constrained")))

(defsystem "ui-backend-webview/tests"
  ;; No dependency on "ui-backend-webview/window": the opt-in window tests load
  ;; it themselves, so this system loads with no native library.
  :depends-on ("ui-backend-webview"
               "ui-backend-webview/layout"
               "ui-layout/gallery"
               "ui-protocol/headless"
               "ui-protocol/gallery"
               (:version "canvas-backend-svg" "0.7.0")
               (:version "image-protocol" "0.4.0")
               (:version "image-backend-lisp" "0.1.0")
               (:version "http-protocol" "0.10.1")
               (:version "http-backend-async" "0.10.1")
               (:version "event-backend-libuv" "0.2.14")
               (:version "sse-protocol" "0.2.0")
               (:version "html-protocol" "0.7.1")
               (:version "html-backend-plump" "0.2.0")
               (:version "encoding-protocol" "0.19.0")
               (:version "json-protocol" "0.15.0")
               (:version "json-backend-jzon" "0.12.0")
               (:version "browser-protocol" "0.4.4")
               "browser-protocol/launch"
               "bordeaux-threads"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "programs")
               (:file "transport")
               (:file "document")
               (:file "frames")
               (:file "gallery")
               (:file "agent")
               (:file "conditions")
               (:file "browser")
               (:file "read-only")
               (:file "surfaces")
               (:file "questions")
               (:file "vocabulary")
               (:file "refusals")
               (:file "vocabulary-browser")
               (:file "text-selection")
               (:file "chords")
               (:file "constrained")
               (:file "charts")
               (:file "elements")
               (:file "drawings")
               (:file "submits")
               (:file "window")
               (:file "window-thread"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
