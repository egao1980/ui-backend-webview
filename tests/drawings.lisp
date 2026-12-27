(in-package #:ui-backend-webview/tests)

;;; Drawings (#42): a draw list of canvas-protocol in the page, drawn by the drawing backend in use.
;;; The markup of each operation is canvas-backend-svg's to test.

(defparameter +svg-drawings+ canvas:*drawing-backend*
  "canvas-backend-svg's, which registers itself when it is loaded.")

(defparameter +red+ '(:rgba 255 0 0 1))
(defparameter +blue+ '(:rgba 0 0 255 1))

(defun red-block (&optional (x 0)) (list (canvas:draw-rect x 0 20 20 +red+)))

(defclass drawing-demo ()
  ((arguments :initarg :arguments :initform '() :reader demo-arguments))
  (:documentation "A field and a drawing of the model's arguments; a message is the new arguments."))

(defmethod ui:ui-init ((p drawing-demo)) (demo-arguments p))
(defmethod ui:ui-update ((p drawing-demo) model message) (if (listp message) message model))
(defmethod ui:ui-view ((p drawing-demo) model)
  (ui:window (list (ui:text-input "field" :key "field" :label "Field")
                   (apply #'ui:drawing-view :key "drawing"
                          (append model (list :a11y '(:label "Plan" :description "A red block")))))
             :key "main" :title "Drawing"))

(defun call-with-drawing-run (function arguments &key (drawings +svg-drawings+) on-error restart (on-warning #'identity))
  "Call FUNCTION with a run of DRAWING-DEMO and its backend. DRAWINGS is the drawing backend on the
run's thread alone. An error of the type ON-ERROR is answered with RESTART; another one is signalled
here. ON-WARNING gets each UI-BACKEND-WARNING."
  (let* ((backend (wv:make-webview-backend :mode :browser :open nil))
         (name (format nil "webview-test-~D" (incf *run-counter*)))
         (failure nil)
         (thread (bt:make-thread
                  (lambda ()
                    (let ((canvas:*drawing-backend* drawings))
                      (handler-case
                          (handler-bind ((error (lambda (condition)
                                                  (when (and on-error (typep condition on-error))
                                                    (invoke-restart restart))))
                                         (ui:ui-backend-warning (lambda (condition)
                                                                  (funcall on-warning condition)
                                                                  (muffle-warning condition))))
                            (ui:run-ui (make-instance 'drawing-demo :arguments arguments)
                                       :backend backend :name name :agent-access :act))
                        (error (e) (setf failure e)))))
                  :name name)))
    (unwind-protect
         (progn
           (unless (wait-until (lambda () (or failure (plusp (wv:webview-backend-commit backend)))))
             (error "no first paint in ~D s" *timeout*))
           (when failure (error failure))
           (funcall function (ui:find-ui-run name) backend))
      (let ((run (ui:find-ui-run name)))
        (when run (ui:ui-stop run)))
      (unless (wait-until (lambda () (not (bt:thread-alive-p thread))))
        (bt:destroy-thread thread)
        (error "the run ~A did not stop" name)))))

(defmacro with-drawing-run ((run backend arguments &rest keys) &body body)
  `(call-with-drawing-run (lambda (,run ,backend) (declare (ignorable ,run ,backend)) ,@body) ,arguments ,@keys))

(defun drawing-html (page run)
  (outer-html (path-element page run '("main" "drawing"))))

(deftest drawing-in-the-page-test
  (with-drawing-run (run backend (list :draw-list (red-block) :width 100 :height 40))
    (with-page (page backend)
      (let* ((element (path-element page run '("main" "drawing")))
             (svg (first (tagged element "svg")))
             (rect (first (tagged element "rect"))))
        (ok (equal "img" (attr element "role")))
        (ok (equal "Plan" (attr element "aria-label")))
        (ok (equal "A red block" (attr element "aria-description")))
        (ok (equal '("100" "40") (list (attr svg "width") (attr svg "height"))))
        (ok (equal "#ff0000" (attr rect "fill")) "never an empty box")))))

(deftest drawing-size-test
  (with-drawing-run (run backend (list :draw-list (list (canvas:draw-rect 3 3 10 20 (canvas:make-stroke-paint +red+ :width 6)))))
    (with-page (page backend)
      (let ((svg (first (tagged (path-element page run '("main" "drawing")) "svg"))))
        (ok (equal "100%" (attr svg "width")) "no width: the width there is")
        (ok (equal "26" (attr svg "height")) "no height: down to the lower end, the whole stroke")))))

(deftest drawing-changes-test
  (with-drawing-run (run backend (list :draw-list (red-block) :draw-version 1 :height 40))
    (with-page (page backend)
      (let ((before (drawing-html page run)))
        (ui:ui-send (list :draw-list (red-block 5) :draw-version 1 :height 40) run)
        (ok (no-frame-p page) "the version is the same: nothing is sent")
        (ui:ui-send (list :draw-list (red-block 5) :draw-version 2 :height 40) run)
        (let ((frame (next-frame page)))
          (ok frame "another version comes in a frame")
          (ok (search "x=\"5\"" (drawing-html page run)))
          (ok (null (search "<input" (princ-to-string frame))) "with the drawing alone in it"))
        (ui:ui-send (list :draw-list (red-block) :draw-version 3 :height 40) run)
        (ok (next-frame page))
        (ok (string= before (drawing-html page run)) "the first one again")
        (ui:ui-send (list :draw-list (red-block) :draw-version 3 :height 60) run)
        (ok (next-frame page))
        (ok (search "height=\"60\"" (drawing-html page run)) "another height")))))

(deftest drawing-support-test
  (let ((backend (wv:make-webview-backend :mode :browser :open nil)))
    (let ((canvas:*drawing-backend* +svg-drawings+))
      (ok (ui:backend-supports-p backend 'ui:drawing-view)))
    (let ((canvas:*drawing-backend* nil))
      (ok (not (ui:backend-supports-p backend 'ui:drawing-view)))
      (ok (ui:backend-supports-p backend 'ui:text))
      (ok (ui:backend-supports-p backend 'canvas:chart) "a chart has its own backend"))))

(deftest drawing-no-backend-test
  (let ((arguments (list :draw-list (red-block))))
    (ok (signals (with-drawing-run (run backend arguments :drawings nil)) 'ui:ui-unsupported-node)
        "nobody draws: refused, not an empty place")
    (with-drawing-run (run backend arguments :drawings nil :on-error 'ui:ui-unsupported-node :restart 'ui:use-placeholder)
      (with-page (page backend)
        (ok (plusp (length (text (path-element page run '("main" "drawing"))))) "the placeholder is a text")))
    (with-drawing-run (run backend arguments :drawings nil :on-error 'ui:ui-unsupported-node :restart 'ui:skip-node)
      (with-page (page backend)
        (ok (path-element page run '("main" "field")) "the rest is shown")))))

(defun failure-of (function)
  "The cause of the UI-BACKEND-ERROR that FUNCTION signals."
  (handler-case (progn (funcall function) nil)
    (ui:ui-backend-error (condition) (ui:ui-error-cause condition))))

(deftest drawing-refused-test
  (ok (typep (failure-of (lambda () (with-drawing-run (run backend (list :draw-list '((:rect 1 2))))))) 'canvas:invalid-draw-list)
      "a list that is none")
  (let ((image (append (red-block) (list (canvas:draw-image "nobody-knows.png" 0 0 10 10)))))
    (ok (typep (failure-of (lambda () (with-drawing-run (run backend (list :draw-list image))))) 'canvas:unsupported-draw-operation)
        "an operation that cannot be drawn is no silent hole")
    (with-drawing-run (run backend (list :draw-list image) :on-error 'ui:ui-backend-error :restart 'continue)
      (with-page (page backend)
        (ok (path-element page run '("main" "field")) "a program that goes on has the rest")))))

(deftest drawing-refused-change-test
  (with-drawing-run (run backend (list :draw-list (red-block) :height 40) :on-error 'ui:ui-backend-error :restart 'continue)
    (with-page (page backend)
      (let ((before (drawing-html page run)))
        (ui:ui-send (list :draw-list '((:rect 1 2)) :height 40) run)
        (ok (no-frame-p page))
        (ok (string= before (drawing-html page run)) "the picture before it stays")
        (ui:ui-send (list :draw-list (red-block 7) :height 40) run)
        (ok (next-frame page) "and the run goes on")
        (ok (search "x=\"7\"" (drawing-html page run)))))))

(deftest drawing-image-test
  (call-with-test-picture
   (lambda ()
     (with-drawing-run (run backend (list :draw-list (list (canvas:draw-image +test-picture+ 0 0 90 40))))
       (with-page (page backend)
         (let ((image (first (tagged (path-element page run '("main" "drawing")) "image"))))
           (ok (char= #\/ (char (attr image "href") 0)) "an asset, from the page's own server")))))))

(deftest drawing-texts-are-text-test
  (with-drawing-run (run backend (list :draw-list (list (canvas:draw-text +hostile+ 0 0 (canvas:make-text-style :families (list +hostile+) :locale +hostile+)))
                                       :width 100 :height 40))
    (with-page (page backend)
      (let ((element (path-element page run '("main" "drawing"))))
        (ok (equal +hostile+ (text element)) "it is shown as it is")
        (ok (null (set-difference (mapcar #'html:html-element-name (descendants element)) '("svg" "text") :test #'string-equal)))
        (dolist (each (descendants element))
          (ok (notany (lambda (attribute) (or (string-equal "style" (car attribute))
                                              (eql 0 (search "on" (car attribute) :test #'char-equal))))
                      (html:html-element-attributes each))))))))

(defclass secret-drawing () ())
(defmethod ui:ui-init ((p secret-drawing)) nil)
(defmethod ui:ui-update ((p secret-drawing) model message) (declare (ignore message)) model)
(defmethod ui:ui-view ((p secret-drawing) model)
  (declare (ignore model))
  (ui:window (list (ui:drawing-view :key "drawing" :width 321 :height 123 :a11y '(:secret t)
                                    :draw-list (list (canvas:draw-text "Payroll" 0 0 (canvas:make-text-style))
                                                     (canvas:draw-clip-rect 0 0 987 654) (canvas:draw-rect 0 0 5 5 +red+))))
             :key "main" :title "Secret"))

(deftest drawing-secret-test
  (with-webview-run (run backend (make-instance 'secret-drawing))
    (with-page (page backend)
      (ok (equal (text (path-element page run '("main" "drawing"))) "********"))
      (ok (null (tagged (page-app page) "svg")))
      (dolist (secret '("Payroll" "321" "123" "987" "654"))
        (ok (not (anywhere-p secret page)))))))

(deftest drawing-events-test
  (let ((warnings '()))
    (flet ((note (condition) (push condition warnings)))
      (with-drawing-run (run backend (list :draw-list (red-block)) :on-warning #'note)
        (ui:ui-send (list :draw-list (red-block 5)) run)
        (ok (wait-until (lambda () (= 2 (wv:webview-backend-commit backend)))))
        (ok (null warnings) "no handler, no word"))
      (with-drawing-run (run backend (list :draw-list (red-block) :on-pointer :pointer :on-key :key) :on-warning #'note)
        (ok (wait-until (lambda () warnings)) "a handler that the page never calls is said")
        (ui:ui-send (list :draw-list (red-block 5) :on-pointer :other) run)
        (ok (wait-until (lambda () (= 2 (wv:webview-backend-commit backend)))))
        (ok (= 1 (length warnings)) "once")))))

;;; ---- in a browser ----

(deftest browser-drawing-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-drawing-run (run backend (list :draw-list (red-block) :width 100 :height 40))
        (with-browser-page (browser backend)
          (let ((selector (format nil "#ui-~D svg" (handle-of run '("main" "drawing"))))
                (field (format nil "#ui-~D input" (handle-of run '("main" "field")))))
            (dolist (scheme '("light" "dark"))
              (stack-browser:cdp-call browser "Emulation.setEmulatedMedia"
                                      `(:features ((:name "prefers-color-scheme" :value ,scheme))))
              (let ((picture (take-picture browser selector)))
                (ok (equal '(100 40) (list (picture-width picture) (picture-height picture))))
                (ok (equal '(255 0 0) (pixel picture 10 10)) scheme)
                (ok (not (equal '(255 0 0) (pixel picture 30 10))))))
            (js browser "document.querySelector('~A').focus(); document.querySelector('~A').dataset.old = 'yes'" field selector)
            (ui:ui-send (list :draw-list (append (red-block) (list (canvas:draw-rect 40 0 20 20 +blue+))) :width 100 :height 40) run)
            (ok (js-eventually browser t "!document.querySelector('~A').dataset.old" selector))
            (let ((picture (take-picture browser selector)))
              (ok (equal '(0 0 255) (pixel picture 50 10)) "the new shape")
              (ok (equal '(255 0 0) (pixel picture 10 10)) "beside the old one"))
            (ok (js browser "document.activeElement === document.querySelector('~A')" field) "the focus stays")
            (ok (equal "" (js browser "window.__violations.join(' ')")) "no CSP violation"))))))

(deftest browser-drawing-narrow-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-drawing-run (run backend (list :draw-list (append (red-block) (red-block 1500)) :width 1600))
        (with-browser-page (browser backend)
          (let ((id (handle-of run '("main" "drawing"))))
            (js browser "document.body.style.maxWidth = '400px'; true")
            (ok (js-eventually browser t "document.querySelector('#ui-~D svg').getBoundingClientRect().width < 400" id)
                "it takes the room there is")
            (ok (equal 20 (js browser "document.querySelector('#ui-~D rect').getBoundingClientRect().width" id))
                "and is cut there, not made smaller"))))))

(deftest browser-drawing-accessibility-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-drawing-run (run backend (list :draw-list (list (canvas:draw-text "Inside" 0 0 (canvas:make-text-style)))))
        (with-browser-page (browser backend)
          (flet ((value (node key) (let ((it (gethash key node))) (and it (gethash "value" it)))))
            (let* ((nodes (remove-if (lambda (node) (gethash "ignored" node))
                                     (gethash "nodes" (stack-browser:cdp-call browser "Accessibility.getFullAXTree"))))
                   (images (remove "image" nodes :key (lambda (node) (value node "role")) :test-not #'equal)))
              (ok (equal '(("Plan" "A red block"))
                         (map 'list (lambda (node) (list (value node "name") (value node "description"))) images)))
              (ok (notany (lambda (node) (equal "Inside" (value node "name"))) nodes)
                  "the drawing is one node, what is in it none")))))))
