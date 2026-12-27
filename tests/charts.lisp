(in-package #:ui-backend-webview/tests)

;;; Charts (#39): the backend says which options of canvas-protocol 0.19.0 the
;;; page draws, by asking the chart backend in use where the pages are rendered,
;;; and the page shows the picture. The last tests look at the picture itself in
;;; a headless browser (opt-in, as tests/browser.lisp).

(defclass plain-charts (canvas:chart-backend) ()
  (:documentation "A chart backend that draws none of the options."))

(defmethod canvas:render-chart ((backend plain-charts) chart &key)
  (canvas:el :figure '(:data-chart "plain") (canvas:chart-title chart)))

(defparameter +svg-charts+ canvas:*chart-backend*
  "canvas-backend-svg's, which registers itself when it is loaded.")

(defparameter +chart-options+
  '((:horizontal-bars :orientation :horizontal)
    (:value-labels :value-labels t)
    (:value-lines :value-lines t))
  "What a backend calls an option, and the arguments of a chart that needs it.")

(defclass chart-demo ()
  ((arguments :initarg :arguments :initform '() :reader chart-demo-arguments))
  (:documentation "A text and a chart of the model's arguments; a message is the new arguments."))

(defmethod ui:ui-init ((p chart-demo)) (chart-demo-arguments p))
(defmethod ui:ui-update ((p chart-demo) model message) (declare (ignore model)) message)

(defun demo-chart (arguments)
  (apply #'ui:chart :bar :key "chart"
         (append arguments
                 (list :title "Cups" :width 400 :height 240
                       :series (list (canvas:make-series "day" '(("Mon" . 1) ("Tue" . 3))))))))

(defmethod ui:ui-view ((p chart-demo) model)
  (ui:window (list (ui:text "Beside the chart" :key "text") (demo-chart model))
             :title "Charts" :key "main"))

(defun call-with-chart-run (function arguments &key (charts +svg-charts+) on-unsupported)
  "Call FUNCTION with a run of CHART-DEMO and its backend. CHARTS is the chart
backend on the run's thread alone. ON-UNSUPPORTED: the restart taken when a node
is refused; without one the UI-UNSUPPORTED-NODE is signalled here."
  (let* ((backend (wv:make-webview-backend :mode :browser :open nil))
         (name (format nil "webview-test-~D" (incf *run-counter*)))
         (failure nil)
         (thread (bt:make-thread
                  (lambda ()
                    (let ((canvas:*chart-backend* charts))
                      (handler-case
                          (handler-bind ((ui:ui-unsupported-node
                                           (lambda (condition)
                                             (declare (ignore condition))
                                             (when on-unsupported (invoke-restart on-unsupported)))))
                            (ui:run-ui (make-instance 'chart-demo :arguments arguments)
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

(defmacro with-chart-run ((run backend arguments &rest keys) &body body)
  `(call-with-chart-run (lambda (,run ,backend) (declare (ignorable ,run ,backend)) ,@body) ,arguments ,@keys))

(deftest chart-capability-test
  (flet ((charts (chart-backend)
           (let ((canvas:*chart-backend* chart-backend))
             (getf (ui:backend-capabilities (wv:make-webview-backend :mode :browser :open nil)) :charts))))
    (ok (null (set-exclusive-or (charts +svg-charts+) (mapcar #'first +chart-options+)))
        "canvas-backend-svg draws them all")
    (ok (null (charts (make-instance 'plain-charts))) "one that draws none")
    (ok (null (charts nil)) "no chart backend")))

(deftest chart-in-the-page-test
  (loop for (option . arguments) in (cons '(:none) +chart-options+)
        do (testing (format nil "~(~A~)" option)
             (with-chart-run (run backend arguments)
               (with-page (page backend)
                 (let* ((element (path-element page run '("main" "chart")))
                        (svg (first (tagged element "svg"))))
                   (ok svg "the picture is in the page")
                   (ok (equal (outer-html svg)
                              (let ((canvas:*chart-backend* +svg-charts+))
                                (outer-html (by-id (parse-html (canvas:to-html (demo-chart arguments))) "chart-cups"))))
                       "it is the chart backend's")))))))

(deftest chart-changes-test
  (with-chart-run (run backend '())
    (with-page (page backend)
      (flet ((picture () (outer-html (path-element page run '("main" "chart")))))
        (let ((before (picture)))
          (ui:ui-send '(:orientation :horizontal :value-labels t) run)
          (ok (next-frame page) "another picture comes in a frame")
          (ok (string/= before (picture)))
          (ui:ui-send '() run)
          (ok (next-frame page))
          (ok (string= before (picture)) "and the first one again"))))))

(deftest chart-option-refused-test
  (loop for (option . arguments) in +chart-options+
        do (testing (format nil "~(~A~)" option)
             (let ((condition (handler-case
                                  (with-chart-run (run backend arguments :charts (make-instance 'plain-charts))
                                    nil)
                                (ui:ui-unsupported-node (c) c))))
               (ok condition "a chart backend that does not draw it: refused")
               (ok (equal (and condition (ui:ui-error-features condition)) (list option)))))))

(deftest chart-plain-backend-test
  (with-chart-run (run backend '() :charts (make-instance 'plain-charts))
    (with-page (page backend)
      (ok (equal (text (path-element page run '("main" "chart"))) "Cups")
          "a chart without options is that backend's picture"))))

(deftest chart-no-backend-test
  (ok (signals (with-chart-run (run backend '() :charts nil)) 'ui:ui-unsupported-node)
      "no chart backend: a chart is refused, not an empty place")
  (with-chart-run (run backend '() :charts nil :on-unsupported 'ui:use-placeholder)
    (with-page (page backend)
      (ok (plusp (length (text (path-element page run '("main" "chart"))))) "the placeholder is a text")
      (ok (equal (text (path-element page run '("main" "text"))) "Beside the chart"))))
  (with-chart-run (run backend '() :charts nil :on-unsupported 'ui:skip-node)
    (with-page (page backend)
      (ok (null (tagged (page-app page) "figure")))
      (ok (equal (text (path-element page run '("main" "text"))) "Beside the chart")
          "the rest is shown"))))

(deftest chart-asked-where-it-is-drawn-test
  (let ((canvas:*chart-backend* (make-instance 'plain-charts)))
    (with-chart-run (run backend '(:orientation :horizontal))
      (with-page (page backend)
        (ok (tagged (path-element page run '("main" "chart")) "svg")
            "the binding of the run's thread counts, not the one here"))))
  (ok (signals (with-chart-run (run backend '(:orientation :horizontal) :charts (make-instance 'plain-charts)))
               'ui:ui-unsupported-node)
      "the other way round"))

;;; ---- texts from elsewhere ----

(defparameter +hostile+ "\"'></title></svg><script>window.__owned=1</script><img src=x onerror=window.__owned=1>"
  "A text that would be markup if anything wrote it as it is.")

(defclass hostile-chart () ()
  (:documentation "A chart whose every text is +HOSTILE+, as an agent might give it."))

(defmethod ui:ui-init ((p hostile-chart)) nil)
(defmethod ui:ui-update ((p hostile-chart) model message) (declare (ignore message)) model)

(defmethod ui:ui-view ((p hostile-chart) model)
  (declare (ignore model))
  (flet ((bars (key orientation)
           (ui:chart :bar :key key :title +hostile+ :description +hostile+ :orientation orientation
                          :value-labels t :value-lines t
                          :x-axis (canvas:make-axis :label +hostile+)
                          :y-axis (canvas:make-axis :label +hostile+)
                          :a11y (list :label +hostile+) :tooltip +hostile+
                          :series (loop for name in (list +hostile+ "other")
                                        collect (canvas:make-series name (list (cons +hostile+ 1) (cons "b" 2)))))))
    (ui:window (list (bars "up" :vertical)
                     (bars "along" :horizontal)
                     (ui:chart :heatmap :key "heat" :title +hostile+
                                        :color-axis (canvas:make-axis :label +hostile+)
                                        :series (list (canvas:make-series
                                                       +hostile+ (list (cons (cons +hostile+ "x") 1)
                                                                       (cons (cons "b" +hostile+) 5))))))
               :title "Texts" :key "main")))

(defparameter +chart-elements+
  '("figure" "figcaption" "svg" "title" "desc" "g" "line" "text" "tspan" "rect" "circle" "path" "polyline")
  "The only elements a chart puts into the page.")

(deftest chart-texts-are-text-test
  (with-webview-run (run backend (make-instance 'hostile-chart))
    (with-page (page backend)
      (dolist (key '("up" "along" "heat"))
        (testing key
          (let ((elements (descendants (path-element page run (list "main" key)))))
            (ok elements)
            (ok (every (lambda (element)
                         (member (html:html-element-name element) +chart-elements+ :test #'string-equal))
                       elements)
                "no element but the chart's own")
            (ok (notany (lambda (element)
                          (some (lambda (attribute)
                                  (member (subseq (string-downcase (car attribute)) 0 (min 2 (length (car attribute))))
                                          '("on" "hx") :test #'string=))
                                (html:html-element-attributes element)))
                        elements)
                "no attribute that runs anything")
            (ok (some (lambda (element) (search +hostile+ (text element))) elements)
                "the text is there, as text")))))))

(defclass secret-chart (chart-demo) ())

(defmethod ui:ui-view ((p secret-chart) model)
  (declare (ignore model))
  (ui:window (list (ui:chart :bar :key "chart" :title "Salaries" :a11y '(:secret t) :value-labels t
                                  :series (list (canvas:make-series "Payroll" '(("Ada" . 987) ("Bob" . 654))))))
             :title "Charts" :key "main"))

(deftest chart-secret-test
  (with-webview-run (run backend (make-instance 'secret-chart))
    (with-page (page backend)
      (ok (equal (text (path-element page run '("main" "chart"))) "********"))
      (ok (null (tagged (page-app page) "svg")))
      (dolist (secret '("Salaries" "Payroll" "Ada" "987" "Bob" "654"))
        (ok (not (anywhere-p secret page)))))))

;;; ---- the picture ----

(defstruct (picture (:constructor make-picture (image)))
  image)

(defun picture-width (picture) (stack-image:image-width (picture-image picture)))
(defun picture-height (picture) (stack-image:image-height (picture-image picture)))

(defun pixel (picture x y)
  "The red, green and blue of a pixel, a list."
  (let* ((image (picture-image picture))
         (size (ecase (stack-image:image-format image) (:rgb 3) (:rgba 4)))
         (at (* size (+ x (* y (stack-image:image-width image))))))
    (loop for i from at repeat 3 collect (aref (stack-image:image-pixels image) i))))

(defun take-picture (browser selector)
  (make-picture (stack-image:decode-image (stack-browser:screenshot browser :selector selector))))

(defun series-colour (browser selector)
  "The colour the browser gives the first bar."
  (mapcar #'parse-integer
          (uiop:split-string (js browser "getComputedStyle(document.querySelector('~A g[data-series] rect')).fill.replace(/[^0-9,]/g, '')"
                                 selector)
                             :separator ",")))

(defun blocks (count test)
  "The (first . last) of each run of numbers below COUNT that satisfy TEST."
  (let ((runs '()))
    (dotimes (i count (nreverse runs))
      (when (funcall test i)
        (if (and runs (= (cdr (first runs)) (1- i)))
            (setf (cdr (first runs)) i)
            (push (cons i i) runs))))))

(defun standing-bars (picture colour)
  "The bars of COLOUR beside each other, as (left right top bottom)."
  (flet ((bar-p (x y) (equal (pixel picture x y) colour)))
    (loop for (left . right) in (blocks (picture-width picture)
                                        (lambda (x) (loop for y below (picture-height picture) thereis (bar-p x y))))
          for middle = (floor (+ left right) 2)
          for rows = (blocks (picture-height picture) (lambda (y) (bar-p middle y)))
          collect (list left right (car (first rows)) (cdr (first (last rows)))))))

(defun lying-bars (picture colour)
  "The bars of COLOUR below each other, as (top bottom left right)."
  (flet ((bar-p (x y) (equal (pixel picture x y) colour)))
    (loop for (top . bottom) in (blocks (picture-height picture)
                                        (lambda (y) (loop for x below (picture-width picture) thereis (bar-p x y))))
          for middle = (floor (+ top bottom) 2)
          for columns = (blocks (picture-width picture) (lambda (x) (bar-p x middle)))
          collect (list top bottom (car (first columns)) (cdr (first (last columns)))))))

(defun ink (picture left right top bottom)
  "How many pixels between those edges are not the background, the pixel in the corner."
  (loop with background = (pixel picture 1 1)
        for y from (max 0 top) to bottom
        sum (loop for x from left to right
                  count (not (equal (pixel picture x y) background)))))

(defun ink-above (picture bar)
  "The ink where the value of BAR stands."
  (destructuring-bind (left right top bottom) bar
    (declare (ignore bottom))
    (ink picture left right (- top 16) (- top 3))))

(defun lines-between (picture bars)
  "How many lines a person crosses who goes down between the two BARS."
  (let ((x (floor (+ (second (first bars)) (first (second bars))) 2)))
    (length (blocks (picture-height picture) (lambda (y) (plusp (ink picture x x y y)))))))

(defun three-times-p (small large)
  ;; the axis covers a pixel or two of each
  (< 2.9 (/ large small) 3.1))

(defun call-with-chart-pictures (function)
  "Call FUNCTION with the browser, the colour of the bars and a function that shows a chart of the
arguments it is given and takes a picture of it."
  (with-chart-run (run backend '())
    (with-browser-page (browser backend)
      (let ((selector (format nil "#ui-~D svg" (handle-of run '("main" "chart")))))
        (funcall function browser (series-colour browser selector)
                 (lambda (&rest arguments)
                   ;; the frame has come when the marked picture is gone
                   (js browser "document.querySelector('~A').dataset.old = 'yes'" selector)
                   (ui:ui-send (append arguments (list :description (format nil "~A" (gensym "Picture ")))) run)
                   (assert (js-eventually browser t "!document.querySelector('~A').dataset.old" selector))
                   (take-picture browser selector))))
      (ok (equal "" (js browser "window.__violations.join(' ')")) "no CSP violation"))))

(deftest browser-chart-pictures-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (call-with-chart-pictures
       (lambda (browser colour show)
         (dolist (scheme '("light" "dark"))
           (stack-browser:cdp-call browser "Emulation.setEmulatedMedia"
                                   `(:features ((:name "prefers-color-scheme" :value ,scheme))))
           (testing (format nil "~A, plain" scheme)
             (let* ((picture (funcall show))
                    (bars (standing-bars picture colour)))
               (ok (= (length bars) 2) "two bars stand beside each other")
               (destructuring-bind ((l1 r1 t1 b1) (l2 r2 t2 b2)) bars
                 (declare (ignore l1 r1 l2 r2))
                 (ok (= b1 b2))
                 (ok (three-times-p (- b1 t1) (- b2 t2)) "one three times as high as the other"))
               (ok (every (lambda (bar) (zerop (ink-above picture bar))) bars) "nothing above them")
               (ok (= (lines-between picture bars) 1) "nothing between them but the axis")))
           (testing (format nil "~A, horizontal bars" scheme)
             (let ((bars (lying-bars (funcall show :orientation :horizontal) colour)))
               (ok (= (length bars) 2) "two bars lie below each other")
               (destructuring-bind ((t1 b1 l1 r1) (t2 b2 l2 r2)) bars
                 (declare (ignore t1 b1 t2 b2))
                 (ok (= l1 l2))
                 (ok (three-times-p (- r1 l1) (- r2 l2)) "one three times as long as the other"))))
           (testing (format nil "~A, value labels" scheme)
             (let* ((picture (funcall show :value-labels t))
                    (bars (standing-bars picture colour)))
               (ok (= (length bars) 2))
               (ok (every (lambda (bar) (< 10 (ink-above picture bar))) bars) "a value stands above each bar")))
           (testing (format nil "~A, value lines" scheme)
             (let ((picture (funcall show :value-lines t)))
               (ok (<= 4 (lines-between picture (standing-bars picture colour)))
                   "a line crosses at each value"))))))))

(deftest browser-chart-texts-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'hostile-chart))
        (with-browser-page (browser backend)
          (dolist (key '("up" "along" "heat"))
            (ok (js-eventually browser t "document.querySelector('#ui-~D svg title').textContent.includes('onerror')"
                               (handle-of run (list "main" key)))
                "the text is shown as text"))
          (ok (js browser "window.__owned === undefined && !document.querySelector('figure script, figure img')")
              "nothing in it ran or loaded")
          (ok (equal "" (js browser "window.__violations.join(' ')")) "no CSP violation")))))
