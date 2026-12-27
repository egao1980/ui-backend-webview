(in-package #:ui-backend-webview/tests)

;;; ui-layout's CONSTRAINED container in a page (#9; src/constrained.lisp): what a
;;; page tells and is told, and (opt-in) the rectangles in a real engine.

(defclass boxes-demo ()
  ((view :initarg :view :reader boxes-view))
  (:documentation "VIEW: a function of the model, a plist, to the window's children."))

(defmethod ui:ui-init ((p boxes-demo)) '())

(defmethod ui:ui-update ((p boxes-demo) model message) (append (rest message) model))

(defmethod ui:ui-view ((p boxes-demo) model)
  (ui:window (funcall (boxes-view p) model) :title "Boxes" :key "w"))

(defun boxes (view) (make-instance 'boxes-demo :view view))

(defun two-texts (constraints &key (key "box") (a "left") (b "right") secret)
  (ui-layout:constrained (list (ui:text a :key "a" :a11y (and secret '(:secret t))) (ui:text b :key "b"))
                         :key key :constraints constraints))

(defparameter +side-by-side+
  '((= (left "a") 0) (= (top "a") 0) (= (top "b") 0)
    (= (left "b") (+ (right "a") 8)) (= (right "b") (width :self))
    (= (width "a") (width "b"))))

;;; ---- without a browser ----

(defun tell-sizes (page container width available sizes &key given)
  "POST what the static script measured. SIZES: lists of handle, natural width (or
NIL), least width and height. => the status."
  (values (request (page-client page) :post (page-sizes-url page)
                   :headers '(("HX-Request" . "true"))
                   :form-data `(("page" . ,(page-number page))
                                ("handle" . ,(princ-to-string container))
                                ("width" . ,(princ-to-string width))
                                ("height" . ,(princ-to-string available))
                                ("given" . ,(if given "1" "0"))
                                ("sizes" . ,(if (stringp sizes)
                                                sizes
                                                (json:encode (map 'vector (lambda (s) (map 'vector (lambda (n) (or n :null)) s)) sizes))))))))

(defun next-layout (page)
  "The next layout PAGE is given: (HANDLE NATURAL-HEIGHT HEIGHT RECTANGLES), lists."
  (labels ((lists (value) (if (and (vectorp value) (not (stringp value))) (map 'list #'lists value) value)))
    (loop for event = (next-event page)
          while event
          when (equal (first event) "layout")
            return (lists (json:decode (third event))))))

(deftest sizes-and-rectangles-test
  (with-webview-run (run backend (boxes (lambda (model) (declare (ignore model)) (list (two-texts +side-by-side+)))))
    (with-page (page backend)
      (let* ((box (handle-of run '("w" "box"))) (a (handle-of run '("w" "box" "a"))) (b (handle-of run '("w" "box" "b")))
             (sizes `((,a 40 40 20) (,b 50 50 30))))
        (ok (attr (by-id (page-app page) (format nil "ui-~D" box)) "data-ui-constrained"))
        (ok (equal "stack" (attr (by-id (page-app page) (format nil "ui-~D" box)) "data-layout"))
            "a stack until the page has rectangles")
        (ok (eql 204 (tell-sizes page box 409 0 sizes)))
        (ok (equal (next-layout page) `(,box 30 30 ((,a 0 0 200 20) (,b 208 0 201 30))))
            "whole pixels, no gap and no overlap; as high as the contents")
        (tell-sizes page box 409 300 sizes)
        (ok (equal (subseq (next-layout page) 0 3) (list box 30 300)) "it fills the height there is")
        (tell-sizes page box 409 10 sizes)
        (ok (equal (subseq (next-layout page) 0 3) (list box 30 30)) "and is never lower than its contents")
        (tell-sizes page box 409 10 sizes :given t)
        (ok (equal (subseq (next-layout page) 0 3) (list box 30 10)) "unless it is in a rectangle")
        (testing "sizes are view facts"
          (flet ((fact (path what)
                   (let ((name (ui-layout:layout-fact-name path what)))
                     (fourth (find name (on-ui run (lambda () (ui:ui-view-facts run :display))) :key #'third :test #'equal)))))
            (ok (eql 409 (fact '("w" "box") :width)))
            (ok (eql 10 (fact '("w" "box") :height)))
            (ok (eql 50 (fact '("w" "box" "b") :natural-width)))
            (ok (eql 50 (fact '("w" "box" "b") :min-width)))
            (ok (eql 30 (fact '("w" "box" "b") :natural-height)))))
        (testing "two pages, two widths"
          (let ((other (open-page backend :client (page-client page))))
            (tell-sizes other box 208 0 sizes)
            (ok (equal (fourth (next-layout other)) `((,a 0 0 100 20) (,b 108 0 100 30))))
            (tell-sizes page box 408 0 sizes)
            (ok (equal (fourth (next-layout page)) `((,a 0 0 200 20) (,b 208 0 200 30))))
            (close-page other)))))))

(deftest an-impossible-layout-test
  (let ((lines (make-string-output-stream))
        (log log-protocol:*log-backend*))
    ;; the UI thread is another one: it sees the global value
    (setf log-protocol:*log-backend* (log-protocol:make-stream-log-backend :stream lines))
    (unwind-protect
         (with-webview-run (run backend (boxes (lambda (model)
                                                 (declare (ignore model))
                                                 (list (two-texts (append +side-by-side+ '((>= (width "a") 100))))))))
           (with-page (page backend)
             (let ((box (handle-of run '("w" "box"))) (a (handle-of run '("w" "box" "a"))) (b (handle-of run '("w" "box" "b"))))
               (flet ((at (width)
                        (tell-sizes page box width 0 `((,a 40 40 20) (,b 50 50 30)))
                        (fourth (next-layout page)))
                      (warnings ()
                        (let ((text (get-output-stream-string lines)))
                          (loop for start = 0 then (1+ at)
                                for at = (search "infeasible layout" text :start2 start)
                                while at count t))))
                 (ok (null (at 100)) "none has held yet: it stays a stack")
                 (ok (= 1 (warnings)))
                 (let ((held (at 408)))
                   (ok (equal held `((,a 0 0 200 20) (,b 208 0 200 30))))
                   (ok (equal held (at 100)) "the last one stays")
                   (ok (equal held (at 90)))
                   (ok (= 1 (warnings)) "it says so once")
                   (at 408)
                   (at 90)
                   (ok (= 1 (warnings)) "and again after one that held"))))))
      (setf log-protocol:*log-backend* log))))

(deftest an-answer-before-the-stream-test
  ;; a page can measure before its stream is open
  (with-webview-run (run backend (boxes (lambda (model) (declare (ignore model)) (list (two-texts +side-by-side+)))))
    (let ((page (open-page backend :stream nil))
          (box (handle-of run '("w" "box"))))
      (dolist (width '(100 208))
        (tell-sizes page box width 0 `((,(handle-of run '("w" "box" "a")) 40 40 20))))
      (on-ui run (constantly nil))
      (connect-stream page)
      (unwind-protect
           (progn (ok (equal (second (first (fourth (next-layout page)))) 0))
             (ok (equal (second (second (fourth (next-layout page)))) 108) "in order"))
        (close-page page)))))

(deftest malformed-sizes-test
  (with-webview-run (run backend (boxes (lambda (model) (declare (ignore model)) (list (two-texts +side-by-side+)))))
    (with-page (page backend)
      (let ((box (handle-of run '("w" "box"))) (a (handle-of run '("w" "box" "a"))))
        (dolist (sizes (list "" "{}" "[1]" "[[1,2,3]]" (format nil "[[~D,-1,0,0]]" a) (format nil "[[~D,1.5,0,0]]" a)
                             (format nil "[[~D,1,0,99999999]]" a)))
          (ok (eql 400 (tell-sizes page box 100 0 sizes)) sizes))
        (ok (eql 400 (tell-sizes page box 99999999 0 '())))
        (testing "sizes of what is not in the container are not used"
          (ok (eql 204 (tell-sizes page box 100 0 `((,box 1 1 1)))))
          (ok (eql 204 (tell-sizes page a 100 0 '())))
          (ok (eql 204 (tell-sizes page 98765 100 0 '())))
          (ok (equal (first (next-layout page)) box)))))))

;;; ---- in a browser ----

(defmacro with-boxes-browser ((run browser view) &body body)
  `(call-with-vocabulary-browser (lambda (,run ,browser) (declare (ignorable ,run)) ,@body)
                                 (boxes ,view)))

(defun resize-page (browser width height)
  (stack-browser:cdp-call browser "Emulation.setDeviceMetricsOverride"
                          (list :width width :height height :device-scale-factor 1 :mobile nil)))

(defun rect-of (browser run &rest path)
  "(LEFT TOP WIDTH HEIGHT) of the node at PATH, relative to the node it is in."
  (let ((text (js browser "(function () { var e = document.getElementById('ui-~D'), r = e.getBoundingClientRect(), p = e.parentElement.closest('[id^=\"ui-\"]').getBoundingClientRect();
return [r.left - p.left, r.top - p.top, r.width, r.height].map(Math.round).join(' '); })()"
                  (handle-of run path))))
    (mapcar #'parse-integer (uiop:split-string text :separator " "))))

(defun rect-eventually (test browser run &rest path)
  "True once TEST holds of the rectangle."
  (or (wait-until (lambda () (apply test (apply #'rect-of browser run path))))
      (progn (format t "~&~S is at ~S~%" path (apply #'rect-of browser run path)) nil)))

(deftest browser-constrained-test
  (with-boxes-browser (run browser (lambda (model)
                                     (list (two-texts +side-by-side+ :a (getf model :a "left")
                                                                     :b (getf model :b "right"))
                                           (ui:text "below" :key "below"))))
    (flet ((halves (window)
             ;; 12 pixels of the page's padding on either side
             (let ((half (/ (- window 24 8) 2)))
               (and (rect-eventually (lambda (l tp w h) (declare (ignore h)) (and (= l 0) (= tp 0) (= w half))) browser run "w" "box" "a")
                    (rect-eventually (lambda (l tp w h) (declare (ignore h)) (and (= l (+ half 8)) (= tp 0) (= w half))) browser run "w" "box" "b")))))
      (resize-page browser 600 400)
      (ok (halves 600))
      (testing "it fills the window, and what comes after it is in view"
        (ok (js-eventually browser t "document.documentElement.scrollHeight <= 400 && document.getElementById('ui-~D').getBoundingClientRect().bottom > 350"
                           (handle-of run '("w" "below")))))
      (testing "a new width"
        (resize-page browser 400 400)
        (ok (halves 400)))
      (testing "a text that wraps is as high as it needs"
        (on-ui run (lambda () (ui:ui-send (list :put :a (format nil "~{~A~^ ~}" (loop repeat 60 collect "word"))) run)))
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore l tp w)) (> h 60)) browser run "w" "box" "a"))
        (ok (js browser "(function (e) { return e.scrollHeight <= e.clientHeight + 1; })(document.getElementById('ui-~D'))" (handle-of run '("w" "box" "a")))
            "nothing is cut")
        (ok (halves 400))))))

(deftest browser-constrained-field-test
  (with-boxes-browser (run browser
                           (lambda (model)
                             (list (ui-layout:constrained
                                    (list (ui:text-input "name" :key "field" :label "Name" :value (getf model :value "") :on-change '(:put :value))
                                          (ui:button "Save" :key "save")
                                          (ui:scroll (list (ui:stack (loop for i below 50 collect (ui:text (format nil "row ~D" i) :key i)) :key "rows"))
                                                     :key "scroll"))
                                    :key "form"
                                    :constraints '((= (left "field") 0) (= (top "field") 0)
                                                   (= (right "field") (- (left "save") 8))
                                                   (= (right "save") (width :self)) (= (top "save") 0)
                                                   (= (left "scroll") 0) (= (right "scroll") (width :self))
                                                   (= (top "scroll") (+ (bottom "field") 8)) (= (bottom "scroll") (height :self))
                                                   (>= (height "scroll") 50))))))
    (resize-page browser 600 500)
    (let ((field (handle-of run '("w" "form" "field"))) (scroll (handle-of run '("w" "form" "scroll"))))
      (ok (rect-eventually (lambda (l tp w h) (declare (ignore tp h)) (and (= l 0) (< 350 w 560))) browser run "w" "form" "field")
          "a field takes the width it is given")
      (ok (js browser "document.querySelector('#ui-~D input').getBoundingClientRect().width > 350" field))
      (ok (js-eventually browser t "(function (e) { return e.clientHeight > 250 && e.scrollHeight > e.clientHeight; })(document.getElementById('ui-~D'))" scroll)
          "a scroll pane has the height it is given")
      (testing "typing moves nothing, and a new width keeps caret and scroll offset"
        (js browser "document.querySelector('#ui-~D input').focus(), document.getElementById('ui-~D').scrollTop = 100, true" field scroll)
        (let ((before (rect-of browser run "w" "form" "field")))
          (type-text browser "a longer text than before, much longer")
          (ok (wait-until (lambda () (search "much longer" (or (getf (on-ui run (lambda () (ui:ui-model run))) :value) "")))))
          (ok (equal before (rect-of browser run "w" "form" "field"))))
        (resize-page browser 500 500)
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore l tp h)) (< 250 w 420)) browser run "w" "form" "field"))
        (ok (equal "100 38" (js browser "[document.getElementById('ui-~D').scrollTop, document.activeElement.selectionStart].join(' ')" scroll)))))))

(deftest browser-impossible-layout-test
  (with-boxes-browser (run browser (lambda (model)
                                     (list (two-texts (append +side-by-side+ (list (list '>= '(width "a") (getf model :least 2000))))))))
    (flet ((put (least) (on-ui run (lambda () (ui:ui-send (list :put :least least) run)))))
      (ok (js-eventually browser t "(function (a, b) { return b.top >= a.bottom && a.width > 0; })(document.getElementById('ui-~D').getBoundingClientRect(), document.getElementById('ui-~D').getBoundingClientRect())"
                         (handle-of run '("w" "box" "a")) (handle-of run '("w" "box" "b")))
          "a stack when none has held")
      (resize-page browser 700 400)
      (put 200)
      (ok (rect-eventually (lambda (l tp w h) (and (= l 334) (= tp 0) (= w 326) (< h 40))) browser run "w" "box" "b"))
      (resize-page browser 300 400)
      (sleep 0.3)
      (ok (equal '(334 0 326) (subseq (rect-of browser run "w" "box" "b") 0 3)) "the last one stays")
      (testing "the program gives way"
        (put 10)
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore tp w h)) (= l 142)) browser run "w" "box" "b"))))))

(deftest browser-nested-constrained-test
  (with-boxes-browser (run browser (lambda (model)
                                     (declare (ignore model))
                                     (list (ui:text "above" :key "above")
                                           (ui:card (list (two-texts +side-by-side+ :key "in-card")) :title "Card" :key "card")
                                           (ui-layout:constrained
                                            (list (two-texts +side-by-side+ :key "inner") (ui:text "under" :key "under"))
                                            :key "outer"
                                            :constraints '((= (left "inner") 10) (= (width "inner") 208) (= (top "inner") 5)
                                                           (= (left "under") 0) (= (top "under") (+ (bottom "inner") 4)))))))
    (resize-page browser 600 700)
    (ok (rect-eventually (lambda (l tp w h) (and (= l 10) (= tp 5) (= w 208) (> h 10))) browser run "w" "outer" "inner"))
    (ok (rect-eventually (lambda (l tp w h) (declare (ignore h)) (and (= l 108) (= tp 0) (= w 100))) browser run "w" "outer" "inner" "b"))
    (ok (rect-eventually (lambda (l tp w h) (declare (ignore l w h)) (< 20 tp 60)) browser run "w" "outer" "under"))
    (testing "in the flow it is as high as its contents"
      (let ((a (progn (rect-eventually (lambda (l tp w h) (declare (ignore l tp w)) (> h 10)) browser run "w" "card" "in-card" "a")
                      (rect-of browser run "w" "card" "in-card" "a"))))
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore l tp w)) (= h (fourth a))) browser run "w" "card" "in-card"))))
    (ok (js-eventually browser t "document.documentElement.scrollHeight <= 700"))))

(deftest browser-layout-by-width-test
  ;; the program hears of the width and changes the constraints
  (with-boxes-browser (run browser (lambda (model)
                                     (list (two-texts (if (getf model :wide)
                                                          +side-by-side+
                                                          '((= (left "a") 0) (= (left "b") 0) (= (top "a") 0) (= (top "b") (bottom "a"))))))))
    (let ((name (ui-layout:layout-fact-name '("w" "box") :width)))
      (flet ((follow (wide)
               (wait-until (lambda ()
                             (eq wide (< 500 (or (fourth (find name (on-ui run (lambda () (ui:ui-view-facts run :display)))
                                                               :key #'third :test #'equal))
                                                 0)))))
               (on-ui run (lambda () (ui:ui-send (list :put :wide wide) run)))))
        (resize-page browser 800 400)
        (follow t)
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore w h)) (and (> l 200) (= tp 0))) browser run "w" "box" "b"))
        (resize-page browser 400 400)
        (follow nil)
        (ok (rect-eventually (lambda (l tp w h) (declare (ignore w h)) (and (= l 0) (> tp 0))) browser run "w" "box" "b"))))))

(deftest browser-other-constraints-redraw-nothing-test
  ;; a frame would empty a secret field, and break a drag or an open list
  (with-boxes-browser (run browser
                           (lambda (model)
                             (list (ui-layout:constrained
                                    (list (ui:text-input "pin" :key "pin" :label "PIN" :a11y '(:secret t))
                                          (ui:text "facts" :key "facts"))
                                    :key "box"
                                    :constraints (append '((= (left "pin") 0) (= (top "pin") 0) (= (right "facts") (width :self)))
                                                         (if (getf model :below)
                                                             '((= (right "pin") (width :self)) (= (left "facts") 0) (= (top "facts") (bottom "pin")))
                                                             '((= (width "facts") 100) (= (right "pin") (left "facts")) (= (top "facts") 0))))))))
    (resize-page browser 900 400)
    (ok (rect-eventually (lambda (l tp w h) (declare (ignore l tp h)) (> w 700)) browser run "w" "box" "pin"))
    (let ((input (format nil "document.querySelector('#ui-~D input')" (handle-of run '("w" "box" "pin")))))
      (ok (js browser "~A.getBoundingClientRect().width > 700" input) "the control is as wide as its field")
      (js browser "window.pin = ~A, pin.focus(), true" input)
      (type-text browser "1843")
      (loop repeat 5 for below = t then (not below)
            do (on-ui run (lambda () (ui:ui-send (list :put :below below) run)))
               (ok (rect-eventually (lambda (l tp w h) (declare (ignore w h)) (if below (and (= l 0) (> tp 0)) (and (> l 700) (= tp 0))))
                                    browser run "w" "box" "facts")))
      (ok (equal "1843 true" (js browser "[pin.value, pin === ~A && pin === document.activeElement].join(' ')" input))))))

(deftest browser-secret-layout-test
  (let ((places (loop for text in '("x" "a much, much longer secret text")
                      collect (with-boxes-browser (run browser (lambda (model)
                                                                 (declare (ignore model))
                                                                 (list (two-texts '((= (left "a") 0) (= (top "a") 0) (= (top "b") 0) (= (left "b") (right "a")))
                                                                                  :a text :secret t))))
                                (resize-page browser 600 400)
                                (rect-eventually (lambda (l tp w h) (declare (ignore tp w h)) (> l 5)) browser run "w" "box" "b")
                                (list (rect-of browser run "w" "box" "b")
                                      (loop for (nil nil name value) in (on-ui run (lambda () (ui:ui-view-facts run :display)))
                                            when (search "layout:" name) collect (cons name value)))))))
    (ok (equal (first places) (second places)) "neither a place nor a fact tells how long it is")))

(deftest browser-layout-gallery-test
  (dolist (name (ui-layout/gallery:gallery-names))
    (if (not (browser-tests-p))
        (skip +browser-skip+)
        (call-with-vocabulary-browser
         (lambda (run browser)
           (declare (ignorable run))
           (resize-page browser 1000 600)
           (ok (js-eventually browser t "Array.from(document.querySelectorAll('[data-ui-constrained]')).every(function (e) { return e.children[0].style.position === 'absolute'; })")
               (format nil "~A is laid out" name)))
         (ui-layout/gallery:gallery-program name)))))
