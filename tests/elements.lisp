(in-package #:ui-backend-webview/tests)

;;; Every element, and every kind of chart, puts something on the screen. A
;;; chart was an empty place in the page until 0.9.0 and no test saw it (#39):
;;; these look at the pixels, in a headless browser (opt-in, as tests/browser.lisp).

(defun numbers (name &rest points) (canvas:make-series name points))

(defparameter +charts+
  (list (list :line (numbers "s" '(0 . 1) '(1 . 4) '(2 . 2)))
        (list :scatter (numbers "s" '(0 . 1) '(1 . 4) '(2 . 2)))
        (list :bar (numbers "s" '("a" . 1) '("b" . 3)))
        (list :stacked-bar (numbers "s" '("a" . 1) '("b" . 3)) (numbers "t" '("a" . 2) '("b" . 1)))
        (list :histogram (numbers "s" 1 2 2 5))
        (list :box (numbers "s" '("a" 1 2 3 9) '("b" 2 3 4 5)))
        (list :heatmap (numbers "s" '(("a" . "x") . 1) '(("b" . "x") . 5))))
  "A chart of each kind of canvas-protocol: the kind and its series.")

(defparameter +test-picture+ "ui-webview-test-picture.svg"
  "The asset an image and an icon show: a red block.")

(defun call-with-test-picture (function)
  (canvas:register-asset
   +test-picture+
   :octets (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                "<svg xmlns='http://www.w3.org/2000/svg' width='90' height='40'><rect width='90' height='40' fill='red'/></svg>")
   :content-type "image/svg+xml" :license "MIT" :source "tests/elements.lisp" :version "1")
  (unwind-protect (funcall function)
    (canvas:remove-asset +test-picture+)))

(defun one-option () (list (ui:option "Row" :key "row")))
(defun one-text () (list (ui:text "inside" :key "inside")))

(defparameter +elements+
  (append
   (list (cons "text" (lambda () (ui:text "text" :key "e")))
         (cons "heading" (lambda () (ui:heading "Heading" :key "e")))
         (cons "badge" (lambda () (ui:badge "badge" :key "e")))
         (cons "button" (lambda () (ui:button "Button" :key "e")))
         (cons "link" (lambda () (ui:link "link" :on-click '(:x) :key "e")))
         (cons "separator" (lambda () (ui:separator :key "e")))
         (cons "progress" (lambda () (ui:progress :value 40 :max 100 :label "Work" :key "e")))
         (cons "image" (lambda () (ui:image +test-picture+ :alt "a picture" :width 90 :height 40 :key "e")))
         (cons "icon" (lambda () (ui:icon +test-picture+ :key "e")))
         (cons "drawing-view" (lambda ()
                                (ui:drawing-view :draw-list (list (canvas:draw-rect 0 0 90 40 '(:rgba 200 80 40 1)))
                                                 :width 90 :height 40 :key "e")))
         (cons "code-block" (lambda () (ui:code-block "(code)" :key "e")))
         (cons "kv-list" (lambda () (ui:kv-list '(("key" . "value")) :key "e")))
         (cons "card" (lambda () (ui:card (one-text) :key "e")))
         (cons "fieldset" (lambda () (ui:fieldset (one-text) :legend "Legend" :key "e")))
         (cons "details" (lambda () (ui:details "Summary" (one-text) :key "e")))
         (cons "grid" (lambda () (ui:grid (one-text) :key "e")))
         (cons "stack" (lambda () (ui:stack (one-text) :key "e")))
         (cons "scroll" (lambda () (ui:scroll (one-text) :key "e")))
         (cons "split" (lambda () (ui:split (list (ui:text "left" :key "l") (ui:text "right" :key "r")) :key "e")))
         (cons "item-list" (lambda () (ui:item-list (one-text) :key "e")))
         (cons "toolbar" (lambda () (ui:toolbar (list (ui:button "Cut" :key "cut")) :key "e")))
         (cons "status-bar" (lambda () (ui:status-bar (one-text) :key "e")))
         (cons "tabs" (lambda () (ui:tabs '(("One" . "#one") ("Two" . "#two")) :key "e")))
         (cons "text-input" (lambda () (ui:text-input "field" :key "e")))
         (cons "number-input" (lambda () (ui:number-input "field" :key "e")))
         (cons "date-input" (lambda () (ui:date-input "field" :key "e")))
         (cons "textarea" (lambda () (ui:textarea "field" :key "e")))
         (cons "checkbox" (lambda () (ui:checkbox "field" :key "e")))
         (cons "switch" (lambda () (ui:switch "field" :key "e")))
         (cons "select-input" (lambda () (ui:select-input "field" '("a" "b") :key "e")))
         (cons "radio-group" (lambda () (ui:radio-group "field" '(("s" . "Small")) :key "e")))
         (cons "slider" (lambda () (ui:slider "field" :min 0 :max 10 :value 4 :key "e")))
         (cons "combobox" (lambda () (ui:combobox "field" (one-option) :key "e")))
         (cons "submit-button" (lambda () (ui:submit-button "Send" :key "e")))
         (cons "form" (lambda () (ui:form (list (ui:submit-button "Send" :key "send")) :key "e")))
         (cons "listbox" (lambda () (ui:listbox (one-option) :key "e")))
         (cons "tree" (lambda () (ui:tree (list (ui:tree-item "Item" '() :total 0 :key "item")) :key "e")))
         (cons "collection" (lambda () (ui:collection (one-text) :total 1 :key "e")))
         (cons "table" (lambda () (ui:table '("x") (list (canvas:column "Name" #'identity)) :key "e")))
         (cons "menu-bar" (lambda () (ui:menu-bar (list (ui:menu "File" (list (ui:menu-item "Open" :key "open")) :key "file"))
                                                  :key "e")))
         (cons "popover" (lambda () (ui:popover (one-text) :key "e")))
         (cons "dialog" (lambda () (ui:dialog (one-text) :title "Dialog" :key "e")))
         (cons "alert" (lambda () (ui:alert "Message" :title "Alert" :key "e")))
         (cons "file-chooser" (lambda () (ui:file-chooser :title "Choose" :key "e"))))
   (loop for (kind . series) in +charts+
         collect (let ((kind kind) (series series))
                   (cons (format nil "chart ~(~A~)" kind)
                         (lambda () (ui:chart kind :series series :title "Chart" :width 400 :height 240 :key "e"))))))
  "The name of each element and a function that makes one with the key e.")

(defclass one-element () ()
  (:documentation "A window with the element the model names."))

(defmethod ui:ui-init ((p one-element)) "text")
(defmethod ui:ui-update ((p one-element) model message) (declare (ignore model)) message)
(defmethod ui:ui-view ((p one-element) model)
  ;; the name below it, with the name as its key, says which one the page shows
  (ui:window (list (funcall (cdr (assoc model +elements+ :test #'string=)))
                   (ui:text model :key model))
             :title "One" :key "main"))

(defun show-element (run browser name)
  "The page shows the element NAME: its CSS selector."
  (ui:ui-send name run)
  (wait-until (lambda () (handle-of run (list "main" name))))
  (js-eventually browser t "!!document.querySelector('#ui-~D')" (handle-of run (list "main" name)))
  (format nil "#ui-~D" (handle-of run '("main" "e"))))

(defun element-ink (browser selector)
  "How many pixels of the element SELECTOR are not the background of the page, in a picture of the page."
  (destructuring-bind (left top right bottom)
      (mapcar #'parse-integer
              (uiop:split-string
               (js browser "(r => [r.left, r.top, r.right, r.bottom].map(Math.floor).join(' '))(document.querySelector('~A').getBoundingClientRect())"
                   selector)))
    (let ((picture (make-picture (stack-image:decode-image (stack-browser:screenshot browser)))))
      (ink picture (max 0 left) (min right (1- (picture-width picture)))
           top (min bottom (1- (picture-height picture)))))))

(defun chart-marks (browser selector)
  "How many pixels have a colour of the marks of the chart SELECTOR, as the browser computes it."
  (let* ((colours (js browser "Array.from(new Set(Array.from(document.querySelectorAll('~A g[data-series] :is(rect, circle, line, path, polyline)')).flatMap(e => [getComputedStyle(e).fill, getComputedStyle(e).stroke]).filter(c => c.startsWith('rgb(')))).map(c => c.replace(/[^0-9,]/g, '')).join(' ')"
                      selector))
         (wanted (loop for colour in (remove "" (uiop:split-string colours) :test #'string=)
                       collect (mapcar #'parse-integer (uiop:split-string colour :separator ","))))
         (picture (take-picture browser (format nil "~A svg" selector))))
    (loop for y below (picture-height picture)
          sum (loop for x below (picture-width picture)
                    count (member (pixel picture x y) wanted :test #'equal)))))

(deftest browser-every-element-is-drawn-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (call-with-test-picture
       (lambda ()
         (with-webview-run (run backend (make-instance 'one-element))
           (with-browser-page (browser backend)
             (dolist (scheme '("light" "dark"))
               (stack-browser:cdp-call browser "Emulation.setEmulatedMedia"
                                       `(:features ((:name "prefers-color-scheme" :value ,scheme))))
               (loop for (name) in +elements+
                     for selector = (show-element run browser name)
                     do (when (member name '("image" "icon") :test #'string=)
                          (js-eventually browser 90 "document.querySelector('~A').naturalWidth" selector))
                        (ok (< 20 (element-ink browser selector)) (format nil "~A: ~A" scheme name))
                        (when (starts-with "chart" name)
                          (ok (< 40 (chart-marks browser selector)) (format nil "~A: the marks of ~A" scheme name)))))
             (ok (equal "" (js browser "window.__violations.join(' ')")) "no CSP violation")))))))
