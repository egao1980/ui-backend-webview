(in-package #:ui-backend-webview/tests)

;;; Opt-in (as tests/browser.lisp): the keys, the pointer and what floats, in a real
;;; engine. The program is VOCABULARY-DEMO of tests/vocabulary.lisp.

(defparameter +keys+
  '(("ArrowDown" . 40) ("ArrowUp" . 38) ("ArrowLeft" . 37) ("ArrowRight" . 39) ("Home" . 36) ("End" . 35)
    ("Enter" . 13) (" " . 32) ("Escape" . 27) ("Tab" . 9) ("F10" . 121))
  "Key name -> the Windows virtual key code.")

(defun key (browser name &rest modifiers)
  "Press and release the key NAME with MODIFIERS (:SHIFT, :CONTROL, :ALT)."
  (let ((code (or (cdr (assoc name +keys+ :test #'string=)) (char-code (char-upcase (char name 0)))))
        (modifiers (loop for m in modifiers sum (ecase m (:alt 1) (:control 2) (:shift 8)))))
    (if (string= name "Enter")
        ;; a button is pressed by the character
        (dolist (type '("keyDown" "keyUp"))
          (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                                  (list :type type :key name :windows-virtual-key-code code :modifiers modifiers
                                        :text (if (string= type "keyDown") (string #\Return) ""))))
        (press-key browser name code :modifiers modifiers))))

(defun mouse (browser type x y &key (button "left") (buttons 1))
  (stack-browser:cdp-call browser "Input.dispatchMouseEvent"
                          (list :type type :x x :y y :button button :buttons buttons :click-count 1)))

(defun middle (browser selector)
  "=> x and y of the middle of the element SELECTOR, scrolled into view."
  (let ((at (json:decode
             (js browser "(function () { var e = document.querySelector(~S); e.scrollIntoView({ block: 'center' }); var r = e.getBoundingClientRect(); return JSON.stringify([Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)]); })()"
                 selector))))
    (values (elt at 0) (elt at 1))))

(defun node-id (run name &rest more)
  (format nil "#ui-~D" (apply #'demo-handle run name more)))

(defun call-with-vocabulary-browser (function program)
  "Call FUNCTION with a run of PROGRAM and a headless browser on it, or skip the
test. There is no CSP violation when it ends."
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend program)
        (with-browser-page (browser backend)
          ;; no focus events reach a page that has not got the focus
          (stack-browser:cdp-call browser "Emulation.setFocusEmulationEnabled" '(:enabled t))
          (funcall function run browser)
          (ok (equal "" (js browser "window.__violations.join(' ')")) "no CSP violation")))))

(defmacro with-vocabulary-browser ((run browser &rest arguments) &body body)
  `(call-with-vocabulary-browser (lambda (,run ,browser) ,@body)
                                 (make-instance 'vocabulary-demo ,@arguments)))

(defun active-row (browser list)
  "The JavaScript for the text of the row the keys are at in LIST, a selector."
  (declare (ignore browser))
  (format nil "(document.getElementById(document.querySelector('~A').getAttribute('aria-activedescendant')) || document.body).id"
          list))

(deftest browser-listbox-test
  (with-vocabulary-browser (run browser)
    (let ((files (node-id run "files")))
      (flet ((at (key) (js-eventually browser (subseq (node-id run "files" key) 1) "~A" (active-row browser files)))
             (selected (value) (wait-until (lambda () (equal value (model-value run :files))))))
        (js browser "document.querySelector('~A').focus(), true" files)
        (ok (at "b") "the focus comes to the row that is selected")
        (key browser "ArrowUp")
        (ok (at "a") "the arrows move the cursor")
        (ok (equal '("b") (model-value run :files)) "and select nothing")
        (key browser " ")
        (ok (selected '("b" "a")) "Space adds the row")
        (key browser " ")
        (ok (selected '("b")) "and takes it out")
        (key browser "ArrowDown" :shift)
        (ok (selected '("a" "b")) "Shift and an arrow extend")
        (ok (at "b") "the cursor stays through the frame")
        (key browser "ArrowDown")
        (key browser " ")
        (ok (selected '("a" "b")) "a disabled row is not taken")
        (key browser "Home")
        (key browser "Enter")
        (ok (message-arrives run '(:run "a")) "Enter activates")
        (testing "the mouse"
          (stack-browser:click-element browser (node-id run "files" "b"))
          (ok (selected '("b")))
          (stack-browser:click-element browser (node-id run "files" "a") :count 2)
          (ok (message-arrives run '(:run "a")) "a double click activates"))))))

(deftest browser-widths-test
  (with-vocabulary-browser (run browser)
    (flet ((width (selector) (js browser "document.querySelector('~A').getBoundingClientRect().width" selector)))
      (let* ((files (node-id run "files"))
             (container (js browser "(e => { const s = getComputedStyle(e); return e.clientWidth - parseFloat(s.paddingLeft) - parseFloat(s.paddingRight) })(document.querySelector('~A').parentElement)"
                            files))
             (field (format nil "~A input" (node-id run "fruit")))
             (limit (js browser "32 * parseFloat(getComputedStyle(document.documentElement).fontSize)")))
        (ok (< limit container) "there is more room than a field takes")
        (ok (< (abs (- container (width files))) 1) "a list fills its container")
        (ok (<= (width field) limit) "a field does not")))))

(deftest browser-tree-test
  (with-vocabulary-browser (run browser)
    (let ((tree (node-id run "mail")))
      (flet ((at (&rest path) (js-eventually browser (subseq (apply #'node-id run "mail" path) 1)
                                             "~A" (active-row browser tree))))
        (js browser "document.querySelector('~A').focus(), true" tree)
        (ok (at "inbox"))
        (key browser "ArrowRight")
        (ok (wait-until (lambda () (eql 3 (model-value run :mail-rows)))) "Right opens an item and its rows come")
        (ok (js-eventually browser "true" "document.querySelector('~A').getAttribute('aria-expanded')"
                           (node-id run "mail" "inbox")))
        (key browser "ArrowRight")
        (ok (at "inbox" "mail-0") "and then goes in")
        (key browser " ")
        (ok (wait-until (lambda () (equal '(("inbox" "mail-0")) (model-value run :mail)))))
        (key browser "ArrowLeft")
        (ok (at "inbox") "Left goes out")
        (key browser "ArrowLeft")
        (ok (message-arrives run '(:open-mail nil)) "and closes")
        (ok (js-eventually browser "false" "document.querySelector('~A').getAttribute('aria-expanded')"
                           (node-id run "mail" "inbox")))
        (key browser "ArrowDown")
        (ok (at "archive") "the rows of a closed item are passed over")
        (stack-browser:click-element browser (format nil "~A [data-marker]" (node-id run "mail" "inbox")))
        (ok (message-arrives run '(:open-mail t)) "the marker opens with the mouse")))))

(deftest browser-table-selection-test
  (with-vocabulary-browser (run browser)
    (js browser "document.querySelector('~A').focus(), true" (node-id run "rows"))
    (key browser "ArrowDown")
    (key browser " ")
    (ok (wait-until (lambda () (equal '(2) (model-value run :rows)))))))

(deftest browser-combobox-test
  (with-vocabulary-browser (run browser)
    (let* ((node (node-id run "fruit"))
           (input (format nil "~A input" node)))
      (flet ((shown (value) (js-eventually browser value "document.querySelector('~A [role=listbox]').matches(':popover-open')" node)))
        (js browser "document.querySelector('~A').focus(), true" input)
        (stack-browser:type-text browser "p" :selector input)
        (ok (wait-until (lambda () (equal "p" (model-value run :typed)))) "typing searches")
        (ok (shown t) "and shows the list")
        (ok (js-eventually browser "true" "document.querySelector('~A').getAttribute('aria-expanded')" input))
        (key browser "ArrowDown")
        (key browser "ArrowDown")
        (key browser "Enter")
        (ok (wait-until (lambda () (equal "pear" (model-value run :fruit)))))
        (ok (js-eventually browser "Pear" "document.querySelector('~A').value" input))
        (ok (shown nil) "the list goes")
        (ok (js-eventually browser t "document.activeElement === document.querySelector('~A')" input)
            "the input keeps the focus")
        (key browser "ArrowDown")
        (ok (shown t))
        (key browser "Escape")
        (ok (shown nil) "Escape closes the list and changes nothing")
        (ok (equal "pear" (model-value run :fruit)))))))

(deftest browser-menu-test
  (with-vocabulary-browser (run browser)
    (let ((more (node-id run "more")) (menu (node-id run "ctx")))
      (flet ((shown (value) (js-eventually browser value "document.querySelector('~A').matches(':popover-open')" menu))
             (at (key) (js-eventually browser (subseq (node-id run "ctx" key) 1) "document.activeElement.id")))
        (stack-browser:click-element browser more :button :right)
        (ok (shown t))
        (ok (message-arrives run '(:opened ("main" "more"))))
        (ok (at "mute") "the focus is in the menu")
        (key browser "ArrowDown")
        (key browser "ArrowDown")
        (ok (at "copy"))
        (key browser "ArrowDown")
        (ok (at "mute") "from the last to the first")
        (key browser "Escape")
        (ok (shown nil))
        (js browser "document.querySelector('~A').focus(), true" more)
        (key browser "F10" :shift)
        (ok (shown t) "the keys open it too")
        (key browser "End")
        (key browser "Enter")
        (ok (message-arrives run '(:copy)))
        (ok (shown nil) "an item that is taken closes it")
        (ok (js-eventually browser (subseq more 1) "document.activeElement.id") "and gives the focus back")))))

(deftest browser-popover-test
  (with-vocabulary-browser (run browser)
    (let ((more (node-id run "more")))
      (flet ((open-it ()
               (stack-browser:click-element browser more)
               (ok (wait-until (lambda () (model-value run :float))))
               (ok (js-eventually browser t "!!document.querySelector('[data-ui-float]:popover-open')")))
             (gone () (ok (message-arrives run '(:close)))
               (ok (js-eventually browser t "document.querySelector('[data-ui-float]') === null"))))
        (open-it)
        (ok (js browser "(function () { var a = document.querySelector('~A').getBoundingClientRect(), f = document.querySelector('[data-ui-float]').getBoundingClientRect(); return Math.abs(f.left - a.left) < 2 && (Math.abs(f.top - a.bottom) < 8 || Math.abs(a.top - f.bottom) < 8); })()" more)
            "it stands at its anchor")
        (key browser "Escape")
        (gone)
        (open-it)
        (stack-browser:click-element browser (node-id run "heading"))
        (gone)))))

(deftest browser-values-test
  (with-vocabulary-browser (run browser)
    (flet ((focus (selector) (js browser "document.querySelector('~A').focus(), true" selector)))
      (testing "a slider"
        (focus (format nil "~A input" (node-id run "level")))
        (key browser "ArrowRight")
        (ok (message-arrives run '(:set :level 4))))
      (testing "a switch and a radio group"
        (stack-browser:click-element browser (format nil "~A input" (node-id run "dark")))
        (ok (message-arrives run '(:set :dark t)))
        (focus (format nil "~A input:checked" (node-id run "size")))
        (key browser "ArrowDown")
        (ok (message-arrives run '(:set :size "l"))))
      (testing "the divider of a split"
        (let ((divider (format nil "~A > [role=separator]" (node-id run "split"))))
          (focus divider)
          (key browser "ArrowRight")
          (ok (message-arrives run '(:set :position 31)))
          (key browser "ArrowLeft" :shift)
          (ok (message-arrives run '(:set :position 21)))
          (multiple-value-bind (x y) (middle browser divider)
            (let ((width (js browser "document.querySelector('~A').offsetWidth" (node-id run "split"))))
              (mouse browser "mousePressed" x y)
              (mouse browser "mouseMoved" (+ x (round width 10)) y)
              (mouse browser "mouseMoved" (+ x (round width 5)) y)
              (mouse browser "mouseReleased" (+ x (round width 5)) y :buttons 0)
              (ok (wait-until (lambda () (< 35 (model-value run :position) 47))) "dragged by a fifth")))))
      (testing "a link without a target"
        (focus (node-id run "here"))
        (key browser "Enter")
        (ok (message-arrives run '(:here)))))))

(deftest browser-bars-test
  (call-with-vocabulary-browser
   (lambda (run browser)
     (flet ((focus (selector) (js browser "document.querySelector('~A').focus(), true" selector))
            (at (text) (js-eventually browser text "document.activeElement.firstChild.textContent.trim()")))
       (testing "a menu bar"
         (focus (format nil "~A summary" (node-id run "bar")))
         (key browser "ArrowRight")
         (ok (at "Edit"))
         (key browser "ArrowLeft")
         (key browser "ArrowDown")
         (ok (at "Save") "Down opens the menu")
         (key browser "q")
         (ok (at "Quit") "a letter goes to its item")
         (key browser "ArrowRight")
         (ok (at "Edit") "the arrows go on with the next menu open")
         (ok (eql 1 (js browser "document.querySelectorAll('details[open]').length")))
         (key browser "Escape")
         (ok (eql 0 (js browser "document.querySelectorAll('details[open]').length")))
         (key browser "ArrowDown")
         (key browser "Enter")
         (ok (message-arrives run '(:undo)))
         (ok (js-eventually browser 0 "document.querySelectorAll('details[open]').length") "an item closes its menu"))
       (testing "a tool bar is one tab stop"
         (ok (eql 1 (js browser "document.querySelectorAll('~A [tabindex=\"0\"]').length" (node-id run "tools"))))
         (focus (node-id run "tools" "cut"))
         (key browser "ArrowRight")
         (ok (at "Paste") "a disabled button is passed over")
         (key browser "ArrowRight")
         (ok (at "Cut")))
       (testing "read-only"
         (focus (format nil "~A input" (node-id run "level")))
         (key browser "ArrowRight")
         (ok (equal "3" (js browser "document.activeElement.value")))
         (focus (format nil "~A input:checked" (node-id run "size")))
         (key browser "ArrowDown")
         (stack-browser:click-element browser (format nil "~A input[value=l]" (node-id run "size")))
         (ok (equal "s" (js browser "document.querySelector('~A input:checked').value" (node-id run "size")))))
       (testing "a dialog that is not modal"
         (stack-browser:click-element browser (node-id run "open"))
         (ok (at "Inside") "it has the focus when it opens")
         (stack-browser:click-element browser (node-id run "tools" "paste"))
         (ok (message-arrives run '(:paste)) "what lies beside it can be used")
         (ok (model-value run :float) "and does not close it")
         (focus (node-id run "tools" "cut"))
         (key browser "ArrowRight")
         (ok (at "Paste") "a popover with a field in a tool bar leaves its arrows alone")
         (key browser "Escape")
         (ok (message-arrives run '(:close))))))
   (make-instance 'bars-demo)))

(deftest browser-range-test
  (with-vocabulary-browser (run browser)
    (js browser "document.querySelector('~A').scrollIntoView({ block: 'start' }), window.scrollBy(0, 40000), true"
        (node-id run "lines"))
    (ok (wait-until (lambda () (plusp (model-value run :first)))) "rows scrolled to are asked for")
    (ok (js-eventually browser t "document.querySelector('~A').querySelector('[data-ui-pos=\"~D\"]') !== null"
                       (node-id run "lines") (model-value run :first)))
    (let ((ranges (count :lines (model-value run :log) :key #'first)))
      (sleep 1)
      (ok (<= (count :lines (model-value run :log) :key #'first) (+ ranges 3)) "and not without end"))))

(deftest browser-drop-test
  (with-vocabulary-browser (run browser)
    (stack-browser:cdp-call browser "Input.setInterceptDrags" '(:enabled t))
    (let ((data nil))
      (stack-browser:on-cdp-event browser "Input.dragIntercepted"
                                  (lambda (params) (setf data (gethash "data" params))))
      (flet ((drag (from to)
               (setf data nil)
               (js browser "document.querySelector('~A').scrollIntoView({ block: 'center' }), true" (node-id run "mail"))
               (multiple-value-bind (x y) (middle browser from)
                 (mouse browser "mousePressed" x y)
                 (mouse browser "mouseMoved" (+ x 5) (+ y 5))
                 (mouse browser "mouseMoved" (+ x 20) (+ y 10)))
               (wait-until (lambda () (stack-browser:pump-cdp-events browser :timeout 0.05) data))
               (multiple-value-bind (x y) (middle browser to)
                 (dolist (type '("dragEnter" "dragOver" "drop"))
                   (stack-browser:cdp-call browser "Input.dispatchDragEvent" (list :type type :x x :y y :data data)))
                 (mouse browser "mouseReleased" x y :buttons 0))))
        (drag (node-id run "files" "a") (format nil "~A > [data-row]" (node-id run "mail" "archive")))
        (ok (message-arrives run '(:dropped (:file "a") :on nil)))
        (ok (js browser "document.querySelector('[data-drop]') === null") "no mark is left")))))
