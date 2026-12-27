(in-package #:ui-backend-webview/tests)

;;; Modal surfaces (#10): the alert, the dialog and the file chooser are
;;; <dialog> elements the static script opens with showModal. The markup is
;;; checked by the page-like client; focus, Escape and what lies behind only in
;;; a real engine (opt-in, as tests/browser.lisp).

(defclass surfaces-demo () ()
  (:documentation "The model is a plist: :SHOWN, the surfaces mounted, and :LOG,
the messages newest first."))

(defmethod ui:ui-init ((p surfaces-demo))
  (values (list :shown '() :log '()) nil))

(defmethod ui:ui-update ((p surfaces-demo) model message)
  (destructuring-bind (&key shown log) model
    (values (list :shown (case (first message)
                           (:show (append shown (rest message)))
                           (:drop (remove (second message) shown))
                           (t shown))
                  :log (cons message log))
            nil)))

(defun surface (name)
  "The surface NAME of SURFACES-DEMO."
  (ecase name
    (:dialog
     (ui:dialog (list (ui:text-input "name" :label "Name" :on-change '(:typed) :key "name")
                      (ui:button "Remove" :on-click '(:show :alert) :key "remove"))
                :title "Edit" :on-close '(:drop :dialog) :key "dialog"))
    (:alert
     (ui:alert "Delete the file?" :title "Delete" :kind :question
               :buttons '(("Yes" . (:drop :alert)) ("No" . (:drop :alert)))
               :on-close '(:drop :alert) :key "alert"))
    (:notice
     (ui:alert "It is done." :on-close '(:drop :notice) :key "notice"))
    (:chooser
     (ui:file-chooser :title "Pick" :on-choose '(:drop :chooser) :on-cancel '(:drop :chooser)
                      :key "chooser"))
    (:vault
     (ui:alert "zanzibar" :title "zanzibar" :kind :warning
                          :buttons '(("zanzibar" . (:drop :vault))) :on-close '(:drop :vault) :key "told"))))

(defmethod ui:ui-view ((p surfaces-demo) model)
  (destructuring-bind (&key shown log) model
    (ui:window
     (append
      (list (ui:menu-bar (list (ui:menu "File"
                                        (list (ui:menu-item "Save" :on-click '(:saved)
                                                            :shortcut "Ctrl+s" :key "save"))
                                        :key "file"))
                         :key "bar"))
      (loop for i below 60
            collect (ui:text (format nil "line ~D" i) :key (format nil "line-~D" i)))
      (list (ui:button "Ask" :on-click '(:show :alert) :key "ask")
            (ui:button "Edit" :on-click '(:show :dialog) :key "edit")
            (ui:button "Tell" :on-click '(:show :notice) :key "tell")
            (ui:button "Pick" :on-click '(:show :chooser) :key "pick")
            (ui:button "Vault" :on-click '(:show :vault) :key "secret")
            (ui:text (format nil "~{~(~A~)~^ ~}" (mapcar #'first (reverse log))) :key "log"))
      (mapcar #'surface shown))
     :title "Surfaces" :a11y (and (member :vault shown) '(:secret t)) :key "main")))

(defun click-in-run (run name)
  "Click the button NAME of SURFACES-DEMO from outside the page."
  (within-deadline (ui:ui-act (list "main" name) :click :run run)))

(defun described (page element attribute)
  "The text of the element that ATTRIBUTE of ELEMENT names."
  (let ((target (by-id (page-app page) (attr element attribute))))
    (and target (text target))))

(deftest modal-markup-test
  (with-webview-run (run backend (make-instance 'surfaces-demo))
    (with-page (page backend)
      (flet ((shown (button name)
               (click-in-run run button)
               (ok (sync-page page run))
               (path-element page run (list "main" name)))
             (labels-of (element) (mapcar #'text (tagged element "button"))))
        (testing "an alert"
          (let ((alert (shown "ask" "alert")))
            (ok (equal (html:html-element-name alert) "dialog"))
            (ok (equal (attr alert "role") "alertdialog"))
            (ok (null (attr alert "open")) "the script opens it, as a modal one")
            (ok (equal (described page alert "aria-labelledby") "Delete"))
            (ok (equal (described page alert "aria-describedby") "Delete the file?"))
            (ok (equal (labels-of alert) '("Yes" "No"))
                "the program's buttons and no Close beside them")
            (ok (equal (attr alert "data-ui-dismiss") "close") "what Escape reports")))
        (testing "an alert with no title and no buttons"
          (let ((notice (shown "tell" "notice")))
            (ok (equal (described page notice "aria-labelledby") "Info") "its kind")
            (ok (equal (labels-of notice) '("OK")))
            (fire page (handle-of run '("main" "notice")) "close")
            (ok (sync-page page run))
            (ok (null (handle-of run '("main" "notice"))) "OK is its close")))
        (testing "a dialog and a file chooser"
          (let ((dialog (shown "edit" "dialog")) (chooser (shown "pick" "chooser")))
            (ok (equal (html:html-element-name dialog) "dialog"))
            (ok (equal (described page dialog "aria-labelledby") "Edit"))
            (ok (equal (attr dialog "data-ui-dismiss") "close"))
            (ok (equal (html:html-element-name chooser) "dialog"))
            (ok (equal (attr chooser "data-ui-dismiss") "cancel"))))
        (testing "an alert below a secret container"
          (click-in-run run "secret")
          (ok (sync-page page run))
          (ok (not (anywhere-p "zanzibar" page)))
          (let ((alert (path-element page run '("main" "told"))))
            (ok (equal (labels-of alert) '("********")))
            (ok (equal (described page alert "aria-labelledby") "********"))))))))

;;; ---- in a browser ----

(defun see-page (browser)
  "Wait until what the page holds now is painted: an alert takes no key from before that, and a
test is quicker than a frame."
  (js browser "window.__seen = false, requestAnimationFrame(function () { setTimeout(function () { window.__seen = true; }, 0); }), true")
  (js-eventually browser t "window.__seen"))

(defun press-key (browser key code &key (modifiers 0))
  "Press and release KEY, whose Windows virtual key code is CODE, as a person
does. MODIFIERS: 1 Alt, 2 Control, 4 Meta, 8 Shift."
  (see-page browser)
  (dolist (type '("rawKeyDown" "keyUp"))
    (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                            (list :type type :key key :windows-virtual-key-code code
                                  :modifiers modifiers))))

(defun node-js (run name)
  "The JavaScript expression of the element of the node NAME of the window."
  (format nil "document.getElementById('ui-~D')" (handle-of run (list "main" name))))

(defparameter +focused-text+
  "(document.activeElement === document.body ? 'body' : document.activeElement.textContent || document.activeElement.name)")

(deftest browser-modal-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'surfaces-demo))
        (with-browser-page (browser backend)
          (flet ((press (name)
                   (let ((node (node-js run name)))
                     (js browser "~A.scrollIntoView(), ~A.focus(), ~A.click(), true" node node node)))
                 (focused (expected) (js-eventually browser expected +focused-text+))
                 (mounted (name) (handle-of run (list "main" name)))
                 (log-text () (js browser "~A.textContent" (node-js run "log")))
                 (escape () (press-key browser "Escape" 27)))
            (testing "an alert is in view, modal and focused when it mounts"
              (press "ask")
              (ok (focused "Yes") "its first button has the focus")
              (let ((alert (node-js run "alert")))
                (ok (js browser "~A.matches(':modal')" alert))
                (ok (js browser "(function (r) { return r.height > 0 && r.top >= 0 && r.bottom <= innerHeight && r.left >= 0 && r.right <= innerWidth; })(~A.getBoundingClientRect())" alert)
                    "wholly in view")))
            (testing "the page behind it is not usable"
              (ok (js browser "(function (b) { b.focus(); var r = b.getBoundingClientRect(); var hit = document.elementFromPoint(r.left + 2, r.top + 2); return document.activeElement !== b && hit !== b; })(~A)"
                      (node-js run "edit")))
              (press-key browser "s" 83 :modifiers 2)
              (escape)
              (ok (wait-until (lambda () (null (mounted "alert")))) "Escape is its on-close")
              (ok (focused "Ask") "the focus is back where it was")
              (ok (equal (log-text) "show drop") "the menu's shortcut did not fire under it")
              (press-key browser "s" 83 :modifiers 2)
              (ok (js-eventually browser "show drop saved" "~A.textContent" (node-js run "log"))
                  "and does without it"))
            (testing "an alert over a dialog"
              (press "edit")
              (ok (focused "name"))
              (js browser "~A.querySelector('button').focus(), document.activeElement.click(), true"
                  (node-js run "dialog"))
              (ok (focused "Yes"))
              (ok (js browser "~A.matches(':modal')" (node-js run "dialog")) "the dialog stays open")
              (escape)
              (ok (focused "Remove") "the alert alone goes, and the focus is back in the dialog")
              (ok (mounted "dialog"))
              (escape)
              (ok (focused "Edit")))
            (testing "an alert that comes from elsewhere while somebody types in a dialog"
              (press "edit")
              (ok (focused "name"))
              (click-in-run run "tell")
              (ok (focused "OK"))
              (escape)
              (ok (focused "name"))
              (escape)
              (ok (focused "Edit")))
            (testing "an alert stays over a file chooser that comes later"
              (press "ask")
              (ok (focused "Yes"))
              (click-in-run run "pick")
              (ok (js-eventually browser t "~A.matches(':modal')" (node-js run "chooser")))
              (ok (js-eventually browser t "~A.contains(document.activeElement)" (node-js run "alert")))
              (escape)
              (ok (wait-until (lambda () (null (mounted "alert")))))
              (ok (mounted "chooser"))
              (ok (js-eventually browser t "~A.contains(document.activeElement)" (node-js run "chooser")))
              (escape)
              (ok (wait-until (lambda () (null (mounted "chooser"))))))
            (ok (eql (js browser "window.__violations.length") 0) "no CSP violation"))))))

(deftest browser-modal-first-paint-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'surfaces-demo))
        (click-in-run run "ask")
        (with-browser-page (browser backend)
          (ok (js-eventually browser t "~A.matches(':modal')" (node-js run "alert"))
              "a page that opens on an alert shows it as one")
          (ok (js-eventually browser "Yes" +focused-text+))))))
