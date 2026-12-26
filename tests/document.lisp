(in-package #:ui-backend-webview/tests)

;;; The document: bulk first paint, one element per mounted node, roles, names,
;;; the :a11y fields, secrets.

(defun tree-nodes (tree)
  "Every node plist of an agent tree (UI-TREE's value), in tree order."
  (let ((nodes nil))
    (labels ((walk (node)
               (push node nodes)
               (mapc #'walk (getf node :children))))
      (mapc #'walk tree))
    (nreverse nodes)))

(defun agent-tree (run)
  (within-deadline (ui:ui-tree :run run)))

(defun named-p (element name)
  "True when ELEMENT carries NAME: as the aria-label of the element or of its
control, or in its text."
  (let ((control (control-of element)))
    (or (equal (attr element "aria-label") name)
        (and control (equal (attr control "aria-label") name))
        (search name (text element)))))

(deftest first-paint-test
  (dolist (name (gal:gallery-names))
    (testing (format nil "~(~A~): the first commit is one document, not ops" name)
      (with-gallery-run (run backend name)
        (with-page (page backend)
          (ok (eql (page-commit page) 1) "the document is commit 1")
          (ok (eql (wv:webview-backend-commit backend) 1))
          (ok (equal (attr (page-app page) "data-ui-commit") "1"))
          (ok (no-frame-p page) "a stream opened at the document's commit gets no frame")
          (let ((nodes (tree-nodes (agent-tree run))))
            (ok (plusp (length nodes)))
            (ok (every (lambda (node)
                         (page-element page (handle-of run (getf node :path))))
                       nodes)
                "every node of the agent tree has its element, id ui-<handle>")))))))

(deftest roles-and-names-test
  (dolist (name (gal:gallery-names))
    (testing (format nil "~(~A~)" name)
      (with-gallery-run (run backend name)
        (with-page (page backend :stream nil)
          (dolist (node (tree-nodes (agent-tree run)))
            (let ((element (page-element page (handle-of run (getf node :path)))))
              (ok (equal (attr element "data-ui-role") (string-downcase (getf node :role)))
                  (format nil "~S has the role ~(~A~)" (getf node :path) (getf node :role)))
              (when (getf node :name)
                (ok (named-p element (getf node :name))
                    (format nil "~S is named ~S" (getf node :path) (getf node :name)))))))))))

(deftest event-listing-test
  (testing "data-ui-events lists what the node reports; a disabled node lists nothing"
    (with-gallery-run (run backend :counter)
      (with-page (page backend)
        (ok (equal (reported-kinds (path-element page run '("main" "inc"))) '("click")))
        (ok (null (reported-kinds (path-element page run '("main" "dec")))))
        (ok (attr (path-element page run '("main" "dec")) "disabled"))
        (ok (null (reported-kinds (path-element page run '("main" "count")))))
        (ok (eq (fire page (handle-of run '("main" "dec")) "click") :not-reported))
        (fire page (handle-of run '("main" "inc")) "click")
        (ok (next-frame page))
        (ok (equal (reported-kinds (path-element page run '("main" "dec"))) '("click"))
            "enabled by the commit")
        (ok (null (attr (path-element page run '("main" "dec")) "disabled"))))))
  (testing "each handler is listed"
    (with-gallery-run (run backend :form)
      (with-page (page backend :stream nil)
        (ok (equal (reported-kinds (path-element page run '("main" "profile"))) '("submit")))
        (ok (equal (reported-kinds (path-element page run '("main" "profile" "name"))) '("change")))))
    (with-gallery-run (run backend :todo)
      (with-page (page backend :stream nil)
        (ok (equal (sort (reported-kinds (path-element page run '("main" "new"))) #'string<)
                   '("change" "submit")))))
    (with-gallery-run (run backend :browser)
      (with-page (page backend :stream nil)
        (ok (equal (reported-kinds (path-element page run '("main" "tabs"))) '("select")))
        (ok (equal (sort (reported-kinds (path-element page run '("main" "tabs" "people"))) #'string<)
                   '("activate" "page" "sort")))
        (ok (equal (reported-kinds (path-element page run '("main" "more"))) '("toggle")))))))

(deftest aria-test
  (with-webview-run (run backend (make-instance 'a11y-demo))
    (with-page (page backend :stream nil)
      (flet ((element (key) (path-element page run (list "main" key))))
        (testing ":label"
          (ok (equal (attr (element "close") "aria-label") "Close panel"))
          (ok (equal (attr (control-of (element "password")) "type") "password")))
        (testing ":description and :live"
          (ok (equal (attr (element "status") "aria-description") "Progress of the load"))
          (ok (equal (attr (element "status") "aria-live") "polite")))
        (testing ":hidden: in the page, hidden from assistive technology"
          (ok (equal (attr (element "decoration") "aria-hidden") "true"))
          (ok (equal (text (element "decoration")) "decoration")))
        (testing ":merge: one name on the node, the parts hidden"
          (ok (equal (attr (element "row") "aria-label") "Ada 36"))
          (ok (equal (attr (path-element page run '("main" "row" "name")) "aria-hidden") "true"))
          (ok (equal (attr (path-element page run '("main" "row" "age")) "aria-hidden") "true")))
        (testing "no aria attribute where no field asks for one"
          (ok (null (attr (element "more") "aria-label")))
          (ok (null (attr (element "more") "aria-hidden")))
          (ok (null (attr (element "length") "aria-live"))))))))

(deftest unlabelled-test
  (with-gallery-run (run backend :unlabelled)
    (with-page (page backend :stream nil)
      (let ((plot (path-element page run '("main" "named-canvas")))
            (search-box (path-element page run '("main" "labelled-by-a11y"))))
        (ok (equal (attr plot "aria-label") "Plot"))
        (ok (equal (attr plot "role") "img") "a drawing view is an image placeholder until U4")
        (ok (equal (attr (control-of search-box) "aria-label") "Search"))))))

(defun anywhere-p (string page)
  "True when STRING is in the page's copy, in any frame read, or in a fresh document."
  (or (search string (outer-html (page-app page)))
      (some (lambda (frame) (search string (or (third frame) ""))) (page-frames page))
      (multiple-value-bind (status body)
          (request (page-client page) :get (wv:webview-backend-url (page-backend page)))
        (declare (ignore status))
        (search string body))))

(deftest secret-test
  (with-webview-run (run backend (make-instance 'a11y-demo))
    (with-page (page backend)
      (let ((password (handle-of run '("main" "password"))))
        (testing "a user's value reaches the program and is never sent back"
          (ok (eql (fire page password "change" :value "hunter2") 204))
          (ok (next-frame page))
          (ok (equal (text (path-element page run '("main" "length"))) "7 chars"))
          (ok (not (anywhere-p "hunter2" page))))
        (testing "an agent's value reaches the program and is never sent to the page"
          (within-deadline (ui:ui-act '("main" "password") :change :value "correct horse" :run run))
          (ok (sync-page page run))
          (ok (equal (text (path-element page run '("main" "length"))) "13 chars"))
          (ok (not (anywhere-p "correct horse" page))))
        (testing "the agent tree redacts it"
          (ok (eq (getf (within-deadline (ui:ui-tree :run run :root '("main" "password"))) :value)
                  :redacted)))))))

(defparameter +secret-texts+
  '("hunter2" "4711" "1999-12-31" "open sesame" "swordfish" "xyzzy" "plugh")
  "What the nodes of SECRETS-DEMO hold.")

(deftest secret-of-every-kind-test
  ;; #17: searched in the page, in every frame and in a fresh document
  (with-webview-run (run backend (make-instance 'secrets-demo))
    (with-page (page backend)
      (flet ((element (key) (path-element page run (list "main" key)))
             (leaks () (remove-if-not (lambda (text) (anywhere-p text page)) +secret-texts+)))
        (testing "the first paint"
          (ok (null (leaks)))
          (dolist (key '("p" "n" "d"))
            (ok (equal (attr (control-of (element key)) "type") "password")))
          (ok (equal (attr (control-of (element "a")) "data-ui-secret") ""))
          (ok (null (attr (control-of (element "open")) "data-ui-secret")))
          (ok (notany (lambda (option) (attr option "selected")) (tagged (element "s") "option"))
              "no option is marked as the chosen one")
          (ok (equal (text (element "b")) "********"))
          (ok (equal (text (element "c")) "********"))
          (ok (equal (attr (element "row") "aria-label") "named end")
              "a merged name leaves the secret text out"))
        (testing "a node mounted later comes in a frame"
          (fire page (handle-of run '("main" "next")) "click")
          (ok (next-frame page))
          (ok (search "********" (text (element "alert"))))
          (ok (null (leaks))))
        (testing "typed by the person, set by an agent"
          (loop for (key typed set) in '(("p" "typed-one" "agent-one") ("n" "1234567" "7654321")
                                         ("a" "typed-two" "agent-two"))
                do (ok (eql (fire page (handle-of run (list "main" key)) "change" :value typed) 204))
                   (within-deadline (ui:ui-act (list "main" key) :change :value set :run run))
                   (ok (sync-page page run))
                   (ok (not (anywhere-p typed page)))
                   (ok (not (anywhere-p set page)))))))))

(deftest secret-container-test
  ;; #19: in the page, in every frame after the move and in a fresh document
  (with-webview-run (run backend (make-instance 'vault-demo))
    (with-page (page backend)
      (flet ((element (name)
               (path-element page run (list "main" "vault" "inner" (ui:run-key name))))
             (press (key)
               (setf (page-frames page) '())
               (fire page (handle-of run (list "main" key)) "click")
               (ok (sync-page page run) key)))
        (ok (anywhere-p "zanzibar" page) "in clear before the move")
        (press "hide")
        (ok (not (anywhere-p "zanzibar" page)) "moved two levels below a secret container")
        (ok (equal (text (element "text")) "********"))
        (ok (equal (text (element "button")) "********"))
        (testing "a field is like one that is marked itself"
          (ok (equal (attr (control-of (element "input")) "type") "password"))
          (ok (equal (attr (control-of (element "area")) "data-ui-secret") ""))
          (ok (search "Caption" (text (element "input"))) "with its caption")
          (ok (= 2 (length (tagged (element "select") "option"))) "and its options")
          (ok (notany (lambda (option) (attr option "selected"))
                      (tagged (element "select") "option")))
          (ok (null (attr (control-of (element "check")) "checked"))))
        (testing "the choice is not told"
          (ok (notany (lambda (tab) (equal (attr tab "aria-selected") "true"))
                      (tagged (element "tabs") "button"))))
        (testing "typed and set there"
          (let ((key (list "main" "vault" "inner" (ui:run-key "input"))))
            (ok (eql (fire page (handle-of run key) "change" :value "typed-one") 204))
            (within-deadline (ui:ui-act key :change :value "agent-one" :run run))
            (ok (sync-page page run))
            (ok (not (anywhere-p "typed-one" page)))
            (ok (not (anywhere-p "agent-one" page)))))
        (press "unmark")
        (ok (equal (text (element "text")) "zanzibar") "the mark goes")
        (press "hide")
        (ok (not (anywhere-p "zanzibar" page)) "the mark comes back, on a container")))))

(deftest no-picture-of-a-secret-test
  ;; a picture shows the whole window: captions, and how many marks a field has
  (with-webview-run (run backend (make-instance 'vault-demo))
    (let ((unmark (handle-of run '("main" "unmark"))))
      (flet ((refusal ()
               (on-ui run (lambda ()
                            (handler-case (progn (ui:backend-capture backend 1) nil)
                              (ui:ui-not-actionable (c) (ui:ui-error-reason c)))))))
        (ok (eq :secret (refusal)))
        (on-ui run (lambda () (ui:ui-dispatch run unmark :click)))
        (ok (wait-until (lambda () (eq :unsupported (refusal)))) "a :browser has no picture")))))
