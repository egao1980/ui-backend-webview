(in-package #:ui-backend-webview/tests)

;;; Every gallery program through the HTTP transport, driven as a page would
;;; drive it, against the headless backend as the reference.

(defun json-array (strings)
  (with-output-to-string (out) (json:encode (coerce strings 'vector) :stream out)))

(defun position-of (key alist)
  (or (position key alist :key #'car :test #'equal)
      (error "~S is not in ~S" key alist)))

(defun fire-as-page (page run reference key-path event arguments)
  "Do one script step the way the page does: change the control, then post what
the static script posts. REFERENCE (the headless run) supplies a node's props
where the wire carries an index. A drop has no page form: it is injected."
  (let ((handle (if key-path (handle-of run key-path) 0))
        (snapshot (hl:ui-snapshot reference)))
    (ecase event
      (:click (fire page handle "click"))
      (:change
       (let ((value (first arguments)))
         (type-into page handle value)
         (fire page handle "change" :value (cond ((eq value t) "true") ((null value) "false") (t value)))))
      (:submit
       (if (equal (attr (page-element page handle) "data-ui-role") "form")
           (fire page handle "submit" :value (form-json page handle))
           (fire page handle "submit" :value (or (attr (control-of (page-element page handle)) "value") ""))))
      (:toggle
       (toggle-details page handle (first arguments))
       (fire page handle "toggle" :value (if (first arguments) "true" "false")))
      (:select
       (fire page handle "select"
             :index (princ-to-string (position-of (first arguments) (snapshot-prop snapshot key-path :tabs)))))
      (:sort (fire page handle "sort" :value (first arguments)))
      (:page (fire page handle "page" :value (princ-to-string (first arguments))))
      (:activate (fire page handle "activate" :index (princ-to-string (first arguments))))
      (:choose (fire page handle "choose" :value (json-array (first arguments))))
      (:cancel (fire page handle "cancel"))
      (:close (fire page handle "close"))
      (:button
       (fire page handle "button"
             :index (princ-to-string (position-of (first arguments) (snapshot-prop snapshot key-path :buttons)))))
      (:resize (fire page handle "resize" :width (princ-to-string (first arguments))
                                         :height (princ-to-string (second arguments))))
      (:focus (fire page handle "focus" :value (if (first arguments) "true" "false")))
      (:drop (within-deadline (apply #'wv:webview-inject run key-path :drop arguments)))
      (:appearance (fire page 0 "app-appearance" :value (string-downcase (first arguments))))
      (:scale (fire page 0 "app-scale" :value (princ-to-string (first arguments))))
      (:shortcut (fire page 0 "shortcut" :value (first arguments))))))

(defun same-tree-p (run reference)
  "True as soon as RUN's agent tree is the reference's (the run's clock is real,
so a timer step is waited for)."
  (let ((expected (ui:ui-tree :run reference)))
    (wait-until (lambda () (equal (agent-tree run) expected)))))

(defun step-reference (reference step)
  (ecase (first step)
    (:fire (apply #'hl:ui-fire reference (rest step))
     (hl:ui-step reference))
    (:advance (hl:ui-advance reference (second step)))))

(defun play-through-page (name)
  "Play NAME's script through a page. => steps that matched, steps."
  (let ((script (gal:gallery-script name))
        (reference (hl:make-headless-ui (gal:gallery-program name) :agent-access :act))
        (matched 0))
    (unwind-protect
         (with-gallery-run (run backend name)
           (with-page (page backend)
             (ok (same-tree-p run reference) "the same tree before the first step")
             (dolist (step script)
               (when (eq (first step) :fire)
                 (destructuring-bind (key-path event &rest arguments) (rest step)
                   (fire-as-page page run reference key-path event arguments)))
               (step-reference reference step)
               (cond ((not (ui:ui-run-live-p reference))
                      ;; the script quit the program: the webview run ends too
                      (when (wait-until (lambda () (not (ui:ui-run-live-p run))))
                        (incf matched))
                      (return))
                     ((and (same-tree-p run reference)
                           (sync-page page run)
                           (page-current-p page))
                      (incf matched))))))
      (when (ui:ui-run-live-p reference) (ui:ui-stop reference)))
    (values matched (length script))))

(deftest gallery-through-http-test
  (let ((total 0) (total-matched 0))
    (dolist (name (gal:gallery-names))
      (testing (format nil "~(~A~)" name)
        (multiple-value-bind (matched steps) (play-through-page name)
          (incf total steps)
          (incf total-matched matched)
          (ok (= matched steps)
              (format nil "~(~A~): ~D of ~D steps give the headless tree and a current page"
                      name matched steps)))))
    (format t "~&gallery through HTTP: ~D of ~D steps~%" total-matched total)
    (ok (= total-matched total))))

(deftest form-submit-test
  (testing "a form posts its fields as one JSON object; the program gets the plist"
    (with-gallery-run (run backend :form)
      (with-page (page backend)
        (flet ((handle (key) (handle-of run (list "main" "profile" key))))
          (type-into page (handle "name") "Ada")
          (fire page (handle "name") "change" :value "Ada")
          (type-into page (handle "age") "36")
          (fire page (handle "age") "change" :value "36")
          (type-into page (handle "news") t)
          (fire page (handle "news") "change" :value "true")
          (type-into page (handle "color") "green")
          (fire page (handle "color") "change" :value "green")
          (ok (sync-page page run))
          (ok (equal (form-json page (handle-of run '("main" "profile")))
                     "{\"name\":\"Ada\",\"age\":\"36\",\"news\":\"on\",\"color\":\"green\"}")
              "the page still shows what was typed")
          (fire page (handle-of run '("main" "profile")) "submit"
                :value (form-json page (handle-of run '("main" "profile"))))
          (ok (wait-until (lambda ()
                            (sync-page page run)
                            (equal (text (path-element page run '("main" "status")))
                                   "Saved Ada, 36, on, green")))))))))
