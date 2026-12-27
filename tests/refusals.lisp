(in-package #:ui-backend-webview/tests)

;;; What a page may not do with the kinds of the wider vocabulary: pick, search,
;;; range, open and drop. The requests are posted as a hostile page would, past
;;; what the static script checks. A well-formed one that names what it must not is
;;; dropped (204, no message, no commit); a malformed one is a 400; the run goes on.

(defun post-raw (page handle kind &rest fields)
  "POST-EVENT, => the status and the body of the answer."
  (request (page-client page) :post (page-event-url page)
           :headers '(("HX-Request" . "true"))
           :form-data (list* (cons "handle" (princ-to-string handle)) (cons "event" kind)
                             (cons "commit" (princ-to-string (page-commit page)))
                             (loop for (name value) on fields by #'cddr
                                   collect (cons (string-downcase name) value)))))

(defun handles-json (handles)
  (format nil "[~{~D~^,~}]" handles))

(defmacro refused ((run page) &body posts)
  "Each of POSTS (description form) answers 204 and tells the program nothing."
  `(let ((before (model-value ,run :log))
         (commit (page-commit ,page)))
     ,@(loop for (description form) in posts
             collect `(ok (eql 204 ,form) ,description))
     ;; an event that is taken comes after them all
     (ok (eql 204 (post-event ,page (demo-handle ,run "here") "click")))
     (ok (message-arrives ,run '(:here)))
     (ok (equal before (rest (model-value ,run :log))) "the program heard of none")
     (sync-page ,page ,run)
     (ok (eql commit (page-commit ,page)) "and the page shows no change")))

(deftest refused-pick-test
  (with-vocabulary-page (run page)
    (let ((files (demo-handle run "files"))
          (mail (demo-handle run "mail"))
          (a (demo-handle run "files" "a"))
          (b (demo-handle run "files" "b"))
          (c (demo-handle run "files" "c"))
          (archive (demo-handle run "mail" "archive")))
      (flet ((pick (list rows &optional (mode "set"))
               (post-event page list "pick" :value (handles-json rows) :mode mode)))
        (refused (run page)
          ("a row that is not mounted" (pick files '(9999)))
          ("a row of another list" (pick files (list archive)))
          ("a node that is no row" (pick files (list (demo-handle run "more"))))
          ("the list itself" (pick files (list files)))
          ("the application" (pick files '(0)))
          ("a disabled row" (pick files (list c)))
          ("a disabled row among others" (pick files (list a b c)))
          ("a row twice" (pick files (list a a) "toggle"))
          ("two rows where one can be selected" (pick mail (list archive (demo-handle run "mail" "inbox"))))
          ("a toggle where one can be selected" (pick mail (list archive) "toggle"))
          ("a table row that is not there" (pick (demo-handle run "rows") '(3)))
          ("two rows of a combobox" (pick (demo-handle run "fruit")
                                          (list (demo-handle run "fruit" "apple") (demo-handle run "fruit" "pear"))))
          ("no row of a combobox" (pick (demo-handle run "fruit") '()))
          ("a toggle in a combobox" (pick (demo-handle run "fruit") (list (demo-handle run "fruit" "pear")) "toggle"))
          ("a disabled option of a combobox" (pick (demo-handle run "fruit") (list (demo-handle run "fruit" "plum"))))
          ("a pick on a node that has no rows" (pick (demo-handle run "more") (list a)))
          ("the activation of a disabled row"
           (post-event page files "activate" :index (princ-to-string c)))
          ("the activation of what is no row"
           (post-event page files "activate" :index (princ-to-string (demo-handle run "more")))))
        (testing "a row in a closed item"
          (put-model run :mail-rows 3)
          (sync-page page run)
          (refused (run page)
            ("its mail" (pick mail (list (demo-handle run "mail" "inbox" "mail-1"))))))
        (testing "a disabled list, a disabled item, a read-only combobox"
          (put-model run :off '("files" "archive" "fruit"))
          (sync-page page run)
          (refused (run page)
            ("the list" (pick files (list a)))
            ("the item" (pick mail (list archive)))
            ("the combobox" (pick (demo-handle run "fruit") (list (demo-handle run "fruit" "pear"))))
            ("its text" (post-event page (demo-handle run "fruit") "search" :value "pe"))))))))

(deftest refused-open-test
  (with-vocabulary-page (run page)
    (flet ((open-at (menu node) (post-event page menu "open" :value (princ-to-string node))))
      (let ((ctx (demo-handle run "ctx")))
        (refused (run page)
          ("at a node that is not mounted" (open-at ctx 9999))
          ("at a node that has no menu" (open-at ctx (demo-handle run "files")))
          ("at the application" (open-at ctx 0))
          ("at the menu itself" (open-at ctx ctx))
          ("of what is no menu" (open-at (demo-handle run "files") (demo-handle run "more"))))
        (put-model run :off '("more"))
        (sync-page page run)
        (refused (run page)
          ("at a disabled node" (open-at ctx (demo-handle run "more"))))))))

(deftest refused-range-test
  (with-vocabulary-page (run page)
    (let ((lines (demo-handle run "lines")))
      (flet ((ask (handle start count)
               (post-event page handle "range" :start (princ-to-string start) :count (princ-to-string count))))
        (refused (run page)
          ("past the end" (ask lines 5000 10))
          ("no rows" (ask lines 0 0))
          ("of a node that has none to give" (ask (demo-handle run "files") 0 10)))
        (ask lines 4990 100)
        (ok (message-arrives run '(:lines 4990 10)) "cut at the end")
        (ask lines 0 999999999)
        (ok (message-arrives run '(:lines 0 1000)) "never more than a thousand rows at once")
        (put-model run :off '("lines"))
        (sync-page page run)
        (refused (run page) ("of a disabled node" (ask lines 20 10)))))))

(deftest refused-drop-test
  (with-vocabulary-page (run page)
    (let ((a (demo-handle run "files" "a"))
          (archive (demo-path "mail" "archive"))
          (inbox (demo-path "mail" "inbox")))
      (put-model run :mail-rows 3)
      (put-model run :open t)
      (sync-page page run)
      (let ((mail-1 (demo-handle run "mail" "inbox" "mail-1")))
        (refused (run page)
          ("of a node that cannot be dragged" (fire-drop page run archive (demo-handle run "more")))
          ("of a node that is not mounted" (fire-drop page run archive 9999))
          ("of a disabled node" (fire-drop page run archive (demo-handle run "files" "c")))
          ("of a node on itself" (fire-drop page run archive (handle-of run archive)))
          ("before nothing" (fire-drop page run archive a :position "before"))
          ("beside a child of another node" (fire-drop page run archive a :position "after" :child mail-1))
          ("beside a child that is not mounted" (fire-drop page run inbox a :position "after" :child 9999))
          ("beside a node further down" (fire-drop page run inbox a :position "after" :child a))
          ("on a node that takes none"
           (post-event page (demo-handle run "files") "drop"
                       :value (princ-to-string a) :position "on" :child "0")))
        (put-model run :off '("archive"))
        (sync-page page run)
        (refused (run page)
          ("on a disabled node"
           (post-event page (handle-of run archive) "drop"
                       :value (princ-to-string a) :position "on" :child "0")))))))

;;; ---- rules of the program ----

(defun call-with-ruled-run (rules function)
  "Call FUNCTION with a run of VOCABULARY-DEMO that has the event RULES besides the
default ones, a page on it, and a function that gives the operations its backend
warned of."
  (let* ((backend (wv:make-webview-backend :mode :browser :open nil))
         (name (format nil "webview-rules-~D" (incf *run-counter*)))
         (warned '())
         (thread (bt:make-thread
                  (lambda ()
                    (handler-case
                        (handler-bind ((ui:ui-backend-warning
                                         (lambda (c)
                                           (push (ui:ui-error-operation c) warned)
                                           (muffle-warning c))))
                          (ui:run-ui (make-instance 'vocabulary-demo)
                                     :backend backend :name name :agent-access :act
                                     :event-rules (append (ui:ui-event-rules) rules)))
                      (error (e) (format t "~&the run failed: ~A~%" e))))
                  :name name)))
    (ok (wait-until (lambda () (and (ui:find-ui-run name) (wv:webview-backend-url backend)))))
    (let ((run (ui:find-ui-run name)))
      (unwind-protect
           (with-page (page backend)
             (funcall function run page (lambda () warned)))
        (ui:ui-stop run)
        (ok (wait-until (lambda () (not (bt:thread-alive-p thread)))))))))

(deftest program-rules-test
  (testing "a program that wants busy nodes to refuse says so in a rule"
    (call-with-ruled-run
     '((logic-protocol:rule (:refused ?e 45 :busy) :- (:event ?e ?v ?h ?n ?c) (:busy ?h)))
     (lambda (run page warned)
       (declare (ignore warned))
       (fire-rows page run (demo-path "files") '(("a")) "set")
       (ok (message-arrives run '(:set :files ("a"))))
       (put-model run :busy t)
       (sync-page page run)
       (let ((log (model-value run :log)))
         (ok (eql 204 (fire-rows page run (demo-path "files") '(("b")) "set")))
         (post-event page (demo-handle run "here") "click")
         (ok (message-arrives run '(:here)))
         (ok (equal log (rest (model-value run :log)))))
       (sync-page page run)
       (ok (has (path-element page run (demo-path "files" "a")) "aria-selected" "true")
           "the page goes back to what is selected")
       (ok (has (path-element page run (demo-path "files" "b")) "aria-selected" "false")))))
  (testing "rules about what may be dropped where"
    (call-with-ruled-run
     ;; nothing onto the folder that is dragged itself, and no file named a
     '((logic-protocol:rule (:refused ?e 45 :locked) :-
                            (:event ?e ?v ?h :drop ?c) (:drop ?e ?s ?p) (:busy ?s)))
     (lambda (run page warned)
       (let ((archive (demo-path "mail" "archive"))
             (a (demo-handle run "files" "a")))
         (ok (eql 204 (fire-drop page run archive a)))
         (ok (message-arrives run '(:dropped (:file "a") :on nil)) "a drop no rule is against")
         (put-model run :held '("b"))
         (sync-page page run)
         (refused (run page)
           ("a drop a rule is against" (fire-drop page run archive (demo-handle run "files" "b"))))
         (ok (eql 204 (fire-drop page run archive a)))
         (ok (message-arrives run '(:dropped (:file "a") :on nil)) "the rule looks at the source")
         (testing "a source that is gone"
           (put-model run :gone '("a"))
           (let ((log (model-value run :log)))
             (ok (eql 204 (fire-drop page run archive a)) "the page does not know it yet")
             (post-event page (demo-handle run "here") "click")
             (ok (message-arrives run '(:here)))
             (ok (equal log (rest (model-value run :log))) "the program gets no drop"))
           (sync-page page run)
           (refused (run page) ("the page knows" (fire-drop page run archive a))))
         (testing "a node no page was sent"
           (refused (run page)
             ("a handle never given" (fire-drop page run archive 9999))
             ("the application" (fire-drop page run archive 0))))
         (ok (null (funcall warned)) "nothing to warn of"))))))

;;; ---- malformed requests ----

(defparameter +typed+ "qwertz-secret" "A text no answer and no log may have.")

(defun set-error-output (stream)
  "Make STREAM the *ERROR-OUTPUT* of every thread that binds none: a binding here is
not seen by the server's and the run's threads. => the stream before."
  (bt:join-thread (bt:make-thread (lambda () (shiftf *error-output* stream)))))

(deftest malformed-event-test
  (let ((log (make-string-output-stream)))
    (let ((stderr (set-error-output log)))
      (unwind-protect
           (with-vocabulary-page (run page :secret t)
             (let ((files (demo-handle run "files"))
                   (lines (demo-handle run "lines"))
                   (archive (demo-handle run "mail" "archive"))
                   (before (model-value run :log)))
               (loop for (handle kind . fields) in
                     `((,files "pick" :value ,+typed+ :mode "set")
                       (,files "pick" :value "7" :mode "set")
                       (,files "pick" :value ,(format nil "~S" +typed+) :mode "set")
                       (,files "pick" :value ,(format nil "[~S]" +typed+) :mode "set")
                       (,files "pick" :value "[-1]" :mode "set")
                       (,files "pick" :value "[1.5]" :mode "set")
                       (,files "pick" :value "[[1]]" :mode "set")
                       (,files "pick" :value "{}" :mode "set")
                       (,files "pick" :value "[" :mode "set")
                       (,files "pick" :value "[1]" :mode ,+typed+)
                       (,files "pick" :value "[1]")
                       (,files "pick" :value "[1]" :mode "set" :child "1")
                       (,files "search")
                       (,files "search" :value ,+typed+ :index "1")
                       (,lines "range" :start "-1" :count "1")
                       (,lines "range" :start "1" :count ,+typed+)
                       (,lines "range" :start "1" :count "99999999999999999999")
                       (,(demo-handle run "ctx") "open" :value ,+typed+)
                       (,archive "drop" :value ,+typed+ :position "on" :child "0")
                       (,archive "drop" :value "1" :position ,+typed+ :child "0")
                       (,archive "drop" :value "1" :position "on" :child ,+typed+)
                       (0 "pick" :value "[1]" :mode "set")
                       (,+typed+ "pick" :value "[1]" :mode "set")
                       (,files ,+typed+ :value "1"))
                     do (multiple-value-bind (status body) (apply #'post-raw page handle kind fields)
                          (ok (and (eql 400 status) (not (search +typed+ body)))
                              (format nil "~A ~S" kind fields))))
               (testing "nor does a drop or a refusal of a text"
                 (ok (eql 204 (post-event page files "search" :value +typed+)))
                 (ok (eql 204 (post-event page (demo-handle run "fruit") "search" :value +typed+))))
               (ok (wait-until (lambda () (equal (list :set :fruit +typed+) (last-message run))))
                   "the run is alive and takes what is right")
               (ok (equal before (cddr (model-value run :log))))
               (sync-page page run)
               (ok (not (search +typed+ (outer-html (page-app page)))) "a secret text is not in the page")))
        (set-error-output stderr)))
    (let ((log (get-output-stream-string log)))
      (ok (not (search +typed+ log)) "no log line repeats it")
      (ok (not (search "zanzibar" log))))))
