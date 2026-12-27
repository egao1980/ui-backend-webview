(in-package #:ui-backend-webview/tests)

;;; An alert that asks something else begins at its first button, and what came before its
;;; question was on the page does not answer it (#41). One alert with one key, as a program
;;; without a key for each question has it.

(defclass asking ()
  ()
  (:documentation "The model is a plist: :NUMBER, the question asked, :LOG, the answers as
(NUMBER ANSWER), the last first, and :STATUS, a text beside the question. The questions from the
third on have the same words. Closing one is noted, and it stays."))

(defmethod ui:ui-init ((p asking))
  (list :number 1 :log '() :status ""))

(defmethod ui:ui-update ((p asking) model message)
  (destructuring-bind (&key number log status) model
    (destructuring-bind (kind &optional value) message
      (flet ((model (&key (number number) (log log) (status status))
               (list :number number :log log :status status)))
        (ecase kind
          (:answer (sleep 0.05)          ; a program takes its time
           (model :number (1+ number) :log (cons (list number value) log)))
          (:close (model :log (cons (list number :close) log)))
          (:next (model :number (1+ number)))
          (:status (model :status value)))))))

(defmethod ui:ui-view ((p asking) model)
  (list (ui:window (list (ui:text (getf model :status) :key "status")
                         (ui:alert (format nil "Remove ~A?" (if (eql 4 (getf model :number)) 3 (getf model :number)))
                                   :key "alert" :title "Remove?"
                                   ;; fresh and equal at each redraw
                                   :buttons (list (cons "No" (list :answer :no))
                                                  (cons "Yes" (list :answer :yes)))
                                   :on-close (list :close)))
                   :key "main" :title "Asking")))

(defun answers (run)
  (reverse (getf (within-deadline (ui:ui-call (lambda () (ui:ui-model run)) :run run :wait t)) :log)))

(defun answered-p (run expected)
  "True as soon as the answers of RUN are EXPECTED, and when they still are a while later."
  (and (wait-until (lambda () (equal expected (answers run))))
       (progn (sleep 0.3) (equal expected (answers run)))))

(deftest an-old-press-is-no-answer
  (with-webview-run (run backend (make-instance 'asking))
    (with-page (page backend)
      (let ((alert (handle-of run '("main" "alert"))))
        (testing "two reports of a page that shows the first question"
          (post-event page alert "button" :index "1")
          (post-event page alert "button" :index "1")
          (ok (answered-p run '((1 :yes)))))
        (testing "a page that has not seen the next question, which another one asked for"
          (ok (sync-page page run))
          (ui:ui-send '(:next) run)
          (ok (wait-until (lambda () (eql 3 (getf (on-ui run (lambda () (ui:ui-model run))) :number)))))
          (post-event page alert "button" :index "1")
          (post-event page alert "close")
          (ok (answered-p run '((1 :yes)))))
        (testing "the next one has the same words"
          (ok (sync-page page run))
          (post-event page alert "button" :index "1")
          (post-event page alert "button" :index "1")
          (ok (answered-p run '((1 :yes) (3 :yes)))))
        (testing "the program keeps the question: it can be answered again"
          (ok (sync-page page run))
          (post-event page alert "close")
          (post-event page alert "button" :index "1")
          (ok (answered-p run '((1 :yes) (3 :yes) (4 :close))))
          (ok (sync-page page run))
          (post-event page alert "button" :index "0")
          (ok (answered-p run '((1 :yes) (3 :yes) (4 :close) (4 :no)))))))))

(defun press-enter (browser)
  (dolist (type '("keyDown" "keyUp"))
    (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                            (list* :type type :key "Enter" :code "Enter"
                                   :windows-virtual-key-code 13
                                   (when (string= type "keyDown") (list :text (string #\Return)))))))

(deftest browser-question-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'asking))
        (with-browser-page (browser backend)
          (labels ((focused (expected) (js-eventually browser expected +focused-text+))
                   (tab () (press-key browser "Tab" 9))
                   (shows (text)
                     (prog1 (js-eventually browser t "~A.textContent.includes('~A')"
                                           (node-js run "alert") text)
                       (sleep 0.1)))
                   (status (text)
                     (ui:ui-send (list :status text) run)
                     (js-eventually browser text "~A.textContent" (node-js run "status"))))
            (testing "another question begins at the first button"
              (ok (focused "No"))
              (sleep 0.1)
              (tab)
              (ok (focused "Yes"))
              (ok (status "one"))
              (ok (status "two"))
              (sleep 0.1)
              (ok (focused "Yes") "a redraw leaves the choice")
              (press-enter browser)
              (ok (shows "Remove 2?"))
              (ok (focused "No")))
            (testing "also when somebody else answered"
              (tab)
              (ok (focused "Yes"))
              (within-deadline (ui:ui-act '("main" "alert") :dismiss :value "No" :run run))
              (ok (shows "Remove 3?"))
              (ok (focused "No")))
            (testing "also when the next one has the same words"
              (tab)
              (ok (focused "Yes"))
              (press-enter browser)
              (press-enter browser)
              (ok (answered-p run '((1 :yes) (2 :no) (3 :yes))) "Enter twice is one answer")
              (ok (focused "No"))
              (tab)
              (ok (focused "Yes"))
              (within-deadline (ui:ui-act '("main" "alert") :dismiss :value "No" :run run))
              (ok (focused "No")))
            (testing "what was pressed while the page was busy drawing the question"
              (sleep 0.1)
              (let ((before (answers run)))
                (js browser "document.addEventListener('htmx:sseMessage', function () { var end = performance.now() + 700; while (performance.now() < end) {} }, { once: true }), true")
                (ui:ui-send '(:next) run)
                (sleep 0.2)
                (press-enter browser)
                (ok (answered-p run before) "does not answer it")
                (press-enter browser)
                (ok (answered-p run (append before '((6 :no)))) "and one after it does")))
            (testing "Enter held down"
              (sleep 0.1)
              (let ((before (answers run)))
                (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                                        (list :type "keyDown" :key "Enter" :code "Enter" :auto-repeat t
                                              :windows-virtual-key-code 13 :text (string #\Return)))
                (ok (answered-p run before) "answers no question")))
            (ok (eql 0 (js browser "window.__violations.length")) "no CSP violation"))))))
