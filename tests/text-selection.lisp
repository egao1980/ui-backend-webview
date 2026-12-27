(in-package #:ui-backend-webview/tests)

;;; The caret and the selection of text fields for agents (#22): what the page
;;; tells, what it is asked, and (opt-in, as tests/browser.lisp) the cases of
;;; ui-protocol's text-selection-test in a real engine.

(defparameter +clef+ (string (code-char #x1D11E))
  "One character outside the BMP: two UTF-16 units.")

(defclass text-demo ()
  ((model :initarg :model :initform '() :reader demo-model))
  (:documentation "The model is a plist; :LOG has the messages, newest first."))

(defmethod ui:ui-init ((p text-demo)) (demo-model p))

(defmethod ui:ui-update ((p text-demo) model message)
  (let ((model (list* :log (cons message (getf model :log)) model)))
    (case (first message)
      (:typed (list* :value (second message) model))
      (:put (append (rest message) model))
      (t model))))

(defmethod ui:ui-view ((p text-demo) model)
  (destructuring-bind (&key (value "ab") secret read-only upcase (count 0) &allow-other-keys) model
    (ui:window (list (ui:text-input "x" :label "X" :key "x" :on-change '(:typed)
                                        :value (if upcase (string-upcase value) value)
                                        :read-only read-only
                                        :a11y (and secret '(:secret t)))
                     (ui:textarea "n" :label "N" :key "n" :initial-value (format nil "one~%two"))
                     (ui:text-input "q" :label "Q" :key "q" :value "quiet")
                     (ui:number-input "i" :label "I" :key "i" :value 12 :on-change '(:number))
                     (ui:text (format nil "~D" count) :key "count"))
               :title (format nil "Text ~D" count) :key "w")))

(defun field-shows (run &optional (key "x"))
  "=> (value caret selection) as an agent reads them."
  (let ((node (within-deadline (ui:ui-tree :run run :root (list "w" key)))))
    (list (getf node :value) (getf node :caret :none) (getf node :selection :none))))

(defun field-actions (run &optional (key "x"))
  (getf (within-deadline (ui:ui-tree :run run :root (list "w" key))) :actions))

(defun shows-eventually (run expected &optional (key "x"))
  (or (wait-until (lambda () (equal expected (field-shows run key))))
      (progn (format t "~&~A shows ~S~%" key (field-shows run key)) nil)))

(defun typed-messages (run)
  "The messages of the program, oldest first."
  (reverse (getf (on-ui run (lambda () (ui:ui-model run))) :log)))

(defun model-value-of (run)
  (getf (on-ui run (lambda () (ui:ui-model run))) :value))

(defun put-text-model (run &rest plist)
  "The program changes its model."
  (on-ui run (lambda () (ui:ui-send (cons :put plist) run))))

(defun text-act (run action &optional value (key "x") &rest options)
  (within-deadline (apply #'ui:ui-act (list "w" key) action :value value :run run options)))

(defun act-refusal (run action &optional value (key "x") &rest options)
  "=> the reason and the condition of the refusal of ACTION, or NIL."
  (handler-case (progn (apply #'text-act run action value key options) nil)
    (ui:ui-not-actionable (c) (values (ui:ui-error-reason c) c))))

(defmacro with-text-run ((run backend &rest model) &body body)
  `(with-webview-run (,run ,backend (make-instance 'text-demo :model (list ,@model)))
     ,@body))

;;; ---- what a page tells and is asked, without a browser ----

(defun tell-texts (page fields &rest more)
  "POST what the static script tells of its text FIELDS, lists of the handle, the
text, and the anchor and the caret in UTF-16 units. MORE: names and values. => the status."
  (values (request (page-client page) :post (page-text-url page)
                   :headers '(("HX-Request" . "true"))
                   :form-data (append `(("page" . ,(page-number page))
                                        ("commit" . ,(princ-to-string (page-commit page)))
                                        ("fields" . ,(if (stringp fields)
                                                         fields
                                                         (json:encode (map 'vector (lambda (f) (coerce f 'vector)) fields)))))
                                      (loop for (name value) on more by #'cddr
                                            collect (cons (string-downcase name) value))))))

(defun next-question (page)
  "The next thing PAGE is asked to do with a text field, a list, or NIL."
  (loop for event = (next-event page)
        while event
        when (equal (first event) "text")
          return (coerce (json:decode (third event)) 'list)))

(defun call-while-answering (page answer function)
  "FUNCTION, while another thread gives ANSWER the question PAGE gets, a list."
  (let ((thread (bt:make-thread (lambda () (funcall answer (next-question page))))))
    (multiple-value-prog1 (funcall function)
      (bt:join-thread thread))))

(deftest a-page-tells-the-caret-test
  (with-text-run (run backend :value (concatenate 'string "a" +clef+ "b"))
    (with-page (page backend)
      (let ((x (handle-of run '("w" "x")))
            (text (concatenate 'string "a" +clef+ "b")))
        (ok (getf (ui:backend-capabilities backend) :text-selection))
        (ok (eq :none (second (field-shows run))) "before a page told: not known")
        (ok (null (intersection '(:select-text :insert-text) (field-actions run))))
        (ok (eql 204 (tell-texts page `((,x ,text 4 4)))))
        (ok (shows-eventually run (list text 3 :none)) "characters, not UTF-16 units")
        (ok (equal '(:change :focus :select-text :insert-text) (field-actions run)))
        (tell-texts page `((,x ,text 3 1)))
        (ok (shows-eventually run (list text 1 '(2 1))) "the anchor first, then the caret")
        (testing "what the page showed before a newer value"
          (let ((commit (page-commit page)))
            (put-text-model run :value "new")
            (ok (shows-eventually run '("new" 1 (2 1))) "held to the places it had")
            (setf (page-commit page) commit)
            (tell-texts page `((,x ,text 0 0)))
            (ok (equal '("new" 1 (2 1)) (progn (tell-texts page '()) (field-shows run))) "is not taken")))
        (testing "a page that has gone knows nothing"
          (close-page page)
          (put-text-model run :count 1)
          (ok (wait-until (lambda () (eq :none (second (field-shows run)))) :timeout 20)))))))

(deftest a-page-is-asked-test
  (with-text-run (run backend :value (concatenate 'string +clef+ "bc"))
    (with-page (page backend)
      (let ((x (handle-of run '("w" "x")))
            (text (concatenate 'string +clef+ "bc"))
            (asked nil))
        (tell-texts page `((,x ,text 0 0)))
        (shows-eventually run (list text 0 :none))
        (testing "a selection"
          (call-while-answering
           page (lambda (question)
                  (setf asked question)
                  (tell-texts page `((,x ,text 4 2)) :answer (princ-to-string (first question)) :action "select"))
           (lambda () (text-act run :select-text '(3 1))))
          (ok (equal (list "select" x 4 2) (rest asked)) "in UTF-16 units")
          (ok (equal (list text 1 '(3 1)) (field-shows run)))
          (ok (null (typed-messages run)) "no event"))
        (testing "an insert, and a letter that was on its way"
          (let ((after (concatenate 'string +clef+ "P-c")))
            (call-while-answering
             page (lambda (question)
                    (setf asked question)
                    (post-event page x "change" :value (concatenate 'string +clef+ "Pc"))
                    (tell-texts page `((,x ,after 4 4)) :answer (princ-to-string (first question)) :action "insert"))
             (lambda () (text-act run :insert-text "-")))
            (ok (equal (list "insert" x "-") (rest asked)))
            (ok (equal after (model-value-of run)) "the text of the page, with the letter")
            (ok (equal (list after 3 :none) (field-shows run)))
            (ok (equal `((:typed ,after)) (typed-messages run)) "the older text does not come after it")))
        (testing "a page that does not do it"
          (ok (eq :composing
                  (call-while-answering
                   page (lambda (question)
                          (tell-texts page '() :answer (princ-to-string (first question)) :action "insert"))
                   (lambda () (act-refusal run :insert-text "-")))))
          (ok (= 1 (length (typed-messages run)))))
        (testing "a page that does not answer in time"
          (ok (eq :unanswered (act-refusal run :insert-text "-")))
          (ok (= 1 (length (typed-messages run))))
          (let ((question (next-question page)))
            (tell-texts page `((,x "late" 4 4)) :answer (princ-to-string (first question)) :action "insert")
            (ok (wait-until (lambda () (equal "late" (model-value-of run))))
                "what it did all the same reaches the program")))))))

(deftest malformed-text-report-test
  (with-text-run (run backend)
    (with-page (page backend)
      (let ((x (handle-of run '("w" "x"))))
        (dolist (fields (list "" "{}" "[1]" "[[1]]" (format nil "[[~D,\"ab\",0,3]]" x) (format nil "[[~D,\"ab\",-1,0]]" x)
                              (format nil "[[~D,7,0,0]]" x)))
          (ok (eql 400 (tell-texts page fields)) fields))
        (ok (eql 400 (tell-texts page '() :answer "x" :action "insert")))
        (ok (eql 400 (tell-texts page '() :answer "1" :action "delete")))
        (testing "what is no text field, or not mounted, is left out"
          (ok (eql 204 (tell-texts page `((,(handle-of run '("w" "count")) "0" 0 0) (98765 "0" 0 0)))))
          (ok (equal '("ab" :none :none) (field-shows run))))
        (testing "a page nobody was given"
          (setf (page-number page) "77")
          (tell-texts page `((,x "ab" 1 1)))
          (on-ui run (constantly nil))
          (ok (equal '("ab" :none :none) (field-shows run))))))))

;;; ---- in a browser ----

(defmacro with-text-browser ((run browser &rest model) &body body)
  `(call-with-vocabulary-browser (lambda (,run ,browser)
                                   (declare (ignorable ,browser))
                                   (ok (wait-until (lambda () (integerp (second (field-shows ,run))))) "the page told")
                                   ,@body)
                                 (make-instance 'text-demo :model (list ,@model))))

(defun control (run key)
  "The JavaScript for the control of the field KEY."
  (format nil "document.querySelector('#ui-~D input, #ui-~:*~D textarea')" (handle-of run (list "w" key))))

(defun person-selects (browser run key anchor caret)
  "The person goes to the field KEY and selects, in UTF-16 units."
  (let ((control (control run key)))
    (js browser "~A.focus(), ~A.setSelectionRange(~D, ~D, '~A'), true" control control
        (min anchor caret) (max anchor caret) (if (< caret anchor) "backward" "forward"))))

(defun page-selection (browser run key)
  "=> \"START END DIRECTION\" of the field KEY in the page."
  (js browser "(function (e) { return [e.selectionStart, e.selectionEnd, e.selectionDirection].join(' '); })(~A)"
      (control run key)))

(defun type-text (browser text)
  (loop for character across text
        do (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                                   (list :type "keyDown" :key (string character) :text (string character)))
           (stack-browser:cdp-call browser "Input.dispatchKeyEvent"
                                   (list :type "keyUp" :key (string character)))))

(defun page-text (browser run &optional (key "x"))
  (js browser "~A.value" (control run key)))

(deftest browser-caret-test
  (with-text-browser (run browser)
    (person-selects browser run "x" 1 1)
    (ok (shows-eventually run '("ab" 1 :none)))
    (person-selects browser run "x" 2 0)
    (ok (shows-eventually run '("ab" 0 (2 0))) "the anchor first, then the caret")
    (person-selects browser run "x" 2 2)
    (type-text browser "c")
    (ok (shows-eventually run '("abc" 3 :none)) "the person's own keys")
    (testing "a view-owned value"
      (person-selects browser run "n" 3 4)
      (ok (shows-eventually run (list (format nil "one~%two") 4 '(3 4)) "n")))
    (ok (eq :none (second (field-shows run "i"))) "no text field")))

(deftest browser-select-text-test
  (with-text-browser (run browser)
    (text-act run :select-text '(0 2))
    (ok (equal '("ab" 2 (0 2)) (field-shows run)))
    (ok (equal "0 2 forward" (page-selection browser run "x")))
    (ok (js browser "document.activeElement === document.body") "the focus is where it was")
    (text-act run :select-text '(2 1))
    (ok (equal '("ab" 1 (2 1)) (field-shows run)))
    (text-act run :select-text '(1 1))
    (ok (equal '("ab" 1 :none) (field-shows run)))
    (ok (null (typed-messages run)) "no event")
    (ok (eq :outside-text (act-refusal run :select-text '(0 3))))
    (ok (equal '("ab" 1 :none) (field-shows run)))
    (testing "a place survives a swap of the window"
      (text-act run :select-text '(2 1))
      (put-text-model run :count 1)
      (js-eventually browser "1" "document.getElementById('ui-~D').textContent" (handle-of run '("w" "count")))
      (ok (shows-eventually run '("ab" 1 (2 1))))
      (ok (equal "1 2 backward" (page-selection browser run "x"))))))

(deftest browser-insert-text-test
  (with-text-browser (run browser)
    (text-act run :select-text '(1 1))
    (text-act run :insert-text "--")
    (ok (equal '("a--b" 3 :none) (field-shows run)) "the caret is behind it")
    (ok (equal "a--b" (page-text browser run)))
    (ok (equal '((:typed "a--b")) (typed-messages run)) "one change")
    (text-act run :select-text '(3 1))
    (text-act run :insert-text "+")
    (ok (equal '("a+b" 2 :none) (field-shows run)) "in place of the selection")
    (text-act run :select-text '(0 2))
    (text-act run :insert-text "")
    (ok (equal '("b" 0 :none) (field-shows run)) "nothing in place of it")
    (text-act run :insert-text "")
    (ok (= 4 (length (typed-messages run))) "a change also when the text is the same")
    (testing "a view-owned value, and lines"
      (person-selects browser run "n" 3 4)
      (shows-eventually run (list (format nil "one~%two") 4 '(3 4)) "n")
      (text-act run :insert-text (format nil "+~%<&>\"") "n")
      (ok (equal (list (format nil "one+~%<&>\"two") 9 :none) (field-shows run "n")))
      (ok (equal (format nil "one+~%<&>\"two") (page-text browser run "n"))))
    (testing "the program has the last word"
      (put-text-model run :upcase t :value "ab")
      (ok (js-eventually browser "AB" "~A.value" (control run "x")))
      (text-act run :select-text '(2 2))
      (text-act run :insert-text "c")
      (ok (shows-eventually run '("ABC" 3 :none)))
      (ok (js-eventually browser "ABC" "~A.value" (control run "x")))
      (put-text-model run :value "z")
      (ok (js-eventually browser "Z" "~A.value" (control run "x")))
      (ok (shows-eventually run '("Z" 1 :none)) "a caret is held to a shorter text"))
    (testing "a field that is only read"
      (put-text-model run :read-only t)
      (ok (js-eventually browser t "~A.readOnly" (control run "x")))
      (ok (act-refusal run :insert-text "-"))
      (ok (equal "Z" (page-text browser run))))))

(deftest browser-insert-beside-a-person-test
  (with-text-browser (run browser)
    (person-selects browser run "x" 1 1)
    (ok (shows-eventually run '("ab" 1 :none)))
    (testing "a letter typed between the read and the insert"
      ;; typed, and the agent does not wait for the program
      (type-text browser "P")
      (text-act run :insert-text "-")
      (ok (equal '("aP-b" 3 :none) (field-shows run)) "no letter is lost")
      (ok (equal "aP-b" (page-text browser run)))
      (ok (equal '(:typed "aP-b") (first (last (typed-messages run))))))
    (testing "letters typed while the agent inserts"
      (let ((agent (bt:make-thread (lambda () (loop repeat 20 do (text-act run :insert-text "-"))))))
        (type-text browser "abcdefghijklmnopqrst")
        (bt:join-thread agent))
      (ok (wait-until (lambda () (equal (page-text browser run) (model-value-of run)))))
      (let ((text (model-value-of run)))
        (ok (equal "aPabcdefghijklmnopqrstb" (remove #\- text)) "every letter, in order")
        (ok (= 21 (count #\- text)) "every insert, once")))
    (testing "the person writes in another field"
      (person-selects browser run "q" 2 4)
      (text-act run :select-text '(0 0))
      (text-act run :insert-text "A")
      (ok (equal "2 4 forward" (page-selection browser run "q")))
      (ok (js browser "~A === document.activeElement" (control run "q")) "the focus stays there"))))

(deftest browser-one-undo-test
  (with-text-browser (run browser)
    (person-selects browser run "x" 1 1)
    (type-text browser "zz")
    (ok (shows-eventually run '("azzb" 3 :none)))
    (text-act run :insert-text "long text")
    (ok (equal "azzlong textb" (page-text browser run)))
    (type-text browser "yy")
    (flet ((undone (text)
             (js browser "document.execCommand('undo'), true")
             (and (js-eventually browser text "~A.value" (control run "x"))
                  (wait-until (lambda () (equal text (model-value-of run)))))))
      (ok (undone "azzlong textb") "what the person typed after it")
      (ok (undone "azzb") "one undo takes the whole insert back, and the program hears of it")
      (ok (undone "ab") "what the person typed before it is a step of its own"))
    (testing "an insert in place of a selection, in a field without the focus"
      (js browser "document.activeElement.blur(), true")
      (text-act run :select-text '(0 2))
      (text-act run :insert-text "X")
      (ok (equal "X" (page-text browser run)))
      (js browser "~A.focus(), document.execCommand('undo'), true" (control run "x"))
      (ok (shows-eventually run '("ab" 2 (0 2))) "with the selection it was put in place of"))))

(deftest browser-clef-test
  (let ((text (concatenate 'string "a" +clef+ "b")))
    (with-text-browser (run browser :value text)
      (person-selects browser run "x" 4 4)
      (ok (shows-eventually run (list text 3 :none)) "not UTF-16 units, not bytes")
      (text-act run :select-text '(1 2))
      (ok (equal "1 3 forward" (page-selection browser run "x")))
      (text-act run :insert-text (concatenate 'string +clef+ +clef+))
      (ok (equal (list (concatenate 'string "a" +clef+ +clef+ "b") 3 :none) (field-shows run)))
      (ok (eq :outside-text (act-refusal run :select-text '(5 5)))))))

(deftest browser-stale-insert-test
  (with-text-browser (run browser)
    (person-selects browser run "x" 1 1)
    (let ((commit (on-ui run (lambda () (ui:ui-run-commit run)))))
      (type-text browser "P")
      (ok (shows-eventually run '("aPb" 2 :none)))
      (ok (typep (nth-value 1 (act-refusal run :insert-text "-" "x" :commit commit)) 'ui:ui-stale-change))
      (ok (typep (nth-value 1 (act-refusal run :select-text '(0 2) "x" :saw "ab")) 'ui:ui-stale-change))
      (ok (equal "aPb" (page-text browser run)))
      (text-act run :insert-text "-" "x" :saw "aPb")
      (ok (equal '("aP-b" 3 :none) (field-shows run))))))

(deftest browser-secret-caret-test
  (with-text-browser (run browser)
    (put-text-model run :secret t :value "hunter2")
    (ok (js-eventually browser "password" "~A.type" (control run "x")))
    (js browser "~A.focus(), true" (control run "x"))
    (type-text browser "swordfish")
    (ok (wait-until (lambda () (equal "swordfish" (model-value-of run)))))
    (let ((node (within-deadline (ui:ui-tree :run run :root '("w" "x")))))
      (ok (eq :none (getf node :caret :none)))
      (ok (eq :none (getf node :selection :none)))
      (ok (equal '(:change :focus :insert-text) (getf node :actions))))
    (dolist (value '((0 1) (0 99)))
      (ok (eq :no-handler (act-refusal run :select-text value)) "whether it fits would tell the length"))
    (js browser "~A.setSelectionRange(0, 5), true" (control run "x"))
    (let ((report (text-act run :insert-text "-")))
      (ok (equal "-fish" (model-value-of run)))
      (ok (equal '(:redacted) (getf (first (last (within-deadline (ui:ui-act-log :run run)))) :payload)))
      (ok (equal '(:ops :changed :closed) (loop for key in report by #'cddr collect key))))
    (ok (js browser "document.documentElement.outerHTML.indexOf('fish') < 0") "the page's markup has none of it")))
