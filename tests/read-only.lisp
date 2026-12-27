(in-package #:ui-backend-webview/tests)

;;; :READ-ONLY fields (ui-protocol#92): the program changes them, a person does not.

(defclass read-only-demo () ())

(defmethod ui:ui-init ((program read-only-demo))
  '(:text "ab" :note "n" :age 7 :day "2026-12-27" :agree t :colour "red"))

(defmethod ui:ui-update ((program read-only-demo) model message)
  (destructuring-bind (key &optional value) message
    (if (eq key :submit)
        (list* :submitted value model)
        (list* key value model))))

(defmethod ui:ui-view ((program read-only-demo) model)
  (destructuring-bind (&key text note age day agree colour (read-only t) submitted &allow-other-keys)
      model
    (ui:window
     (list (ui:form
            (list (ui:text-input "text" :value text :on-change :text :read-only read-only :key "text")
                  (ui:textarea "note" :value note :on-change :note :read-only read-only :key "note")
                  (ui:number-input "age" :value age :on-change :age :read-only read-only :key "age")
                  (ui:date-input "day" :value day :on-change :day :read-only read-only :key "day")
                  (ui:checkbox "agree" :checked agree :on-change :agree :read-only read-only :key "agree")
                  (ui:select-input "colour" '(("red" . "Red") ("blue" . "Blue"))
                                   :value colour :on-change :colour :read-only read-only
                                   :key "colour"))
            :on-submit :submit :key "form")
           (ui:text (prin1-to-string submitted) :key "submitted"))
     :title "Read-only" :key "main")))

(defparameter +read-only-fields+ '("text" "note" "age" "day" "agree" "colour"))

(defun field-path (key) (list "main" "form" key))

(defun put (run key value)
  "The program changes its model."
  (within-deadline (ui:ui-send (list key value) run)))

(defun model-value (run key)
  (getf (within-deadline (ui:ui-model run)) key))

(defun selected (control)
  (loop for option in (tagged control "option")
        when (attr option "selected") return (attr option "value")))

(deftest a-read-only-field-in-the-page
  (with-webview-run (run backend (make-instance 'read-only-demo))
    (with-page (page backend)
      (flet ((control (key) (control-of (path-element page run (field-path key)))))
        (dolist (key +read-only-fields+)
          (ok (null (reported-kinds (path-element page run (field-path key))))
              (format nil "~A reports no change" key))
          (ok (null (attr (control key) "disabled")) "it can be focused and read"))
        (dolist (key '("text" "note" "age" "day"))
          (ok (attr (control key) "readonly") key))
        (dolist (key '("agree" "colour"))
          (ok (equal "true" (attr (control key) "aria-readonly")) key))
        (ok (equal '(nil "") (mapcar (lambda (option) (attr option "disabled"))
                                     (tagged (control "colour") "option")))
            "no other option can be picked")
        (testing "the mark goes"
          (put run :read-only nil)
          (ok (next-frame page))
          (dolist (key +read-only-fields+)
            (ok (equal '("change") (reported-kinds (path-element page run (field-path key)))) key)
            (ok (null (attr (control key) "readonly")))
            (ok (null (attr (control key) "aria-readonly"))))
          (ok (notany (lambda (option) (attr option "disabled"))
                      (tagged (control "colour") "option"))))))))

(deftest the-program-changes-a-read-only-field
  (with-webview-run (run backend (make-instance 'read-only-demo))
    (with-page (page backend)
      (with-page (other backend :client (page-client page))
        (loop for (key name value shown)
                in '((:text "text" "new" "new") (:note "note" "lines" "lines") (:age "age" 8 "8")
                     (:day "day" "2027-01-01" "2027-01-01") (:colour "colour" "blue" "blue")
                     (:agree "agree" nil nil))
              do (put run key value)
                 (dolist (each (list page other))
                   (ok (next-frame each) (format nil "~A: every page gets a frame" name))
                   (let ((control (control-of (path-element each run (field-path name)))))
                     (ok (equal shown (cond ((equal name "note") (text control))
                                            ((equal name "colour") (selected control))
                                            ((equal name "agree") (attr control "checked"))
                                            (t (attr control "value"))))))))))))

(deftest a-change-a-page-sends-for-a-read-only-field
  (with-webview-run (run backend (make-instance 'read-only-demo))
    (with-page (page backend)
      (dolist (key +read-only-fields+)
        (ok (eql 204 (post-event page (handle-of run (field-path key)) "change" :value "true"))))
      (ok (no-frame-p page))
      (ok (equal "ab" (model-value run :text)) "dropped: the program hears nothing")
      (ok (equal "red" (model-value run :colour)))
      (testing "a form gives the program's value, whatever the page says"
        (post-event page (handle-of run '("main" "form")) "submit"
                    :value "{\"text\": \"forged\", \"note\": \"n\", \"age\": \"99\", \"day\": \"2026-12-27\", \"colour\": \"blue\"}")
        (ok (next-frame page))
        (ok (equal '(:text "ab" :note "n" :age "7" :day "2026-12-27" :agree "on" :colour "red")
                   (model-value run :submitted)))))))

;;; #26: a form takes no text of the page for a read-only field, also where the
;;; program gives no value and where the field is secret.
(defclass unchecked-demo () ())

(defmethod ui:ui-init ((program unchecked-demo)) '())

(defmethod ui:ui-update ((program unchecked-demo) model message)
  (list* :submitted (second message) model))

(defmethod ui:ui-view ((program unchecked-demo) model)
  (let ((secret '(:secret t)))
    (ui:window
     (list (ui:form
            (list (ui:text-input "text" :read-only t)
                  (ui:textarea "note" :read-only t)
                  (ui:number-input "age" :read-only t)
                  (ui:select-input "colour" '(("red" . "Red") ("blue" . "Blue")) :read-only t)
                  (ui:text-input "token" :value "own" :read-only t :a11y secret)
                  (ui:text-input "code" :read-only t :a11y secret)
                  (ui:checkbox "on" :checked t :read-only t :a11y secret)
                  (ui:checkbox "off" :read-only t :a11y secret)
                  (ui:text-input "open"))
            :on-submit :submit :key "form")
           (ui:text (if (getf model :submitted) "sent" "") :key "state"))
     :title "Unchecked" :key "main")))

(deftest a-form-takes-no-page-text-for-a-read-only-field
  (with-webview-run (run backend (make-instance 'unchecked-demo))
    (with-page (page backend)
      (post-event page (handle-of run '("main" "form")) "submit"
                  :value "{\"text\": \"x\", \"note\": \"x\", \"age\": \"9\", \"colour\": \"blue\", \"token\": \"x\", \"code\": \"x\", \"off\": \"on\", \"open\": \"typed\"}")
      (ok (next-frame page))
      (ok (equal '(:text "" :note "" :age "" :token "own" :code "" :on "on" :open "typed")
                 (model-value run :submitted))))))

(deftest a-letter-typed-before-the-page-had-the-mark
  (with-webview-run (run backend (make-instance 'read-only-demo))
    (with-page (page backend)
      (put run :read-only nil)
      (ok (next-frame page))
      (let ((handle (handle-of run (field-path "text"))))
        (put run :read-only t)
        (ok (wait-until (lambda () (> (wv:webview-backend-commit backend) (page-commit page)))))
        ;; the page has not read that frame yet
        (ok (eql 204 (post-event page handle "change" :value "abc")))
        (ok (wait-until (lambda () (equal "abc" (model-value run :text)))) "it is kept")
        (ok (sync-page page run))
        (ok (equal "abc" (attr (control-of (path-element page run (field-path "text"))) "value"))
            "and shown: the frame of the mark had taken it out of the control")
        (post-event page handle "change" :value "abcd")
        (ok (no-frame-p page))
        (ok (equal "abc" (model-value run :text)) "the page has the mark now")))))

(deftest the-run-refuses-what-gets-past-the-page
  (with-webview-run (run backend (make-instance 'read-only-demo))
    (put run :read-only t)
    (let ((before (model-value run :text)))
      (wv:webview-inject run (field-path "text") :change "typed")
      (put run :agree t)
      (ok (equal before (model-value run :text)) "a change with no page behind it"))))

(deftest browser-read-only-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'read-only-demo))
        (with-browser-page (browser backend)
          (flet ((selector (key tag) (format nil "#ui-~D ~A" (handle-of run (field-path key)) tag)))
            (stack-browser:click browser :selector (selector "agree" "input"))
            (ok (eq t (js browser "document.querySelector('~A').checked" (selector "agree" "input")))
                "a click does not change a read-only checkbox")
            (ok (eq t (js browser "document.querySelector('~A').readOnly" (selector "text" "input"))))
            (put run :agree nil)
            (ok (js-eventually browser nil "document.querySelector('~A').checked"
                               (selector "agree" "input"))
                "the program does")
            (put run :text "new")
            (ok (js-eventually browser "new" "document.querySelector('~A').value"
                               (selector "text" "input")))
            (put run :read-only nil)
            (ok (js-eventually browser nil "document.querySelector('~A').readOnly"
                               (selector "text" "input")))
            (stack-browser:click browser :selector (selector "agree" "input"))
            (ok (wait-until (lambda () (model-value run :agree))) "editable again"))))))
