(in-package #:ui-backend-webview/tests)

;;; What a form submits (#38): the rule is UI-FORM-FIELDS of ui-protocol, so a page
;;; sends what the headless backend sends for the same form.

(defclass every-field-demo () ()
  (:documentation "A form with every kind of input, filled in, empty and below a stack."))

(defmethod ui:ui-init ((program every-field-demo)) '())
(defmethod ui:ui-update ((program every-field-demo) model message)
  (declare (ignore model))
  (second message))

(defmethod ui:ui-view ((program every-field-demo) model)
  (declare (ignore model))
  (let ((choices '(("s" . "Small") ("l" . "Large"))))
    (ui:window
     (list (ui:form
            (list (ui:text-input "name" :value "Grace")
                  (ui:text-input "empty")
                  (ui:stack (list (ui:number-input "Age" :value 36)
                                  (ui:number-input "no-age"))
                            :key "inner")
                  (ui:date-input "day" :value "2026-12-27")
                  (ui:textarea "note" :value "two words")
                  (ui:checkbox "on" :value "yes" :checked t)
                  (ui:checkbox "off" :checked nil)
                  (ui:switch "lit" :checked t)
                  (ui:switch "dark" :checked nil)
                  (ui:select-input "size" choices :value "l")
                  (ui:radio-group "cut" choices :value "l")
                  (ui:slider "level" :min 0 :max 10 :value 4)
                  (ui:text-input "fixed" :value "own" :read-only t)
                  (ui:submit-button "Send" :key "send"))
            :on-submit :submit :key "form"))
     :title "Every field" :key "main")))

(defun shown-values (plist)
  "PLIST with its values as a page has them, texts."
  (loop for (name value) on plist by #'cddr
        append (list name (princ-to-string value))))

(defun headless-submit ()
  (let ((run (hl:make-headless-ui (make-instance 'every-field-demo) :agent-access :act)))
    (unwind-protect
         (progn (ui:ui-act '("main" "form") :submit :run run)
                (hl:ui-step run)
                (shown-values (ui:ui-model run)))
      (ui:ui-stop run))))

(defun submitted (run)
  (wait-until (lambda () (on-ui run (lambda () (ui:ui-model run)))))
  (on-ui run (lambda () (ui:ui-model run))))

(deftest submit-as-headless-test
  (let ((wanted (headless-submit)))
    (ok (equal '(:name :empty :age :no-age :day :note :on :lit :size :cut :level :fixed)
               (loop for (name) on wanted by #'cddr collect name)))
    (with-webview-run (run backend (make-instance 'every-field-demo))
      (with-page (page backend)
        ;; as the page sends it: the order of the object says nothing
        (post-event page (handle-of run '("main" "form")) "submit"
                    :value "{\"level\": \"4\", \"name\": \"Grace\", \"empty\": \"\", \"Age\": \"36\", \"no-age\": \"\", \"day\": \"2026-12-27\", \"note\": \"two words\", \"on\": \"yes\", \"lit\": \"on\", \"size\": \"l\", \"cut\": \"l\", \"fixed\": \"own\", \"stranger\": \"x\"}")
        (ok (equal wanted (submitted run)))))))

(deftest browser-submit-as-headless-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'every-field-demo))
        (with-browser-page (browser backend)
          (js browser "document.querySelector('form').requestSubmit(), true")
          (ok (equal (headless-submit) (submitted run)))))))

(defclass combobox-form-demo (every-field-demo) ())

(defmethod ui:ui-view ((program combobox-form-demo) model)
  (declare (ignore model))
  (ui:window
   (list (ui:form (list (ui:text-input "first" :value "1")
                        (ui:combobox "fruit" (list (ui:option "Apple" :key "apple")) :value "apple" :key "fruit")
                        (ui:text-input "first" :value "2" :key "again"))
                  :on-submit :submit :key "form"))
   :title "Combobox" :key "main"))

(deftest submit-with-a-combobox-test
  (with-webview-run (run backend (make-instance 'combobox-form-demo))
    (with-page (page backend)
      (post-event page (handle-of run '("main" "form")) "submit" :value "{\"first\": \"1\", \"fruit\": \"x\"}")
      (ok (equal '(:first "1" :fruit "apple") (submitted run))
          "a combobox is in it, with the choice the program knows; of one name, one field"))))
