(in-package #:ui-backend-webview/tests)

;;; A program for what the gallery does not show: every :a11y field, a secret,
;;; and a subtree mounted in one update.

(defclass a11y-demo () ())

(defmethod ui:ui-init ((p a11y-demo))
  (values (list :secret "" :more nil) nil))

(defmethod ui:ui-update ((p a11y-demo) model message)
  (values (cond ((and (consp message) (eq (first message) :secret))
                 (list :secret (second message) :more (getf model :more)))
                ((eq message :more)
                 (list :secret (getf model :secret) :more (not (getf model :more))))
                (t model))
          nil))

(defmethod ui:ui-view ((p a11y-demo) model)
  (ui:window
   (list (ui:text-input "password" :key "password" :label "Password" :value (getf model :secret)
                                    :on-change :secret :a11y '(:secret t))
         (ui:text (format nil "~D chars" (length (getf model :secret))) :key "length")
         (ui:text "Loading" :key "status" :a11y '(:live :polite :description "Progress of the load"))
         (ui:button "x" :key "close" :on-click :noop :a11y '(:label "Close panel"))
         (ui:text "decoration" :key "decoration" :a11y '(:hidden t))
         (ui:stack (list (ui:text "Ada" :key "name") (ui:text "36" :key "age"))
                   :key "row" :a11y '(:merge t))
         (ui:button "More" :key "more" :on-click :more)
         (ui:stack (and (getf model :more)
                        (list (ui:stack (list (ui:text "one" :key "one")
                                              (ui:text "two" :key "two")
                                              (ui:button "Three" :key "three" :on-click :noop))
                                        :key "panel")))
                   :key "slot"))
   :key "main" :title "A11y"))
