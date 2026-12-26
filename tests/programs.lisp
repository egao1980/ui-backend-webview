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

(defclass secrets-demo () ()
  (:documentation "A secret of every kind that holds a text, each with a value from
the start. The model is a counter: a click mounts an alert."))

(defmethod ui:ui-init ((p secrets-demo))
  (values 0 nil))

(defmethod ui:ui-update ((p secrets-demo) count message)
  (values (if (eq message :next) (1+ count) count) nil))

(defmethod ui:ui-view ((p secrets-demo) count)
  (let ((secret '(:secret t)))
    (ui:window
     (list (ui:text-input "p" :key "p" :value "hunter2" :on-change :typed :a11y secret)
           (ui:number-input "n" :key "n" :value 4711 :on-change :typed :a11y secret)
           (ui:date-input "d" :key "d" :value "1999-12-31" :on-change :typed :a11y secret)
           (ui:textarea "a" :key "a" :value "open sesame" :on-change :typed :a11y secret)
           (ui:textarea "open" :key "open" :value "plain")
           (ui:select-input "s" '(("r" . "Red") ("g" . "Green")) :key "s" :value "g" :a11y secret)
           (ui:badge "swordfish" :key "b" :a11y secret)
           (ui:code-block "xyzzy" :key "c" :a11y secret)
           (ui:stack (list (ui:badge "swordfish" :key "text" :a11y secret)
                           (ui:badge "swordfish" :key "named" :a11y '(:secret t :label "named"))
                           (ui:text "end" :key "end"))
                     :key "row" :a11y '(:merge t))
           (ui:button "Next" :key "next" :on-click :next)
           (and (plusp count)
                (ui:alert "plugh" :key "alert" :title "Title" :a11y secret)))
     :key "main" :title "Secrets")))

;;; Everything that holds a text or a choice, below a secret container (#19).

(defclass vault-demo () ()
  (:documentation "The model is where the things are: :OPEN, in clear; :HIDDEN, two levels
below a secret container; :UNMARKED, there, with the mark gone."))

(defun vault-things (s)
  "Nodes with the text S wherever they take one, each with a run key."
  (flet ((key (name) (ui:run-key name)))
    (list (ui:text s :key (key "text"))
          (ui:badge s :key (key "badge"))
          (ui:code-block s :language s :key (key "code"))
          (ui:kv-list (list (cons s s)) :key (key "pairs"))
          (ui:button s :on-click :noop :key (key "button") :a11y (list :description s))
          (ui:card (ui:text s :key "leaf") :title s :footer s :key (key "card"))
          (ui:details s (ui:text s :key "leaf") :key (key "details"))
          (ui:fieldset (ui:text s :key "leaf") :legend s :key (key "fieldset"))
          (ui:tabs (list (cons s s) (cons "other" s)) :active s :on-select :noop :key (key "tabs"))
          (ui:table (list (list :c s) (list :d s)) (list (canvas:column s :c :name s :sortable t))
                    :caption s :empty s :sort s :on-sort :noop :on-activate :noop
                    :key (key "table"))
          (ui:stack (list (ui:text s :key "leaf")) :a11y '(:merge t) :key (key "merged"))
          (ui:text-input "p" :label "Caption" :value s :on-change :noop :key (key "input"))
          (ui:textarea "a" :label "Caption" :value s :on-change :noop :key (key "area"))
          (ui:select-input "s" (list (cons "r" "Red") (cons "g" "Green")) :value "g"
                                                                          :on-change :noop :key (key "select"))
          (ui:checkbox "c" :label "Caption" :checked t :on-change :noop :key (key "check")))))

(defmethod ui:ui-init ((p vault-demo))
  (values :open nil))

(defmethod ui:ui-update ((p vault-demo) model message)
  (values (if (eq message :noop) model message) nil))

(defmethod ui:ui-view ((p vault-demo) model)
  (let ((things (vault-things "zanzibar")))
    (ui:window
     (list (ui:stack (and (eq model :open) things) :key "open")
           (ui:stack (list (ui:stack (and (not (eq model :open)) things) :key "inner"))
                     :key "vault" :a11y (and (not (eq model :unmarked)) '(:secret t)))
           (ui:button "Hide" :key "hide" :on-click :hidden)
           (ui:button "Unmark" :key "unmark" :on-click :unmarked))
     :key "main" :title "Vault")))
