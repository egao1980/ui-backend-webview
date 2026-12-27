(in-package #:ui-backend-webview/tests)

;;; The vocabulary of ui-protocol 0.8.0 (#7): markup, events and secrets through
;;; the page-like client. The keys, the pointer and what floats need a real engine:
;;; tests/vocabulary-browser.lisp. What a page may not do: tests/refusals.lisp.

;;; ---- the gallery's two programs ----

(defun edit-element (page id function)
  "Replace the element ID of PAGE's copy by what FUNCTION makes of it: what the
static script does on its own, before any frame."
  (setf (page-app page)
        (replace-by-id (page-app page) id (funcall function (by-id (page-app page) id)))))

(defun change-attr (element name value)
  "ELEMENT with another VALUE of its attribute NAME, which keeps its place."
  (copy-element element
                :attributes (loop for (n . v) in (html:html-element-attributes element)
                                  collect (cons n (if (string= n name) value v)))))

(defun fire-rows (page run key-path rows mode)
  "The gesture that picks the ROWS (key paths under KEY-PATH) in a list."
  (fire page (handle-of run key-path) "pick"
        :value (format nil "[~{~D~^,~}]"
                       (loop for row in rows collect (handle-of run (append key-path row))))
        :mode mode))

(defun fire-vocabulary (page run reference key-path event arguments)
  "FIRE-AS-PAGE for the steps of the new nodes."
  (let* ((handle (handle-of run key-path))
         (element (page-element page handle))
         (role (attr element "data-ui-role"))
         (value (first arguments)))
    (cond ((and (eq event :change) (equal role "radiogroup"))
           (edit-element page (ui-id handle)
                         (lambda (group)
                           (map-element (lambda (e)
                                          (and (string= (html:html-element-name e) "input")
                                               (with-attr e "checked" (and (equal (attr e "value") value) ""))))
                                        group)))
           (fire page handle "change" :value value))
          ((and (eq event :change) (attr element "data-split"))
           (edit-element page (ui-id handle)
                         (lambda (split)
                           (change-attr (map-element (lambda (e)
                                                       (and (equal (attr e "role") "separator")
                                                            (change-attr e "aria-valuenow" (princ-to-string value))))
                                                     split)
                                        "data-position" (princ-to-string value))))
           (fire page handle "change" :value (princ-to-string value)))
          ((and (eq event :change) (equal role "combobox"))
           (fire-rows page run key-path (list (list value)) "set"))
          ((and (eq event :change) (realp value))
           (type-into page handle (princ-to-string value))
           (fire page handle "change" :value (princ-to-string value)))
          ((eq event :select)
           (fire-rows page run key-path (mapcar (lambda (row) (if (listp row) row (list row))) value) "set"))
          ((and (eq event :toggle) (equal role "treeitem"))
           (fire page handle "toggle" :value (if value "true" "false")))
          ((eq event :search)
           (type-into page handle value)
           (fire page handle "search" :value value))
          ((eq event :open)
           (fire page handle "open" :value (princ-to-string (handle-of run value))))
          (t (fire-as-page page run reference key-path event arguments)))))

(deftest vocabulary-gallery-through-http-test
  (dolist (name '(:vocabulary :selection))
    (testing (format nil "~(~A~): every step of the script, as a page reports it" name)
      (let ((reference (hl:make-headless-ui (gal:gallery-program name) :agent-access :act)))
        (unwind-protect
             (with-gallery-run (run backend name)
               (with-page (page backend)
                 (ok (same-tree-p run reference) "the same tree before the first step")
                 (dolist (step (gal:gallery-script name))
                   (destructuring-bind (key-path event &rest arguments) (rest step)
                     (case event
                       ;; the payload of the script's drop is no node's
                       (:drop (within-deadline (apply #'wv:webview-inject run key-path :drop arguments)))
                       ;; an item that is opened asks for its rows by itself
                       (:range)
                       (t (fire-vocabulary page run reference key-path event arguments)))
                     (step-reference reference step)
                     (unless (eq event :toggle)
                       (ok (and (same-tree-p run reference) (sync-page page run) (page-current-p page))
                           (format nil "~S" (rest step))))))))
          (when (ui:ui-run-live-p reference) (ui:ui-stop reference)))))))

(deftest vocabulary-gallery-agent-test
  (dolist (name '(:vocabulary :selection))
    (testing (format nil "~(~A~): the agent's script, against headless" name)
      (let ((reference (hl:make-headless-ui (gal:gallery-program name) :agent-access :act)))
        (unwind-protect
             (with-gallery-run (run backend name)
               (with-page (page backend)
                 (dolist (step (gal:gallery-agent-script name))
                   (agent-step run step)
                   (agent-step reference step :headless t)
                   (ok (and (same-tree-p run reference) (sync-page page run) (page-current-p page))
                       (format nil "~S" (rest step))))))
          (when (ui:ui-run-live-p reference) (ui:ui-stop reference)))))))

;;; ---- a program with every node ----

(defclass vocabulary-demo ()
  ((secret :initarg :secret :initform nil :reader demo-secret))
  (:documentation "The model is a plist; a message (:SET key value) changes it, and
every message is in :LOG, the newest first. With SECRET the window is a secret
and every text is zanzibar, but for what a person needs to fill in a field."))

(defmethod ui:ui-init ((p vocabulary-demo))
  (list :files '("b") :rows '(1) :mail '() :open '() :fruit nil :typed "" :free t :size "s" :level 3
        :gain 1/2 :dark nil :position 30 :float nil :mail-rows 0 :first 0 :busy nil :off '() :log '()))

(defmethod ui:ui-update ((p vocabulary-demo) model message)
  (let ((model (copy-list model)))
    (push message (getf model :log))
    (case (first message)
      (:set (setf (getf model (second message)) (third message)))
      (:open-mail (setf (getf model :open) (second message)))
      (:mail-range (setf (getf model :mail-rows) (+ (second message) (third message))))
      (:lines (setf (getf model :first) (second message)))
      (:close (setf (getf model :float) nil)))
    model))

(defun every-node (demo model)
  (let ((word (and (demo-secret demo) "zanzibar")))
    (flet ((say (text) (or word text))
           (on (name) (not (member name (getf model :off) :test #'string=))))
      (list
       (ui:heading (say "Everything") :level 3 :key "heading")
       (ui:separator :orientation :vertical :key "line")
       (ui:progress :label (say "Work") :key "busy")
       (ui:link (say "Site") :href (format nil "https://~A.example/" (say "a")) :key "site")
       (ui:link (say "Here") :on-click '(:here) :key "here")
       (ui:item-list (list (ui:text (say "one") :key "one")) :ordered t :key "items")
       (ui:toolbar (list (ui:button (say "Cut") :on-click '(:cut) :key "cut"))
                   :label (say "Edit") :orientation :vertical :key "tools")
       (ui:status-bar (list (ui:text (say "Ready") :key "ready")) :key "status")
       (ui:slider "level" :label "Level" :min 0 :max 10 :value (getf model :level)
                          :description "From 0 to 10"
                          :on-change '(:set :level) :key "level")
       (ui:slider "gain" :label "Gain" :min 0 :max 1 :step 1/4 :value (getf model :gain)
                         :on-change '(:set :gain) :key "gain")
       (ui:switch "dark" :label "Dark" :checked (getf model :dark)
         :on-change '(:set :dark) :key "dark")
       (ui:radio-group "size" '(("s" . "Small") ("l" . "Large"))
                       :legend "Size" :value (getf model :size)
                       :on-change '(:set :size) :key "size")
       (ui:split (list (ui:text (say "left") :key "left") (ui:text (say "right") :key "right"))
                 :position (getf model :position) :on-change '(:set :position) :key "split")
       (ui:listbox (append
                    (unless (getf model :gone)
                      (list (ui:option (say "a.txt") :description (say "text") :drag '(:file "a") :key "a")))
                    (list (ui:option (say "b.txt") :drag '(:file "b") :busy (getf model :held) :key "b")
                          (ui:option (say "c.txt") :enabled nil :drag '(:file "c") :key "c")))
                   :label (say "Files") :selection-mode :multiple :selected (getf model :files)
                   :enabled (on "files") :busy (getf model :busy)
                   :on-select '(:set :files) :on-activate '(:run) :key "files")
       (ui:tree (list (ui:tree-item (say "Inbox")
                                    (loop for i below (getf model :mail-rows)
                                          collect (ui:tree-item (say (format nil "Mail ~D" i)) '() :total 0
                                                                :key (format nil "mail-~D" i)))
                                    :total 3 :on-range '(:mail-range) :on-drop '(:filed)
                                    :expanded (getf model :open) :on-toggle '(:open-mail) :key "inbox")
                      (ui:tree-item (say "Archive") '() :total 0 :on-drop '(:dropped) :drag '(:folder "archive")
                                                        :enabled (on "archive") :key "archive"))
                :label (say "Mail") :selected (getf model :mail) :on-select '(:set :mail)
                :on-activate '(:read) :key "mail")
       (ui:combobox "fruit" (list (ui:option (say "Apple") :key "apple") (ui:option (say "Pear") :key "pear")
                                  (ui:option (say "Plum") :enabled nil :key "plum"))
                    :label "Fruit" :value (getf model :fruit) :free (getf model :free)
                    :read-only (not (on "fruit"))
                    :on-search '(:set :typed) :on-change '(:set :fruit) :key "fruit")
       (ui:table (list (say "x") (say "y") (say "z"))
                 (list (canvas:column (say "Name") #'identity))
                 :selection-mode :single :selected (getf model :rows) :on-select '(:set :rows) :key "rows")
       (ui:button (say "More") :on-click '(:set :float t) :tooltip (say "Shows more") :context-menu "ctx"
                               :enabled (on "more") :key "more")
       (ui:collection (loop for i from (getf model :first) below (min 5000 (+ 10 (getf model :first)))
                            collect (ui:text (say (format nil "line ~D" i)) :key i))
                      :total 5000 :offset (getf model :first) :enabled (on "lines")
                      :on-range '(:lines) :key "lines")))))

(defmethod ui:ui-view ((p vocabulary-demo) model)
  (ui:window
   (append
    (every-node p model)
    (when (getf model :float)
      (list (ui:popover (list (ui:text "float" :key "inside")) :anchor "more" :on-close '(:close) :key "float")))
    (list (ui:menu "Context" (list (ui:menu-item "Mute" :kind :check :checked t :on-click '(:mute) :key "mute")
                                   (ui:menu-item "One" :kind :radio :on-click '(:one) :key "one")
                                   (ui:menu-item "Copy" :on-click '(:copy) :key "copy"))
                   :on-open '(:opened) :key "ctx")))
   :title "Everything" :a11y (and (demo-secret p) '(:secret t)) :key "main"))

(defclass bars-demo (vocabulary-demo) ()
  (:documentation "A menu bar, a tool bar, fields that cannot be changed and a dialog that is not modal."))

(defmethod ui:ui-view ((p bars-demo) model)
  (ui:window
   (list*
    (ui:menu-bar
     (list (ui:menu "File" (list (ui:menu-item "Save" :shortcut "Ctrl+Shift+s" :on-click '(:save) :key "save")
                                 (ui:menu-item "Quit" :on-click '(:quit) :key "quit"))
                    :key "file")
           (ui:menu "Edit" (list (ui:menu-item "Undo" :shortcut "Alt+u" :on-click '(:undo) :key "undo")) :key "edit"))
     :key "bar")
    (ui:toolbar (list (ui:button "Cut" :on-click '(:cut) :key "cut")
                      (ui:button "Copy" :on-click '(:copy) :enabled nil :key "copy")
                      (ui:button "Paste" :on-click '(:paste) :key "paste")
                      (when (getf model :float)
                        (ui:popover (list (ui:checkbox "plain" :label "Plain" :key "plain"))
                                    :anchor "paste" :dismiss :none :key "how")))
                :label "Edit" :key "tools")
    (ui:slider "level" :label "Level" :min 0 :max 10 :value (getf model :level) :read-only t
                       :on-change '(:set :level) :key "level")
    (ui:radio-group "size" '(("s" . "Small") ("l" . "Large")) :legend "Size" :value (getf model :size)
                                                              :read-only t :on-change '(:set :size) :key "size")
    (ui:button "Open" :on-click '(:set :float t) :key "open")
    (when (getf model :float)
      (list (ui:dialog (list (ui:button "Inside" :on-click '(:inside) :key "inside"))
                       :title "Beside" :modal nil :on-close '(:close) :key "beside"))))
   :title "Bars" :key "main"))

(defmacro with-vocabulary-page ((run page &rest arguments) &body body)
  (let ((backend (gensym "BACKEND")))
    `(with-webview-run (,run ,backend (make-instance 'vocabulary-demo ,@arguments))
       (with-page (,page ,backend) ,@body))))

(defun demo-path (name &rest more) (list* "main" name more))

(defun demo-handle (run name &rest more) (handle-of run (apply #'demo-path name more)))

(defun last-message (run)
  (first (model-value run :log)))

(defun message-arrives (run message)
  "True as soon as MESSAGE is the last one of RUN."
  (wait-until (lambda () (equal message (last-message run)))))

(defun put-model (run key value)
  "The program of VOCABULARY-DEMO changes its model."
  (within-deadline (ui:ui-send (list :set key value) run)))

(defun has (element &rest attributes)
  "True when ELEMENT has the ATTRIBUTES (name value ...); NIL: it has no such one."
  (loop for (name value) on attributes by #'cddr
        always (equal value (attr element name))))

;;; ---- markup ----

(deftest vocabulary-markup-test
  (with-vocabulary-page (run page)
    (flet ((node (&rest path) (path-element page run (cons "main" path))))
      (testing "leaves and containers"
        (ok (string= "h3" (html:html-element-name (node "heading"))))
        (ok (has (node "line") "aria-orientation" "vertical"))
        (ok (has (node "busy") "value" nil "aria-label" "Work") "how far is not known")
        (ok (has (node "site") "href" "https://a.example/" "target" "_blank" "rel" "noopener noreferrer"))
        (ok (has (node "here") "href" nil "role" "link" "tabindex" "0") "a link without a target takes the keys")
        (ok (string= "ol" (html:html-element-name (node "items"))))
        (ok (has (node "tools") "role" "toolbar" "aria-orientation" "vertical"))
        (ok (has (node "status") "role" "status")))
      (testing "fields"
        (ok (has (control-of (node "level")) "type" "range" "min" "0" "max" "10" "value" "3"))
        (ok (has (control-of (node "gain")) "step" "0.25" "value" "0.5") "a ratio is a decimal in HTML")
        (let ((hint (attr (control-of (node "level")) "aria-describedby")))
          (ok (equal "From 0 to 10" (text (by-id (page-app page) hint)))))
        (ok (has (control-of (node "dark")) "role" "switch" "checked" nil))
        (ok (equal '("s") (loop for radio in (tagged (node "size") "input")
                                when (attr radio "checked") collect (attr radio "value")))))
      (testing "a split and its divider"
        (let ((divider (find "separator" (element-children (node "split"))
                             :key (lambda (e) (attr e "role")) :test #'equal)))
          (ok (has divider "aria-valuenow" "30" "aria-orientation" "vertical" "tabindex" "0"))
          (ok (by-id (page-app page) (attr divider "aria-controls")))))
      (testing "a list box"
        (ok (has (node "files") "role" "listbox" "aria-multiselectable" "true" "tabindex" "0"))
        (ok (has (node "files" "a") "role" "option" "aria-selected" "false" "aria-posinset" "1" "aria-setsize" "3"
                 "draggable" "true"))
        (ok (has (node "files" "b") "aria-selected" "true"))
        (ok (has (node "files" "c") "aria-disabled" "true" "draggable" nil)))
      (testing "a tree"
        (ok (has (node "mail") "role" "tree"))
        (ok (has (node "mail" "inbox") "role" "treeitem" "aria-expanded" "false" "aria-level" "1"))
        (ok (has (node "mail" "archive") "aria-expanded" nil) "no rows, nothing to open"))
      (testing "a combobox"
        (let ((input (control-of (node "fruit"))))
          (ok (has input "role" "combobox" "aria-expanded" "false" "aria-autocomplete" "list"))
          (ok (has (by-id (page-app page) (attr input "aria-controls")) "role" "listbox" "popover" "manual"))))
      (testing "a table with a selection"
        (ok (has (node "rows") "role" "grid" "tabindex" "0"))
        (ok (equal '("false" "true" "false")
                   (loop for row in (tagged (node "rows") "tr")
                         when (attr row "data-ui-index") collect (attr row "aria-selected")))))
      (testing "what every node can have"
        (ok (has (node "more") "title" "Shows more"
                 "data-ui-menu" (princ-to-string (demo-handle run "ctx"))))
        (put-model run :busy t)
        (sync-page page run)
        (ok (has (node "files") "aria-busy" "true")))
      (testing "a context menu"
        (ok (has (node "ctx") "role" "menu" "popover" "manual" "aria-label" "Context"))
        (ok (has (node "ctx" "mute") "role" "menuitemcheckbox" "aria-checked" "true"))
        (ok (has (node "ctx" "one") "role" "menuitemradio" "aria-checked" "false"))
        (ok (has (node "ctx" "copy") "role" "menuitem" "aria-checked" nil)))
      (testing "rows that are not mounted"
        (ok (has (node "lines") "data-ui-range" "5000"))
        (ok (equal '(("10" "4990"))
                   (loop for e in (element-children (node "lines"))
                         when (attr e "data-ui-space")
                           collect (list (attr e "data-ui-from") (attr e "data-ui-space")))))
        (ok (has (node "lines" 0) "data-ui-pos" "0")))
      (testing "a popover names what it stands at"
        (ok (eql 204 (fire page (demo-handle run "more") "click")))
        (ok (wait-until (lambda () (model-value run :float))))
        (ok (sync-page page run))
        (ok (has (node "float") "popover" "manual" "data-ui-anchor" (ui-id (demo-handle run "more"))
                 "data-ui-dismiss" "close" "data-ui-outside" ""))))))

(deftest key-shortcuts-markup-test
  ;; #11: a chord says Ctrl, ARIA says Control
  (with-webview-run (run backend (make-instance 'bars-demo))
    (let ((page (open-page backend)))
      (flet ((item (&rest path) (path-element page run (list* "main" "bar" path))))
        (ok (has (item "file" "save") "aria-keyshortcuts" "Control+Shift+s" "data-ui-shortcut" "Ctrl+Shift+s"))
        (ok (has (item "edit" "undo") "aria-keyshortcuts" "Alt+u"))
        (ok (has (item "file" "quit") "aria-keyshortcuts" nil))))))

;;; ---- events ----

(deftest vocabulary-values-test
  (with-vocabulary-page (run page)
    (flet ((change (name value) (fire page (demo-handle run name) "change" :value value)))
      (ok (eql 204 (change "level" "7")))
      (ok (message-arrives run '(:set :level 7)) "a slider of integers reports an integer")
      (change "gain" "0.75")
      (ok (message-arrives run '(:set :gain 3/4)) "one of ratios a ratio")
      (change "level" "99")
      (ok (message-arrives run '(:set :level 10)) "never outside its bounds")
      (change "dark" "true")
      (ok (message-arrives run '(:set :dark t)))
      (change "size" "l")
      (ok (message-arrives run '(:set :size "l")))
      (change "split" "45")
      (ok (message-arrives run '(:set :position 45)))
      (testing "what the node cannot have is dropped"
        (dolist (junk '(("level" "many") ("size" "xl") ("split" "0") ("split" "x") ("dark" "maybe")))
          (ok (eql 204 (apply #'change junk))))
        (change "level" "1")
        (ok (message-arrives run '(:set :level 1)))
        (ok (equal '(:set :position 45) (second (model-value run :log))))))))

(deftest vocabulary-selection-test
  (with-vocabulary-page (run page)
    (flet ((becomes (key value) (wait-until (lambda () (equal value (model-value run key))))))
      (fire-rows page run (demo-path "files") '(("a")) "toggle")
      (ok (becomes :files '("b" "a")) "a toggle adds at the end")
      (fire-rows page run (demo-path "files") '(("b")) "toggle")
      (ok (becomes :files '("a")) "or takes out")
      (fire-rows page run (demo-path "files") '(("a") ("b")) "set")
      (ok (becomes :files '("a" "b")) "a range of rows")
      (fire-rows page run (demo-path "mail") '(("archive")) "set")
      (ok (becomes :mail '(("archive"))) "a tree selects key paths")
      (fire page (demo-handle run "rows") "pick" :value "[2]" :mode "set")
      (ok (becomes :rows '(2)) "a table the indices of its rows")
      (testing "a row that is activated"
        (fire page (demo-handle run "files") "activate" :index (princ-to-string (demo-handle run "files" "b")))
        (ok (message-arrives run '(:run "b")))
        (fire page (demo-handle run "mail") "activate" :index (princ-to-string (demo-handle run "mail" "archive")))
        (ok (message-arrives run '(:read ("archive"))))))))

(deftest vocabulary-tree-test
  (with-vocabulary-page (run page)
    (let ((inbox (demo-path "mail" "inbox")))
      (fire page (handle-of run inbox) "toggle" :value "true")
      (ok (wait-until (lambda () (eql 3 (model-value run :mail-rows)))) "a lazy item is asked for its rows")
      (ok (sync-page page run))
      (ok (has (path-element page run inbox) "aria-expanded" "true"))
      (ok (has (path-element page run (append inbox '("mail-1")))
               "aria-level" "2" "aria-posinset" "2" "aria-setsize" "3"))
      (fire-rows page run (demo-path "mail") '(("inbox" "mail-1")) "set")
      (ok (wait-until (lambda () (equal '(("inbox" "mail-1")) (model-value run :mail)))))
      (fire page (handle-of run inbox) "toggle" :value "false")
      (ok (message-arrives run '(:open-mail nil)))
      (ok (sync-page page run))
      (ok (has (find "group" (element-children (path-element page run inbox))
                     :key (lambda (e) (attr e "role")) :test #'equal)
               "hidden" "")
          "the rows of a closed item are hidden"))))

(deftest vocabulary-combobox-test
  (with-vocabulary-page (run page)
    (let* ((path (demo-path "fruit"))
           (handle (handle-of run path)))
      (flet ((shown () (sync-page page run) (attr (control-of (page-element page handle)) "value")))
        (type-into page handle "pe")
        (fire page handle "search" :value "pe")
        (ok (message-arrives run '(:set :fruit "pe")) "where any text will do, the text is the value")
        (ok (equal "pe" (model-value run :typed)))
        (fire-rows page run path '(("pear")) "set")
        (ok (message-arrives run '(:set :fruit "pear")))
        (ok (equal "Pear" (shown)) "the label of the option chosen")
        (put-model run :fruit "apple")
        (ok (equal "Apple" (shown)) "the program chooses")
        (put-model run :free nil)
        (ok (sync-page page run))
        (fire page handle "search" :value "ap")
        (ok (message-arrives run '(:set :typed "ap")))
        (ok (equal "apple" (model-value run :fruit)) "a search alone chooses nothing")))))

(deftest vocabulary-menu-and-range-test
  (with-vocabulary-page (run page)
    (fire page (demo-handle run "ctx") "open" :value (princ-to-string (demo-handle run "more")))
    (ok (message-arrives run '(:opened ("main" "more"))) "the menu's program hears where it was opened")
    (fire page (demo-handle run "ctx" "copy") "click")
    (ok (message-arrives run '(:copy)))
    (fire page (demo-handle run "lines") "range" :start "40" :count "30")
    (ok (message-arrives run '(:lines 40 30)))
    (ok (sync-page page run))
    (ok (equal '(("0" "40") ("50" "4950"))
               (loop for e in (element-children (path-element page run (demo-path "lines")))
                     when (attr e "data-ui-space")
                       collect (list (attr e "data-ui-from") (attr e "data-ui-space")))))))

(defun fire-drop (page run target source &key (position "on") (child 0))
  "The drop of the node with the handle SOURCE on the node at the key path TARGET."
  (fire page (handle-of run target) "drop"
        :value (princ-to-string source) :position position :child (princ-to-string child)))

(deftest vocabulary-drop-test
  (with-vocabulary-page (run page)
    (fire-drop page run (demo-path "mail" "archive") (demo-handle run "files" "a"))
    (ok (message-arrives run '(:dropped (:file "a") :on nil)) "the payload is the program's, not the page's")
    (put-model run :mail-rows 3)
    (put-model run :open t)
    (sync-page page run)
    (fire-drop page run (demo-path "mail" "inbox") (demo-handle run "files" "b")
               :position "after" :child (demo-handle run "mail" "inbox" "mail-1"))
    (ok (message-arrives run '(:filed (:file "b") :after "mail-1")) "beside a child, named by its key")))

;;; ---- secrets ----

(deftest vocabulary-secret-test
  (with-vocabulary-page (run page :secret t)
    (ok (not (search "zanzibar" (outer-html (page-app page)) :test #'char-equal))
        "no text, name, label, description, target or option of a node below a secret is in the page")
    (flet ((node (&rest path) (path-element page run (cons "main" path))))
      (ok (search "From 0 to 10" (text (node "level"))) "what a person needs to fill in a field is")
      (ok (has (node "site") "href" nil))
      (ok (has (node "more") "title" nil))
      (ok (has (node "files" "b") "aria-selected" nil) "nor which rows are selected")
      (ok (notany (lambda (row) (attr row "aria-selected")) (tagged (node "rows") "tr")))
      (ok (notany (lambda (radio) (attr radio "checked")) (tagged (node "size") "input")))
      (ok (has (control-of (node "dark")) "checked" nil))
      (ok (has (control-of (node "level")) "value" nil))
      (testing "a person can still set it, and the page is told nothing back"
        (fire page (demo-handle run "level") "change" :value "8")
        (ok (message-arrives run '(:set :level 8)))
        (put-model run :dark t)
        (put-model run :files '("a" "b"))
        (put-model run :mail '(("archive")))
        (sync-page page run)
        (ok (has (node "files" "a") "aria-selected" nil))
        (ok (has (node "mail" "archive") "aria-selected" nil))
        (ok (has (control-of (node "dark")) "checked" nil "data-ui-mixed" nil))
        (ok (has (control-of (node "level")) "value" nil))))))

;;; ---- props the view owns ----

(defclass owned-demo () ())

(defmethod ui:ui-init ((p owned-demo)) 0)

(defmethod ui:ui-update ((p owned-demo) model message)
  (declare (ignore message))
  (1+ model))

(defmethod ui:ui-view ((p owned-demo) model)
  (ui:window
   (list (ui:text (princ-to-string model) :key "n")
         (ui:listbox (list (ui:option "A" :key "a") (ui:option "B" :key "b"))
                     :initial-selected '("a") :key "list")
         (ui:slider "s" :min 0 :max 10 :initial-value 4 :key "slider")
         (ui:split (list (ui:text "l" :key "l") (ui:text "r" :key "r")) :initial-position 20 :key "split")
         (ui:tree (list (ui:tree-item "T" (list (ui:tree-item "U" '() :total 0 :key "u"))
                                      :initial-expanded t :key "t"))
                  :key "tree"))
   :title "Owned" :key "main"))

(deftest vocabulary-owned-test
  (with-webview-run (run backend (make-instance 'owned-demo))
    (with-page (page backend)
      (labels ((node (&rest path) (path-element page run (cons "main" path)))
               (state () (list (attr (node "list" "a") "aria-selected")
                               (attr (node "list" "b") "aria-selected")
                               (attr (control-of (node "slider")) "value")
                               (attr (node "split") "data-position")
                               (attr (node "tree" "t") "aria-expanded"))))
        (ok (equal '("true" "false" "4" "20" "true") (state)) "the initial values")
        (ok (equal '("pick") (reported-kinds (node "list"))) "the view reports them without a handler")
        (fire-rows page run '("main" "list") '(("b")) "set")
        (fire page (handle-of run '("main" "slider")) "change" :value "9")
        (fire page (handle-of run '("main" "split")) "change" :value "60")
        (fire page (handle-of run '("main" "tree" "t")) "toggle" :value "false")
        (ok (wait-until
             (lambda ()
               (null (getf (on-ui run (lambda () (ui:ui-node-state '("main" "tree" "t") :run run)))
                           :expanded :none))))
            "the run keeps them")
        (within-deadline (ui:ui-send :again run))
        (ok (wait-until (lambda () (sync-page page run) (equal "1" (text (node "n"))))))
        (with-page (reload backend :client (page-client page))
          (setf page reload)
          (ok (equal '("false" "true" "9" "60" "false") (state)) "and so does a page loaded again"))))))
