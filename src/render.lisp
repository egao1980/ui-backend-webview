(in-package #:ui-backend-webview)

(defvar *rendering* nil "The backend whose tree is being rendered.")

;;; Markup: one element per entry, from the node's class and the entry's props.
;;;
;;; NODE-MARKUP gives the node's own HTML (canvas's constructors for canvas's
;;; components, plain elements for the nodes canvas does not have) around the
;;; already rendered children. DECORATE then adds what every node carries: the
;;; id, the role, the event listing, the accessibility attributes, and last
;;; the echo attribute (value, checked, open), because typing in a page appends
;;; that attribute and a reload has to give the same element.
;;;
;;; The props are the source, not the node's slots: a user's value is written
;;; into the props (ECHO), and ui-protocol emits no op for it.

;;; ---- elements ----

(defun attribute-string (value)
  (cond ((eq value t) "")
        ((stringp value) value)
        ((keywordp value) (string-downcase value))
        (t (princ-to-string value))))

(defun attribute-list (plist)
  "PLIST of name and value as html-protocol's alist; a NIL value is left out, T is
the empty string."
  (loop for (name value) on plist by #'cddr
        when value
          collect (cons (if (stringp name) name (string-downcase name)) (attribute-string value))))

(defun child-list (children)
  (loop for child in children
        append (cond ((null child) '())
                     ((listp child) (child-list child))
                     (t (list child)))))

(defun tag (name attributes &rest children)
  "An element. ATTRIBUTES is a plist (see ATTRIBUTE-LIST); CHILDREN are elements,
strings and lists of them, NIL left out. canvas's EL makes the text nodes."
  (let ((element (apply #'canvas:el (intern (string-upcase name) :keyword) '() (child-list children))))
    (html:make-html-element (html:html-element-name element)
                            :attributes (attribute-list attributes)
                            :children (html:html-element-children element))))

(defun text-nodes (string)
  "STRING as the children of an element: one text node, none for the empty string."
  (if (plusp (length string))
      (html:html-element-children (canvas:el :span '() string))
      '()))

(defun with-attributes (element &rest plist)
  "ELEMENT with the attributes of PLIST set, each moved to the end; a NIL value
removes the attribute."
  (let ((attributes (html:html-element-attributes element)))
    (loop for (name value) on plist by #'cddr
          do (setf attributes (remove name attributes :key #'car :test #'string=))
             (when value
               (setf attributes (append attributes (list (cons name (attribute-string value)))))))
    (html:make-html-element (html:html-element-name element)
                            :attributes attributes
                            :children (html:html-element-children element))))

(defun with-children (element children)
  (html:make-html-element (html:html-element-name element)
                          :attributes (html:html-element-attributes element)
                          :children children))

(defun control-element-p (node)
  (and (html:html-element-p node)
       (member (html:html-element-name node) '("input" "select" "textarea") :test #'string=)
       t))

(defun rewrite-control (element function)
  "ELEMENT with its control (the first input, select or textarea, itself or
inside) replaced by what FUNCTION returns for it."
  (let ((done nil))
    (labels ((walk (node)
               (cond ((or done (not (html:html-element-p node))) node)
                     ((control-element-p node) (setf done t) (funcall function node))
                     (t (let ((children (mapcar #'walk (html:html-element-children node))))
                          (if done (with-children node children) node))))))
      (walk element))))

(defun element-html (element)
  (canvas:to-html element))

;;; ---- rendered children inside canvas's containers ----

(defclass rendered (canvas:component)
  ((element :initarg :element :reader rendered-element))
  (:documentation "An already rendered child, for canvas's container constructors."))

(defmethod canvas:render ((component rendered))
  (rendered-element component))

(defun rendered (elements)
  (mapcar (lambda (element) (make-instance 'rendered :element element)) elements))

(defun as-element (rendering)
  "RENDERING as one element: itself, or wrapped when it is not an element."
  (if (html:html-element-p rendering)
      rendering
      (tag "div" '() rendering)))

(defun show (value)
  "VALUE as page text: a string, or its printed form."
  (cond ((null value) "")
        ((stringp value) value)
        (t (princ-to-string value))))

(defparameter +secret-marks+ "********"
  "What a page shows for a text of a secret node, whatever its length.")

(defparameter +field-needs+
  '(:name :label :legend :placeholder :description :error :options :min :max :step)
  "What the page needs of a secret field, so that a person can fill it in.")

(defun marked (prop value)
  "VALUE, a hidden PROP, as the page may have it: marks, or NIL for a choice, a
number and what a page would use without showing it."
  (case prop
    ((:value :initial-value :checked :initial-checked :active :selected
      :sort :page :page-count :position :max :min :step :href :tooltip)
     nil)
    (:tabs (loop repeat (length value) collect (cons :hidden +secret-marks+)))
    (:buttons (loop repeat (length value) collect (list +secret-marks+)))
    (:columns (list (list :header +secret-marks+)))
    (:rows (list (list nil +secret-marks+)))
    (t +secret-marks+)))

(defun page-value (backend entry prop value)
  "VALUE, of PROP of the secret ENTRY, as the page may have it: what an agent is
told, the words a field needs, how a node is laid out and which events it has."
  (let ((told (ui:ui-told-prop (backend-run backend) (entry-handle entry) prop value)))
    (cond ((eq prop :a11y)
           (loop for (key value) on told by #'cddr
                 unless (eq value :redacted) append (list key value)))
          ((not (eq told :redacted)) told)
          ((or (assoc prop +handler-kinds+)
               (and (input-entry-p entry) (member prop +field-needs+))
               (and (member prop '(:gap :kind :dismiss)) (keywordp value))
               (and (eq prop :ordered) (typep value 'boolean))
               (and (member prop '(:columns :rows)) (integerp value))
               ;; the script binds the chord
               (eq prop :shortcut))
           value)
          (t (marked prop value)))))

(defun page-entry (backend entry)
  "ENTRY as the page may have it: itself, or for a secret one a copy whose props
are PAGE-VALUEs. All markup is made from it."
  (if (entry-secret-p entry)
      (let ((copy (copy-entry entry)))
        (setf (entry-props copy)
              (loop for (prop . value) in (entry-props entry)
                    collect (cons prop (page-value backend entry prop value))))
        copy)
      entry))

(defun page-prop (entry prop)
  "PROP of ENTRY, a node around the one being rendered, as the page may have it."
  (let ((value (entry-prop entry prop)))
    (if (entry-secret-p entry) (page-value *rendering* entry prop value) value)))

(defun cell-content (value)
  "A table cell or a pair's value: text, an html node, or a canvas component."
  (cond ((html:html-element-p value) value)
        ((typep value 'canvas:component) (canvas:render value))
        (t (show value))))

;;; ---- the node's own markup ----

(defgeneric node-markup (node entry children)
  (:documentation "The HTML of NODE around CHILDREN (elements), from ENTRY's props."))

(defun sender (kind label enabled &rest attributes)
  "A button that reports KIND of its node when clicked (the static script)."
  (tag "button" (list* :type "button" :data-ui-send kind :disabled (not enabled) attributes) label))

(defmethod node-markup (node entry children)
  (cond ((not (html:html-element-p node)) (tag "div" '() children))
        ((entry-secret-p entry) (tag "span" '() +secret-marks+))
        (t node)))

(defmethod node-markup ((node canvas:component) entry children)
  ;; a canvas leaf with no state of its own in the page (badge, code-block,
  ;; kv-list, a plain canvas component)
  (declare (ignore children))
  (if (entry-secret-p entry)
      (tag "span" '() +secret-marks+)
      (canvas:render node)))

(defmethod node-markup ((node canvas:chart) entry children)
  ;; no CANVAS:COMPONENT; the chart backend in use draws it
  (declare (ignore children))
  (if (entry-secret-p entry)
      (tag "span" '() +secret-marks+)
      (canvas:render node)))

(defmethod node-markup ((node ui:window) entry children)
  (tag "section" '()
       (let ((title (entry-prop entry :title)))
         (and title (tag "h1" '() (show title))))
       children))

(defmethod node-markup ((node ui:text) entry children)
  (declare (ignore children))
  (tag "p" '() (show (entry-prop entry :string))))

(defmethod node-markup ((node ui:button) entry children)
  (declare (ignore children))
  (tag "button" (list :type "button" :data-ui-send "click") (show (entry-prop entry :label))))

(defmethod node-markup ((node ui:submit-button) entry children)
  (declare (ignore children))
  (tag "button" (list :type "submit" :name (entry-prop entry :name) :data-ui-send "click")
       (show (entry-prop entry :label))))

;;; canvas's input components: canvas builds the label and the control; the
;;; value is added by DECORATE (last, and never a secret's).

(defmethod node-markup ((node ui:text-input) entry children)
  (declare (ignore children))
  (canvas:render (canvas:text-input (entry-prop entry :name)
                                    :label (entry-prop entry :label)
                                    :placeholder (entry-prop entry :placeholder)
                                    :required (entry-prop entry :required))))

(defmethod node-markup ((node ui:number-input) entry children)
  (declare (ignore children))
  (canvas:render (canvas:number-input (entry-prop entry :name)
                                      :label (entry-prop entry :label)
                                      :min (entry-prop entry :min)
                                      :max (entry-prop entry :max)
                                      :step (entry-prop entry :step)
                                      :required (entry-prop entry :required))))

(defmethod node-markup ((node ui:date-input) entry children)
  (declare (ignore children))
  (canvas:render (canvas:date-input (entry-prop entry :name)
                                    :label (entry-prop entry :label)
                                    :min (entry-prop entry :min)
                                    :max (entry-prop entry :max)
                                    :required (entry-prop entry :required))))

(defmethod node-markup ((node ui:checkbox) entry children)
  (declare (ignore children))
  (canvas:render (canvas:checkbox (entry-prop entry :name)
                                  :label (entry-prop entry :label)
                                  :value (or (entry-prop entry :value) "on"))))

(defmethod node-markup ((node ui:select-input) entry children)
  (declare (ignore children))
  (canvas:render (canvas:select-input (entry-prop entry :name) (entry-prop entry :options)
                                      :label (entry-prop entry :label)
                                      :required (entry-prop entry :required))))

(defmethod node-markup ((node ui:textarea) entry children)
  (declare (ignore children))
  (canvas:render (canvas:textarea (entry-prop entry :name)
                                  :label (entry-prop entry :label)
                                  :rows (entry-prop entry :rows)
                                  :placeholder (entry-prop entry :placeholder)
                                  :required (entry-prop entry :required))))

;;; canvas's containers, over the rendered children

(defmethod node-markup ((node ui:stack) entry children)
  (canvas:render (canvas:stack (rendered children)
                               :gap (or (entry-prop entry :gap) :m)
                               :direction (or (entry-prop entry :direction) :vertical))))

(defmethod node-markup ((node ui:grid) entry children)
  (canvas:render (canvas:grid (rendered children)
                              :columns (or (entry-prop entry :columns) 2)
                              :gap (or (entry-prop entry :gap) :m))))

(defmethod node-markup ((node ui:card) entry children)
  (canvas:render (canvas:card (rendered children)
                              :title (entry-prop entry :title)
                              :footer (entry-prop entry :footer))))

(defmethod node-markup ((node ui:fieldset) entry children)
  (canvas:render (canvas:fieldset (rendered children) :legend (entry-prop entry :legend))))

(defmethod node-markup ((node ui:details) entry children)
  (canvas:render (canvas:details (show (entry-prop entry :summary)) (rendered children))))

(defmethod node-markup ((node ui:form) entry children)
  ;; no action: the static script reports the submit and the page stays
  (declare (ignore entry))
  (tag "form" '() children))

(defmethod node-markup ((node ui:tabs) entry children)
  (let ((active (entry-prop entry :active))
        (enabled (entry-prop entry :enabled)))
    (tag "section" '()
         (tag "nav" (list :role "tablist")
              (loop for (key . label) in (entry-prop entry :tabs)
                    for index from 0
                    collect (sender "select" (show label) enabled
                                    :role "tab"
                                    :aria-selected (if (equal key active) "true" "false")
                                    :data-ui-index index)))
         (tag "div" (list :role "tabpanel") children))))

(defun sort-request (name sort)
  "What a click on the header of column NAME asks for: NAME, or -NAME when the
table is sorted by NAME ascending now."
  (if (equal sort name) (format nil "-~A" name) name))

(defun sort-state (name sort)
  (cond ((equal sort name) "ascending")
        ((equal sort (format nil "-~A" name)) "descending")))

(defmethod node-markup ((node ui:table) entry children)
  (declare (ignore children))
  (let* ((columns (entry-prop entry :columns))
         (rows (entry-prop entry :rows))
         (sort (entry-prop entry :sort))
         (page (entry-prop entry :page))
         (page-count (entry-prop entry :page-count))
         (enabled (entry-prop entry :enabled))
         (mode (find (entry-prop entry :selection-mode) '(:single :multiple)))
         (activate (and enabled (not mode) (entry-prop entry :on-activate)))
         (width (max 1 (length columns))))
    (flet ((header-cell (column)
             (let* ((name (getf column :name))
                    (header (show (or (getf column :header) name))))
               (tag "th" (list :scope "col"
                               :data-align (getf column :align)
                               :aria-sort (and name (sort-state name sort)))
                    (if (and (getf column :sortable) name)
                        (sender "sort" header enabled :data-ui-value (sort-request name sort))
                        header))))
           (row (key cells)
             (tag "tr" (cond ((not (integerp key)) '())
                             (activate (list :data-ui-send "activate" :data-ui-index key :tabindex 0))
                             (mode (list :id (format nil "row-~D-~D" (entry-handle entry) key)
                                         :data-ui-index key
                                         :aria-selected (let ((selected (row-selected entry key)))
                                                          (cond ((eq selected :none) nil)
                                                                (selected "true")
                                                                (t "false"))))))
                  (loop for cell in cells
                        for index from 0
                        collect (tag "td" (list :data-align (getf (nth index columns) :align))
                                     (cell-content cell))))))
      (tag "table" (and mode
                        ;; the table takes the keys and moves a cursor through its rows
                        (append (list :role "grid" :tabindex (and enabled 0))
                                (list-attributes entry "table" mode)))
           (let ((caption (entry-prop entry :caption)))
             (and caption (tag "caption" '() (show caption))))
           (tag "thead" '() (tag "tr" '() (mapcar #'header-cell columns)))
           (tag "tbody" '()
                (if rows
                    (loop for (key . cells) in rows collect (row key cells))
                    (tag "tr" '() (tag "td" (list :colspan width) (show (entry-prop entry :empty))))))
           (and (integerp page)
                (tag "tfoot" '()
                     (tag "tr" '()
                          (tag "td" (list :colspan width)
                               (sender "page" "Previous" (and enabled (> page 1)) :data-ui-value (1- page))
                               (if (integerp page-count)
                                   (format nil " Page ~D of ~D " page page-count)
                                   (format nil " Page ~D " page))
                               (sender "page" "Next"
                                       (and enabled (or (not (integerp page-count)) (< page page-count)))
                                       :data-ui-value (1+ page))))))))))

;;; the nodes canvas does not have: rendered in the page

(defmethod node-markup ((node ui:menu-bar) entry children)
  (declare (ignore entry))
  (tag "nav" '() children))

(defmethod node-markup ((node ui:menu) entry children)
  (let ((label (show (entry-prop entry :label)))
        (above (entry-above *rendering* entry)))
    (if (and above (typep (entry-node above) 'ui:window))
        ;; a context menu: out of flow until the script shows it at a node
        (tag "div" (list :popover "manual" :role "menu" :aria-label label :tabindex -1) children)
        (tag "details" '() (tag "summary" '() label)
             (tag "div" (list :role "menu" :aria-label label) children)))))

(defun aria-chord (chord)
  "CHORD, without Mod, as aria-keyshortcuts has it: Control where canvas-protocol
says Ctrl."
  (if (eql 0 (search "Ctrl+" chord))
      (concatenate 'string "Control+" (subseq chord 5))
      chord))

(defmethod node-markup ((node ui:menu-item) entry children)
  (declare (ignore children))
  (let* ((shortcut (entry-prop entry :shortcut))
         ;; what Mod is on most platforms; on Apple's the static script says it
         (keys (and shortcut (canvas:resolve-key-chord (show shortcut) :other)))
         (above (entry-above *rendering* entry))
         (role (and above (typep (entry-node above) 'ui:menu)
                    (case (entry-prop entry :kind)
                      (:check "menuitemcheckbox")
                      (:radio "menuitemradio")
                      (t "menuitem"))))
         (checked (if (entry-prop entry :checked) "true" "false"))
         (marks (and role (string/= role "menuitem"))))
    (tag "button" (list :type "button" :role role :data-ui-send "click"
                        :data-ui-shortcut shortcut
                        :aria-keyshortcuts (and keys (aria-chord keys))
                        :aria-checked (and marks checked)
                        :aria-pressed (and (not marks) (entry-prop entry :checked) "true"))
         (show (entry-prop entry :label))
         (and keys (list " " (tag "kbd" '() keys))))))

(defmethod node-markup ((node ui:menu-separator) entry children)
  (declare (ignore entry children))
  (tag "hr" '()))

(defmethod node-markup ((node ui:tray) entry children)
  (let ((enabled (entry-prop entry :enabled)))
    (tag "aside" '()
         (sender "click" (show (or (entry-prop entry :tooltip) (entry-prop entry :icon) "Tray")) enabled)
         children)))

(defun modal (entry rank kind title children &rest attributes)
  "The element of the modal surface ENTRY: a <dialog>, which the static script
shows over the page, the highest RANK on top. KIND is the event that Escape
reports, if any. TITLE names it, unless the program gives it a name."
  (let ((id (and title (format nil "modal-title-~D" (entry-handle entry)))))
    (tag "dialog"
         (append attributes
                 (list :data-ui-modal rank :data-ui-dismiss kind
                       :aria-labelledby (and (not (entry-a11y entry :label)) id)))
         (and title (tag "h2" (list :id id) (show title)))
         children)))

(defun dismissal (entry default)
  "The attributes that tell the static script which gestures of the user ask for
the :ON-CLOSE of ENTRY's node, :DISMISS being DEFAULT when the tree says nothing."
  (let ((dismiss (or (entry-prop entry :dismiss) default)))
    (when (and (entry-prop entry :on-close) (not (eq dismiss :none)))
      (list :data-ui-dismiss "close"
            :data-ui-outside (eq dismiss :any)))))

(defmethod node-markup ((node ui:dialog) entry children)
  (let* ((title (entry-prop entry :title))
         (closes (entry-prop entry :on-close))
         (content (append children
                          (and closes
                               (list (sender "close" "Close" (entry-prop entry :enabled)))))))
    (if (entry-prop entry :modal)
        (modal entry 20 (and closes (not (eq (entry-prop entry :dismiss) :none)) "close")
               title content)
        (let ((id (and title (format nil "modal-title-~D" (entry-handle entry)))))
          (tag "section" (append (list :role "dialog" :popover "manual" :data-popover "center"
                                       :data-ui-float ""
                                       :aria-labelledby (and (not (entry-a11y entry :label)) id))
                                 (dismissal entry :request))
               (and title (tag "h2" (list :id id) (show title)))
               content)))))

(defmethod node-markup ((node ui:alert) entry children)
  (declare (ignore children))
  (let ((kind (entry-prop entry :kind))
        (enabled (entry-prop entry :enabled))
        (closes (entry-prop entry :on-close))
        (text-id (format nil "modal-text-~D" (entry-handle entry))))
    (modal entry 40 (and closes "close")
           (or (entry-prop entry :title) (string-capitalize kind))
           (cons (tag "p" (list :id text-id) (show (entry-prop entry :text)))
                 (or (loop for (label) in (entry-prop entry :buttons) for index from 0
                           collect (sender "button" (show label) enabled :data-ui-index index))
                     ;; with nothing to press nobody without Escape gets out
                     (and closes (list (sender "close" "OK" enabled)))))
           :role "alertdialog" :data-alert kind :aria-describedby text-id)))

(defmethod node-markup ((node ui:file-chooser) entry children)
  ;; a page gets no file paths from the system: the user types them, one a line
  (declare (ignore children))
  (let ((title (entry-prop entry :title))
        (enabled (entry-prop entry :enabled))
        (multiple (entry-prop entry :multiple)))
    (modal entry 30 (and (entry-prop entry :on-cancel) "cancel") title
           (list (tag "label" '()
                      (if multiple "Paths, one a line" "Path")
                      (if multiple
                          (tag "textarea" (list :data-ui-paths t :rows 3 :disabled (not enabled)))
                          (tag "input" (list :type "text" :data-ui-paths t :disabled (not enabled)))))
                 (and (entry-prop entry :on-choose) (sender "choose" "Choose" enabled))
                 (and (entry-prop entry :on-cancel) (sender "cancel" "Cancel" enabled)))
           :data-chooser (entry-prop entry :mode))))

(defmethod node-markup ((node ui:drawing-view) entry children)
  ;; a placeholder until U4
  (declare (ignore entry children))
  (tag "div" (list :role "img")))

;;; ---- what every node carries ----

(defun handler-kind (entry prop kind)
  "The kind the handler PROP of ENTRY's node reports where that is not KIND."
  (let ((node (entry-node entry)))
    (cond ((and (eq prop :on-select) (not (typep node 'ui:tabs)))
           (and (member (entry-prop entry :selection-mode) '(:single :multiple)) "pick"))
          ((typep node 'ui:combobox)
           ;; a person can choose without a handler: the page is not the one to know
           (if (eq prop :on-change) nil kind))
          ;; the files the platform drops on a window: WEBVIEW-INJECT
          ((and (eq prop :on-drop) (typep node 'ui:window)) nil)
          (t kind))))

(defun owned-kinds (entry)
  "The kinds that report the view-owned props of ENTRY's node."
  (loop with node = (entry-node entry)
        for prop in (owned-props node)
        for kind = (cond ((eq prop (reported-prop node :change)) "change")
                         ((eq prop (reported-prop node :toggle)) "toggle")
                         ((typep node 'ui:tabs) "select")
                         (t "pick"))
        unless (typep node 'ui:combobox) collect kind))

(defun lazy-item-p (entry)
  "True for a tree item whose rows come when it is opened."
  (and (typep (entry-node entry) 'ui:tree-item)
       (entry-prop entry :on-range)
       (null (entry-children entry))
       (not (eql (entry-prop entry :total) 0))))

(defun listed-kinds (entry &optional (commit (entry-marked-at entry)))
  "The event kinds ENTRY's node reports now: one per handler it has and per prop
the view owns, none while it is disabled or invisible, no change of a read-only
field. The same list gates the event route, where COMMIT is the one the page
showed: a change made before the page had the read-only mark is one more kind."
  (when (and (entry-prop entry :enabled) (entry-prop entry :visible))
    (let* ((combobox (typep (entry-node entry) 'ui:combobox))
           (kinds (append (loop for (prop . kind) in +handler-kinds+
                                when (entry-prop entry prop)
                                  collect (handler-kind entry prop kind))
                          (owned-kinds entry)
                          (when (and (typep (entry-node entry) 'ui:alert) (entry-prop entry :buttons))
                            (list "button"))
                          (when combobox (list "pick"))
                          (when (and combobox (entry-prop entry :free)) (list "search"))
                          (when (lazy-item-p entry) (list "toggle")))))
      (when (and (entry-prop entry :read-only) (>= commit (entry-marked-at entry)))
        (setf kinds (set-difference kinds '("change" "pick" "search") :test #'equal)))
      ;; in the order of the first of each
      (remove-duplicates (remove nil kinds) :test #'string= :from-end t))))

(defun input-entry-p (entry)
  "True when ENTRY's node shows as a label around a control."
  (typep (entry-node entry) '(or canvas:input-component ui:combobox)))

(defun merged-name (backend entry)
  "The names under ENTRY in tree order, joined: what a :MERGE node is called.
A secret node gives no name but its :A11Y :LABEL."
  (let ((names '()))
    (labels ((walk (entry)
               (dolist (child (entry-child-entries backend entry))
                 (let ((name (cond ((entry-secret-p child) (entry-a11y child :label))
                                   ((typep (entry-node child) 'ui:ui-node)
                                    (ui:node-name (entry-node child))))))
                   (if name (push name names) (walk child))))))
      (walk entry))
    (and names (format nil "~{~A~^ ~}" (nreverse names)))))

(defun show-number (number)
  "NUMBER as HTML has it: an integer or a decimal."
  (if (integerp number)
      (format nil "~D" number)
      (string-right-trim "." (string-right-trim "0" (format nil "~,6F" number)))))

(defun combobox-text (entry)
  "What stands in the input of a combobox: its text, or else the label of the
option chosen, or the value where any string is one."
  (let* ((value (entry-prop entry :value))
         (chosen (and value (child-with-key *rendering* entry value))))
    (cond ((entry-prop entry :text))
          (chosen (entry-prop chosen :label))
          ((entry-prop entry :free) value))))

(defun note-id (entry what)
  "The id of the element with the description or the error of ENTRY's node."
  (format nil "~A-~D" what (entry-handle entry)))

(defun entry-notes (entry)
  "The description and the error of the field ENTRY as (id text role)."
  (loop for (prop what role) in '((:description "hint" nil) (:error "error" "alert"))
        for text = (entry-prop entry prop)
        when (stringp text) collect (list (note-id entry what) text role)))

(defun described-by (entry)
  (let ((notes (entry-notes entry)))
    (and notes (format nil "~{~A~^ ~}" (mapcar #'first notes)))))

(defun echo-attributes (entry)
  "The plist of the control's echo attribute: what the user (or the program) put
into the control. Never a secret's value."
  (let ((node (entry-node entry)))
    (cond ((typep node '(or ui:checkbox ui:switch))
           (list "data-ui-mixed" (eq (entry-prop entry :checked) :mixed)
                 "checked" (and (entry-prop entry :checked)
                                (not (eq (entry-prop entry :checked) :mixed)))))
          ((entry-secret-p entry) '())
          ((typep node '(or ui:select-input ui:textarea)) '())
          (t (let ((value (if (typep node 'ui:combobox)
                              (combobox-text entry)
                              (entry-prop entry :value))))
               (list "value" (cond ((realp value) (show-number value))
                                   (value (show value)))))))))

(defun select-option (control value read-only)
  "CONTROL, a select, with the option of VALUE selected. READ-ONLY: the others
cannot be picked (HTML has no readonly for a select)."
  (let ((value (and value (show value))))
    (with-children control
      (mapcar (lambda (option)
                (if (and (html:html-element-p option)
                         (string= (html:html-element-name option) "option"))
                    (let ((selected (and value
                                         (equal (cdr (assoc "value" (html:html-element-attributes option)
                                                            :test #'string=))
                                                value))))
                      (with-attributes option
                        "disabled" (and read-only (not selected))
                        "selected" selected))
                    option))
              (html:html-element-children control)))))

(defun decorate-control (entry control)
  (let* ((node (entry-node entry))
         ;; HTML has readonly for text only: the script holds the others, and
         ;; SELECT-OPTION a select
         (held (typep node '(or ui:checkbox ui:switch ui:slider ui:select-input)))
         (control (apply #'with-attributes control
                         (append (list "type" (if (and (entry-secret-p entry) (not held)
                                                       (string= (html:html-element-name control) "input"))
                                                  "password"
                                                  (cdr (assoc "type" (html:html-element-attributes control)
                                                              :test #'string=))))
                                 (list "aria-label" (entry-a11y entry :label)
                                       "aria-description" (entry-a11y entry :description)
                                       "aria-describedby" (described-by entry)
                                       "aria-live" (entry-a11y entry :live)
                                       "aria-invalid" (and (entry-prop entry :error) "true")
                                       "disabled" (not (entry-prop entry :enabled))
                                       "readonly" (and (entry-prop entry :read-only) (not held))
                                       "aria-readonly" (and (entry-prop entry :read-only) held "true"))
                                 (list* "data-ui-secret"       ; a textarea has no password type: the script's style draws marks
                                        (and (entry-secret-p entry) (typep node 'ui:textarea))
                                        (echo-attributes entry))))))
    (cond ((entry-secret-p entry) control)
          ((typep node 'ui:select-input) (select-option control (entry-prop entry :value) (entry-prop entry :read-only)))
          ((typep node 'ui:textarea)
           (let ((value (entry-prop entry :value)))
             (with-children control (if value (text-nodes (show value)) '()))))
          (t control))))

(defun decorate-radios (entry fieldset)
  "FIELDSET, the markup of a radio group, with the state of the group and of
each radio button."
  (labels ((walk (element)
             (cond ((not (html:html-element-p element)) element)
                   ((control-element-p element)
                    (let ((value (cdr (assoc "value" (html:html-element-attributes element) :test #'string=))))
                      (with-attributes element
                        "disabled" (not (entry-prop entry :enabled))
                        "aria-readonly" (and (entry-prop entry :read-only) "true")
                        "checked" (and (entry-prop entry :value) (equal value (entry-prop entry :value))))))
                   (t (with-children element (mapcar #'walk (html:html-element-children element)))))))
    (with-attributes (walk fieldset)
      "role" "radiogroup"
      "aria-label" (entry-a11y entry :label)
      "aria-description" (entry-a11y entry :description)
      "aria-describedby" (described-by entry)
      "aria-live" (entry-a11y entry :live)
      "aria-required" (and (entry-prop entry :required) "true")
      "aria-readonly" (and (entry-prop entry :read-only) "true")
      "aria-invalid" (and (entry-prop entry :error) "true"))))

(defun context-menu-handle (backend entry)
  "The handle of the menu ENTRY's node names, a child of its window, or NIL."
  (let* ((key (entry-prop entry :context-menu))
         (window (and key
                      (loop for at = (entry-above backend entry) then (entry-above backend at)
                            while at
                            when (typep (entry-node at) 'ui:window) return at)))
         (menu (and window (child-with-key backend window key 'ui:menu))))
    (and menu (entry-handle menu))))

(defun row-position (backend entry)
  "Which row of its collection ENTRY's node is, from 0; NIL when it is none."
  (let* ((parent (entry-above backend entry))
         (at (and parent (typep (entry-node parent) 'ui:collection)
                  (position (entry-handle entry) (entry-children parent)))))
    (and at (or (nth at (entry-prop parent :indices))
                (+ at (or (entry-prop parent :offset) 0))))))

(defun decorate (backend entry element)
  "ELEMENT, the markup of ENTRY's node, with the id, the role, the event listing,
what every node can have and the accessibility attributes. The echo attribute
goes last. ENTRY is the page's (PAGE-ENTRY); the handles come from the tree's."
  (let* ((node (entry-node entry))
         (real (find-entry backend (entry-handle entry)))
         (input (input-entry-p entry))
         (parent (entry-above backend entry))
         (kinds (listed-kinds real))
         (merge (entry-a11y entry :merge))
         (label (or (entry-a11y entry :label) (and merge (merged-name backend entry))))
         (button (string= (html:html-element-name element) "button"))
         (element (cond ((typep node 'ui:radio-group) (decorate-radios entry element))
                        (input (rewrite-control element (lambda (control) (decorate-control entry control))))
                        (t element)))
         (element (if input
                      (with-children element
                        (append (html:html-element-children element)
                                (loop for (id text role) in (entry-notes entry)
                                      collect (tag "small" (list :id id :role role) text))))
                      element)))
    (apply #'with-attributes element
           (append (list "id" (format nil "ui-~D" (entry-handle entry))
                         "data-ui-role" (string-downcase (ui:node-role node))
                         "data-ui-events" (and kinds (format nil "~{~A~^ ~}" kinds)))
                   (unless input
                     (append (and label (list "aria-label" label))
                             (list "aria-description" (entry-a11y entry :description)
                                   "aria-live" (entry-a11y entry :live))))
                   (list "title" (entry-prop entry :tooltip)
                         "aria-busy" (and (entry-prop entry :busy) "true")
                         "draggable" (and (entry-prop entry :drag) (entry-prop entry :enabled) "true")
                         "data-ui-menu" (context-menu-handle backend real)
                         "data-ui-pos" (and parent (entry-prop parent :on-range) (row-position backend real)))
                   (when (or (entry-a11y entry :hidden) (and parent (entry-a11y parent :merge)))
                     (list "aria-hidden" "true"))
                   (list "hidden" (not (entry-prop entry :visible)))
                   (when button
                     (list "disabled" (not (entry-prop entry :enabled))))
                   (when (typep node 'ui:details)
                     (list "open" (and (entry-prop entry :open) t)))))))

;;; ---- entries to elements ----

(defun application-element (children)
  "The element of handle 0 without the two attributes that depend on the commit
and the server (APPLICATION-ROOT adds them)."
  (tag "main" (list :id "ui-0") children))

(defun application-root (element commit event-path)
  "#ui-0 as the page gets it: the commit it shows and the event route."
  (html:make-html-element "main"
                          :attributes (list (cons "id" "ui-0")
                                            (cons "data-ui-commit" (princ-to-string commit))
                                            (cons "data-ui-event" (or event-path "")))
                          :children (html:html-element-children element)))

(defun entry-element (backend entry)
  "The element of ENTRY's subtree, cached. The one code path of the document,
of a frame and of a reconnect."
  (or (entry-html entry)
      (setf (entry-html entry)
            (let* ((*rendering* backend)
                   (canvas:*canvas-resolver* (backend-resolver backend))
                   (children (mapcar (lambda (child) (entry-element backend child))
                                     (entry-child-entries backend entry)))
                   (entry (page-entry backend entry)))
              (if (zerop (entry-handle entry))
                  (application-element children)
                  (decorate backend entry
                            (as-element (node-markup (entry-node entry) entry children))))))))
