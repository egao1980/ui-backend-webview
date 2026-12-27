(in-package #:ui-backend-webview)

;;; Markup of the nodes of ui-protocol 0.8.0 (slice UN): the leaves, the
;;; containers, the anchored nodes and the collections of rows. Native HTML where
;;; there is an element for it, ARIA where there is none. What moves (the cursor of a
;;; list, a divider, a menu) is the static script's; what is selected or open is
;;; the tree's, and the page reports a gesture by handle.

;;; ---- leaves ----

(defmethod node-markup ((node ui:heading) entry children)
  (declare (ignore children))
  (canvas:render (canvas:heading (show (entry-prop entry :text)) :level (entry-prop entry :level))))

(defmethod node-markup ((node ui:separator) entry children)
  (declare (ignore entry children))
  (canvas:render node))

(defmethod node-markup ((node ui:progress) entry children)
  (declare (ignore children))
  (canvas:render (canvas:progress :value (entry-prop entry :value)
                                  :max (or (entry-prop entry :max) 1)
                                  :label (entry-prop entry :label))))

(defun inside-page-p (href)
  "True for a target that opens no other page: a fragment, or a mail address."
  (or (eql 0 (search "#" href)) (eql 0 (search "mailto:" href :test #'char-equal))))

(defmethod node-markup ((node ui:link) entry children)
  (declare (ignore children))
  (let ((href (entry-prop entry :href))
        (enabled (entry-prop entry :enabled)))
    (tag "a" (append (cond ((not enabled) (list :role "link" :aria-disabled "true"))
                           ((not href) (list :role "link" :tabindex 0))
                           ((inside-page-p href) (list :href href))
                           ;; the page is the program's window: a link opens beside it
                           (t (list :href href :target "_blank" :rel "noopener noreferrer")))
                     (list :data-ui-send (and (entry-prop entry :on-click) "click")))
         (show (entry-prop entry :label)))))

;;; ---- fields ----

(defmethod node-markup ((node ui:slider) entry children)
  (declare (ignore children))
  (canvas:render (canvas:slider (entry-prop entry :name)
                                :label (entry-prop entry :label)
                                :min (or (entry-prop entry :min) 0)
                                :max (or (entry-prop entry :max) 100)
                                :step (entry-prop entry :step)
                                :required (entry-prop entry :required))))

(defmethod node-markup ((node ui:switch) entry children)
  (declare (ignore children))
  ;; canvas.css draws the switch where the input has data-switch
  (rewrite-control (canvas:render (canvas:switch (entry-prop entry :name)
                                    :label (entry-prop entry :label)
                                    :value (or (entry-prop entry :value) "on")))
                   (lambda (control) (with-attributes control "data-switch" t))))

(defmethod node-markup ((node ui:radio-group) entry children)
  (declare (ignore children))
  (canvas:render (canvas:radio-group (entry-prop entry :name) (entry-prop entry :options)
                                     :legend (entry-prop entry :legend)
                                     :required (entry-prop entry :required))))

;;; ---- containers ----

(defmethod node-markup ((node ui:item-list) entry children)
  (canvas:render (canvas:item-list (rendered children) :ordered (entry-prop entry :ordered))))

(defmethod node-markup ((node ui:toolbar) entry children)
  (canvas:render (canvas:toolbar (rendered children)
                                 :label (entry-prop entry :label)
                                 :orientation (or (entry-prop entry :orientation) :horizontal))))

(defmethod node-markup ((node ui:status-bar) entry children)
  (declare (ignore entry))
  (canvas:render (canvas:status-bar (rendered children))))

(defmethod node-markup ((node ui:scroll) entry children)
  (canvas:render (canvas:scroll (rendered children)
                                :direction (or (entry-prop entry :direction) :vertical)
                                :label (entry-prop entry :label))))

(defmethod node-markup ((node ui:split) entry children)
  (let* ((direction (or (entry-prop entry :direction) :horizontal))
         (moves (and (entry-prop entry :enabled)
                     (or (entry-prop entry :on-change) (owned-props node))))
         (position (or (entry-prop entry :position) (and moves 50)))
         (element (canvas:render (canvas:split (rendered children) :direction direction :position position)))
         (panes (loop for pane in (html:html-element-children element)
                      for index from 0
                      collect (with-attributes pane "id" (format nil "pane-~D-~D" (entry-handle entry) index)))))
    (with-children element
      (if moves
          (list (first panes)
                (tag "div" (list :role "separator" :tabindex 0
                                 :aria-label (or (entry-a11y entry :label) "Divider")
                                 ;; the line between panes side by side stands upright
                                 :aria-orientation (if (eq direction :horizontal) "vertical" "horizontal")
                                 :aria-valuenow position :aria-valuemin 1 :aria-valuemax 99
                                 :aria-controls (format nil "pane-~D-0" (entry-handle entry))))
                (second panes))
          panes))))

;;; ---- anchored ----

(defun anchor-id (entry)
  "The id of what the popover ENTRY stands at: the sibling its :ANCHOR names, else
the node it is in."
  (let* ((real (find-entry *rendering* (entry-handle entry)))
         (above (entry-above *rendering* real))
         (key (entry-prop real :anchor))
         (sibling (and key above (child-with-key *rendering* above key))))
    (format nil "ui-~D" (entry-handle (or sibling above real)))))

(defmethod node-markup ((node ui:popover) entry children)
  (let ((dismiss (dismissal entry :any)))
    (tag "div" (append (list :popover "manual" :role "dialog" :data-ui-float ""
                             :data-ui-anchor (anchor-id entry))
                       dismiss)
         children
         ;; at :ANY a press outside closes it, at :REQUEST a control has to
         (and dismiss (eq (entry-prop entry :dismiss) :request)
              (sender "close" "Close" (entry-prop entry :enabled))))))

;;; ---- collections of rows ----

(defun row-space (tag from count)
  "An element in place of COUNT rows from FROM on that are not mounted."
  (tag tag (list :role "presentation" :data-ui-from from :data-ui-space count)))

(defun windowed (entry children tag)
  "CHILDREN, the mounted rows of the collection ENTRY, with a TAG element for each
stretch of rows that are not, when the program can be asked for them."
  (if (entry-prop entry :on-range)
      (let ((next 0)
            (total (entry-prop entry :total)))
        (append (loop for child in children
                      for handle in (entry-children entry)
                      for at = (row-position *rendering* (find-entry *rendering* handle))
                      when (> at next) collect (row-space tag next (- at next))
                        collect child
                      do (setf next (max next (1+ at))))
                (when (and (integerp total) (> total next))
                  (list (row-space tag next (- total next))))))
      children))

(defun range-attributes (entry)
  "What tells the static script that ENTRY's node can be asked for rows, and of
how many."
  (let ((total (entry-prop entry :total)))
    (list :data-ui-range (and (entry-prop entry :on-range) (integerp total) total))))

(defun list-attributes (entry kind mode)
  "The attributes of a list of rows that takes the keys."
  (append (list :data-ui-rows kind :data-ui-select (string-downcase mode)
                :aria-multiselectable (and (eq mode :multiple) "true"))
          (range-attributes entry)))

(defmethod node-markup ((node ui:collection) entry children)
  (apply #'with-attributes
         (canvas:render (canvas:stack (rendered (windowed entry children "div"))
                                      :gap (or (entry-prop entry :gap) :m)
                                      :direction (or (entry-prop entry :direction) :vertical)))
         (list "data-ui-range" (second (range-attributes entry)))))

(defun row-attributes (entry selected)
  "What the row ENTRY says of itself: SELECTED is :NONE where nothing is, else true
or false; where it stands in its collection."
  (let* ((above (entry-above *rendering* entry))
         (total (entry-prop above :total))
         (at (row-position *rendering* (find-entry *rendering* (entry-handle entry)))))
    (list :aria-selected (cond ((eq selected :none) nil) (selected "true") (t "false"))
          :aria-disabled (and (not (entry-prop entry :enabled)) "true")
          :aria-posinset (and at (1+ at))
          ;; -1: not known
          :aria-setsize (or total (if (entry-prop above :on-range) -1 (length (entry-children above)))))))

(defun row-selected (list key)
  "Is the row of KEY selected in LIST, an entry with the selection model? :NONE when
it takes no selection or must not say."
  (if (or (entry-secret-p list)
          (not (member (entry-prop list :selection-mode) '(:single :multiple))))
      :none
      (and (member key (entry-prop list :selected) :test #'equal) t)))

(defmethod node-markup ((node ui:option) entry children)
  (declare (ignore children))
  (let* ((above (entry-above *rendering* entry))
         (key (entry-key *rendering* entry))
         (description (entry-prop entry :description)))
    (tag "li" (list* :role "option"
                     (row-attributes entry
                                     (cond ((not (typep (entry-node above) 'ui:combobox)) (row-selected above key))
                                           ((entry-secret-p above) :none)
                                           (t (equal key (entry-prop above :value))))))
         (show (entry-prop entry :label))
         (and description (tag "small" '() (show description))))))

(defmethod node-markup ((node ui:listbox) entry children)
  (tag "ul" (append (list :role "listbox" :aria-label (entry-prop entry :label)
                          :tabindex (and (entry-prop entry :enabled) 0)
                          :aria-disabled (and (not (entry-prop entry :enabled)) "true")
                          :aria-orientation (and (eq (entry-prop entry :direction) :horizontal) "horizontal"))
                    (list-attributes entry "listbox" (entry-prop entry :selection-mode)))
       (windowed entry children "li")))

(defmethod node-markup ((node ui:tree) entry children)
  (tag "ul" (append (list :role "tree" :aria-label (entry-prop entry :label)
                          :tabindex (and (entry-prop entry :enabled) 0)
                          :aria-disabled (and (not (entry-prop entry :enabled)) "true"))
                    (list-attributes entry "tree" (entry-prop entry :selection-mode)))
       (windowed entry children "li")))

(defun tree-of (entry)
  "The entry of the tree the item ENTRY is in, and the level of the item, from 1."
  (loop for at = (entry-above *rendering* entry) then (entry-above *rendering* at)
        for level from 1
        while at
        when (typep (entry-node at) 'ui:tree) return (values at level)))

(defmethod node-markup ((node ui:tree-item) entry children)
  (multiple-value-bind (tree level) (tree-of entry)
    (let ((branch (not (eql (entry-prop entry :total) 0)))
          (open (entry-prop entry :expanded)))
      (tag "li" (append (list :role "treeitem" :aria-level level
                              :aria-expanded (and branch (if open "true" "false")))
                        (row-attributes entry (row-selected tree (key-path *rendering* entry tree))))
           (tag "div" (list :data-row "")
                (tag "span" (list :data-marker "" :aria-hidden "true"))
                (show (entry-prop entry :label)))
           ;; the program may give the rows of a closed item: they are there, hidden
           (and branch
                (tag "ul" (list* :role "group" :hidden (not open) (range-attributes entry))
                     (windowed entry children "li")))))))

(defmethod node-markup ((node ui:combobox) entry children)
  (let ((list-id (format nil "list-~D" (entry-handle entry)))
        (label (entry-prop entry :label)))
    (tag "div" '()
         (tag "label" '()
              (and label (show label))
              (tag "input" (list :type "text" :role "combobox" :name (entry-prop entry :name)
                                 :placeholder (entry-prop entry :placeholder)
                                 :required (entry-prop entry :required)
                                 :autocomplete "off" :aria-autocomplete "list" :aria-haspopup "listbox"
                                 :aria-expanded "false" :aria-controls list-id)))
         (tag "ul" (append (list :id list-id :popover "manual" :role "listbox"
                                 :aria-label (and label (show label)))
                           (list-attributes entry "combobox" :single))
              (windowed entry children "li")))))
