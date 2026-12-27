(in-package #:ui-backend-webview)

;;; ui-layout's CONSTRAINED container (#9; the system ui-backend-webview/layout).
;;; Without this file it is the stack it inherits from.
;;;
;;; The page knows the sizes, this side has the solver. The static script measures
;;; the container and its children (UI-SIZES, server.lisp) whenever one of them can
;;; have changed, and gets the rectangles back as an event of its stream, not as a
;;; frame: nothing is swapped. When a text wraps at the width it got, the script
;;; measures again; that ends when nothing changes. Every page has its own width, so
;;; its own solver session.
;;;
;;; What is secret is measured as the page shows it: marks, however long the text is.

(defmethod node-markup ((node ui-layout:constrained) entry children)
  (declare (ignore entry children))
  (with-attributes (call-next-method) "data-ui-constrained" ""))

(defstruct solving
  "A layout-session and what it was last asked."
  (session nil) (asked nil) (feasible t))

(defstruct placing
  "What a container keeps for a page: the layout at the height it has, the one as high
as the contents, and what the page measured last with the constraints it was for."
  page (placed (make-solving)) (natural (make-solving)) (warned nil) constraints measured)

(defun solve-boxes (solving constraints content width height)
  "=> the rectangles of the last layout that could hold."
  (let ((asked (list constraints content width height))
        (before (solving-asked solving)))
    (unless (equal asked before)
      (setf (solving-asked solving) nil)
      (if (and before (equal (subseq asked 0 2) (subseq before 0 2)))
          (ui-layout:layout-resize (solving-session solving) width height)
          (let ((layout (ui-layout:make-layout :children (mapcar #'first content) :constraints constraints
                                               :width width :height height :content content)))
            (if (solving-session solving)
                (ui-layout:layout-session-follow (solving-session solving) layout)
                (setf (solving-session solving) (ui-layout:make-layout-session layout)))))
      (setf (solving-feasible solving) t)
      (handler-bind ((ui-layout:layout-infeasible
                       (lambda (condition)
                         (setf (solving-feasible solving) nil)
                         (invoke-restart (find-restart 'continue condition)))))
        (ui-layout:update-layout (solving-session solving)))
      (setf (solving-asked solving) asked))
    (ui-layout:layout-session-rectangles (solving-session solving))))

(defun inside-constraints (keys)
  "Wishes that KEYS lie inside the container: with no height given, constraints from
the bottom would else be met above the top."
  (loop for key in keys
        for i from 0
        collect `(:constraint ,(intern (format nil "INSIDE-TOP-~D" i) '#:ui-backend-webview)
                              (>= (ui-layout:top ,key) 0) :strength :strong)
        collect `(:constraint ,(intern (format nil "INSIDE-BOTTOM-~D" i) '#:ui-backend-webview)
                              (<= (ui-layout:bottom ,key) (ui-layout:height :self)) :strength :strong)))

(defun page-placing (backend entry page)
  "What the container ENTRY keeps for PAGE; what it kept for pages that have gone is
dropped."
  (setf (entry-layouts entry)
        (bt:with-lock-held ((backend-lock backend))
          (remove-if-not (lambda (placing) (page-mailbox backend (placing-page placing)))
                         (entry-layouts entry))))
  (or (find page (entry-layouts entry) :key #'placing-page)
      (first (push (make-placing :page page) (entry-layouts entry)))))

(defun warn-once (path placing)
  "Log the report of a layout that cannot hold, once until one holds again."
  (let ((solving (placing-placed placing)))
    (cond ((solving-feasible solving) (setf (placing-warned placing) nil))
          ((placing-warned placing))
          (t (setf (placing-warned placing) t)
             (log-protocol:warn (ui-layout:layout-report-text
                                 (ui-layout:layout-session-report (solving-session solving)))
                                :container path)))))

(defun note-facts (run path width height content)
  "Tell the program the sizes, as facts of its display."
  (flet ((fact (path what value)
           (ui:ui-set-view-fact run :display (ui-layout:layout-fact-name path what) value)))
    (fact path :width width)
    (fact path :height height)
    (loop for (key . sizes) in content
          do (loop for (what value) on sizes by #'cddr
                   do (fact (append path (list key)) what value)))))

(defmethod lay-out ((node ui-layout:constrained) backend entry page width height given sizes)
  (let* ((run (backend-run backend))
         (path (key-path backend entry))
         (children (loop for child in (entry-child-entries backend entry)
                         collect (cons (entry-key backend child) (entry-handle child))))
         (constraints (entry-prop entry :constraints))
         (placing (page-placing backend entry page))
         (content (loop for (key . handle) in children
                        for (natural least high) = (rest (assoc handle sizes))
                        collect (append (list key) (and natural (list :natural-width natural))
                                        (list :min-width (or least 0) :natural-height (or high 0)))))
         (natural (placing-natural placing)))
    (setf (placing-constraints placing) constraints
          (placing-measured placing) (list width height given sizes))
    (solve-boxes natural (append constraints (inside-constraints (mapcar #'car children))) content width :natural)
    (let* ((needed (ceiling (or (second (ui-layout:layout-session-size (solving-session natural))) 0)))
           (height (if given height (max height needed)))
           (rectangles (solve-boxes (placing-placed placing) constraints content width height)))
      (warn-once path placing)
      (note-facts run path width height content)
      (values needed height
              (loop for (key . rectangle) in (ui-layout:pixel-rectangles rectangles)
                    for handle = (cdr (assoc key children :test #'equal))
                    when handle collect (cons handle rectangle))))))

(defmethod lay-out-again ((node ui-layout:constrained) backend entry)
  (dolist (placing (entry-layouts entry))
    (destructuring-bind (width height given sizes) (placing-measured placing)
      ;; a child it did not measure is new in the page, which then measures again
      (unless (or (equal (placing-constraints placing) (entry-prop entry :constraints))
                  (loop for child in (entry-child-entries backend entry)
                          thereis (not (assoc (entry-handle child) sizes))))
        (multiple-value-call #'tell-layout backend entry (placing-page placing)
                             (lay-out node backend entry (placing-page placing) width height given sizes))))))
