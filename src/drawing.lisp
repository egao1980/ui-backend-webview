(in-package #:ui-backend-webview)

;;; A drawing (#42): CANVAS:DRAWING-NODE, that is the drawing backend in use, makes the picture of a
;;; draw list. It is made in the op that brings the list and kept in the entry (backend-create and
;;; backend-set in model.lisp): a list that is none, or an operation that nobody can draw, is an
;;; error of that op, and the restart CONTINUE of the UI-BACKEND-ERROR leaves the picture before it.

(defun asset-address (source)
  "The address of the image SOURCE, the name of an asset of canvas-protocol; NIL for anything else."
  (and (stringp source)
       (member source (canvas:asset-names) :test #'string=)
       (canvas:resolve-asset-url canvas:*canvas-resolver* source)))

(defun draw (backend entry &optional changed value)
  "UI thread: the picture of the drawing ENTRY, whose prop CHANGED will be VALUE. NIL when ENTRY is
no drawing or the picture stays as it is."
  (when (and (typep (entry-node entry) 'ui:drawing-view)
             (member changed '(nil :draw-list :width :height)))
    (flet ((prop (name) (if (eq name changed) value (entry-prop entry name))))
      (let ((canvas:*canvas-resolver* (backend-resolver backend)))
        (canvas:drawing-node (prop :draw-list) :width (prop :width) :height (prop :height)
                                               :id (format nil "ui-~D-drawing" (entry-handle entry))
                                               :image-href #'asset-address)))))

(defun tell-dead-handlers (backend entry)
  "UI thread: warn, once a run, when the drawing ENTRY has a handler. The page does not report the
pointer and the keys of a drawing yet (#47)."
  (when (and (typep (entry-node entry) 'ui:drawing-view)
             (or (entry-prop entry :on-pointer) (entry-prop entry :on-key))
             (not (backend-told-dead-handlers-p backend)))
    (setf (backend-told-dead-handlers-p backend) t)
    (ui:ui-backend-warn (backend-run backend) 'ui:backend-create
                        :message "a drawing in a page does not report the pointer or keys yet")))

(defmethod node-markup ((node ui:drawing-view) entry children)
  (declare (ignore children))
  (if (entry-secret-p entry)
      (tag "div" (list :role "img") +secret-marks+)
      (tag "div" (list :role "img")
           ;; one node for assistive technology: the texts in the picture are none
           (with-attributes (entry-drawing entry) "aria-hidden" "true"))))
