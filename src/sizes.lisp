(in-package #:ui-backend-webview)

;;; Sizes a page measured, and the places it gets for them. Which container is laid
;;; out so, and how, is a method of LAY-OUT: constrained.lisp has the one there is.

(defgeneric lay-out (node backend entry page width height given sizes)
  (:documentation "UI thread: the page numbered PAGE has WIDTH pixels for NODE, the
container ENTRY, and HEIGHT: exactly that when GIVEN, else at least. SIZES: lists of a
child's handle, its natural width (NIL for a field: what it is given), its least
width, and its height at the width it has. => the height the contents need, the height
of the container, and the rectangles, lists of handle, left, top, width and height;
none when there is no layout to show.")
  (:method (node backend entry page width height given sizes)
    (declare (ignore node backend entry page width height given sizes))
    nil))

(defgeneric lay-out-again (node backend entry)
  (:documentation "UI thread, after a frame that may have changed NODE, the container
ENTRY: tell each page that measured it the new places, if they are others. A change
of the layout alone draws nothing again, so what is typed or open in it stays.")
  (:method (node backend entry)
    (declare (ignore node backend entry))
    nil))

(defparameter +early-events+ 64
  "How many events are kept at most for pages whose stream is not open.")

(defun keep-event (backend event page)
  "Lock held: a page can measure before its stream is open, or while it connects again.
EVENT waits for it, among the newest +EARLY-EVENTS+."
  (let ((early (append (backend-early-events backend) (list (cons page event)))))
    (setf (backend-early-events backend)
          (nthcdr (max 0 (- (length early) +early-events+)) early))))

(defun tell-layout (backend entry page needed height rectangles)
  (let ((event (sse:make-sse-event
                :event "layout"
                :data (json:encode (vector (entry-handle entry) needed height
                                           (map 'vector (lambda (r) (coerce r 'vector)) rectangles))))))
    (bt:with-lock-held ((backend-lock backend))
      (if (page-mailbox backend page)
          (post-event backend event page)
          (keep-event backend event page)))))

(defun hear-sizes (backend page handle width height given sizes)
  "UI thread: PAGE measured the container HANDLE. It gets the answer in any case: it
waits for one before it measures again."
  (let ((entry (find-entry backend handle)))
    (when entry
      (multiple-value-bind (needed height rectangles)
          (lay-out (entry-node entry) backend entry page width height given sizes)
        (when needed
          (tell-layout backend entry page needed height rectangles))))))

(deftype pixels ()
  "A size a page can have."
  '(integer 0 1000000))

(defun pixels-field (value name)
  (let ((number (decimal-field value name)))
    (unless (typep number 'pixels) (bad-request "~A is no size" name))
    number))

(defun sizes-field (value)
  "VALUE, a JSON array of [handle, natural width or null, least width, height], as lists."
  (let ((sizes (json-field value "sizes")))
    (flet ((refuse () (bad-request "sizes is not an array of sizes")))
      (unless (and (vectorp sizes) (not (stringp sizes))) (refuse))
      (loop for size across sizes
            collect (progn
                      (unless (and (vectorp size) (not (stringp size)) (= (length size) 4)
                                   (typep (aref size 0) '(integer 1))
                                   (or (json:null-p (aref size 1)) (typep (aref size 1) 'pixels))
                                   (typep (aref size 2) 'pixels)
                                   (typep (aref size 3) 'pixels))
                        (refuse))
                      (list (aref size 0)
                            (if (json:null-p (aref size 1)) nil (aref size 1))
                            (aref size 2) (aref size 3)))))))
