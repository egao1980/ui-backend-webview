(in-package #:ui-backend-webview/tests)

;;; The key chords of the static script (#13), against canvas-protocol's vectors.

(defclass chords-demo ()
  ()
  (:documentation "A menu item for every row of the vectors' resolve list. The model has the
shortcuts used, newest first."))

(defun chord-vectors (list)
  "The rows of LIST, hash tables."
  (coerce (gethash list (json:decode (uiop:read-file-string (canvas:key-chord-vectors-pathname)
                                                            :external-format :utf-8)))
          'list))

(defun chord-items ()
  (append (mapcar (lambda (row) (gethash "chord" row)) (chord-vectors "resolve"))
          (list (format nil "Ctrl+q~A" (code-char #x303)))))

(defmethod ui:ui-init ((p chords-demo)) '())

(defmethod ui:ui-update ((p chords-demo) model message) (cons (second message) model))

(defmethod ui:ui-view ((p chords-demo) model)
  (declare (ignore model))
  (ui:window (list (ui:menu-bar
                    (list (ui:menu "File" (loop for chord in (chord-items)
                                                collect (ui:menu-item chord :shortcut chord :key chord
                                                                            :on-click (list :used chord)))
                                   :key "file"))
                    :key "bar"))
             :title "Chords" :key "w"))

(deftest mod-shortcut-markup-test
  (with-webview-run (run backend (make-instance 'chords-demo))
    (let ((page (open-page backend)))
      (flet ((item (chord) (path-element page run (list "w" "bar" "file" chord))))
        (ok (has (item "Mod+Shift+z") "data-ui-shortcut" "Mod+Shift+z" "aria-keyshortcuts" "Control+Shift+z")
            "ARIA has no Mod: what it is where the platform is not Apple's")
        (ok (has (item "Mod+Meta+s") "aria-keyshortcuts" "Control+Meta+s"))
        (ok (has (item "Meta+s") "aria-keyshortcuts" "Meta+s"))))))

(deftest keys-script-test
  (with-webview-run (run backend (make-instance 'chords-demo))
    (with-page (page backend :stream nil)
      (let* ((urls (script-urls page))
             (keys (position-if (lambda (url) (ends-with "/canvas-keys.js" url)) urls))
             (own (position-if (lambda (url) (ends-with "/ui-webview.js" url)) urls)))
        (ok (and keys own (< keys own)) "canvas-protocol's functions come before the script that calls them")
        (ok (every (lambda (url) (starts-with "/" url)) urls) "every script is of the page's own origin")
        (flet ((get-script (client index)
                 (request client :get (format nil "~A~A" (origin backend) (nth index urls)))))
          (multiple-value-bind (status source response) (get-script (page-client page) keys)
            (ok (eql status 200))
            (ok (search "javascript" (header (http:response-headers response) "content-type")))
            (ok (equal source (map 'string #'code-char (canvas:asset-octets "canvas-keys.js")))
                "the asset of canvas-protocol, unchanged"))
          (ok (eql (get-script (make-client) keys) 403) "behind the same gate")
          (let ((source (nth-value 1 (get-script (page-client page) own))))
            (ok (search "canvasKeys.chord" source))
            (ok (search "canvasKeys.resolve" source))
            (ok (notany (lambda (part) (search part source)) '("function chord" "function resolve" "AltGraph" "userAgentData" "p{M}"))
                "no copy of them is left")))))))

(defun press-chords (browser events)
  "Dispatch a keydown for each of EVENTS, plists of KeyboardEvent fields. => the chord
the page reports for each, or NIL."
  (map 'list (lambda (chord) (and (stringp chord) chord))
       (json:decode
        (js browser "(function (events) {
  var fetched = window.fetch, chord = null;
  window.fetch = function (url, options) {
    var body = new URLSearchParams(options.body);
    if (body.get('event') === 'shortcut') { chord = body.get('value'); }
    return Promise.resolve({});
  };
  return new Promise(function (resolve) {
    var chords = [];
    (function next() {
      if (events.length === 0) { window.fetch = fetched; resolve(JSON.stringify(chords)); return; }
      chord = null;
      document.body.dispatchEvent(new KeyboardEvent('keydown', Object.assign({ bubbles: true, cancelable: true }, events.shift())));
      setTimeout(function () { chords.push(chord || 0); next(); }, 5);
    })();
  });
})(~A)"
            (json:encode (map 'vector (lambda (event)
                                        (let ((table (make-hash-table :test 'equal)))
                                          (loop for (name value) on event by #'cddr
                                                do (setf (gethash name table) value))
                                          table))
                              events))))))

(deftest browser-chord-vectors-test
  ;; a page reports no chord for plain text, so each row is pressed with Meta too
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (with-webview-run (run backend (make-instance 'text-demo))
        (with-browser-page (browser backend)
          (let* ((rows (chord-vectors "events"))
                 (reported (press-chords browser
                                         (loop for row in rows
                                               collect (list* "metaKey" t
                                                              (loop for name in '("key" "code" "ctrlKey" "altKey" "shiftKey" "isComposing")
                                                                    collect name collect (gethash name row)))))))
            (ok (= (length rows) (length reported)))
            (loop for row in rows
                  for chord in reported
                  do (ok (equal chord
                                (canvas:key-event-chord (gethash "key" row)
                                                        :ctrl (eq t (gethash "ctrlKey" row)) :alt (eq t (gethash "altKey" row))
                                                        :shift (eq t (gethash "shiftKey" row)) :meta t
                                                        :composing (eq t (gethash "isComposing" row))))
                         (format nil "~S ~S" (gethash "key" row) chord))))))))

(defun chord-event (chord)
  "The KeyboardEvent fields of CHORD, one without Mod."
  (let* ((words (uiop:split-string chord :separator "+"))
         (key (first (last words))))
    (flet ((down (word) (and (member word (butlast words) :test #'string=) t)))
      (list "key" (if (string= key "Plus") "+" key) "ctrlKey" (down "Ctrl") "altKey" (down "Alt")
            "shiftKey" (down "Shift") "metaKey" (down "Meta")))))

(deftest browser-mod-shortcut-test
  (if (not (browser-tests-p))
      (skip +browser-skip+)
      (dolist (platform '(:apple :other))
        (with-webview-run (run backend (make-instance 'chords-demo))
          (with-browser-page (browser backend)
            (stack-browser:cdp-call browser "Emulation.setUserAgentOverride"
                                    (list :user-agent "Test" :platform (if (eq platform :apple) "MacIntel" "Win32")))
            (js browser "window.stale = true")
            (js browser "location.reload(), true")
            (js-eventually browser t "!window.stale && document.getElementById('ui-0') !== null && !!window.htmx")
            (flet ((used (chord)
                     (let ((before (length (on-ui run (lambda () (ui:ui-model run)))))
                           (event (chord-event chord)))
                       (js browser "document.body.dispatchEvent(new KeyboardEvent('keydown', Object.assign({ bubbles: true }, ~A))), true"
                           (json:encode (let ((table (make-hash-table :test 'equal)))
                                          (loop for (name value) on event by #'cddr do (setf (gethash name table) value))
                                          table)))
                       (wait-until (lambda () (< before (length (on-ui run (lambda () (ui:ui-model run)))))))
                       (first (on-ui run (lambda () (ui:ui-model run))))))
                   (resolved (chord) (canvas:resolve-key-chord chord platform)))
              (dolist (row (remove-if-not (lambda (row) (find #\+ (gethash "chord" row))) (chord-vectors "resolve")))
                (let ((chord (gethash (if (eq platform :apple) "apple" "other") row)))
                  (ok (equal (used chord) (find chord (chord-items) :key #'resolved :test #'equal))
                      (format nil "~A: ~A" platform chord))))
              (ok (equal (used (format nil "Ctrl+Q~A" (code-char #x303))) (first (last (chord-items))))
                  "a base with a mark, as Caps Lock gives it")
              (ok (js-eventually browser (if (eq platform :apple) "Shift+Meta+z Shift+Meta+z" "Control+Shift+z Ctrl+Shift+z")
                                 "(function (e) { return e.getAttribute('aria-keyshortcuts') + ' ' + e.querySelector('kbd').textContent; })(document.querySelector('[data-ui-shortcut=\"Mod+Shift+z\"]'))")
                  "what a person sees and a screen reader says")
              (ok (eql (js browser "window.__violations ? window.__violations.length : 0") 0))))))))
