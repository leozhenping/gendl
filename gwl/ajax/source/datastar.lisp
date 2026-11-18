;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

;;;;
;;;; Datastar on gwl: sections pushed, not polled.
;;;;
;;;; gdlAjax answers a request with the sections it made stale.  A page
;;;; whose state changes on its own -- a background thread, an agent at
;;;; work -- has nothing to answer until the browser asks again.  This
;;;; layer keeps gwl's staleness engine (ajax-response's replace-lists,
;;;; unchanged) and adds a second way out for what it finds:
;;;;
;;;;   /gdlStream?iid=   text/event-stream.  Whenever the sheet is told
;;;;                     it changed (sheet-changed!), the stale sections
;;;;                     go out as Datastar `datastar-patch-elements'
;;;;                     events, which Datastar morphs into the page by
;;;;                     id (focus, caret and form state survive).
;;;;   /gdlAction?iid=&fn=
;;;;                     Datastar's @post: the page's signals arrive as a
;;;;                     JSON body, and FN must be named in the sheet's
;;;;                     `datastar-actions' -- gdlAjax will call any
;;;;                     message of any object, this door does not.
;;;;
;;;; A page mixes in `datastar-mixin', puts `datastar-head-content' in
;;;; its head and `datastar-stream-attribute' on an element as data-init.
;;;; While a stream is open, gdlAjax answers its own requests with
;;;; nothing and hands the stale sections to the stream (ajax.lisp), so
;;;; the viewport's own calls and the stream never race for them.
;;;;
;;;; NO TREE LOCK.  The mixin turns lock-responses? off: the response
;;;; lock was the stopgap for object trees that were not thread-safe,
;;;; and structural thread safety (base/source, the default since
;;;; 2026-07) is what makes a background thread's set-slot! and a
;;;; stream's demand safe together.  What is locked here is only the
;;;; emission: one thread at a time collects a sheet's stale sections,
;;;; and every open stream of that sheet gets the same events.
;;;;
;;;; gdlAjax's client contract is kept around the morph: a section's
;;;; gdlCleanupFunction runs before it is patched, its jsToEval after,
;;;; with evalCodes running the section's own scripts
;;;; (*datastar-client-shim*).  Without that the viewport's svg stayed
;;;; hidden after a patch.
;;;;

(defparameter *datastar-url*
  "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.4/bundles/datastar.js"
  "String. Where a datastar-mixin page loads Datastar from.")

(defparameter *datastar-keepalive-seconds* 15
  "Integer. Seconds a quiet stream waits before it writes a comment line,
which keeps proxies from closing it and tells the stream when its
browser has gone.")

(defparameter *datastar-client-shim*
  "window.gwlBefore=function(id){var c=window.gdlCleanupFunction;if(c&&c[id]){try{c[id]()}catch(e){console.warn(e)}delete c[id]}};
window.gwlAfter=function(id,js){var el=document.getElementById(id);if(!el)return;var codes=el.getElementsByTagName('script');
var evalCodes=function(){for(var j=0;j<codes.length;j++){var t=codes[j].text;if(t)eval(t)}};
if(js==='parseme')evalCodes();else eval(js)};"
  "String. The client half of gdlAjax's contract, for sections patched by
a stream: gwlBefore runs a section's cleanup, gwlAfter its jsToEval.")

(defvar *datastar-request* nil
  "The aserve request of the /gdlAction call being served, for an action
that needs it (the client's address, a header).")


;;;
;;; SSE events
;;;

(defun datastar-patch-event (html &key selector mode)
  "String. A datastar-patch-elements event carrying HTML (one or more
elements, matched by id unless SELECTOR is given; MODE outer by default,
or inner, append, prepend, before, after, replace, remove)."
  (with-output-to-string (s)
    (format s "event: datastar-patch-elements~%")
    (when selector (format s "data: selector ~a~%" selector))
    (when mode (format s "data: mode ~(~a~)~%" mode))
    (with-input-from-string (in html)
      (loop for line = (read-line in nil) while line
            do (format s "data: elements ~a~%" line)))
    (terpri s)))

(defun datastar-signals-event (signals)
  "String. A datastar-patch-signals event.  SIGNALS is a JSON string, or a
hash table or alist that yason encodes."
  (let ((json (if (stringp signals)
                  signals
                  (with-output-to-string (s)
                    (if (hash-table-p signals)
                        (yason:encode signals s)
                        (yason:encode-alist signals s))))))
    (format nil "event: datastar-patch-signals~%data: signals ~a~%~%"
            (substitute #\Space #\Newline json))))

(defun js-string-literal (string)
  "String. STRING as a JavaScript string literal, safe inside a script
element."
  (glisp:replace-regexp (with-output-to-string (s) (yason:encode string s)) "</" "<\\/"))

(defun datastar-script-event (js)
  "String. An event that runs JS once in the page (a script element
appended to the body, which removes itself)."
  (datastar-patch-event (format nil "<script data-effect=\"el.remove()\">~a</script>" js)
                        :selector "body" :mode :append))


;;;
;;; What a sheet has to send
;;;

(defun stale-section-patches (sheet)
  "List of event strings: SHEET's stale sections and fragments, found by
gwl's own ajax-response exactly as /gdlAjax finds them, each patched into
its element (inner mode, so the section's own div and id stay) between
the gdlAjax contract's before and after calls."
  (let* ((response (make-object 'ajax-response :respondent sheet :req nil :ent nil))
         (stale (the-object response html-sections-stale))
         (paths (mapcar #'(lambda (s) (reverse (the-object s section root-path))) stale))
         ;; a section inside another stale section goes out inside that one:
         ;; patched on its own as well it has no target left (the sluice's
         ;; tree, whose every node is a section, warned at each redraw)
         (outermost (loop for s in stale
                          for path in paths
                          unless (some #'(lambda (other)
                                           (and (< (length other) (length path))
                                                (equal other (subseq path 0 (length other)))))
                                       paths)
                            collect s)))
    (loop for plist in (append (mapcar #'(lambda (s)
                                           (let ((plist (the-object s replace-list)))
                                             ;; an inner one keeps its script (gdlAjax would
                                             ;; run it after the outer patch), not its html
                                             (if (member s outermost)
                                                 plist
                                                 (list :dom-id (getf plist :dom-id)
                                                       :js-to-eval (getf plist :js-to-eval)))))
                                       stale)
                               (the-object response fragment-replace-lists))
          for dom-id = (getf plist :dom-id)
          for html = (getf plist :inner-html)
          for js = (getf plist :js-to-eval)
          when html
            collect (datastar-script-event (format nil "gwlBefore(~a)" (js-string-literal dom-id)))
            and collect (datastar-patch-event html :selector (format nil "[id='~a']" dom-id) :mode :inner)
          when (and js (not (equal js "")))
            collect (datastar-script-event (format nil "gwlAfter(~a,~a)"
                                                   (js-string-literal dom-id) (js-string-literal js))))))

(defun prime-sections! (sheet)
  "Evaluate the js-to-eval of SHEET's sections, so a stream that opens on
a page just rendered does not run the sections' scripts a second time.
Their html, if stale, still goes out."
  (dolist (section (instantiated-html-sections sheet))
    (ignore-errors (the-object section js-to-eval))))


;;;
;;; Channels: one per sheet instance, any number of open streams
;;;

(defstruct sheet-channel
  (lock (bt2:make-lock :name "gwl sheet channel"))
  (cv (bt2:make-condition-variable))
  (dirty? nil)
  (collecting? nil)
  ;; events for whoever reads next, while no stream is open
  (pending nil)
  ;; one list of waiting events per open stream: (events)
  (subscribers nil)
  ;; collections finished, for await-sheet-flush
  (generation 0))

(defvar *sheet-channels* (make-hash-table :test #'equal))
(defvar *sheet-channels-lock* (bt2:make-lock :name "gwl sheet channels"))

(defun sheet-key (sheet)
  (string (the-object sheet root instance-id)))

(defun sheet-channel (sheet &key (create? t))
  (let ((key (sheet-key sheet)))
    (bt2:with-lock-held (*sheet-channels-lock*)
      (or (gethash key *sheet-channels*)
          (and create? (setf (gethash key *sheet-channels*) (make-sheet-channel)))))))

(defun drop-sheet-channel (iid)
  "Forget the channel of the instance IID, cleared: one of the default
*instance-finalizers* (gwl-session/source/cleanup.lisp, which loads after
this file and so names it there)."
  (bt2:with-lock-held (*sheet-channels-lock*)
    (remhash (string iid) *sheet-channels*)))

(defparameter *sheet-pending-limit* 500
  "Integer. The most events a sheet keeps for a stream not yet open; the
oldest go first.")

(defun sheet-streaming-p (sheet)
  "Boolean. True while a stream of SHEET's page is open."
  (let ((channel (and sheet (sheet-channel sheet :create? nil))))
    (and channel (sheet-channel-subscribers channel) t)))

(defun sheet-changed! (sheet)
  "SHEET's sections may be stale: wake its streams to send what is.  Call
it after a set-slot! made outside a request -- from a background thread,
say.  A sheet with no stream open keeps nothing; its next stream or
action finds the stale sections itself."
  (let ((channel (sheet-channel sheet :create? nil)))
    (when channel
      (bt2:with-lock-held ((sheet-channel-lock channel))
        (setf (sheet-channel-dirty? channel) t)
        (bt2:condition-broadcast (sheet-channel-cv channel))))))

(defun await-sheet-flush (sheet &key (timeout 60))
  "Mark SHEET changed, as sheet-changed! does, and return once its stream
has collected the change -- the events are then queued for every open
stream -- or after TIMEOUT seconds.  A gdlAjax call whose answer is handed
to the stream waits here, so the call ends when its redraw is on its way
(the sluice's busy sign, gendl #47, follows the call) and not before the
work has begun.  A collection already under way when the mark is made may
not include it: then the next one is waited for."
  (let ((channel (sheet-channel sheet :create? nil)))
    (when channel
      (bt2:with-lock-held ((sheet-channel-lock channel))
        (let ((target (+ (sheet-channel-generation channel)
                         (if (sheet-channel-collecting? channel) 2 1)))
              (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
          (setf (sheet-channel-dirty? channel) t)
          (bt2:condition-broadcast (sheet-channel-cv channel))
          (loop while (and (< (sheet-channel-generation channel) target)
                           (sheet-channel-subscribers channel)
                           (< (get-internal-real-time) deadline))
                do (bt2:condition-wait (sheet-channel-cv channel) (sheet-channel-lock channel)
                                       :timeout (max 0.05 (/ (- deadline (get-internal-real-time))
                                                             internal-time-units-per-second)))))))))

(defun sheet-send! (sheet &rest events)
  "Send EVENTS (strings from datastar-patch-event, datastar-signals-event,
datastar-script-event) to every open stream of SHEET, as they are --
outside the staleness engine, for what is no slot's value: a token as it
streams, a signal, a script.  With no stream open they wait for the next
stream or action."
  (let ((channel (sheet-channel sheet)))
    (bt2:with-lock-held ((sheet-channel-lock channel))
      (if (sheet-channel-subscribers channel)
          (dolist (subscriber (sheet-channel-subscribers channel))
            (setf (car subscriber) (append (car subscriber) events)))
          (%add-pending! channel events))
      (bt2:condition-broadcast (sheet-channel-cv channel)))))

(defun %add-pending! (channel events)
  "Call with the channel's lock held."
  (let ((pending (append (sheet-channel-pending channel) events)))
    (setf (sheet-channel-pending channel)
          (nthcdr (max 0 (- (length pending) *sheet-pending-limit*)) pending))))

(defun %collect-stale! (sheet channel)
  "When SHEET is marked changed and nobody is collecting, collect its stale
sections (outside the lock) and hand them to every open stream."
  (when (bt2:with-lock-held ((sheet-channel-lock channel))
          (when (and (sheet-channel-dirty? channel) (not (sheet-channel-collecting? channel)))
            (setf (sheet-channel-dirty? channel) nil
                  (sheet-channel-collecting? channel) t)))
    (let ((events nil))
      (unwind-protect
           (setq events (handler-case (stale-section-patches sheet)
                          (error (condition)
                            (list (datastar-script-event
                                   (format nil "console.error(~a)"
                                           (js-string-literal (format nil "gwl stream: ~a" condition))))))))
        (bt2:with-lock-held ((sheet-channel-lock channel))
          (setf (sheet-channel-collecting? channel) nil)
          (incf (sheet-channel-generation channel))
          (if (sheet-channel-subscribers channel)
              (dolist (subscriber (sheet-channel-subscribers channel))
                (setf (car subscriber) (append (car subscriber) events)))
              (%add-pending! channel events))
          (bt2:condition-broadcast (sheet-channel-cv channel)))))))

(defun %take-pending! (channel)
  (bt2:with-lock-held ((sheet-channel-lock channel))
    (prog1 (sheet-channel-pending channel)
      (setf (sheet-channel-pending channel) nil))))

(defun %touch-sheet (sheet)
  (let ((root (the-object sheet root)))
    (when (typep root 'session-control-mixin)
      (ignore-errors (the-object root set-expires-at))
      (ignore-errors (the-object root set-time-last-touched!)))))


;;;
;;; The doors
;;;

(defun %sheet-for-request (req)
  (let ((iid (request-query-value "iid" req)))
    (when (and iid (plusp (length iid)))
      (first (gethash (make-keyword-sensitive iid) *instance-hash-table*)))))

(defun %respond-not-found (req ent)
  (with-http-response (req ent :response *response-not-found*)
    (with-http-body (req ent))))

(defun gdl-stream (req ent)
  "GET /gdlStream?iid=<instance id>: an event stream of the sheet's
changes, open until the browser goes."
  (let ((sheet (%sheet-for-request req)))
    (if (null sheet)
        (%respond-not-found req ent)
        (let* ((channel (sheet-channel sheet))
               (subscriber (list nil)))
          (prime-sections! sheet)
          ;; what waited and the subscription in one hold of the lock: an
          ;; event sent between taking the one and making the other went
          ;; to the pending list after it was emptied, and waited for the
          ;; next stream (an action answered at once, as a page opens)
          (bt2:with-lock-held ((sheet-channel-lock channel))
            (setf (car subscriber) (sheet-channel-pending channel)
                  (sheet-channel-pending channel) nil)
            (push subscriber (sheet-channel-subscribers channel))
            ;; whatever changed between the page and this stream
            (setf (sheet-channel-dirty? channel) t))
          (unwind-protect
               ;; a day: past it the browser reconnects
               (with-http-response (req ent :content-type "text/event-stream" :timeout 86400)
                 (with-http-body (req ent :headers '(;; no-transform: a proxy that compresses
                                                     ;; for a client accepting gzip holds
                                                     ;; a compressed reply to its end, and
                                                     ;; a stream has none (Cloudflare, in
                                                     ;; front of the public labs, 2026-10-02)
                                                     (:cache-control . "no-cache, no-transform")
                                                     (:x-accel-buffering . "no")))
                   (let ((stream (request-reply-stream req)))
                     (loop
                       (%collect-stale! sheet channel)
                       (let ((events nil))
                         (bt2:with-lock-held ((sheet-channel-lock channel))
                           (unless (or (car subscriber) (sheet-channel-dirty? channel))
                             (bt2:condition-wait (sheet-channel-cv channel) (sheet-channel-lock channel)
                                                 :timeout *datastar-keepalive-seconds*))
                           (setq events (car subscriber))
                           (setf (car subscriber) nil))
                         (unless (handler-case
                                     (progn
                                       (if events
                                           (dolist (event events) (write-string event stream))
                                           (unless (sheet-channel-dirty? channel)
                                             (format stream ": keepalive~%~%")))
                                       (force-output stream)
                                       t)
                                   (error () nil))
                           (return))
                         (%touch-sheet sheet))))))
            (bt2:with-lock-held ((sheet-channel-lock channel))
              (setf (sheet-channel-subscribers channel)
                    (remove subscriber (sheet-channel-subscribers channel) :test #'eq))))))))

(defun %request-signals (req)
  "Hash table. The page's signals: the JSON body of a POST, the datastar
query parameter of a GET."
  (let ((text (if (eq (request-method req) :get)
                  (or (request-query-value "datastar" req) "")
                  (request-body-text req))))
    (or (and (plusp (length text))
             (ignore-errors (let ((value (yason:parse text)))
                              (and (hash-table-p value) value))))
        (make-hash-table :test #'equal))))

(defun gdl-action (req ent)
  "POST /gdlAction?iid=<instance id>&fn=<function>: call FN of the sheet
with the page's signals (a hash table), when FN is one of its
datastar-actions.  With a stream open the answer is 204 and the stream
carries what changed; without one the answer is itself an event stream
of the stale sections and anything the action sent."
  (unless (request-body-admissible? req ent) (return-from gdl-action nil))
  (let* ((sheet (%sheet-for-request req))
         (name (request-query-value "fn" req))
         (key (and sheet name
                   (find name (ensure-list (the-object sheet datastar-actions))
                         :key #'symbol-name :test #'string-equal))))
    (cond ((null sheet) (%respond-not-found req ent))
          ((null key)
           (with-http-response (req ent :response *response-forbidden*)
             (with-http-body (req ent))))
          (t
           (let ((signals (%request-signals req)))
             (let ((*datastar-request* req))
               (handler-case (the-object sheet ((evaluate key) signals))
                 (error (condition)
                   (sheet-send! sheet (datastar-script-event
                                       (format nil "console.error(~a)"
                                               (js-string-literal (format nil "~a: ~a" name condition))))))))
             (%touch-sheet sheet)
             (if (sheet-streaming-p sheet)
                 (progn (sheet-changed! sheet)
                        (with-http-response (req ent :response *response-no-content*)
                          (with-http-body (req ent))))
                 (let ((events (append (%take-pending! (sheet-channel sheet))
                                       (stale-section-patches sheet))))
                   (with-http-response (req ent :content-type "text/event-stream")
                     (with-http-body (req ent :headers '((:cache-control . "no-cache, no-transform")))
                       (let ((stream (request-reply-stream req)))
                         (dolist (event events) (write-string event stream))))))))))))

;; NOT COMPRESSED (2026-10-02).  Allegro's aserve compresses a reply
;; for a client that accepts gzip -- every browser -- when the server
;; enables compression, and a compressed reply goes out only when it is
;; done: an event stream never is, so the page heard nothing, not even
;; the headers (curl, which asks for no gzip, heard every event).  CCL's
;; zacl takes the keyword and compresses nothing either way.
(defun publish-datastar-doors (server)
  (publish :path "/gdlStream" :function 'gdl-stream :server server :compress nil)
  (publish :path "/gdlAction" :function 'gdl-action :server server :compress nil))

(pushnew 'publish-datastar-doors *publishers*)


;;;
;;; Redefinitions: a definition compiled again at the REPL, heard by the
;;; pages that show its objects
;;;

;;; A define-object re-evaluates its defclass, which calls
;;; reinitialize-instance on the class; the method below notes the class,
;;; and half a second after the last such note (a file defines many
;;; classes, and each class's message methods follow its defclass) the
;;; hooks get the whole batch.  A page that shows objects -- the sluice --
;;; registers a hook that refreshes what it shows (update!) and calls
;;; sheet-changed!, so an open page follows the code with no Update! click.

(defvar *class-redefinition-hooks* nil
  "List of functions of one argument, the list of gdl classes redefined in
one batch (see note-class-redefined).  Called from a thread of their own; a
hook that fails is skipped.")

(defparameter *redefinition-settle-seconds* 0.5
  "Number. How long after the last redefinition the hooks are called.")

(defvar *redefined-classes* nil)
(defvar *redefinition-lock* (bt2:make-lock :name "gwl redefinitions"))
(defvar *redefinition-due* nil
  "Universal internal time at which the pending batch goes out, or nil.")

(defun note-class-redefined (class)
  "CLASS (a gdl class) was defined again: remember it, and start the
thread that hands the batch to *class-redefinition-hooks* once
redefinitions have stopped for *redefinition-settle-seconds*."
  (when *class-redefinition-hooks*
    (let ((start? nil))
      (bt2:with-lock-held (*redefinition-lock*)
        (pushnew class *redefined-classes*)
        (setq start? (null *redefinition-due*))
        (setq *redefinition-due* (+ (get-internal-real-time)
                                    (round (* *redefinition-settle-seconds*
                                              internal-time-units-per-second)))))
      (when start?
        (bt2:make-thread
         #'(lambda ()
             (loop
               (let ((wait (bt2:with-lock-held (*redefinition-lock*)
                             (- *redefinition-due* (get-internal-real-time)))))
                 (if (> wait 0)
                     (sleep (/ wait internal-time-units-per-second))
                     (return))))
             (let ((classes (bt2:with-lock-held (*redefinition-lock*)
                              (prog1 *redefined-classes*
                                (setq *redefined-classes* nil *redefinition-due* nil)))))
               (dolist (hook *class-redefinition-hooks*)
                 (ignore-errors (funcall hook classes)))))
         :name "gwl redefinitions")))))

(#+allegro excl:without-package-locks #-allegro progn
 (defmethod reinitialize-instance :after ((class gdl-class) &rest initargs)
   (declare (ignore initargs))
   (ignore-errors (note-class-redefined class))))

;;; The same for every live page, behind a switch that is off.  The
;;; sluice's hook reaches the models of open sluices and nothing else: the
;;; root of every other page in *instance-hash-table* -- a session's, a
;;; shared site's -- answers after a hot-load as it did before it, until
;;; update! is called on it.  refresh-redefined-pages! calls it.
;;;
;;; Which roots: those of a redefined class (typep, so of a class that
;;; mixes one in too) and those whose type is named in the package of a
;;; redefined class, the sluice's own rule: an application's parts are
;;; classes of its own package, and a load of its code redefines them
;;; together.  A page's tree is not searched for objects of the redefined
;;; classes, so a root of another package whose parts alone were redefined
;;; (gwl's own form controls, say) is left as it is; calling the function
;;; with that root's class refreshes it.
;;;
;;; A sluice's page is a root like any other, of the sluice's package; its
;;; model is no root, and stays the sluice's hook's.  So the two hooks
;;; act on the same sluice only when the sluice's own classes are among
;;; those redefined, and then update! of the page makes it a new model
;;; from its type.

(defvar *refresh-pages-on-redefinition?* nil
  "Boolean. When non-nil, a batch of redefined classes (a define-object
compiled again, a define-object-amendment) has update! called on every
live page root in *instance-hash-table* that is of one of those classes,
or whose type is of the package of one, and a root with a stream open
then sends what changed (refresh-redefined-pages!, one of
*class-redefinition-hooks*, on that hook's thread).  The cost is less
the update than what follows it: each such root has forgotten all it had
computed, its children with it, and computes it again as its next
requests ask, every root of the hot-load at once.  Slots set by hand are
kept.  A root that keeps the response lock is updated holding it; a page
that keeps none (datastar-mixin) may be answering a request meanwhile,
made partly from the old tree.  An address a child page had published
answers from the old child until the new child is asked for its url.
NIL by default: nothing is refreshed, and a page kept from before a
redefinition answers as it did until update! is called on it.  A defvar,
so that loading this file again keeps what a deployment set.")

(defun page-root-concerned-p (root classes packages)
  "True when ROOT is of one of CLASSES, or its type is named in one of
PACKAGES."
  (or (some #'(lambda (class) (typep root class)) classes)
      (and (member (symbol-package (class-name (class-of root))) packages) t)))

(defun refresh-redefined-pages! (classes)
  "List of the page roots refreshed, and as a second value a list of
(root . condition) for those whose update! signaled an error.  CLASSES
is a list of classes defined again.  Does nothing, and answers NIL,
while *refresh-pages-on-redefinition?* is NIL.  Otherwise update! is
called on every root in *instance-hash-table* that is of one of CLASSES
or whose type is of the package of one, and sheet-changed! on each of
those with a stream open.  A root whose tree keeps the response lock
(lock-responses?) is updated holding it, as a request holds it, and
keeps the same lock afterwards; so call this from outside a request to
such a tree.  A root that fails is reported on *error-output* and the
rest go on.  One of *class-redefinition-hooks*, and callable by hand."
  (when (and *refresh-pages-on-redefinition?* classes)
    (let ((packages (remove nil (remove-duplicates
                                 (mapcar #'(lambda (class) (symbol-package (class-name class)))
                                         classes))))
          (seen (make-hash-table :test #'eq))
          (roots nil) (refreshed nil) (failed nil))
      ;; collected first: update! runs the application's code, and the
      ;; table is not walked while that goes on
      (maphash #'(lambda (key entry)
                   (declare (ignore key))
                   (let ((root (first entry)))
                     (when (and root (not (gethash root seen))
                                (page-root-concerned-p root classes packages))
                       (setf (gethash root seen) t)
                       (push root roots))))
               *instance-hash-table*)
      (dolist (root roots)
        (handler-case
            (progn
              (if (typep root 'base-html-sheet)
                  ;; update! would have the root make a new response lock
                  ;; at its next request, while a request waiting on the
                  ;; old one went ahead beside it.  A slot is unbound with
                  ;; what it depends on, and the lock, a defaulting slot
                  ;; named by the instance id, depends on that and on the
                  ;; parent: the three are kept out of the update, and
                  ;; neither of the two can have changed.
                  (with-response-lock (root)
                    (the-object root (update! :immune-message-keys
                                              (list :response-lock :instance-id :%parent%))))
                  (the-object root update!))
              (push root refreshed)
              (when (ignore-errors (sheet-streaming-p root))
                (ignore-errors (sheet-changed! root))))
          (error (condition)
            (push (cons root condition) failed)
            (format *error-output* "~&refresh-redefined-pages!: update! of ~s failed: ~a~%"
                    root condition))))
      (values (nreverse refreshed) (nreverse failed)))))

(pushnew 'refresh-redefined-pages! *class-redefinition-hooks*)


;;;
;;; The mixin
;;;

(define-object datastar-mixin ()

  :documentation
  (:description "Mix into a base-html-page (ahead of it) to have its sections
pushed to the browser over a stream as they go stale, and its actions
called by Datastar.  Put datastar-head-content into the page's
additional-header-content and datastar-stream-attribute on an element as
its data-init attribute; make buttons with datastar-action.  Turns the
legacy tree-wide response lock off (lock-responses? nil): the sheet is
served concurrently, which structural thread safety makes sound."
   :author "Genworks International")

  :input-slots
  (("List of keywords. The functions of this sheet that /gdlAction may call.
Each takes one argument, the page's signals as a hash table.  Defaults
to nil: nothing."
    datastar-actions nil)

   ("Boolean. The tree-wide response lock, off: see the mixin's description."
    lock-responses? nil)

   ("String. Where Datastar is loaded from.  Defaults to *datastar-url*."
    datastar-url *datastar-url*))

  :computed-slots
  (("String of HTML. Datastar, the gdlAjax contract's client half and the
viewport renderers' baseline script, for the page's head."
    datastar-head-content
    (with-lhtml-string ()
      (:script :type "module" :src (the datastar-url))
      (:script (str *datastar-client-shim*))
      (:script (str (or (ignore-errors (the viewport-renderers-js-baseline)) "")))))

   ("String. A Datastar expression that opens the page's stream, for an
element's data-init attribute."
    datastar-stream-attribute
    (format nil "@get('/gdlStream?iid=~a', {openWhenHidden: true, retryMaxCount: 1000})"
            (the instance-id))))

  :functions
  (("String. A Datastar expression that calls FUNCTION (one of
datastar-actions) with the page's signals, for a data-on attribute.
:&key ((options nil) \"String. Datastar's options object, e.g.
\\\"{filterSignals: {include: /^prompt$/}}\\\".\")"
    datastar-action
    (function &key options)
    (format nil "@post('/gdlAction?iid=~a&fn=~(~a~)'~@[, ~a~])"
            (the instance-id) function options))))


(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(datastar-mixin datastar-actions datastar-head-content datastar-stream-attribute
            datastar-action sheet-changed! sheet-send! sheet-streaming-p
            datastar-patch-event datastar-signals-event datastar-script-event
            js-string-literal *datastar-request* *datastar-url*
            *class-redefinition-hooks*
            *refresh-pages-on-redefinition?* refresh-redefined-pages!
            ;; ajax.lisp's allowlist, kept with the rest of what a public page needs
            *viewport-ajax-functions* ajax-callable-functions
            register-ajax-call! valid-instance-id? request-body-admissible?)
          :gwl))
