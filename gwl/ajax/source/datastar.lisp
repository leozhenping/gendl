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
  "String. Where a datastar-mixin page whose local-assets? is nil loads
Datastar from.  With local-assets? true (the default) the page loads the
copy shipped in gwl/static/3rdpty/datastar/ instead (datastar-script-url),
as it does the other libraries there.")

(defun datastar-script-url (local-assets?)
  "String. Where a datastar-mixin page loads Datastar from: the copy under
/static/3rdpty/datastar/ (the same release, with its license) when
LOCAL-ASSETS? is true, else *datastar-url*."
  (if local-assets? "/static/3rdpty/datastar/datastar-1.0.4.js" *datastar-url*))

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

(defvar *datastar-reply* nil
  "While a /gdlAction call is served, a cons whose car is the list of
events for that request alone (sheet-reply!); nil otherwise.")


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
                         ;; an update of the tree holding the channel
                         ;; (:refresh) is no collection, and ends in none
                         (if (eq (sheet-channel-collecting? channel) t) 2 1)))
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

(defun sheet-reply! (sheet &rest events)
  "Send EVENTS to the request in hand alone: in the answer to the
/gdlAction call being served on SHEET, never to the page's streams, so
only the browser that made the call has them.  Outside an action nothing
is sent.  True when the events were taken."
  (declare (ignore sheet))
  (when (consp *datastar-reply*)
    (setf (car *datastar-reply*) (append (car *datastar-reply*) events))
    t))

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
      (let ((key (request-instance-key iid)))
        (and key (first (gethash key *instance-hash-table*)))))))

(defun %fresh-sheet-for-request (req)
  "The sheet the request names, as %sheet-for-request finds it, brought up
to date first when it is marked for an update (ensure-page-fresh)."
  (let ((sheet (%sheet-for-request req)))
    (when sheet (ensure-page-fresh sheet))
    sheet))

(defun %respond-not-found (req ent)
  (with-http-response (req ent :response *response-not-found*)
    (with-http-body (req ent))))

(defun gdl-stream (req ent)
  "GET /gdlStream?iid=<instance id>: an event stream of the sheet's
changes, open until the browser goes."
  (let ((sheet (%fresh-sheet-for-request req)))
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
                           ;; while the tree is updated (collecting?
                           ;; :refresh) a change waits for the update's end
                           (unless (or (car subscriber)
                                       (and (sheet-channel-dirty? channel)
                                            (not (eq (sheet-channel-collecting? channel) :refresh))))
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
datastar-actions.  With a stream open the stream carries what changed, and
the answer is 204, or an event stream of what the action sent the request
alone (sheet-reply!); without one the answer is itself an event stream of
the stale sections, anything the action sent, and its replies."
  (unless (request-body-admissible? req ent) (return-from gdl-action nil))
  (let* ((sheet (%fresh-sheet-for-request req))
         (name (request-query-value "fn" req))
         (key (and sheet name
                   (find name (ensure-list (the-object sheet datastar-actions))
                         :key #'symbol-name :test #'string-equal))))
    (cond ((null sheet) (%respond-not-found req ent))
          ((null key)
           (with-http-response (req ent :response *response-forbidden*)
             (with-http-body (req ent))))
          (t
           (let ((signals (%request-signals req))
                 (reply (list nil)))
             (let ((*datastar-request* req)
                   (*datastar-reply* reply))
               (handler-case (the-object sheet ((evaluate key) signals))
                 (error (condition)
                   (sheet-send! sheet (datastar-script-event
                                       (format nil "console.error(~a)"
                                               (js-string-literal (format nil "~a: ~a" name condition))))))))
             (%touch-sheet sheet)
             (if (sheet-streaming-p sheet)
                 (progn (sheet-changed! sheet)
                        (if (car reply)
                            ;; what the action said to this request alone
                            (with-http-response (req ent :content-type "text/event-stream")
                              (with-http-body (req ent :headers '((:cache-control . "no-cache, no-transform")))
                                (let ((stream (request-reply-stream req)))
                                  (dolist (event (car reply)) (write-string event stream)))))
                            (with-http-response (req ent :response *response-no-content*)
                              (with-http-body (req ent)))))
                 (let ((events (append (%take-pending! (sheet-channel sheet))
                                       (stale-section-patches sheet)
                                       (car reply))))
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

;;; The same for every live page, behind a switch that is off
;;; (*refresh-pages-on-redefinition?*, in source/base-html-sheet.lisp
;;; with the doors that read it).  The sluice's hook reaches the models
;;; of open sluices and nothing else: the root of every other page in
;;; *instance-hash-table* -- a session's, a shared site's -- answers
;;; after a hot-load as it did before it, until update! is called on it.
;;; refresh-redefined-pages! has it called.
;;;
;;; When: a root with a stream open has update! called on it as the
;;; batch is heard, since nothing else would ask it, and its streams
;;; send what changed.  Any other root is marked, and has update! called
;;; on it at its next request, at the door, before any object the
;;; request names is found (ensure-page-fresh, with-fresh-page-root).
;;; An update made at once there would only move the recompute to the
;;; moment of the hot-load, and a request that had found its objects
;;; before it would act on objects the update dropped.  The marks are
;;; kept apart from the instance table, in a table of their own with a
;;; count beside it, so that while nothing is marked a door's check is
;;; two variable reads.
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
;;; Which roots take part: those whose refresh-on-redefinition? is
;;; non-nil, by default those that keep the response lock.  A page that
;;; keeps none (datastar-mixin) is touched, by its mixin's contract, by
;;; threads gwl does not see -- a background thread, an agent at work --
;;; and no gate at gwl's doors could hold an update off from all of them,
;;; so it is left as it is unless its application says t.  The sluice's
;;; page is such a page: neither mode updates it, which would give it a
;;; new model and lose the slots set by hand on the old one, and its own
;;; hook, which brings the MODEL of an open sluice up to date, goes on
;;; as before.
;;;
;;; An update while a stream is open is kept apart from the stream's own
;;; collection of stale sections: the stream reads the tree without the
;;; response lock, and cannot be made to take it (a gdlAjax holds that
;;; lock while await-sheet-flush waits for the collection).  So the
;;; update claims the sheet's channel instead, as a collection does,
;;; waiting for one under way to end, and no collection starts until it
;;; is done.  Lock order: the response lock first, then the channel.
;;;
;;; The MOP kernel's classes are not gdl-class, so their redefinitions
;;; reach none of this.

(defvar *stale-pages-lock* (bt2:make-lock :name "gwl stale pages"))

(defvar *stale-pages* (glisp:make-weak-hash-table :weakness :key :test #'eq)
  "Hash table, weak on its keys. The page roots marked for an update at
their next request, each to t.  Read and written under *stale-pages-lock*,
with *stale-page-count* kept equal to its count.  The weakness is not
relied on: the marks of roots gone from *instance-hash-table* are dropped
at each batch and when an instance is cleared (forget-stale-pages-of).")

(defparameter *page-refresh-failures-limit* 20
  "Integer. How many failed page refreshes *page-refresh-failures* keeps.")

(defvar *page-refresh-failures* nil
  "List of (instance-id . text), the page refreshes that signaled an error,
newest first, at most *page-refresh-failures-limit*.  The condition's text,
not the condition, which could hold on to a session's tree.")

(defparameter *refresh-claim-seconds* 10
  "Number. The longest an update of a streaming page waits for a
collection of its stale sections already under way; past it the update
goes ahead.")

(defun %count-stale-pages ()
  "Call with *stale-pages-lock* held."
  (setq *stale-page-count* (hash-table-count *stale-pages*)))

(defun mark-page-stale! (root)
  "Mark the page root ROOT for an update at its next request.  ROOT."
  (bt2:with-lock-held (*stale-pages-lock*)
    (setf (gethash root *stale-pages*) t)
    (%count-stale-pages))
  root)

(defun forget-stale-page! (root)
  "Unmark the page root ROOT.  True when it was marked."
  (bt2:with-lock-held (*stale-pages-lock*)
    (prog1 (remhash root *stale-pages*)
      (%count-stale-pages))))

(defun page-stale-p (root)
  "Boolean. True while the page root ROOT is marked for an update."
  (and (plusp *stale-page-count*)
       (bt2:with-lock-held (*stale-pages-lock*)
         (values (gethash root *stale-pages*)))))

(defun %purge-stale-pages! (live)
  "Unmark every root not in LIVE, an eq hash table of the roots of
*instance-hash-table*."
  (bt2:with-lock-held (*stale-pages-lock*)
    (let ((gone nil))
      (maphash #'(lambda (root value)
                   (declare (ignore value))
                   (unless (gethash root live) (push root gone)))
               *stale-pages*)
      (dolist (root gone) (remhash root *stale-pages*))
      (%count-stale-pages))))

(defun forget-stale-pages-of (iid)
  "Unmark the page root whose instance id is IID: one of the default
*instance-finalizers* (gwl-session/source/cleanup.lisp)."
  (when (plusp *stale-page-count*)
    (bt2:with-lock-held (*stale-pages-lock*)
      (let ((name (string iid)) (gone nil))
        (maphash #'(lambda (root value)
                     (declare (ignore value))
                     (when (string-equal name (string (ignore-errors (the-object root instance-id))))
                       (push root gone)))
                 *stale-pages*)
        (dolist (root gone) (remhash root *stale-pages*))
        (%count-stale-pages)))))

(defun note-page-refresh-failure (root condition)
  "Report on *error-output* that the update of the page root ROOT
signaled CONDITION, and keep a line of it in *page-refresh-failures*."
  (let ((iid (ignore-errors (the-object root instance-id)))
        (text (or (ignore-errors (princ-to-string condition)) "(unprintable)")))
    (format *error-output* "~&gwl: update! of the page ~a after a redefinition failed: ~a~%"
            iid text)
    (bt2:with-lock-held (*stale-pages-lock*)
      (push (cons iid text) *page-refresh-failures*)
      (when (> (length *page-refresh-failures*) *page-refresh-failures-limit*)
        (setq *page-refresh-failures*
              (subseq *page-refresh-failures* 0 *page-refresh-failures-limit*))))))

(defun %claim-sheet-channel (channel)
  "Keep CHANNEL's streams from collecting stale sections while the sheet's
tree is updated: wait, at most *refresh-claim-seconds*, for a collection
under way to end, then mark the channel as taken (collecting? :refresh).
True when claimed; nil when the wait ran out."
  (bt2:with-lock-held ((sheet-channel-lock channel))
    (let ((deadline (+ (get-internal-real-time)
                       (round (* *refresh-claim-seconds* internal-time-units-per-second)))))
      (loop while (and (sheet-channel-collecting? channel)
                       (< (get-internal-real-time) deadline))
            do (bt2:condition-wait (sheet-channel-cv channel) (sheet-channel-lock channel)
                                   :timeout (max 0.05 (/ (- deadline (get-internal-real-time))
                                                         internal-time-units-per-second))))
      (unless (sheet-channel-collecting? channel)
        (setf (sheet-channel-collecting? channel) :refresh)
        t))))

(defun %release-sheet-channel (channel claimed?)
  "Give CHANNEL back after an update (%claim-sheet-channel), marked changed,
and wake its streams."
  (bt2:with-lock-held ((sheet-channel-lock channel))
    (when (and claimed? (eq (sheet-channel-collecting? channel) :refresh))
      (setf (sheet-channel-collecting? channel) nil))
    (setf (sheet-channel-dirty? channel) t)
    (bt2:condition-broadcast (sheet-channel-cv channel))))

(defun refresh-page-root! (root &key lock-held?)
  "ROOT, the page root, after update! has been called on it now, whatever
*refresh-pages-on-redefinition?* says: what the switch has done to a root
whose class was defined again, for calling by hand.  ROOT's response lock,
where it keeps one, is held for the update unless LOCK-HELD? says the
caller holds it, and ROOT keeps that lock, its instance id and the slots
set by hand.  Where ROOT's page has a channel, no stream collects its
sections while the update goes on, and its streams are woken after it.
ROOT's mark (refresh-stale-page!) is cleared, whether the update returns
or signals; what update! signals is not handled here."
  (flet ((update ()
           (unwind-protect
                (let* ((channel (sheet-channel root :create? nil))
                       (claimed? (and channel (%claim-sheet-channel channel))))
                  (unwind-protect
                       ;; update! would have the root make a new response
                       ;; lock at its next request, while a request
                       ;; waiting on the old one went ahead beside it.  A
                       ;; slot is unbound with what it depends on, and the
                       ;; lock, a defaulting slot named by the instance
                       ;; id, depends on that and on the parent: the three
                       ;; are kept out of the update, and neither of the
                       ;; two can have changed.
                       (the-object root (update! :immune-message-keys
                                                 (list :response-lock :instance-id :%parent%)))
                    (when channel (%release-sheet-channel channel claimed?))))
             (forget-stale-page! root))))
    (if lock-held?
        (update)
        (with-response-lock (root) (update))))
  root)

(defun refresh-stale-page! (root &key lock-held?)
  "T when the page root ROOT was marked for an update at its next request
and has now been brought up to date (refresh-page-root!), else nil.
ensure-page-fresh calls it, at a door, before the request's objects are
found.  Where ROOT keeps a response lock the mark is checked again once
the lock is held, so a request that waited there while another updated
ROOT finds it fresh; with :lock-held? t the caller holds it already.  A
root that keeps none is updated by the first request to take its mark.
An update that signals is reported (note-page-refresh-failure), its mark
is cleared all the same, and the request goes on with ROOT as it stands."
  (flet ((refresh ()
           (handler-case (progn (refresh-page-root! root :lock-held? t) t)
             (error (condition)
               (note-page-refresh-failure root condition)
               nil))))
    (when (page-stale-p root)
      (if (and (typep root 'base-html-sheet) (the-object root lock-responses?))
          (if lock-held?
              (when (page-stale-p root) (refresh))
              (with-response-lock (root)
                (when (page-stale-p root) (refresh))))
          (when (forget-stale-page! root) (refresh))))))

(defun page-root-concerned-p (root classes packages)
  "True when ROOT is of one of CLASSES, or its type is named in one of
PACKAGES."
  (or (some #'(lambda (class) (typep root class)) classes)
      (and (member (symbol-package (class-name (class-of root))) packages) t)))

(defun refresh-redefined-pages! (classes)
  "Four lists, as values: the page roots updated now, a stream of each
being open; (root . condition) for those whose update signaled an error;
the roots marked for an update at their next request; and the roots left
alone because their refresh-on-redefinition? is nil.  CLASSES is a list
of classes defined again.  Does nothing, and answers NIL, while
*refresh-pages-on-redefinition?* is NIL.  Otherwise every base-html-sheet
root in *instance-hash-table* that is of one of CLASSES, or whose type is
of the package of one, is updated or marked as that switch's
documentation says, and the marks of roots no longer in the table are
dropped.  An update holds the root's response lock, as a request holds
it (refresh-page-root!), so call this from outside a request to such a
tree.  A root that fails is reported on *error-output* and the rest go
on.  One of *class-redefinition-hooks*, and callable by hand."
  (when (and *refresh-pages-on-redefinition?* classes)
    (let ((packages (remove nil (remove-duplicates
                                 (mapcar #'(lambda (class) (symbol-package (class-name class)))
                                         classes))))
          (live (make-hash-table :test #'eq))
          (roots nil) (refreshed nil) (failed nil) (marked nil) (fenced nil))
      ;; collected first: update! runs the application's code, and the
      ;; table is not walked while that goes on
      (maphash #'(lambda (key entry)
                   (declare (ignore key))
                   (let ((root (first entry)))
                     (when (and root (not (gethash root live)))
                       (setf (gethash root live) t)
                       (when (and (typep root 'base-html-sheet)
                                  (page-root-concerned-p root classes packages))
                         (push root roots)))))
               *instance-hash-table*)
      (%purge-stale-pages! live)
      (dolist (root (nreverse roots))
        (handler-case
            (cond ((not (the-object root refresh-on-redefinition?))
                   (push root fenced))
                  ((sheet-streaming-p root)
                   (refresh-page-root! root)
                   (push root refreshed))
                  (t
                   (mark-page-stale! root)
                   (push root marked)))
          (error (condition)
            (push (cons root condition) failed)
            (note-page-refresh-failure root condition))))
      (values (nreverse refreshed) (nreverse failed) (nreverse marked) (nreverse fenced)))))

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

   ("String. Where Datastar is loaded from.  Defaults to the copy shipped
with gwl when the page's local-assets? is true (the default), else to
*datastar-url* (datastar-script-url)."
    datastar-url (datastar-script-url (the local-assets?))))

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
            datastar-action sheet-changed! sheet-send! sheet-reply! sheet-streaming-p
            datastar-patch-event datastar-signals-event datastar-script-event
            js-string-literal *datastar-request* *datastar-url* datastar-script-url
            *class-redefinition-hooks*
            *refresh-pages-on-redefinition?* refresh-redefined-pages!
            refresh-page-root! refresh-on-redefinition?
            ;; ajax.lisp's allowlist, kept with the rest of what a public page needs
            *viewport-ajax-functions* ajax-callable-functions
            register-ajax-call! valid-instance-id? request-body-admissible?)
          :gwl))
