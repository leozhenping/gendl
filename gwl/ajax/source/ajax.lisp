;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defparameter *ajax-snap-restore?* nil)

(defparameter *self* nil)

(defun quick-save (self &key (snap-folder (glisp:snap-folder)))
  (when *ajax-snap-restore?*
    (let ((snap-file 
	   (merge-pathnames 
	    (make-pathname :name (format nil "~a" (the instance-id))
			   :type "snap") snap-folder)))
      (with-error-handling ()
	(the (write-snapshot :filename snap-file))))))


(defun restore-from-snap (iid)
  (when (and *ajax-snap-restore?* (valid-instance-id? iid))
    (let ((new-self
           (let ((snap-file 
                  (merge-pathnames 
                   (make-pathname :name (format nil "~a" iid) 
                                  :type "snap") (glisp:snap-folder))))
             (when (probe-file snap-file)
               (with-error-handling ()
                 (read-snapshot :filename snap-file
                                :keys-to-ignore (list :time-last-touched 
                                                      :time-instantiated 
                                                      :expires-at)))))))
        
      (when new-self
        (register-instance! (the-object new-self instance-id) (list new-self nil))
        (when (typep new-self 'session-control-mixin) (the-object new-self set-expires-at))
        (the-object new-self set-instantiation-time!)
        (the-object new-self set-time-last-touched!)
          
        (format t "~%~%*************** Session ~a Restarted! ***************~%~%" 
                (the-object new-self instance-id))

        ;;
        ;; Force it to set html-sections.
        ;;
        ;; But, have to do the one at root-path as well if root-path is not nil. 
        ;;
        (the-object new-self main-sheet-body)
        
        (the-object new-self custom-snap-restore!)
          
        )
    
      ;;
      ;; No snapshot is the ORDINARY case for a dead session that never
      ;; posted ajax (a probe, a crawler, a page only ever GET-ed), and
      ;; every caller `or`s this result with its own fallback --
      ;; respond-session-expired in gdlAjax, the /sessions/ redirect in
      ;; unknown-session, the root lookup in answer.lisp.  Signalling
      ;; here handed them an error where they expected nil: with the
      ;; flag on, a dead /sessions/ URL without a snapshot dropped the
      ;; connection instead of redirecting (2026-09-04; seen as a proxy
      ;; 404 on every genworks.com demo the status board had cached).
      ;; Say so on stdout and answer nil.
      ;;
      (unless new-self
        (format t "~&restore-from-snap: no usable snapshot for session ~a; not restored.~%" iid))

      new-self)))

(defparameter *new-debug?* nil)

;;
;; The allowlist.  gdlAjax calls whatever message the browser names, on
;; whatever object of the tree it names, with whatever arguments it sends,
;; so the root sheet's ajax-callable-functions (base-html-sheet) says what
;; may be called.  By default (*ajax-callable-default*, :emitted) that is
;; what the page itself rendered: every gdl-ajax-call registers its
;; function on the page's session as it is written out (register-ajax-call!),
;; and the viewport panes' own calls, written by hand in their scripts, are
;; *viewport-ajax-functions*.  A page may instead list its calls, or say
;; :any, as before.  Each entry is a function's keyword, or a list (KEYWORD
;; FIRST-ARGUMENT ...) admitting the function only with one of those first
;; arguments -- set-slot! wants that, since unrestricted it sets any slot
;; of any object; a rendered set-slot! registers as (:set-slot! SLOT).  A
;; call that only submits form fields names no function and passes.  A
;; root whose ajax-callable-functions cannot be read (its expression
;; signals) admits no function.
;;
(defparameter *viewport-ajax-functions*
  '(:set-view-transform-quietly! :sync-container-size-quietly!
    :sync-x3dom-viewpoint-quietly! :reset-x3dom-viewpoint!
    :sync-x-ite-viewpoint-quietly! :reset-x-ite-viewpoint!
    :call-onclick-function!
    (:set-slot! :viewport-dimensions))
  "The calls a viewport-html-div's own panes make (pose, size, reset, a
click on a drawn object), for a page's ajax-callable-functions.")

(defvar *ajax-emitted-calls* (make-hash-table :test #'equal)
  "Hash table. A session's instance id (a string) to the allowlist entries
its page has rendered with gdl-ajax-call.  Filled by register-ajax-call!,
read by ajax-call-allowed? for a page whose ajax-callable-functions is
:emitted, and emptied for a session by clear-instance-from-hash.")

(defvar *ajax-emitted-calls-lock* (bt:make-lock "ajax emitted calls"))

(defun ajax-call-entry (function arguments)
  "The allowlist entry for a call of FUNCTION with ARGUMENTS: set-slot! is
admitted one slot at a time, (:set-slot! SLOT); anything else by its keyword."
  (if (and (eq function :set-slot!) arguments)
      (list :set-slot! (first arguments))
      function))

(defun register-ajax-call! (sheet function arguments)
  "Record that SHEET's page rendered a gdlAjax call of FUNCTION with
ARGUMENTS, under the instance id the call will carry, so that
ajax-call-allowed? admits it when the page's allowlist is :emitted."
  (let ((iid (and sheet function (ignore-errors (the-object sheet instance-id)))))
    (when iid
      (let ((entry (ajax-call-entry function arguments)))
        (bt:with-lock-held (*ajax-emitted-calls-lock*)
          (pushnew entry (gethash (string iid) *ajax-emitted-calls*) :test #'equal))))))

(defun emitted-ajax-calls (root)
  "The entries registered for ROOT's session."
  (let ((iid (ignore-errors (the-object root instance-id))))
    (when iid
      (bt:with-lock-held (*ajax-emitted-calls-lock*)
        (gethash (string iid) *ajax-emitted-calls*)))))

(defun forget-ajax-calls! (iid)
  "Drop the entries registered for the session IID (a string or keyword)."
  (when iid
    (bt:with-lock-held (*ajax-emitted-calls-lock*)
      (remhash (string iid) *ajax-emitted-calls*))))

(defun ajax-entry-admits? (entry function arguments)
  (if (consp entry)
      (and (eq (first entry) function)
           (member (first arguments) (rest entry)))
      (eq entry function)))

(defun ajax-call-allowed? (root function arguments)
  "True when the root sheet ROOT admits a gdlAjax call of FUNCTION with
ARGUMENTS (see ajax-callable-functions and *ajax-callable-default*).  A
root whose ajax-callable-functions cannot be read admits no function: the
page meant to say what may be called, and what it meant is not known."
  (let ((allowed (handler-case (the-object root ajax-callable-functions)
                   (error (condition)
                     (format *error-output* "~&gdlAjax: the ajax-callable-functions of ~a could not be read (~a); no function is admitted.~%"
                             (or (ignore-errors (the-object root instance-id)) root) condition)
                     nil))))
    (flet ((admitted-by (entries)
             (some #'(lambda (entry) (ajax-entry-admits? entry function arguments))
                   (ensure-list entries))))
      (or (eq allowed :any)
          (null function)
          (if (eq allowed :emitted)
              (or (admitted-by *viewport-ajax-functions*)
                  (admitted-by (emitted-ajax-calls root)))
              (admitted-by allowed))))))

(defun valid-instance-id? (iid)
  "True for an instance id of the shape make-new-instance-id makes, or that
an application may set: one to 128 letters, digits, hyphens or underscores.
Anything else names no session and must not reach the snap folder, where
restore-from-snap builds a file name from it."
  (and (stringp iid) (<= 1 (length iid) 128)
       (every #'(lambda (c) (or (alphanumericp c) (char= c #\-) (char= c #\_))) iid)))

(defun respond-bad-request (req ent why)
  "Answer REQ with 400 and say WHY on *error-output*."
  (format *error-output* "~&~a: ~a; answering 400.~%"
          (net.aserve::uri-path (net.aserve::request-uri req)) why)
  (with-http-response (req ent :response *response-bad-request*)
    (with-http-body (req ent))))

;; *response-payload-too-large* and *response-length-required* are defined
;; in source/answer.lisp, which loads first and refuses with them too.

(defun request-body-admissible? (req ent &key (limit *ajax-max-body-bytes*))
  "True when REQ carries no body, or one whose declared length is within
LIMIT bytes.  Otherwise REQ is answered here -- 411 for a body of
undeclared length, 413 for one over LIMIT -- before any of it is read, the
connection is closed rather than kept alive with the body still unread,
and the answer is nil."
  (if (not (member (request-method req) '(:post :put :patch)))
      t
      (let* ((declared (header-slot-value req :content-length))
             (length (and declared (ignore-errors (parse-integer declared :junk-allowed t)))))
        (if (and length (<= 0 length limit))
            t
            (progn
              (format *error-output* "~&~a: request body ~a refused (limit ~a bytes); answering ~a.~%"
                      (net.aserve::uri-path (net.aserve::request-uri req))
                      (if length (format nil "of ~a bytes" length) "of undeclared length")
                      limit (if length 413 411))
              (with-http-response (req ent :response (if length *response-payload-too-large* *response-length-required*))
                ;; with-http-body reads the whole body of a kept-alive
                ;; connection before the headers go out, which is the
                ;; cost being refused: drop keep-alive, so the reply says
                ;; Connection: close and nothing more is read
                (setf (net.aserve::request-reply-strategy req)
                      (remove :keep-alive (net.aserve::request-reply-strategy req)))
                (with-http-body (req ent)))
              nil)))))

;; datastar.lisp, which loads after this file
(declaim (ftype function sheet-streaming-p sheet-changed! await-sheet-flush))

(defun gdlAjax (req ent)
  ;; the body's length is checked before request-query reads it
  (unless (request-body-admissible? req ent) (return-from gdlAjax nil))
  (let* ((query (request-query req))
         (query-plist (gwl::assoc-list-to-plist query))
         ;; args and fields are plists the page wrote; text that does not
         ;; read as one (read-request-plist) is answered 400
         (plist (progn (when *debug?* (print-variables query-plist))
                       (handler-case
                           (read-request-plist
                            (base64-decode-safe (coerce (getf query-plist :|args|) 'string)))
                         (error ()
                           (return-from gdlAjax (respond-bad-request req ent "unreadable args"))))))
         (fields 
          (progn (when *debug?* (print-variables plist))
                 (handler-case
                     ;; a field's name is a key: one the image has no
                     ;; keyword for stays a symbol of no package
                     (let ((encoded-fields
                             (let ((*request-unknown-names* :uninterned))
                               (read-request-plist
                                (base64-decode-safe (coerce (getf query-plist :|fields|) 
                                                            'string))))))
                       (mapcan 
                        #'(lambda(key value)
                            (list key 
                                  (if (or (glisp:match-regexp "^radio-" (string-downcase (format nil "~a" key)))
                                          (glisp:match-regexp "-checkedp$" (string-downcase (format nil "~a" key))))
                                      value
                                      (base64-decode-safe value))))
                        (plist-keys encoded-fields)
                        (plist-values encoded-fields)))
                   (error ()
                     (return-from gdlAjax (respond-bad-request req ent "unreadable fields"))))))
         (raw-fields (getf query-plist :|raw-fields|))
         (iid (getf plist :|iid|))

         ;; an id of another shape names no session and must not reach the
         ;; snap folder (restore-from-snap builds a file name from it)
         (%iid-ok% (unless (valid-instance-id? iid)
                     (return-from gdlAjax (respond-bad-request req ent "malformed session id"))))

         ;; looked up, not made (request-instance-key)
         (self (let ((key (request-instance-key iid)))
                 (and key (first (gethash key gwl:*instance-hash-table*)))))

	 (self (or self (restore-from-snap iid)))

	 ;; Session gone (expired, reaped, or lost to a server
	 ;; restart): answer with the standard reload directive
	 ;; instead of erroring on a nil instance.  The browser's
	 ;; reload then lands on the /sessions/ prefix fallback
	 ;; (see unknown-session below).
	 (%session-alive% (or self (return-from gdlAjax
				     (respond-session-expired req ent iid)))))
    (declare (ignorable %iid-ok% %session-alive%))
    ;; The objects the request names are found in SELF's tree by
    ;; gdlajax-respond.  With *refresh-pages-on-redefinition?* on, SELF is
    ;; first brought up to date if it is marked for it, and its response
    ;; lock, where it keeps one, is held from before those objects are
    ;; found until the reply is written: a request that waited on the lock
    ;; then acts on the tree as it is, not on objects an update dropped
    ;; while it waited.
    ;; A bashee, respondent or argument whose root path names anything
    ;; but children is refused before anything is called
    ;; (follow-request-path, through decode-from-ajax).
    (handler-case
        (if *refresh-pages-on-redefinition?*
            (with-fresh-page-root (self held)
              (gdlajax-respond req ent self iid query query-plist plist fields raw-fields held))
            (gdlajax-respond req ent self iid query query-plist plist fields raw-fields nil))
      (request-path-refused (condition)
        (answer-request-path-refused req ent condition))
      ;; a function name, js values or a field's value that did not read
      (request-data-refused ()
        (respond-bad-request req ent "unreadable request text")))))

(defun gdlajax-respond (req ent self iid query query-plist plist fields raw-fields held)
  "The rest of gdlAjax, from finding the objects PLIST names in the tree
of SELF, the session's root.  HELD is SELF's response lock when the
caller holds it already (with-fresh-page-root), else nil."
  (let* ((plist-raw plist)
         (plist (decode-from-ajax plist self))
         (bashee (getf plist :|bashee|))
         (respondent (progn (when *debug?* (print-variables plist))
                            (or (getf plist :|respondent|) bashee)))
         (function (let ((func (getf plist :|function|)))
		     (if (stringp func) (read-request-data func) func)))
	 (js-vals (let ((jsvals (getf query-plist :|jsvals|)))
		    (when jsvals (read-request-data jsvals))))
         (arguments (getf plist :|arguments|)))
    (when *debug?* (print-variables query))


    (setq *self* self)

    ;; before anything is set or called: a page that names what may be
    ;; called refuses the rest (ajax-call-allowed?)
    (unless (ajax-call-allowed? self function arguments)
      (format *error-output* "~&gdlAjax: ~s refused on ~a (not in its ajax-callable-functions)~%"
              function iid)
      (return-from gdlajax-respond
        (with-http-response (req ent :response *response-forbidden* :content-type "text/xml")
          (with-http-body (req ent)
            (with-html-output (*html-stream* nil) (:document))))))

    (when *debug?*
      (let ((bashee-root (the-object bashee root-path))
            (respondent-root (the-object respondent root-path)))
        (print-variables plist-raw plist raw-fields bashee-root respondent-root fields function)
	))

    
    (let ((*clicked-x* (let ((string (getf query-plist :|x|)))
                         (when string (ignore-errors (parse-integer string)))))
          (*clicked-y* (let ((string (getf query-plist :|y|)))
                         (when string (ignore-errors (parse-integer string)))))

	  )
      
      (with-response-lock-unless (respondent held)
      (let ((f-e-p (make-object 'form-element-processor 
                                :bashee bashee 
                                :query-plist (merge-plist-duplicates fields))))
        
        (the-object f-e-p  validate-and-set!)
        (when *debug?* (setq *f-e-p* f-e-p)))
      
      (when js-vals (the-object bashee (set-js-vals! js-vals)))
      
      (when function 
        (with-error-handling (:timeout *ajax-timeout*) 
          (the-object bashee ((evaluate function) (:apply arguments)))))

      (when (and respondent (the-object respondent root) 
                 (typep (the-object respondent root) 'session-control-mixin))
        (the-object respondent root (set-expires-at)))

      
      (when (and respondent (the-object respondent root)
		 (typep (the-object respondent root) 'session-control-mixin))
        (the-object respondent root (set-time-last-touched!)))

      #+nil ;; FLAG -- add this back when cleaning up remote-objects.
      (when (and respondent (the-object respondent root) 
                 (the-object respondent root (set-remote-host! req))))
      
      (quick-save self)

      ;; A QUIET call (a pane remembering its own pan, zoom, size or
      ;; viewpoint) changes what the server would draw next time, not what
      ;; the page shows now.  The page throws such a reply's sections away;
      ;; with a stream open the reply sends none, so the staleness the call
      ;; made is taken up here and the stream is not woken -- or it redraws
      ;; the pane under the gesture that is still going on (the svg's zoom
      ;; snapping back, x3dom blinking, 2026-10-02).
      (if (and (quiet-call? function)
               (let ((root (ignore-errors (the-object respondent root))))
                 (and root (sheet-streaming-p root))))
          (progn (take-up-staleness! bashee)
                 (respond-with-empty-document req ent))
          (respond-with-new-html-sections req ent respondent))))))

(defun quiet-call? (function)
  "True for a gdlAjax function named as a quiet one: ...-quietly!."
  (and function
       (let ((name (string function)) (suffix "-QUIETLY!"))
         (and (>= (length name) (length suffix))
              (string-equal suffix name :start2 (- (length name) (length suffix)))))))

(defun take-up-staleness! (object)
  "Evaluate the html and script of the sections OBJECT is, or is inside,
so that what a quiet call just made stale is not sent to the page."
  (loop for node = object then (ignore-errors (the-object node parent))
        while node
        do (when (typep node 'sheet-section)
             (ignore-errors (the-object node inner-html))
             (ignore-errors (the-object node js-to-eval)))))

(defun respond-with-empty-document (req ent)
  (with-http-response (req ent :content-type "text/xml")
    (with-http-body (req ent)
      (with-html-output (*html-stream* nil)
        (:document)))))



(defun respond-session-expired (req ent iid)
  "Answer a gdlAjax request naming a session that no longer exists
\(expired, reaped, or lost to a server restart): send the standard
reload directive rather than erroring on a nil instance.  The
browser's reload then lands on the /sessions/ prefix fallback, which
redirects to *recovery-url-default*."
  (format t "~&gdlAjax: unknown session ~a; directing browser to reload.~%" iid)
  (with-http-response (req ent :content-type "text/xml")
    (with-http-body (req ent)
      (with-html-output (*html-stream* nil)
        (:document (:html-section (:|replaceId| nil)
                                  (:|newHTML| nil)
                                  (:|jsToEval| "location.reload(true);")))))))

(defun session-iid-from-path (uri-path)
  "The instance-id segment of a /sessions/<iid>/... URI-PATH, or nil if
URI-PATH doesn't have that shape.  Shares the split-and-drop-empties
idiom crawler.lisp already uses for the same kind of path."
  (let ((segments (remove "" (glisp:split-regexp "/" uri-path) :test #'string=)))
    (when (and (>= (length segments) 2) (string-equal (first segments) "sessions"))
      (second segments))))

(defvar *unknown-session-recoveries* nil
  "List of functions of one argument, the request for a /sessions/ address
whose instance is gone.  Each answers the address the visitor should be
sent to instead -- the page that makes a fresh instance of what they were
looking at -- or nil when the request is none of its business.  The first
answer wins; with none, the visitor goes to *recovery-url-default*.  An
application whose state outlives its page instances (it is named in the
address's query, say) pushes a function here, so an expired, reaped or
restarted page comes back as itself rather than as the site's front
page.")

(defun unknown-session-recovery (req)
  "Where the application says the dead /sessions/ address of REQ belongs,
or nil.  A recovery function that signals is passed over: this is the
last handler on the path."
  (dolist (recovery *unknown-session-recoveries*)
    (let ((address (ignore-errors (funcall recovery req))))
      (when (and (stringp address) (plusp (length address)))
        (return address)))))

(defun unknown-session (req ent)
  "Prefix fallback for /sessions/.  Live sessions are served by their
per-instance exact publishes, and aserve's exact locator runs before
its prefix locator, so any request landing here names a session with
no live instance -- expired, reaped, or lost to a server restart.

When *ajax-snap-restore?* is on (default off -- see quick-save and
restore-from-snap above, which this reuses rather than duplicates),
try restoring the named session from its snapshot before giving up:
a bookmarked or reloaded URL for a session that only LOOKS dead (the
process restarted, or the reaper collected it) gets its state back
and is served the real page, exactly as if its exact publish had
still been there.  restore-from-snap already does all of the
session-control-mixin bookkeeping a fresh gwl-make-object would.

Otherwise the visitor is redirected: to the address an application's
recovery function gives for the request (*unknown-session-recoveries*),
which makes a fresh instance of what the dead one showed, or, when no
application claims it, to *recovery-url-default* instead of a raw 404.
Apps that never call write-snapshot and register no recovery see no
change here at all."
  (let* ((uri-path (net.aserve::uri-path (net.aserve::request-uri req)))
         (iid (session-iid-from-path uri-path))
         ;; A restore that fails for any reason -- corrupt snapshot,
         ;; a class that no longer exists -- must still end in the
         ;; redirect below: this is the last handler on the path, and
         ;; an error here drops the connection.
         (restored (and iid *ajax-snap-restore?*
                        (handler-case (restore-from-snap iid)
                          (error (e)
                            (format t "~&unknown-session: restore of ~a failed (~a); redirecting.~%"
                                    iid e)
                            nil)))))
    (if restored
        (progn
          (format t "~&unknown-session: restored ~a from snapshot for a fresh request (~a).~%"
                  iid uri-path)
          (the-object restored (present-part req ent)))
        (with-http-response (req ent :response *response-found*)
          (setf (reply-header-slot-value req :location)
                (or (unknown-session-recovery req) *recovery-url-default*))
          (setf (reply-header-slot-value req :cache-control) "no-cache")
          (with-http-body (req ent))))))

(defun publish-session-fallback (server)
  (publish-prefix :prefix "/sessions/" :function 'unknown-session :server server))

(pushnew 'publish-session-fallback *publishers*)

(defun publish-gdlajax (server)
  (publish :path "/gdlAjax" :function 'gdlAjax :server server))


(pushnew 'publish-gdlajax *publishers*)
	     

#+nil
(defun publish-gdlajax ()
  (with-all-servers (server)
    (publish :path "/gdlAjax" :function 'gdlAjax :server server)))

;;(publish-gdlajax)

;;
;; FLAG -- remove this defunct version. 
;;
;; (publish :path "/gdlAjax" :function 'gdlAjax)


(defun wrap-cdata (string)
  "STRING as one CDATA section's worth of XML.  A ]]> inside it would end
the section early and break the reply (a section showing source code or
a model's text can hold one), so it is split across two sections."
  (string-append "<![CDATA["
                 (glisp:replace-regexp string "\\]\\]>" "]]]]><![CDATA[>")
                 "]]>"))


(defun respond-with-nothing (req ent)
  (with-http-response (req ent :content-type "text/xml")
    (with-http-body (req ent)
      (with-html-output(*html-stream* nil)
        ))))

(defparameter *ajax-response* nil)
(defun respond-with-new-html-sections (req ent respondent )

  (let ((ajax-response
	  (make-object 'ajax-response :req req :ent ent
				      :respondent respondent
				      )))
    (setq *ajax-response* ajax-response)
    (the-object ajax-response respond!)))

(defparameter *current-status* nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *current-status* *compile-dependency-tracking?*)
  (setq *compile-dependency-tracking?* nil))

(define-object ajax-response ()

  :input-slots (req ent respondent )

  :computed-slots 
  ((security-ok? (the respondent root do-security-check))

   (html-sections-stale (remove-if-not #'(lambda(object) (the-object object stale?))
				       (list-elements (the html-sections))))
   
   (replace-lists (append (mapsend (the html-sections-stale) :replace-list)
                          (the fragment-replace-lists)))

   ;; [2026-07-20] Toplevel fragments: slots listed in the
   ;; respondent's html-fragments whose status is :invalidated get
   ;; recomputed and shipped -- content need not live in a child
   ;; section object.  Fragments still :evaluated are untouched.
   (fragment-replace-lists
    (let (pairs)
      (dolist (key (remove-duplicates
                     (append (rendered-fragment-keys (the respondent))
                             (the respondent html-fragments))))
        (when (eql (%raw-slot-state (the respondent) key) :invalidated)
          (push (list :dom-id (the respondent (fragment-dom-id key))
                      :inner-html
                      (multiple-value-bind (value error)
                          (ignore-errors (the respondent (evaluate key)))
                        (if (typep error 'error)
                            (with-cl-who-string ()
                              (:i (esc (format nil "!! Fragment ~a threw: ~a !!"
                                               key error))))
                            value))
                      :js-to-eval nil)
                pairs)))
      (nreverse pairs)))
   
   (html-section-objects
    ;; [2026-07-20] computed fresh per response via plain
    ;; function: instantiation status is probed outside dependency
    ;; tracking, so it must not come from a cached slot.  NOTE: pages
    ;; overriding html-sections-valid are no longer consulted here.
    (instantiated-html-sections (the respondent)))
   
   )

  :objects
  ((html-sections :type 'html-replacement-section
		  :sequence (:size (length (the html-section-objects)))
		  :section (nth (the-child index) (the html-section-objects))))
  
  :functions
  ((respond!
    ()
    ;; While a stream of this page is open (datastar.lisp), it carries
    ;; the stale sections: this reply sends none and wakes the stream,
    ;; so the two never race for them.
    (let ((root (ignore-errors (the respondent root))))
      (if (and root (sheet-streaming-p root))
          ;; the reply waits until the stream has the redraw, so the call
          ;; ends when its result is on its way
          (progn (await-sheet-flush root :timeout *ajax-timeout*)
                 (with-http-response ((the req) (the ent) :content-type "text/xml")
                   (with-http-body ((the req) (the ent))
                     (with-html-output (*html-stream* nil)
                       (:document)))))
          (the %respond!))))

   (%respond!
    ()

    (when *debug?* (print-messages replace-lists))

    
    (let ((replace-lists (the replace-lists)))
      (with-http-response ((the req) (the ent) :content-type "text/xml")
        (with-http-body ((the req) (the ent))
          (with-html-output (*html-stream* nil)
            (:document
             (mapc #'(lambda(replace-pair )

                       (declare (ignore js-to-eval-status)) ;; this can play into the flag

                       (when *debug?* (print-variables (base64-decode-safe (getf replace-pair :dom-id))))
                       (destructuring-bind (&key dom-id inner-html js-to-eval) replace-pair
                         (let ((js-to-eval? (and js-to-eval (not (string-equal js-to-eval "")))))
                           (when (or inner-html js-to-eval?)
                             (htm
                              (:html-section (:|replaceId| (str dom-id))
                                             (:|newHTML| (str (if inner-html
                                                                  (wrap-cdata (if (the security-ok?) inner-html
                                                                                  (with-cl-who-string ()
                                                                                    (:i "Security Error")))) "")))
                                             (:|jsToEval| (str (if (and js-to-eval? (the security-ok?))
                                                                   (wrap-cdata js-to-eval) "")))))))))
                   replace-lists)))))))))


(define-object html-replacement-section ()
  :input-slots (section )
  :computed-slots ((status (the section (slot-status :inner-html)))
		   (js-status (the section (slot-status :js-to-eval)))
		   
		   (stale? (or (member (the status) '(:unbound :invalidated))
			       (member (the js-status) '(:unbound :invalidated))))

		   (dom-id (the section dom-id))

		   (inner-html (when (member (the status) '(:unbound :invalidated))
				 (let ((timeout? nil))
				   (multiple-value-bind (value error backtrace)
				       (ignore-errors-with-backtrace (the section inner-html))
				     (cond ((typep error 'error)
					    (with-cl-who-string () 
					      (:i (esc (format nil "!! This section threw error: ~a !!" 
							       error)))
					      (:pre (esc backtrace))))
					   (timeout?
					    (with-cl-who-string ()
					      (:i (fmt "!! This section timed out after ~a seconds.
You can reload to get previous state" *ajax-timeout*))
					      (:pre (esc backtrace))))
					   (t value))))))

		   (js-to-eval (multiple-value-bind (value error)
				   (ignore-errors (the section js-to-eval))
				 (if (typep error 'error)
				     (with-cl-who-string ()
				       (:i (fmt "alert('This section threw error: ~a !!');" error)))
				     (if (equalp value :parse) "parseme" value))))


		   (replace-list
		    (progn

		      (when *debug?* (print-variables (the stale?) (the section root-path)))
		      ;;(print-variables (the section root-path))
		      
		      (when t ;; (the stale?) ;; already filtering for stale? before calling now.
			(list :dom-id (the dom-id)
			      :inner-html (the inner-html)
			      :js-to-eval (the js-to-eval)))))))
		   
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *compile-dependency-tracking?* *current-status*))


#+nil
(defun remove-html-sections (sections string)
  (remove-substrings string (mapsend sections :main-div)))

#+nil
(defun remove-substrings (string substrings)
  (let ((result string))
    (dolist (substring substrings result)
      (setq result (replace-substring result substring "")))))




