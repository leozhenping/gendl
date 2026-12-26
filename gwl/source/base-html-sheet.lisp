;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defmethod encode-for-ajax ((item t)) item)

(defmethod encode-for-ajax ((item list))
  (when item
    (cons (encode-for-ajax (first item))
          (encode-for-ajax (rest item)))))

(defmethod encode-for-ajax ((self gdl::root-path-container))
  (list :%container-rp% (the root-path)))

(defmethod encode-for-ajax ((self gdl::gdl-basis))
  (list :%rp% (the root-path)))


(defmethod decode-from-ajax ((item t) self) 
  (declare (ignore self)) item)

(defmethod decode-from-ajax ((item list) self)
  (when item
    (cond ((eql (first item) :%rp%)
           ;; a path from the request: children only
           (follow-request-path self (getf item :%rp%)))
	  ((eql (first item) :%container-rp%)
           (make-object 'gdl::root-path-container :root-path (getf item :%container-rp%)))
          (t (cons (decode-from-ajax (first item) self)
                   (decode-from-ajax (rest item) self))))))
        

(defmacro with-cl-who ((&rest args) &body body)

    "Form. Sets up body to be evaluated with cl-who and output the resulting string to the default *stream*

Note that the args are spliced into cl-who:with-html-output after `*stream*` nil, so for example you can do 

```lisp
    (with-cl-who (:indent t) ...)
```



and it will expand into:



```lisp
    (with-html-output (*stream* nil :indent t) ...)
```



."

    `(with-format (html-format *stream*)

        (with-html-output (*stream* nil ,@args)

            ,@body)))


(defmacro with-cl-who-string ((&rest args) &body body)

    "Form. Sets up body to be evaluated with our with-cl-who return the resulting string instead

of side-effecting anything at all to the default *stream*."

    `(with-output-to-string (*stream*)

        (with-cl-who (,@args) ,@body)))

(defmacro with-htm (&body body)
  `(with-cl-who-string () ,@body))

(defparameter *lock-session-responses?* t)

(defmacro with-response-lock ((sheet) &body body)
  "Serialize BODY on SHEET's tree-wide response-lock (trickled down
from the root), matching present-part's discipline.  No-op when SHEET
is nil or its lock-responses? is off.  Never call anything that
re-acquires the same lock (e.g. present-part) inside BODY.
[2026-07-20]"
  (let ((s (gensym "SHEET")))
    `(let ((,s ,sheet))
       (if (and ,s (the-object ,s lock-responses?))
           (bt2:with-lock-held ((the-object ,s response-lock))
             ,@body)
           (progn ,@body)))))

;;;
;;; Pages kept from before a redefinition
;;;
;;; An instance answers from what it has computed until update! is called
;;; on it, so a page root made before a define-object was compiled again
;;; goes on answering as it did.  With the switch below on, a root whose
;;; class, or a class of its type's package, has been defined again is
;;; brought up to date: at once when a stream of its page is open, since
;;; nothing else would ask it, and otherwise at its next request, at the
;;; door, before any object the request names is found.  The marking and
;;; the update are in ajax/source/datastar.lisp, beside the hook that
;;; hears of redefinitions; here is what every door needs, and further
;;; down the door of this file, respond-with-part.
;;;

(defvar *refresh-pages-on-redefinition?* nil
  "Boolean. When non-nil, a batch of redefined classes (a define-object
compiled again, a define-object-amendment) concerns every live page root
in *instance-hash-table* that is of one of those classes, or whose type
is of the package of one (refresh-redefined-pages!, one of
*class-redefinition-hooks*).  A root with a stream open has update!
called on it then, on the hook's thread, and its stream sends what
changed.  Any other root is marked, and has update! called on it at its
next request, at the door, before the request's objects are found:
holding the tree's response lock, which it keeps, as it keeps its
instance id and the slots set by hand.  The address a child page
published then answers from the child the root has now.  Only roots
whose refresh-on-redefinition? is non-nil take part; it defaults to
lock-responses?, so a page that keeps no response lock (datastar-mixin,
the sluice) is left alone by both until its application says otherwise.
The cost is less the update than what follows it: a refreshed root has
forgotten all it had computed, its children with it, and computes it
again as its requests ask.  NIL by default: nothing is marked or
refreshed, no door does anything it did not do before, and a page kept
from before a redefinition answers as it did until update! is called on
it.  A defvar, so that loading this file again keeps what a deployment
set.")

(defvar *stale-page-count* 0
  "Integer. How many page roots are marked for an update at their next
request (see *refresh-pages-on-redefinition?*).  A door reads it before
it looks its root up, so that with none marked the check is two variable
reads.  Kept by mark-page-stale! and forget-stale-page!, under their
lock.")

;; ajax/source/datastar.lisp, which loads after this file
(declaim (ftype function refresh-stale-page!))

(defmacro ensure-page-fresh (root &rest keys)
  "Form. Brings the page root ROOT up to date when it is marked for it
and *refresh-pages-on-redefinition?* is on; otherwise two variable reads
at most.  For a door, before it finds any object of ROOT's tree.  KEYS
are refresh-stale-page!'s: :lock-held? t from a door that already holds
ROOT's response lock."
  `(when (and *refresh-pages-on-redefinition?* (plusp *stale-page-count*))
     (refresh-stale-page! ,root ,@keys)))

(defmacro with-fresh-page-root ((root held) &body body)
  "Form. BODY with the page root ROOT brought up to date if it is marked
for it, and with ROOT's response lock held throughout where ROOT keeps
one, so that the objects BODY finds in the tree are still its objects
when BODY acts on them.  HELD is bound to that lock, or to nil.  BODY
must not take the same lock again: see with-response-lock-unless."
  `(call-with-fresh-page-root ,root #'(lambda (,held) ,@body)))

(defmacro with-response-lock-unless ((sheet held) &body body)
  "Form. As with-response-lock, except that BODY runs as it is when HELD
is SHEET's response lock: the caller holds it already (with-fresh-page-root),
and the lock cannot be taken twice."
  (let ((s (gensym "SHEET")) (h (gensym "HELD")) (run (gensym "RUN")))
    `(let ((,s ,sheet) (,h ,held))
       (flet ((,run () ,@body))
         (if (and ,h ,s (eq ,h (the-object ,s response-lock)))
             (,run)
             (with-response-lock (,s) (,run)))))))

(define-object base-html-sheet (sheet-section)

  :documentation
  (:description "This mixin allows a part to be displayed as a web page in GWL. 
The main output can be specified either in a `write-html-sheet` function in the object which
mixes  this in, or in a `main-sheet` output-function in an html-format view of the 
object.")

  :input-slots
  (
   (pre-published? nil)
   ;;
   ;; FLAG -- make a switch to turn off descriptive urls. 
   ;;
   (compute-urls (let ((url-base (format nil "~{~(~a~)~^/~}"
					 (mapcar #'(lambda(component)
						     (if (listp component)
							 (format nil "~a/~a" (first component) (second component))
							 component))
						 (reverse (the root-path))))))
		   (append (mapcar #'(lambda(extension)
				       (string-append url-base (if (zerop (length url-base)) "" "/")  extension))
				   (the url-extensions))
			   (remove nil (list url-base (ignore-errors (the descriptive-url)))))))

   (respondent (the bashee) :defaulting)
   ;;(respondent (the bashee))

   ("GDL object. Default object to which control will return with the write-back-link method"
    return-object (the :parent))
   ("String. Name of a browser frame or window to display this page. Default of NIL indicates to use the same window."
    target nil)
   
   (instance-id nil :defaulting :settable)
   
   (cookies-to-send nil)
   
   (cookies-received nil :settable)
   
   (fixed-url-prefix nil :defaulting)
   
   (tree-root (the root) :defaulting)
   
   ;;
   ;; Stuff to support dashboard
   ;;
   (time-last-touched nil :settable)
   (time-instantiated nil :settable)

   (last-visited-root-path nil :settable)

   (remote-host-original nil :settable)
   (remote-host nil :settable)

   
   
   ("List of keyword symbols. Messages corresponding to form fields which should not be retained
against Updates to the model (e.g. calls to the update! function or hitting the Update button or link in 
the browser in development mode). Defaults to NIL (the empty list)."
    transitory-slots nil)
   
   ("Boolean. Determines whether a a sanity check is done (with the `check-sanity` function) before
 presenting the response page if this page is a respondent. Default is NIL."
    check-sanity? nil)
   
   (home-page nil :defaulting)
   
   
   ($$tatu-object (the $$tatu) :settable)
   ($$ta2-object (the $$ta2) :settable)
   
   (plain-url? nil :defaulting)
   
   (host nil :defaulting)
   (content-type "text/html; charset=UTF-8")
   
   (query-toplevel nil :settable)

   (url-extensions (list "index.html" ""))

   (response-lock (bt2:make-lock
		   :name (format nil
				 "Response Lock for ~a" (the instance-id)))
		  :defaulting)

   (lock-responses? *lock-session-responses?*)

   ("Boolean. Whether this page, as the root of its tree, has update! called
on it after its class, or a class of its type's package, is defined again
while gwl:*refresh-pages-on-redefinition?* is on.  Read on the root sheet
only, when the redefinitions are heard of.  Defaults to lock-responses?: a
tree that keeps the response lock is updated holding it, between its
requests.  A tree that keeps none (datastar-mixin) can be answering a
request, sending to its stream or computing on a thread of the
application's own at any moment, and nothing would hold those off, so it
is left as it is; a page for which a reply made partly from the old tree
does no harm says t here.  Nil keeps any page as it was made."
    refresh-on-redefinition? (the lock-responses?))

   ("Keyword :emitted, :any, or list. What a gdlAjax call to this tree may
name, read from the root sheet.  :emitted admits the calls this page
rendered itself with gdl-ajax-call, plus *viewport-ajax-functions* (the
viewport panes' own calls); :any admits every message; a list admits the
keywords in it, and an entry (KEYWORD FIRST-ARG ...) admits KEYWORD only
with one of those first arguments.  Defaults to *ajax-callable-default*,
:emitted (see ajax.lisp).  A root for which this expression signals an
error admits no function."
    ajax-callable-functions *ajax-callable-default*)

   ("Boolean. Whether a form posted to /answer for this tree is taken, read
from the root sheet.  T by default.  A page whose calls all go by gdlAjax
or a stream, and that posts no form, says nil: /answer then answers a
form that names its session as an address that does not exist, and sets
nothing."
    respond-to-forms? t)

   ("Boolean. True for a page that is one of a sheet's developer's children
(its update and break pages and the like, the children whose names begin
with two dollar signs) or is under one.  Such a page's address answers
only in a developer's image (gwl:*developing?*), and as an address that
does not exist in any other."
    developer-page? (and (some #'developer-step? (the root-path)) t))

   ("Keyword :settable or list of keywords. Which of this page's slots a form
posted to /answer may set, among those it declares :settable.  :settable,
the default: all of them.  A list: only the slots named in it, so that a
slot declared :settable for the page's own code to set is not a form's to
set.  Read on the page the form is for."
    form-settable-slots :settable))

  
  :computed-slots
  (
   
   
   ("Plist. Extra http headers to be published with the URI for this page."
    header-plist nil)


   
   ("String. The canonical web address in the current session which points at this page. Also see `full-url`. Published on demand."
    url (first (the urls)))


   (urls (if (the pre-published?) (the compute-urls)
	     (let ((urls
		     (mapcar
		      #'(lambda(url)
			  (let ((session-prefix (unless (the plain-url?)
						  (format nil "/sessions/~a" (the instance-id))))
				(fixed-url-prefix (the fixed-url-prefix)))
			    (string-append (if fixed-url-prefix (format nil "/~a" fixed-url-prefix) "")
					   session-prefix "/" url))) (the compute-urls))))
	       (dolist (url urls)
		 (with-all-servers
		     (server)
		     (publish
		      :path url
		      :server server
		      :content-type (the content-type)
		      :host (the host)
		      :function #'(lambda (req ent)
				    (respond-with-part self req ent))))
		 (with-session-registries
		   (pushnew url (gethash (instance-key (the instance-id)) *url-hash-table*) :test #'string-equal))
		 (let ((root-path (the root-path)))
		   (with-session-registries
		     (setf (gethash url *descriptive-url-hash*) root-path)))
		 (when *debug?* (print-variables url)))
	    
	       (when (the fixed-url-prefix) (publish-fixed-prefix (the fixed-url-prefix))) urls)))


   
   ("Plist. Contains submitted form field names and values for which no corresponding settable 
computed-slots exist. Where corresponding settable computed-slots exist, their values are set from 
the submitted form fields automatically."
    query-plist nil :settable)
   
   (%internal-hidden-object-keywords% (append (list :$$update :$$update-full :$$break :$$tatu :$$ta2 :color-palette
                                                    :security-check-failed)
                                              (call-next-method)))

)
			   

  :trickle-down-slots
  (tree-root instance-id plain-url? host home-page query-toplevel 
	     fixed-url-prefix response-lock)

  :hidden-objects
  (($$update :type 'update
             :return-to self)
   ($$update-full :type 'update-full
                  :return-to self)
   ($$break :type 'break-on
            :break-on self)
   ($$tatu :type (read-safe-string "tatu:assembly")
           :root-object self)
   
   ($$ta2 :type (if (find-package :ta2) (read-safe-string "ta2:assembly") 'null-part)
          ;;:root (the-child)
          :root-object self)
   
   
   (security-check-failed :type 'security-check-failed)
   
   (color-palette :type 'color-palette))
  
  :input-slots
   
  (("Void. This is an empty function by default, but can be overridden in
a user specialization of base-html-sheet, to do some processing before the 
header-plist is evaluated and before the HTTP response is actually initiated, but after
the cookies-received have been set."
    process-cookies! nil)
   
   ("Void. This is an empty function by default, but can be overridden in
a user specialization of base-html-sheet, to do some processing before the 
header-plist is evaluated and before the HTTP response is actually initiated."
    before-response! nil)
   
   
   ("Void. This is an empty function by default, but can be overridden in
the respondent of a form, to do some processing before the respondent's 
`write-html-sheet` function runs to present the object. This can be
useful especially for objects which are subclasses of higher-level mixins such as 
`application-mixin` and `node-mixin`, where you do not have
direct access to the `write-html-sheet` function and typically only define
the `model-inputs` function. It is not always reliable to do processing
in the `model-inputs` function, since some slots which depend on your
intended modifications may already have been evaluated by the time the
`model-inputs` function runs."
    before-present! nil)

   
   ("Void. This is an empty function by default, but can be overridden in
the respondent of a form, to do some processing after the respondent's 
`write-html-sheet` function runs to present the object."
    after-present! nil)
   
   
   ("Void. This is an empty function by default, but can be overridden in
the requestor of a form, to do some processing before the requestor's form
values are set into the specified bashee."
    before-set! nil)   
   
   
   ("Void. This is an empty function by default, but can be overridden in
the requestor of a form, to do some processing after the requestor's form
values are set into the specified bashee."
    after-set! nil))   

  
  :functions
  ((full-url (&key uri)
	     (if uri
		 (let ((scheme (net.uri:uri-scheme uri))
		       (url-host (net.uri:uri-host uri))
		       (port (net.uri:uri-port uri)))
		   (format nil "~(~a~)://~a~a~a~a"
			   scheme url-host
			   (if (and port (/= port (getf *default-ports* scheme))) ":" "")
			   (if (and port (/= port (getf *default-ports* scheme))) port "")
			   (the url)))
		 (when *http-server*
		   (format nil "http://localhost:~a~a"
			   (server-port)
			   (the url)))))

   (present-part
    (req ent)
    (if (the lock-responses?)
	(bt2:with-lock-held ((the response-lock))
	  (the (%present-part req ent)))
	(the (%present-part req ent))))
   
   (%present-part (req ent)
  
     (let ((cookies (when *process-cookies?* (get-cookie-values req))))
       (let* ((skin (third (gethash (instance-key (the instance-id)) *instance-hash-table*)))
	      (respondent self))


	 (when *debug?* (print-variables (the instance-id) (the root)
					 (the root-path) respondent))
	 ;;
	 ;; FLAG -- use actual application-root rather than global root here
	 ;;
	 (when (and respondent (the-object respondent root) 
                    (typep (the-object respondent root)
			   'session-control-mixin))
           (the-object respondent root (set-expires-at)))
	 (when (and respondent (the-object respondent root) 
                    (the-object respondent root (set-time-last-touched!))))
	 (when (and respondent (the-object respondent root) 
                    (the-object respondent root (set-slot! :last-visited-root-path (the root-path)))))
	 (when (and respondent (the-object respondent root) 
                    (the-object respondent root (set-remote-host! req))))
      
	 (when (and *process-cookies?* respondent) (the-object respondent (set-slot! :cookies-received cookies)))
      
	 (when *process-cookies?* (the-object respondent process-cookies!))
      
	 (let ((header-plist (the-object respondent header-plist))
               (security-ok? (the-object respondent root do-security-check)))
        
           (cond ((and respondent security-ok?)
		  (with-http-response (req ent :response (cond ((getf header-plist :location) 
								*response-moved-permanently*)
                                                               (t *response-ok*)))
            
                    (setf (reply-header-slot-value req :cache-control) "no-cache")
                    (setf (reply-header-slot-value req :pragma) "no-cache")
                    (mapc #'(lambda(key val)
                              (setf (reply-header-slot-value req key) val)) 
			  (plist-keys header-plist) (plist-values header-plist))

                    (when *process-cookies?*
                      (mapc #'(lambda(plist)
				(apply #'set-cookie-header req plist))
                            (the-object respondent cookies-to-send)))
            
                    (with-http-body (req ent)
                      (when (null (getf header-plist :location))
			(let ((*req* req) (*ent* ent) (*skin* skin))

			  (when *debug?* (print-variables (socket:remote-host (net.aserve:request-socket req))))
		       
			  (the-object respondent (:before-present!))
			  (let ((*stream* *html-stream*))
                            (the-object respondent (:write-html-sheet)))
			  (the-object respondent (:after-present!)))))))
		 (respondent
		  (with-http-response (req ent)
                    (setf (reply-header-slot-value req :cache-control) "no-cache")
                    (setf (reply-header-slot-value req :pragma) "no-cache")
                    (with-http-body (req ent)
                      (the-object respondent root security-check-failed write-html-sheet))))
		 (t (net.aserve::failed-request req)))))))

   (do-security-check ()
     (or *bypass-security-check?*
         (the plain-url?)
         (eql (the remote-host) (the remote-host-original))
         ;; Allegro returns ipv6-address structs whose :text slot fills
         ;; lazily on first print, so eql/equalp on them is unreliable --
         ;; compare addresses with ipaddr-equalp instead.
         #+allegro
         (and (the remote-host) (the remote-host-original)
              (socket:ipaddr-equalp (the remote-host) (the remote-host-original)))
         #-allegro
         (equalp (the remote-host) (the remote-host-original))))
   
   (descriptive-url () (string-append (the descriptive-url-base) ".html"))
   
   (descriptive-url-base
    ()
    
    (let ((url
           (let ((escaped-strings-for-display (html-escape (the strings-for-display))))
             (if (ignore-errors (and (the parent) (typep (the parent) 'base-html-sheet)))
                 (or (ignore-errors (string-append (the parent descriptive-url-base)
                                                   "/"
                                                   escaped-strings-for-display)) escaped-strings-for-display)
                 escaped-strings-for-display))))
      (string-downcase url)))

   ;;
   ;; FLAG -- this can prolly go away.
   ;;
   #+nil
   (compute-url 
    ()
    (compute-url (the root-path)))
   
   (set-self () 
             (if *break-on-set-self?*
                 
                 (progn (set-self self)
                        (let ((*package* (symbol-package (the type))))
                          (break)))
               (progn
                 (set-self self))))
   
   ("Void. Calls restore-defaults! on all the form-controls in this sheet."
    restore-form-controls!
    ()
    (dolist (form-control (the form-controls))
      (the-object form-control restore-defaults!)))
   
   
   (set-remote-host!
    (req &key original?)
    (if original?
        (the (set-slot! :remote-host-original (glisp:remote-host (request-socket req))))
      (the (set-slot! :remote-host (glisp:remote-host (request-socket req))))))
   
   (set-time-last-touched!
    ()
    (the (set-slot! :time-last-touched (get-universal-time))))
   
   (set-instantiation-time!
    ()
    (the (set-slot! :time-instantiated (get-universal-time))))
   
   ;;
   ;; FLAG -- make sure the instance-urls are in fact being
   ;; unpublished whenever we do an update! of a base-html-sheet.
   ;;
   
   ("NIL or error object. This function checks the \"sanity\" of this object. By 
default, it checks that following the object's root-path from the root resolves
to this object. If the act of following the root-path throws an error, this error
will be returned. Otherwise, if the result of following the root-path does not
match the identity of this object, an error is thrown indicating this. Otherwise,
NIL is returned and no error is thrown. You can override this function to do what 
you wish. It should return NIL if the object is found to be \"sane\" and an throw
an error otherwise.

If check-sanity? is set to T in this object, this function will be invoked automatically
within an ignore-errors by the function handling the GWL \"/answer\" form action URI 
when this object is a respondent, before the main-sheet is presented."
    check-sanity
    ()
    (let ((sanity (the root (follow-root-path (the root-path)))))
      (when (not (eql self sanity))
        (error "Object identity does not match its root-path (failed sanity check)."))))
   
   ("Void. Emits a page explaining the sanity error. This will be invoked instead of the write-main-sheet
if check-sanity? is set to T and the check-sanity throws an error. You may override this function to
do what you wish. By default a minimal error message is displayed and a link to the root object
is presented.

:arguments (error \"an error object, presumably from the `check-sanity` function.\")"
    sanity-error 
    (error)
    (html (:html (:head (:title "Error computing response page"))
                 (:body (:p "The expected Respondent object could not be presented. 

The error was: "
                            (:pre (:princ-safe error)))
                        (when (ignore-errors (the root-path))
                          (html (:p "The reference chain to the expected Respondent was: "
                                    (:pre (:prin1-safe (cons 'the (reverse (the root-path))))))))
                        (:p "Click " 
                            (:b (the root (write-self-link :display-string "Here")))
                            " to visit the root of the site hierarchy.")))))

   (self-link
    (&key (display-string (the strings-for-display))
          (display-color nil)
          (target nil)
          (title nil)
          class id
          on-click
          on-mouse-over on-mouse-out
          local-anchor)
    (with-cl-who-string ()
      ((:a :href 
           (if local-anchor (format nil "~a#~a" 
                                    (the url) local-anchor) (the :url))
           :target target
           :onmouseover on-mouse-over 
           :onmouseout on-mouse-out
           :title title
           :class class
           :onclick on-click
           :id id)
       (if display-color
           (htm ((:font :color display-color) (str display-string)))
         (str display-string)))))
   
      
   ("Void. Emits a hyperlink pointing to self. Note that if you need extra customization
on the display-string (e.g. to include an image tag or other arbitrary markup), use with-output-to-string
in conjunction with the html-stream macro.

:&key ((display-string (the :strings-for-display)) \"String. String to be displayed.\"
       (display-color nil) \"Keyword symbol or HTML color string. Determines the color of the displayed link text. Default of NIL indicates web browser default (usually blue).\"
       (target (the :target)) \"String. Names a frame or window to open the link when clicked.\"
       (class nil) \"String. Names a stylesheet class.\"
       (id nil) \"String. Names a stylesheet id.\"
       (on-mouse-over nil) \"String. Javascript code to run on mouse over.\"
       (on-mouse-out nil) \"String. Javascript code to run on mouse out.\")"
    write-self-link
    (&key (display-string (the :strings-for-display)) 
          (display-color nil)
          (title nil)
          (target (the :target))
          class id
          local-anchor
          on-click
          on-mouse-over 
          on-mouse-out)
    (with-format (html-format *stream*)
      (write-the (self-link :display-string display-string
                            :display-color (when display-color (lookup-color display-color :format :hex))
                            :target target
                            :title title
                            :class class :id id
                            :local-anchor local-anchor
                            :on-click on-click
                            :on-mouse-over on-mouse-over :on-mouse-out on-mouse-out))))

   
   (write-back-link
    (&key (display-string (if (and (the return-object) (the return-object strings-for-display))
                              (the return-object strings-for-display)
                            "&lt;-Back"))
          (display-color nil)
          (title nil)
          (target (the :target))
          class id
          local-anchor
          on-mouse-over on-mouse-out)
    (when (the return-object)
      (the return-object (write-self-link
                          :display-string display-string
                          :display-color (when display-color (lookup-color display-color :format :hex))
                          :target target
                          :title title
                          :class class :id id
                          :local-anchor local-anchor
                          :on-mouse-over on-mouse-over :on-mouse-out on-mouse-out))))
   

   ("Void. Creates a default unordered list with links to each child part of self.
The text of the links will come from each child's strings-for-display."
    write-child-links
    nil
    (html (:ul
           (mapc #'(lambda (child)
                     (html (:li (the-object child :write-self-link))))
                 (the :children)))))


   
   (devo-links-string
    ()
    (with-output-to-string (*html-stream*)
      (with-format (html-format *html-stream*)
        (write-the local-development-links))))
      
   
   ("Void. Writes links for access to the standard developer views of the object, currently consisting 
of an update (Refresh!) link, a Break link, and a ta2 link."
    write-development-links
    ()
    (let ((*stream* (or *html-stream* *stream*)))
      (with-format (html-format *stream*) (write-the development-links))))

   
   ;;
   ;; FLAG -- superseded by form-controls
   ;;      -- but still used in bus demo, need to rewrite that interface!!
   ;;
   ("Void. Writes an HTML Select field with Options.
:&key ((size 1) \"Integer. determines size of selection list. Default of 1 is a pulldown menu.\"
       name \"Keyword symbol or string. Determines the name of the field, which should probably match a settable computed-slot.\"
       keys \"List of strings, numbers, or symbols. Values, the selected one of which will be returned as the value of the field.\"
       (values keys) \"List of strings. Keys to display in the selection-list.\"
       tabindex \"Integer. If given, this will generate the tabindex tag for this HTML input field.\")"
    select-choices
    (&key (size 1) name keys (values keys) tabindex (use-default? t))
    (html ((:select :name name :size size :if* tabindex :tabindex tabindex)
           (mapc #'(lambda (key value)
                     (html ((:option :value key :if*
                                     (and use-default? (equalp key (the (evaluate name)))) 
                                     :selected :selected)
                            (:princ value))))
                 keys values))))


   ("Void. Writes some standard footer information. Defaults to writing Genworks and Franz 
copyright and product links. Note that VAR agreements often require that you include a \"powered by\" 
link to the vendor on public web pages."
    write-standard-footer
    (&key (include-copyright? t) (copyright-only? nil))
    (html ((:p :class "copyrightFooter")
           (when (or include-copyright? copyright-only?)
             (html "Copyright &copy; "
                   (multiple-value-bind (seconds
                                         minutes
                                         hours
                                         date
                                         month
                                         year)
                       (get-decoded-time)
                     (declare (ignore seconds minutes hours date month))
                     (html (:princ year)))
                   " "
                   ((:a :href "http://www.genworks.com") "Genworks")
                   (:sup "&reg;") " "
                   ((:a :href "http://www.genworks.com")
                    "International") ". "))
           (when copyright-only? (html "All rights reserved."))
           (when (not copyright-only?)
             (html "This site is powered by "
                   ((:a :href "http://www.franz.com")
                    "Allegro CL")
                   " and "
                   ((:a :href "http://www.genworks.com")
                    "Genworks")
                   " GDL.")))))

   ("Void. This GDL function should be redefined to generate the HTML page corresponding to this object.
It can be specified here, or as the `main-sheet` output-function in an html-format lens for this
object's type. This `write-html-sheet` function, if defined,  will override any `main-sheet`
function defined in the lens. Typically a `write-html-sheet` function would look as follows:

:example


```lisp
 (write-html-sheet
  ()
  (html (:html (:head (:title (:princ (the :page-title))))
               (:body ;;; fill in your body here

               ))))
```

"
    write-html-sheet
    ()
    (with-format (html-format *html-stream* )
      (write-the (main-sheet))))))

;;;
;;; The door of a page's own address
;;;
;;; What every address a page publishes for itself answers with, and the
;;; address of a shared or virtual-host site: before-response! and
;;; present-part of the page.  The function that an address is published
;;; with holds the page object it was made for, and an update! above that
;;; page gives its parent a new child of the same name; the old object
;;; went on answering at the address until the new one was asked for its
;;; url.  With *refresh-pages-on-redefinition?* on, the root is brought
;;; up to date first if it is marked for it, and the page that answers is
;;; the one found now from the root by the old one's root path, all in
;;; one hold of the root's response lock.
;;;

(defun call-with-fresh-page-root (root function)
  "What FUNCTION answers, called with the response lock of the page root
ROOT held where ROOT keeps one, and passed that lock, or nil; ROOT is
brought up to date first if it is marked for it (ensure-page-fresh).  See
with-fresh-page-root."
  (if (and (typep root 'base-html-sheet) (the-object root lock-responses?))
      (let ((lock (the-object root response-lock)))
        (bt2:with-lock-held (lock)
          (ensure-page-fresh root :lock-held? t)
          (funcall function lock)))
      (progn
        (ensure-page-fresh root)
        (funcall function nil))))

(defun current-part (part root)
  "The page now at PART's root path under ROOT, the root of PART's tree:
PART itself, unless an update! above it has since given its parent a new
child of that name.  NIL, and a line on *error-output*, when the path no
longer leads to a page."
  (let ((path (the-object part root-path)))
    (if (null path)
        root
        (handler-case
            (let ((object root))
              (dolist (step (reverse path))
                (setq object (if (consp step)
                                 (the-object object ((evaluate (first step)) (:apply (rest step))))
                                 (the-object object (evaluate step)))))
              (and (typep object 'base-html-sheet) object))
          (error (condition)
            (format *error-output* "~&gwl: no page at ~s of ~s any more: ~a~%"
                    (reverse path) root condition)
            nil)))))

(defun respond-with-part (part req ent)
  "Answer REQ at an address published for the page PART: before-response!
and present-part of PART.  With *refresh-pages-on-redefinition?* on, of
the page now at PART's root path instead (current-part), found once the
root has been brought up to date if it was marked for it and with the
root's response lock held from then until the reply is written; a path
that leads to no page any more is answered as not found."
  ;; a developer's page (developer-page?) is not there outside a
  ;; developer's image
  (when (and (not *developing?*) (the-object part developer-page?))
    (return-from respond-with-part (net.aserve::failed-request req)))
  (if (not *refresh-pages-on-redefinition?*)
      (progn
        (the-object part before-response!)
        (the-object part (present-part req ent)))
      (let ((root (the-object part root)))
        (with-fresh-page-root (root held)
          (let ((respondent (current-part part root)))
            (cond ((null respondent) (net.aserve::failed-request req))
                  (t
                   (the-object respondent before-response!)
                   ;; present-part takes the response lock, which is held
                   ;; already when it is the root's; a page given a lock
                   ;; of its own takes that one inside it
                   (if (and held (eq held (the-object respondent response-lock)))
                       (the-object respondent (%present-part req ent))
                       (the-object respondent (present-part req ent))))))))))



