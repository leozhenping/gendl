(in-package :gendl-lisply)

;;;; Lisply Supported Endpoints

;; Define supported Lisply endpoints for common Gendl operations
;; including those needed for Lisply handshaking e.g. /lisply/tools/list

(defun %lisply-request-header (req name)
  "The value of request header NAME, case-insensitively, from REQ's
non-standard-header alist, or NIL -- without the memoizing lookup of
header-slot-value."
  (dolist (cell (net.aserve::request-headers req))
    (when (string-equal (string (car cell)) name)
      (return (cdr cell)))))

(defun lisply-authorized-p (req)
  "T when no secret is required, or REQ carries it as X-Lisply-Secret."
  (let ((secret (lisply-secret)))
    (cond ((null secret) t)
          ((eq secret :unavailable) nil)      ; a secret file was named but cannot be read
          (t (let ((given (%lisply-request-header req "x-lisply-secret")))
               (and (stringp given) (string= given secret)))))))

(defparameter *lisply-authorizer*
  (make-instance 'net.aserve:function-authorizer
                 :function (lambda (req ent auth)
                             (declare (ignore auth))
                             (if (lisply-authorized-p req)
                                 t
                                 (progn
                                   (with-http-response (req ent :response *response-forbidden*
                                                                :content-type "text/plain")
                                     (with-http-body (req ent)
                                       (write-string "Forbidden." *html-stream*)))
                                   :done))))
  "Guards every /lisply endpoint (see *LISPLY-SECRET*).")

(defun decode-lisply-request (body-string)
  "BODY-STRING decoded as JSON, its object keys interned the way the
endpoints look them up (\"code\" -> :CODE): cl-json's own default key
conversion, bound here rather than taken from the global setting.  An
application loaded into the same image may change that setting for its
own requests; one that set it to IDENTITY turned \"code\" into :|code|,
and lisp-eval found no code and answered NIL for everything."
  (let ((json:*json-identifier-name-to-lisp* #'json:camel-case-to-lisp)
        (json:*json-symbols-package* (find-package :keyword)))
    (with-input-from-string (ss body-string)
      (json:decode-json ss))))

(defun publish-lisply-endpoints (server)
  "Publish the standard Lisply endpoints on SERVER, each but the ping
behind *lisply-authorizer*.  A publisher: ENABLE-LISPLY! puts it on
*PUBLISHERS*."
  
  (progn

      ;; Basic ping endpoint for alive test.  Left open even when a
      ;; secret is set: it answers only "pong", and container
      ;; healthchecks, watchdogs and dashboards ask it without one.
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* *lisply-ping-endpoint*)
       :server server
       :content-type "text/plain"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (format *html-stream* "pong")))))
      
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/resources/list")
       :server server
       :authorizer *lisply-authorizer*
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (json:encode-json nil *html-stream*)))))

      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/prompts/list")
       :server server
       :authorizer *lisply-authorizer*
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (json:encode-json nil *html-stream*)))))
      
      
      ;; General-purpose evaluation including compile-file, load-file,
      ;; ql:quickload of systems etc. - powerful so need to be careful
      ;; with this.
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix*
			*lisply-eval-endpoint*)
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
	 (let* ((body-string (request-body-text req))
		(json-input (when (plusp (length body-string))
			      (decode-lisply-request body-string)))
		(code (rest (assoc :CODE json-input)))
			  (requested-package
                          (or (rest (assoc :PACKAGE json-input))
                              (package-name *package*)))
                         (eval-package nil)
			  stdout-string
			  result
		(error
		  (unless json-input
		    (format nil "Malformed or missing input.
This endpoint needs a json object with {code: <lisp-expression>}.
What we got was:

  ~s

" body-string)))
		success)
	   
	   (when (and (null error) code)
	     (handler-case
		 (progn
		   (setq stdout-string
			 (with-output-to-string (*standard-output*)
			   (setq result
				 (let ((*package*
                                             (setq eval-package
                                                   (lisply-find-package requested-package)))
                                               ;; the REPL convention of a Gendl image,
                                               ;; whatever the global default
                                               (*read-default-float-format* 'double-float)
				       (*standard-output*
					 *standard-output*))
				   (eval
				    (read-from-string code))))))
		   (setq success t))
			 (error (condition)
			   (setq error (format nil "~a" condition))
			   (setq success nil))))
	   (with-http-response (req ent)
	     (with-http-body (req ent)
	       (let ((json-alist
		       `(("success" . ,success)
			 ("result" . ,(glisp:with-default-float-format (format nil "~s" result)))
			 ("stdout" . ,stdout-string)
                             ;; the package the code was read and evaluated in,
                             ;; as a REPL prompt would show it
                             ,@(when eval-package
                                 `(("package" . ,(package-name eval-package))))
			 ,@(when error `(("error" . ,error))))))
		 (json:encode-json-alist json-alist
					 *html-stream*)))))))


   
      ;; Tools list endpoint - required for Lisply initialization
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/tools/list")
       :server server
       :authorizer *lisply-authorizer*
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (write-string (generate-lisply-tool-description) *html-stream*)))))

      ;; Optional extra-tools dispatch endpoint. The MCP wrapper
      ;; forwards calls to tools beyond its native set here as
      ;; POST {"name": <tool-name>, "arguments": {...}}. Response is
      ;; an MCP-style result: {"content": [...], ("isError": true)}.
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/tools/call")
       :server server
       :authorizer *lisply-authorizer*
       :content-type "application/json"
       :function
       #'(lambda (req ent)
	   (let* ((body-string (request-body-text req))
		  (json-input (when (plusp (length body-string))
				(decode-lisply-request body-string)))
		  (name (rest (assoc :NAME json-input)))
		  (arguments (rest (assoc :ARGUMENTS json-input))))
	     (multiple-value-bind (content error-p)
		 (call-extra-tool name arguments)
	       (with-http-response (req ent)
		 (with-http-body (req ent)
		   (json:encode-json-alist
		    `(("content" . ,(coerce content 'vector))
		      ,@(when error-p `(("isError" . t))))
		    *html-stream*)))))))

      ;; Documentation list endpoint
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/list")
       :server server
       :authorizer *lisply-authorizer*
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (json:encode-json 
                `((:docs
		   .
		   ,(vector
                     `((:id . "claude-lisply-md")
                       (:description . "Gendl Lisply backend API and HTTP service documentation")
                       (:path . "/src/gendl/gwl/lisply-backend/CLAUDE.md"))
                     `((:id . "claude-gendl-md")
                       (:description . "Main Gendl documentation and development guide")
                       (:path . "/src/gendl/CLAUDE.md"))
                     `((:id . "glime-md")
                       (:description . "Message lookup and reference checking: the gendl_messages and gendl_check tools")
                       (:path . "/src/gendl/gwl/lisply-backend/GLIME.md")))))
                 *html-stream*)))))

      ;; Documentation content endpoint (backend-specific CLAUDE.md)
      (publish-file
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/claude-lisply-md")
       :server server
       :authorizer *lisply-authorizer*
       :file "/src/gendl/gwl/lisply-backend/CLAUDE.md"
       :content-type "text/markdown")

      ;; Main documentation content endpoint
      (publish-file
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/claude-gendl-md")
       :server server
       :authorizer *lisply-authorizer*
       :file "/src/gendl/CLAUDE.md"
       :content-type "text/markdown")

      ;; Glime for Lisply: gendl_messages and gendl_check (source/glime-tools.lisp)
      (publish-file
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/glime-md")
       :server server
       :authorizer *lisply-authorizer*
       :file "/src/gendl/gwl/lisply-backend/GLIME.md"
       :content-type "text/markdown")))


(defun initialize-lisply-endpoints ()
  "Publish the standard Lisply endpoints on every server now.  This
does not opt the image in for later server starts; ENABLE-LISPLY! does
both."
  (with-all-servers (server) (publish-lisply-endpoints server)))


;;; Lisply is OPT-IN (2026-10-19).  /lisply/lisp-eval evaluates the Lisp
;;; it is sent, so an image that does not serve an MCP client should not
;;; publish it; until now every image did, from the moment GWL loaded,
;;; open to anyone who could reach the server unless a lisply secret was
;;; configured.  An image that does serve one -- a container started by
;;; docker/build-build/start-services.lisp, for instance -- calls
;;; (gendl-lisply:enable-lisply!) once its servers are up, or sets
;;; gendl-lisply:*publish-lisply?* true before this file loads.

(defvar *publish-lisply?* nil
  "True when this image publishes the Lisply endpoints on every server
(see ENABLE-LISPLY!).  NIL by default.")

(defun enable-lisply! (&key (publish-now t))
  "Opt this image in to the Lisply endpoints: they join *PUBLISHERS*, so
every later start publishes them, and with PUBLISH-NOW (the default) they
are published on the servers at once.  Returns T."
  (setq *publish-lisply?* t)
  (pushnew 'publish-lisply-endpoints *publishers*)
  (when publish-now (initialize-lisply-endpoints))
  t)

(when *publish-lisply?* (pushnew 'publish-lisply-endpoints *publishers*))
