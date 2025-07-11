(in-package :gendl-lisply)

;;;; Lisply Supported Endpoints

;; Define supported Lisply endpoints for common Gendl operations
;; including those needed for Lisply handshaking e.g. /lisply/tools/list

(defun initialize-lisply-endpoints ()
  "Set up standard Lisply endpoints."
  
  (with-all-servers
      (server)

      ;; Basic ping endpoint for alive test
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
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (json:encode-json nil *html-stream*)))))

      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/prompts/list")
       :server server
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
     :content-type "application/json"
     :function
     #'(lambda (req ent)
	 (let* ((body-string (get-request-body req))
		(json-input (when (plusp (length body-string))
			      (with-input-from-string
				  (ss body-string)
				(json:decode-json ss))))
		(code (rest (assoc :code json-input)))
			  (package-key
			    (make-keyword
			     (or (rest (assoc :package json-input))
				 (package-name *package*))))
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
					 (find-package package-key))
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
			 ("result" . ,(format nil "~s" result))
			 ("stdout" . ,stdout-string)
			 ,@(when error `(("error" . ,error))))))
		 (json:encode-json-alist json-alist
					 *html-stream*)))))))


   
      ;; Tools list endpoint - required for Lisply initialization
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/tools/list")
       :server server
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
	       (write-string (generate-lisply-tool-description) *html-stream*)))))

      ;; Documentation list endpoint
      (publish
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/list")
       :server server
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (json:encode-json 
                 `((:docs . ,(vector
                              `((:id . "claude-md")
                                (:description . "Gendl backend API and HTTP service documentation")
                                (:path . "/projects/gendl/gwl/lisply-backend/CLAUDE.md"))
                              `((:id . "main-claude-md")
                                (:description . "Main Gendl framework documentation and development guide")
                                (:path . "/projects/gendl/CLAUDE.md")))))
                 *html-stream*)))))

      ;; Documentation content endpoint (backend-specific CLAUDE.md)
      (publish-file
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/claude-md")
       :server server
       :file "/projects/gendl/gwl/lisply-backend/CLAUDE.md"
       :content-type "text/markdown")

      ;; Main documentation content endpoint
      (publish-file
       :path (concatenate 'string *lisply-endpoint-prefix* "/docs/main-claude-md")
       :server server
       :file "/projects/gendl/CLAUDE.md"
       :content-type "text/markdown")))




(initialize-lisply-endpoints)
