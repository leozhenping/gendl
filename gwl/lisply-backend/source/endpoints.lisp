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
       :path "/lisply/ping-lisp"
       :server server
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (let ((stream (request-reply-stream req)))
		 (format stream
			 "pong"))))))

      
      (publish
       :path "/lisply/resources/list"
       :server server
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (let ((stream (request-reply-stream req)))
		 (format stream
			 "Resources currently empty."))))))

      (publish
       :path "/lisply/prompts/list"
       :server server
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (let ((stream (request-reply-stream req)))
		 (format stream
			 "Prompts currently empty."))))))
      
      ;; General-purpose evaluation including compile-file, load-file,
      ;; ql:quickload of systems etc. - powerful so need to be careful
      ;; with this.
      (publish :path "/lisply/lisp-eval"
	       :server server
               :content-type "application/json"
               :function
               #'(lambda (req ent)
		   (let* ((body-string (get-request-body req))
			  (json-input (when (plusp (length body-string))
					(with-input-from-string (stream body-string)
					  (json:decode-json stream))))
			  (code (rest (assoc :code json-input)))
			  (package-key
			    (make-keyword
			     (or (rest (assoc :package json-input))
				 (package-name *package*))))
			  stdout-string
			  result
			  (error (unless json-input
				   (format nil "Malformed or missing input.
This endpoint needs a json object with {code: <lisp-expression>}. What we got was:

  ~s

" body-string)))
			  success)

		     (when (and (null error) code)
		       (handler-case
			   (progn
			     (setq stdout-string
				   (with-output-to-string (*standard-output*)
				     (setq result
					   (let ((*package* (find-package package-key))
						 (*standard-output* *standard-output*))
					     (eval (read-from-string code))))))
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
			   (json:encode-json-alist json-alist (request-reply-stream req))))))))


   
      ;; Tools list endpoint - required for Lisply initialization
      (publish
       :path "/lisply/tools/list"
       :server server
       :content-type "application/json"
       :function
       #'(lambda(req ent)
           (with-http-response (req ent)
             (with-http-body (req ent)
               (let ((stream (request-reply-stream req)))
		 (write-string (generate-lisply-tool-description) stream))))))


      ))



(initialize-lisply-endpoints)
