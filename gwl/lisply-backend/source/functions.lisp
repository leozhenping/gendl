(in-package :gendl-lisply)

;;;; Lisply Protocol for Claude integration

;; This file contains functions to help define the Lisply Protocol
;; for Claude to interact with Gendl objects

(defun generate-lisply-tool-description ()
  "Generate a tool description for Claude Lisply integration."
  ;; Generate JSON tool descriptions in the format expected by MCP
  (with-output-to-string (ss)
    (json:encode-json
     `((:tools
	.
        ,(vector
          (make-tool-def
           :name "ping_lisp"
           :description "Check if the Gendl server is available"
           :properties nil
           :required nil)
                
          (make-tool-def
           :name "lisp_eval"
           :description "Evaluate Lisp code on the Gendl server"
           :properties
	   '(("code" . (("type" . "string")
                        ("description" . "The Lisp code to evaluate")))
	     ("package"
	      . (("type" . "string")
		 ("description" .
		  "The package to use for the evaluation (optional).")))

	     ("mode" ;; Mode is only used by the middleware but we advertise it here because it's standard.
	      . (("type" . "string")
		 ("description" .
		  "The mode used by the middleware lisply mcp-wrapper.js to talk
to Gendl. Either http (default) or stdio.
Stdio will only be respected for local Gendl containers started by the MCP server itself."))))

           :required '("code"))
	  
          
                 
          ))) ss)))


(defun make-tool-def (&key name description properties required)
  "Helper function to create a consistent tool definition structure."
  `(("name" . ,name)
    ("description" . ,description)
    ("inputSchema" . (("type" . "object")
                     ("properties" . ,(or properties (make-hash-table)))
                     ("required" . ,(or required (vector)))))))


  
