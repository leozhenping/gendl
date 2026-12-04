(in-package :gendl-lisply)

;;;; Lisply Protocol for Claude integration

(defun lisply-image-case (string)
  "Fold STRING to the symbol-name case convention of the running image.
Modern-mode Lisps (Allegro modern mode, readtable-case :preserve) name
standard symbols in lower case; ANSI-mode Lisps up-case them.  Without
this, keywords built here would come out as :TRIMETRIC on a modern-mode
image while the drawing code was read with :trimetric, and never match."
  (if (eq (readtable-case *readtable*) :preserve)
      (string-downcase string)
      (string-upcase string)))

(defun lisply-find-package (name)
  "Find the package called NAME, tolerating case convention.
Tries NAME exactly as given first, so a modern-mode caller can pass the
literal lower-case name, then the running image's own convention, then
the other one.  Signals an error if none of those names a package -- an
evaluation must never run with *package* bound to nil."
  (or (find-package name)
      (find-package (lisply-image-case name))
      (find-package (string-upcase name))
      (find-package (string-downcase name))
      (error "Package ~a not found." name)))

;; This file contains functions to help define the Lisply Protocol
;; for Claude to interact with Gendl objects

(defun generate-lisply-tool-description ()
  "Generate a tool description for Claude Lisply integration."
  ;; Generate JSON tool descriptions in the format expected by MCP
  (with-output-to-string (ss)
    (json:encode-json
     `((:tools
	.
        ,(coerce
	  (append
	   (list
          (make-tool-def
           :name "ping_lisp"
           :description "Check if the Gendl server is available"
           :properties nil
           :required nil)
                
          (make-tool-def
           :name "lisp_eval"
           :description "Evaluate Lisp code on the Gendl server. Only the first top-level form is evaluated; wrap multiple forms in (progn ...)."
           :properties
	   '(("code" . (("type" . "string")
                        ("description" . "The Lisp code to evaluate. Only the first top-level form runs; wrap multiple forms in (progn ...).")))
	     ("package"
	      . (("type" . "string")
		 ("description" .
		  "The package to use for the evaluation (optional)."))))

           :required '("code")))
	   (extra-tool-defs))
	  'vector))) ss)))


(defun make-tool-def (&key name description properties required)
  "Helper function to create a consistent tool definition structure."
  `(("name" . ,name)
    ("description" . ,description)
    ("inputSchema" . (("type" . "object")
                     ("properties" . ,(or properties (make-hash-table)))
                     ("required" . ,(or required (vector)))))))


  
