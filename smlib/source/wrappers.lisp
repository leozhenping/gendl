;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;
;; FLAG -- compile and use this when we need to bind to the new nlib.
;;

(define-object prototypes ()
  :input-slots
  ((header-file "/tmp/nurbs.h")
   
   (lines (let (lines)
	    (with-open-file (in (the header-file))
	      (do ((line (read-line in nil nil) (read-line in nil nil)))
		  ((null line) (nreverse lines))
		(setq line (replace-regexp line "" ""))
		(push line lines)))))
   
   (export-lines  (let (lines previous)
		    (dolist (line (the lines) (nreverse lines))
		      
		      (print-variables line)
		      (when (> (length line) 9)
			(cond (previous 
			       (if (or (search ");" line) (search ") ;" line))
				   (progn
				     (push (replace-regexp (string-append previous " " line) "\\b+" " ") lines)
				     (setq previous nil))
				 (setq previous (string-append previous " " line))))
			      ((and (string-equal (subseq line 0 9) "GW_EXPORT")
				    (not (or (search ");" line) (search ") ;" line))))
			       (setq previous line))
			      ((string-equal (subseq line 0 9) "GW_EXPORT")
			       (push (replace-regexp line "\\b+" " ") lines))))))))
  
  
  :objects
  ((wrappers :type 'wrapper
	     :sequence (:size (length (the export-lines)))
	     :prototype (nth (the-child index) (the export-lines))))
  
  
  :functions
  ((write-header-file
    ()
    (let ((output-path ;;"~/garage/nlib/code/inc/lisp-wrappers.h"
	   "/tmp/lisp-wrappers.h"
	   ))
      (with-open-file (out output-path :direction :output :if-exists :supersede
		       :if-does-not-exist :create)
	(mapc #'(lambda(wrapper)
		  (when (the-object wrapper need-wrapper?)
		    (format out "~&~%")
		    (write-string (the-object wrapper lisp-proto) out)
		    (format out "~%")))
	      (list-elements (the wrappers))))))
   
   
   (write-c-file
    ()
    (let ((output-path ;;"~/garage/nlib/code/src/lisp-wrappers.c"
	   "/tmp/lisp-wrappers.c"))
      (with-open-file (out output-path :direction :output :if-exists :supersede
		       :if-does-not-exist :create)
	
	(format out "
#include <nurbs.h>	
#include <lisp-wrappers.h>")

	(mapc #'(lambda(wrapper)
		  (when (the-object wrapper need-wrapper?)
		    (format out "~&~%")
		    (write-string (the-object wrapper lisp-func) out)
		    (format out "~%")))
	      (list-elements (the wrappers))))))
   
   
   (write-foreign-call-definitions
    ()
    (let ((output-path ;;"~/genworks/gdl/nlib/source/calls.lisp"
	   "/tmp/calls.lisp"
	   ))
      (with-open-file (out output-path :direction :output :if-exists :supersede
		       :if-does-not-exist :create)
	(print `(in-package :nlib) out)
	(mapc #'(lambda(wrapper)
		  (print (the-object wrapper foreign-call-form) out))
	      (list-elements (the wrappers))))))))


(define-object wrapper ()
  :input-slots
  (prototype
   
   (known-structs (list "POINT" "CPOINT" "VECTOR" "CVECTOR" "PLANE" "CURVE" "NURBS-CURVE" "SURFACE" "NURBS-SURFACE" 
			"IMATRIX" "RMATRIX" "STACKS"
			"CPOLYGON" "CNET" "LINESEG" "EPOLYGON" "ENET" "MINMAXBOX" "PMATRIX" 
			"CMATRIX"))
   
   (argument-names (list "a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m" 
			 "n" "o" "p" "q" "r" "s" "tee" "u" "v" "w" "x" "y" "z"
			 "aa" "ab" "ac" "ad" "ae" "af" "ag" "ah" "ai" "aj" "ak" "al" "am"
			 "an" "ao" "ap" "aq" "ar" "as" "at" "au" "av" "aw" "ax" "ay" "az")))
  
  :computed-slots
  ((names-and-args (let ((names-args #-lispworks (split-regexp "(" (the prototype)) #+lispworks (cl-ppcre:split "\\(" (the prototype))))
		     (list #-lispworks (split-regexp " " (first names-args) ) #+lispworks (cl-ppcre:split " " (first names-args) )
			   (mapcar 
			    #'(lambda(arg) (string-trim (list #\space) arg))
			    #-lispworks (split-regexp "," (first (split-regexp ") *;" (string-trim (list #\space) (second names-args)))))
                            #+lispworks (cl-ppcre:split "," (first (cl-ppcre:split "\\) *;" (string-trim (list #\space) (second names-args)))))))))
   
   (c-type (second (first (the names-and-args))))
   (stars (count #\* (third (first (the names-and-args)))))
   (name (subseq (third (first (the names-and-args)))
		 (the stars) (length (third (first (the names-and-args))))))

   (args (second (the names-and-args)))
   
   (new-name (string-append "LISP_" (the name)))
   
   (pointer-map (mapcar #'(lambda(arg)
			    (member arg (the known-structs) :test #'string-equal))
			(the args)))
   
   (need-wrapper? (not (every #'null (the pointer-map))))
   
   (lisp-proto (when (the need-wrapper?)
		 (format nil "GW_EXPORT ~a ~a~a(~{~a~^, ~});"
			 (the c-type) (make-string (the stars) :initial-element #\*) (the new-name)
			 (mapcar #'(lambda(arg add-star?)
				     (if add-star? (string-append arg " *") arg))
				 (the args) (the pointer-map)))))

   (lisp-func (when (the need-wrapper?)
		(format nil "~a ~a~a(~{~a~^, ~})
{
 ~a~a (~{~a~^, ~})~a;
}"
			
			(the c-type) (make-string (the stars) :initial-element #\*) (the new-name)
			(mapcar #'(lambda(arg add-star? argument-name)
				    (string-append (if add-star? (string-append arg " *") arg)
						   " " argument-name))
				(the args) (the pointer-map) (the argument-names))

			(if (string-equal (the c-type) "VOID") 
			    ""
			  "return (")
			
			(the name)
		      
			(mapcar #'(lambda(add-star? argument-name)
				    (if add-star? (string-append "*" argument-name)  argument-name))
				(the pointer-map) (the argument-names))
			(if (string-equal (the c-type) "VOID") "" ")"))))
   
   
   (foreign-call-form (let ((name (if (the need-wrapper?) (the new-name) (the name))))
			(when (> (length name) 0)
			  `(uffi:def-function (,name ,(read-from-string name))
			       ,(if (the args)
				    (mapcar #'(lambda(arg add-star? arg-name)
						(setq arg (prefix-stars (replace-regexp
									 (replace-regexp arg "CURVE" "NURBS-CURVE") 
									 "SURFACE" "NURBS-SURFACE") (the known-structs))
						      arg-name (intern (string-upcase arg-name) *package*))
						`(,arg-name 
						  ,(if (null add-star?) 
						       arg
						     `(* ,arg))))
					    (the args) (the pointer-map) (the argument-names))
				  `(:void))
			     :returning ,(let ((expression (wrap-with-stars 
							    (intern (replace-regexp
								     (replace-regexp (string-upcase (the c-type)) 
										     "CURVE" "NURBS-CURVE")
								     "SURFACE" "NURBS-SURFACE") *package*)
							    (the stars))))
					   (if (listp expression) `(,expression) expression))))))))

(defun prefix-stars (string known-structs)
  (cond ((search "[" string)
	 (let* ((position (position #\[ string))
		(index-1 (read-from-string (subseq string (1+ position) (+ position 2))))
		(position-2 (position #\[ string :from-end t))
		(index-2 (when (not (= position position-2))
			 (read-from-string (subseq string (1+ position-2) (+ position-2 2)))))
		(arg (string-trim (list #\space) (subseq string 0 position)))
		(struct? (member arg known-structs :test #'string-equal)))
	   (declare (ignore index-1))
	   (if struct?
	       (if index-2 
		   `(* ,(intern arg *package*))
		 (intern arg *package*))
	     (if index-2 
		 `(* (* ,(intern arg *package*)))
	       `(* ,(intern arg *package*))))))
	((search "*" string)
	 (let ((stars (count #\* string))
	       (arg (string-trim (list #\space) (subseq string 0 (position #\* string)))))
	   (setq stars (if (member arg known-structs :test #'string-equal) (1- stars) stars))
	   (wrap-with-stars (intern arg *package*) stars)))
	((search " " string) (intern (first #-lispworks (split-regexp " " string) #+lispworks (cl-ppcre:split " " string)) *package*))
	(t (intern string *package*))))


(defun wrap-with-stars (expression stars)
  (if (zerop stars) 
      expression
    `(* ,(wrap-with-stars expression (1- stars)))))


