;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.lisp)

(defparameter *external-text-format* :default)

#+nil
(defparameter *external-text-format*
  #+(and allegro windows) (excl:crlf-base-ef :default)
  #-(and allegro windows) nil)



(defparameter *text-element-type*
  #+allegro nil
  #-allegro 'base-char
  #-(or allegro sbcl ccl egcl ecl dotcl)
  (error "*with-format-element-type* needs a value for ~a.~%"
	 (lisp-implementation-type))
"Element-type. The default for the :element-type format-slot
  for the base format. Defaults to nil for allegro or 'base-char for
  non-allegro.")


(defparameter *fasl-extension*
    #+allegro excl:*fasl-default-type*
    #+lispworks compiler:*fasl-extension-string*
    #+sbcl sb-fasl:*fasl-file-type*
    #+ccl (pathname-type ccl:*.fasl-pathname*)
    #+abcl "abcl"
    #+clisp "fas"
    #+(or clasp egcl ecl dotcl) (pathname-type (compile-file-pathname "test.lisp"))
    #-(or allegro lispworks sbcl ccl abcl clasp clisp egcl ecl dotcl) (error "Need fasl extension string for the currently running lisp.~%"))

#+nil
(defparameter *external-text-format*
    #+(and mswindows allegro) (excl:crlf-base-ef :1252)
    #-(and mswindows allegro) :default)

(defparameter *genworks-source-home* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun set-genworks-source-home-if-known ()
    (when (find-package :asdf)
      (multiple-value-bind (base-home error)
	  (ignore-errors (funcall (read-from-string "asdf:system-source-directory") "base"))
	(if (typep error 'error)
	    (warn "~&ASDF is loaded, but :base is not registered. glisp:*genworks-source-home* remains unknown and set to nil.~%")
	    (when base-home
	      (setq *genworks-source-home*
		    (make-pathname :name nil
				   :type nil
				   :directory (butlast (butlast (pathname-directory base-home)))
				   :defaults base-home)))))))
  ;;(set-genworks-source-home-if-known)
  )


(defparameter *gendl-source-home* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun set-gendl-source-home-if-known ()
      (when (find-package :asdf)
	(multiple-value-bind (gendl-home error)
	    (ignore-errors (funcall (read-from-string "asdf:system-source-directory") "gendl"))
	  (if (typep error 'error)
	      (warn "~&ASDF is loaded, but :base is not registered. glisp:*genworks-source-home* remains unknown and set to nil.~%")
	      (setq *gendl-source-home* gendl-home)))))
  ;;(set-gendl-source-home-if-known)
  )



#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for command-line-arguments in currently running lisp.~%")
(defun basic-command-line-arguments ()
  #+allegro (sys:command-line-arguments :application nil)
  #+lispworks system:*line-arguments-list*
  #+sbcl sb-ext:*posix-argv*
  #+ccl (ccl::command-line-arguments)
  #+abcl extensions:*command-line-argument-list*
  #+ecl (loop for n from 0 below (si:argc) collect (si:argv n))
  #+(or clasp egcl) (uiop:command-line-arguments)
  #+dotcl (dotcl:command-line-arguments)
  #+clisp (coerce (ext:argv) 'list)
  )


#-(or allegro lispworks cmu sbcl ccl abcl ecl clisp egcl dotcl) 
(error "Need implementation for executable-homedir-pathname for currently running lisp.~%")
(defun executable-homedir-pathname ()
  #+allegro (translate-logical-pathname "sys:")
  #+sbcl (make-pathname :name nil :type nil :defaults sb-ext:*core-pathname*)
  ;; EGCL: uiop's argument list starts at the script arguments, so the
  ;; executable's directory is not in it; the working directory stands in.
  ;; dotcl: the first argument is the runtime's own runtime.dll in the .NET
  ;; tool store, which says nothing about a Gendl home; the same stands in.
  #+(or egcl dotcl) (uiop/os:getcwd)
  #+(or lispworks ccl ecl clisp)
  (let* ((exe (first (glisp:basic-command-line-arguments)))
	 (exe-dir (pathname-directory exe)))
    (cond ((null exe-dir)
           ;; a bare command name found on PATH ("ecl"): the working
           ;; directory stands in, as on EGCL, rather than #P""
           (uiop/os:getcwd))
          (t (make-pathname :name nil :type nil
                            :defaults (if (eql (first exe-dir) :relative)
                                          (merge-pathnames exe (uiop/os:getcwd))
                                          exe))))))



(defparameter *gdl-program-home* #-abcl (glisp:executable-homedir-pathname)
	      #+abcl
	      (progn (warn "Don't know how to get executable-homedir-pathname on ~a! Please find out.~%"
			   (lisp-implementation-type)) nil))

(defparameter *gendl-program-home* *gdl-program-home*)


(defparameter *gdl-home* #-abcl 
  (make-pathname :name nil
 		 :type nil
		 :directory (butlast (pathname-directory *gdl-program-home*))
		 :defaults *gdl-program-home*)
  #+abcl
  (progn (warn "Don't know how to get *gdl-home* on ABCL! Please find out.~%")
	 nil))

(defparameter *gendl-home* *gdl-home*)


;;
;; FLAG -- bind these redefinitions more precisely/surgically.  for
;;         now we are using a sledgehammer and just turning off
;;         redefinition warnings until we get a better handle on
;;         things.
;;
#-(or allegro lispworks sbcl clisp egcl ecl dotcl) 
(warn "Need parameter for redefinition warnings for currently running lisp.~%")

(let (#+(or allegro lispworks clisp)
	(original-redefinition-warnings 
	 #+allegro excl:*redefinition-warnings*
	 #+lispworks lw:*redefinition-action*
	 #+clisp custom:*suppress-check-redefinition*))
  
  (defun begin-redefinitions-ok () 
    #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    #+(or allegro lispworks clisp)
    (setq #+allegro excl:*redefinition-warnings* 
          #+lispworks lw:*redefinition-action* 
	  #+clisp custom:*suppress-check-redefinition* nil))
  (defun end-redefinitions-ok () 
    #+sbcl (declare (sb-ext:unmuffle-conditions sb-ext:compiler-note))
    #+(or allegro lispworks clisp)
    (setq #+allegro excl:*redefinition-warnings* 
          #+lispworks lw:*redefinition-action* 
	  #+clisp custom:*suppress-check-redefinition*
	  original-redefinition-warnings)))


#-(or allegro lispworks cmu sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for current-directory for currently running lisp.~%")
(defun current-directory ()
  #+allegro (excl:current-directory)
  #+lispworks (sys:current-directory)
  #+(or sbcl abcl ecl clisp egcl dotcl)  *default-pathname-defaults*
  #+clasp (ext:getcwd)
  #+cmu (second (multiple-value-list (unix:unix-current-directory)))
  #+ccl (ccl:current-directory)
  
  )

;;
;; From SBCL manual (to avoid redef errors when compiling/loading defconstants in SBCL):
;;
(defmacro define-constant (name value &optional doc)
  `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
     ,@(when doc (list doc))))


#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for class-direct-superclasses for currently running lisp.~%")
#-egcl
(defun direct-superclasses (class)
  "Return a list of the direct superclasses."
  (#+(or allegro abcl) mop:class-direct-superclasses
   #+lispworks hcl:class-direct-superclasses 
   #+sbcl sb-mop:class-direct-superclasses 
   #+ccl ccl:class-direct-superclasses 
   #+(or ecl clasp clisp) clos:class-direct-superclasses #+dotcl dotcl-mop:class-direct-superclasses
   class))

;; EGCL: the EGCL-MOP package, installed by atgreen/evergreen#380 (2026-10-17).
#+egcl
(defun direct-superclasses (class)
  "Return a list of the direct superclasses."
  (egcl-mop:class-direct-superclasses class))


(defun direct-superclass-names (class)
  "Return a list of names of the direct superclasses."
  (mapcar #'gl-class-name
          (direct-superclasses class)))

#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl)
(error "Need implementation for class-precedence-list for currently running lisp.~%")
;; EGCL finalizes at defclass, so the finalization check has nothing to
;; do; EGCL-MOP exports CLASS-PRECEDENCE-LIST since atgreen/evergreen#383.
#+egcl
(defun class-precedence-list (class)
  "Return the class precedence list, most specific first."
  (egcl-mop:class-precedence-list class))
#-egcl
(defun class-precedence-list (class)
  "Return the class precedence list, most specific first, finalizing
CLASS first if necessary (some implementations, e.g. SBCL, signal an
error when asked for the precedence list of an unfinalized class)."
  (unless (#+(or allegro abcl) mop:class-finalized-p
           #+lispworks clos:class-finalized-p
           #+sbcl sb-mop:class-finalized-p
           #+ccl ccl:class-finalized-p
           #+(or ecl clasp clisp) clos:class-finalized-p #+dotcl dotcl-mop:class-finalized-p
           class)
    (#+(or allegro abcl) mop:finalize-inheritance
     #+lispworks clos:finalize-inheritance
     #+sbcl sb-mop:finalize-inheritance
     #+ccl ccl:finalize-inheritance
     #+(or ecl clasp clisp) clos:finalize-inheritance #+dotcl dotcl-mop:finalize-inheritance
     class))
  (#+(or allegro abcl) mop:class-precedence-list
   #+lispworks clos:class-precedence-list
   #+sbcl sb-mop:class-precedence-list
   #+ccl ccl:class-precedence-list
   #+(or ecl clasp clisp) clos:class-precedence-list #+dotcl dotcl-mop:class-precedence-list
   class))

#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl)
(error "Need implementation for finalize-class-tree for currently running lisp.~%")
;; EGCL finalizes at defclass, so there is nothing to finalize.
#+egcl
(defun finalize-class-tree (class)
  "Void.  On EGCL every class is finalized at defclass already."
  (declare (ignore class)))
#-egcl
(defun finalize-class-tree (class)
  "Void.  Finalize CLASS and every class below it that is not finalized
yet and can be (no forward-referenced class above it).

Redefining a class brings its subclasses up to date, but CCL, coming to
a subclass that is not finalized, only finalizes that one and goes no
further down, so finalized classes below it keep their old slots.  CCL
can finalize a class while a superclass of it is not: in a cold load of
geom-base, cone is finalized when cone.lisp loads while cylinder is not
yet, so an amendment adding a computed slot to base-object left cone
without it in the built image.  define-object-amendment calls this
before it redefines a class."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((finalized-p (class)
               (#+(or allegro abcl) mop:class-finalized-p
                #+lispworks clos:class-finalized-p
                #+sbcl sb-mop:class-finalized-p
                #+ccl ccl:class-finalized-p
                #+(or ecl clasp clisp) clos:class-finalized-p #+dotcl dotcl-mop:class-finalized-p
                class))
             ;; A forward-referenced class is never finalized and is not
             ;; a standard-class, so this stops at one.
             (finalizable-p (class)
               (or (finalized-p class)
                   (and (typep class 'standard-class)
                        (every #'finalizable-p (direct-superclasses class)))))
             (walk (class)
               (unless (gethash class seen)
                 (setf (gethash class seen) t)
                 (when (and (not (finalized-p class)) (finalizable-p class))
                   (#+(or allegro abcl) mop:finalize-inheritance
                    #+lispworks clos:finalize-inheritance
                    #+sbcl sb-mop:finalize-inheritance
                    #+ccl ccl:finalize-inheritance
                    #+(or ecl clasp clisp) clos:finalize-inheritance #+dotcl dotcl-mop:finalize-inheritance
                    class))
                 (mapc #'walk (#+(or allegro abcl) mop:class-direct-subclasses
                               #+lispworks clos:class-direct-subclasses
                               #+sbcl sb-mop:class-direct-subclasses
                               #+ccl ccl:class-direct-subclasses
                               #+(or ecl clasp clisp) clos:class-direct-subclasses #+dotcl dotcl-mop:class-direct-subclasses
                               class)))))
      (walk class))))

#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl)
(error "Need implementation for generic-function-methods for currently running lisp.~%")
#+egcl
(defun generic-function-methods (gf)
  "Return the list of methods of the generic function GF."
  (egcl-mop:generic-function-methods gf))
#-egcl
(defun generic-function-methods (gf)
  "Return the list of methods of the generic function GF."
  (#+(or allegro abcl) mop:generic-function-methods
   #+lispworks clos:generic-function-methods
   #+sbcl sb-mop:generic-function-methods
   #+ccl ccl:generic-function-methods
   #+(or ecl clasp clisp) clos:generic-function-methods #+dotcl dotcl-mop:generic-function-methods
   gf))




#-(or allegro lispworks cmu sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for eql-specializer for currently running lisp.~%")
(defun eql-specializer (attr-sym)
  #+(or allegro abcl) (mop:intern-eql-specializer attr-sym)
  #+(or lispworks cmu) (list 'eql attr-sym)
  #+egcl (egcl-mop:intern-eql-specializer attr-sym)
  #+sbcl (sb-mop:intern-eql-specializer attr-sym)
  #+ccl (ccl:intern-eql-specializer attr-sym)
  #+(or ecl clasp clisp) (clos:intern-eql-specializer attr-sym)
  #+dotcl (dotcl-mop:intern-eql-specializer attr-sym)
  )

(defun ensure-string (string-designator)
  (string string-designator))

(defun find-feature (feature) (find feature *features*))

#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation of featurep for currently running lisp.~%")
;;
;; FLAG -- for full-featured featurep, use uiop:featurep
;;
(defun featurep (x) (find x *features*))

(defun find-feature-version (feature &optional (errorp t))
  (when (find-package :asdf)
    (let ((system (funcall (read-from-string "asdf:find-system")
			   (intern feature :keyword) errorp)))
      (when system (funcall (read-from-string "asdf:component-version") system)))))


(defun gl-class-name (class)
  "Return the class name."
  (#-cmu class-name #+cmu mop:class-name class))


#-(or allegro lispworks cmu sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for method-specializers for currently running lisp.~%")
(defun gl-method-specializers (method)
  "Return a list of method specializers for the given method."
  (#+(or allegro abcl) mop:method-specializers  
   #+egcl cl::method-specializers
   #+lispworks hcl:method-specializers
   #+cmu pcl:method-specializers 
   #+sbcl sb-mop:method-specializers 
   #+ccl ccl:method-specializers 
   #+(or ecl clasp clisp) clos:method-specializers #+dotcl dotcl-mop:method-specializers
   method))


(defun hex-string-to-integer (string)
  #+allegro(excl:hex-string-to-integer string)
  #-allegro 
  (let ((*read-base* 16) *read-eval*) (read-from-string string)))

;;
;; FLAG -- where ever this is used, we can pass it a raw symbol now -
;; no more need to do (symbol-name ...) or (string ...) around the argument
;; to this.
;;
(defun intern (symbol &optional (package *package*))
  (common-lisp:intern (string symbol) package))

#-allegro(warn "Find implementation for make-sans-value-equalp-hash-table for currently running lisp.~%")
(defun make-sans-value-equalp-hash-table ()
  "Make an equalp hash-table that acts like a set - just keys, no values."
  #+allegro (make-hash-table :values nil :test #'equalp)
  #-allegro (make-hash-table :test #'equalp))


#-allegro(warn "Find implementation for make-sans-value-hash-table for currently running lisp.~%")
(defun make-sans-value-hash-table (&key (size nil))
  "Make a hash-table that acts like a set - just keys, no values."
  (if size
      #+allegro (make-hash-table :values nil :size size)
      #-allegro (make-hash-table :size size)
    #+allegro (make-hash-table :values nil)
    #-allegro (make-hash-table)))


(defun make-versioned-features (feature)
  (mapcar #'(lambda(string)
	      (intern string :keyword))
	  (remove 
	   nil
	   (list feature (let ((version (find-feature-version feature nil)))
			   (when version (format nil "~a-~a" feature version)))))))

		    

;;
;; FLAG -- add missing options e.g. :key-or-value for LW.
;;
#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl) 
(error "Need implementation for make-weak-hash-table for currently running lisp.~%")
(defun make-weak-hash-table (&rest args &key (weakness :key-and-value) &allow-other-keys)
  (flet ((remove-plist-key (plist key)
	   (let (result on-remark?)
	     (dolist (element plist (nreverse result))
	       (cond ((eql element key)
		      (setq on-remark? t))
		     (on-remark?
		      (setq on-remark? nil))
		     (t (push element result)))))))
    (apply #'make-hash-table 
	   #+allegro :weak-keys #+allegro (case weakness ((:key-and-value :key)  t) (otherwise nil))
           #+allegro :values #+allegro (case weakness
					 ((:key-and-value :value) :weak)
					 (otherwise (let ((values (getf args :values :missing)))
						      (ecase values
							(:missing t)
							(:weak :weak)
							('nil nil)))))
           #+clasp :weakness #+clasp :key #+clasp :test #+clasp #'eq
	 
           #+lispworks :weak-kind #+lispworks (ecase weakness
						(:key-and-value :both)
						(:key :key) (:value :value))
	   #+(or sbcl abcl egcl ecl dotcl) :weakness #+(or sbcl abcl egcl ecl dotcl) (ecase weakness
							 (:key-and-value :key-and-value)
							 (:key :key) (:value :value))
	   #+clisp :weak #+clisp (ecase weakness
				   (:key-and-value :key-and-value)
				   (:key :key) (:value :value))
	 
	   #+ccl :weak #+ccl (ecase weakness (:key-and-value :key) (:key :key) (:value :value)) #+ccl :test #+ccl (case weakness ((:key-and-value :key) #'eq) (otherwise #'eql))

           (remove-plist-key args :weakness))))


(defun compact-hash-table (table)
  "Hash table. On implementations whose remhash leaves removed entries
strongly referenced in the table's backing storage until the next
rehash -- observed on Allegro CL 11.0 SMP, where removed keys and
values survive repeated global gcs while hash-table-count and maphash
already exclude them -- returns a fresh table with the same test and
live contents, leaving the old storage to the garbage collector.  On
other implementations returns TABLE unchanged.  Not for use on weak
hash tables.

:arguments (table \"Hash table.\")"
  #-allegro table
  #+allegro
  (let ((new (make-hash-table :test (hash-table-test table)
                              :size (max 64 (ceiling (* 1.3 (hash-table-count table)))))))
    (maphash #'(lambda (key val) (setf (gethash key new) val)) table)
    new))


#-(or allegro lispworks sbcl ccl clasp clisp abcl egcl ecl dotcl) 
(error "Need implementation for package-documentation for the currently running Lisp.~%")
(defun package-documentation (package)
  #+(or allegro lispworks ccl clasp clisp egcl ecl dotcl) (documentation (find-package package) t)
  #+sbcl (sb-kernel:package-doc-string (find-package package))
  #+abcl (format nil "Please find how to get documentation for ~a" (find-package package))
  )


(defun set-default-character-width ()
  #+lispworks (lispworks:set-default-character-element-type 'lispworks:simple-char)

  )

(defun set-default-float-format ()
  "Void. Makes double-float the image's *read-default-float-format*,
globally and in every thread, as The ICAD System shipped its Lisp
image: `0.1' read anywhere is then a double, matching the double-float
arithmetic of Gendl's geometry.

The Gendl image builds call this before saving the image, so every
image Genworks ships carries the convention.  Loading Gendl as a
library (`ql:quickload') leaves the image's value alone, since
2026-10-08: Gendl's own code compiles under the convention through the
around-compile hook of every generated .asd (`gendl-asdf:around-compile'),
and its lenses (`with-format'), `read-safe-string' and the lisply door
bind it where they read and print.  Call this yourself to have the
convention image-wide in an image of your own; `with-default-float-format'
binds it around a form instead."
  #+allegro (tpl:setq-default *read-default-float-format* 'double-float)
  #+ccl (ccl::def-standard-initial-binding *read-default-float-format* 'double-float)
  #+sbcl (setf (sb-ext:symbol-global-value '*read-default-float-format*) 'double-float)
  (setq *read-default-float-format* 'double-float))

(defmacro with-default-float-format (&body body)
  "Evaluates BODY with *read-default-float-format* bound to
double-float, Gendl's convention, whatever the image's global value:
`0.1' reads as a double, and a double prints without a d0 marker.
Gendl's lenses (`with-format'), `read-safe-string' and the lisply door
use it; so may a program that loaded Gendl as a library, around the
reading or compiling of source written for Gendl.  See
`set-default-float-format'."
  `(let ((*read-default-float-format* 'double-float)) ,@body))


(defun set-default-package ()
  #+allegro (tpl:setq-default *package* (find-package :gdl-user))
  (setq *package* (find-package :gdl-user))
  #+allegro 
  (rplacd (assoc 'tpl::*saved-package*
                 tpl:*default-lisp-listener-bindings*) (find-package :gdl-user))
  #+allegro (top-level:do-command "package" :gdl-user))

(defun set-defpackage-behavior ()
  #+lispworks (setq hcl:*handle-existing-defpackage* (list :add))
  #-lispworks nil ;; No action needed for non-lispworks platform currently.
  )


(defun set-settings (settings)
  (let (anything-changed?)


    ;;(gdl:print-variables settings)
    
    (dolist (setting settings)

      ;;(gdl:print-variables setting)
      
      (destructuring-bind (symbol default new-value-or-func) setting

	;;(gdl:print-variables symbol default new-value-or-func)
	
	(let ((new-value (or default
			     (if (functionp new-value-or-func)
				 (funcall new-value-or-func) new-value-or-func))))
	  (unless (equalp (symbol-value symbol) new-value)
	    (setf (symbol-value symbol) new-value)
	    (setq anything-changed? t)
	    (format t "~&Set ~s from default value ~s to non-default value ~s.~%" 
		    symbol default new-value))))) anything-changed?))


(defun set-features (features)
  (let (anything-changed?)
    (dolist (feature features)
      (dolist (feature (make-versioned-features feature))
	(unless (or (null feature) (glisp:featurep feature))
	  (format t "~&Pushing ~s onto *features*.~%" feature)
	  (push feature *features*)
	  (setq anything-changed? t)))) anything-changed?))




#-allegro(warn "Find out how to retitle relevant windows in currently running lisp.~%")
#+(and allegro mswindows)
(defun set-window-titles ()
  (excl:console-control :title "Genworks Gendl™ Console")
  ;;(retitle-emacs)
  )

#-(and allegro mswindows)
(defun set-window-titles ())

;; One definition for every implementation: the source file is captured when
;; the form is compiled (or, loading source, when it is read), so a fasl
;; loaded from an output cache still answers its source's directory.  Each
;; implementation's own variable for this (excl:*source-pathname*,
;; ccl:*loading-file-source-file*, ...) answered the same for a whole file;
;; for a single form compiled from an editor buffer, this answers the
;; editor's temporary file instead.
(defmacro source-pathname ()
  "Pathname. The truename of the source file this form is compiled or loaded
from, or NIL when it is neither (typed at a REPL)."
  `,(or *compile-file-truename* *load-truename*))

;;#+sbcl
#+nil
(defun find-definition-pathname (object)
  (sb-introspect:definition-source-pathname
   (sb-introspect:find-definition-source object)))


#+nil
(defun retitle-emacs (&key (title "Genworks Gendl™ Interactive Authoring Environment"))
  "Retitles the associated GDL emacs window with the specified title.

:arguments (title \"The title to be placed on emacs title bar.\")"
  (declare (ignorable title))
  #+allegro 
  (when (lep:lep-is-running)
    (lep::eval-in-emacs "(defun frame-retitle (title)
                         (modify-frame-parameters  nil (list (cons 'name title))))")
    (lep::eval-in-emacs (concatenate 'string "(frame-retitle \"" title "\")"))))


(defun system-description (system-designator &optional (errorp t))
  (let (description (home (system-home system-designator errorp)))
    (when home 
      ;; description.sexp since 2026-10-07; description.isc read for compatibility
      (let ((description-file (or (probe-file (merge-pathnames "description.sexp" home))
                                  (probe-file (merge-pathnames "description.isc" home)))))
	(when description-file
	  (setq description
		(with-open-file (in description-file :external-format #+lispworks :default #-lispworks :utf-8) (read in))))))
    (or description (format nil "~a Subsystem" system-designator))))


(defun system-home (system-designator &optional (errorp t))
  (if (find-package :asdf)
      (funcall (read-from-string "asdf:system-source-directory") system-designator)
      (when errorp (error "~&glisp:system-home was called, but cannot function because asdf is not loaded.~%"))))


(defun upcase (string)
  "Upcases the string, except in Allegro-CL's case-sensitive-lower mode, in which case the string is not modified."
  #-allegro (string-upcase string) 
  #+allegro (ecase excl:*current-case-mode* 
              (:case-insensitive-upper (string-upcase string))
              (:case-sensitive-lower string)))


;;
;; FLAG w-o-interrupts is deprecated and ineffective in an SMP Lisp. 
;; glisp:w-o-interrupts becomes a simple progn currently.
;; This must be replaced with e.g. appropriate process-locks.~%
;;
(defmacro w-o-interrupts (&body body)
  `(progn ,@body))


(defmacro without-package-variance-warnings (&body body)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (handler-bind (#+sbcl(sb-int:package-at-variance #'muffle-warning))
       ,@body)))


;;
;; FLAG -- fill these next two in with simple equivalent on each
;; lisp. Don't want to depend on libraries yet.
;;
(defmacro with-lock-held ((lock) &body body)
  (declare (ignore lock))
  `(progn ,@body))

(defun make-lock (name)
  name)

;;
;; Atomic cell primitives for structural thread-safety of KB
;; referencing + dependency tracking.  See
;; tmp/gendl-kb-referencing-thread-safety-design.md (D2 + compute-once).
;;
;; Portable CAS here targets CONS CELLS only -- not CLOS instance
;; slots.  Coordination points (the notify-log head, the compute-once
;; placeholder) must therefore live in a cons box reachable from the
;; slot value.  On Lisps without a native CAS we fall back to plain
;; non-atomic operations (no worse than the status quo) and issue a
;; compile-time warning.
;;
;; Primitive survey (verified live 2026-07-21):
;;   Allegro (SMP + non-SMP): (excl:atomic-conditional-setf place new old) => boolean
;;   SBCL: (sb-ext:compare-and-swap (car x) old new) => OLD value, not boolean
;;   CCL:  (ccl::%rplaca-conditional x old new) / %rplacd-conditional => boolean
;;   EGCL: (egcl-ext:cas (car x) old new) => OLD value, as SBCL (2026-10-22)
;;   dotcl: (dotcl:compare-and-swap (car x) old new) => OLD value, as SBCL
;;

#-(or allegro sbcl ccl egcl ecl dotcl)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (warn "glisp atomic cell primitives (cas-car etc.) have no native implementation on this Lisp; falling back to non-atomic operations."))

(defvar *interrupts-deferred?* nil
  "True in a thread while it runs a stretch that must not be cut short
(without-interrupts).")

(defmacro without-interrupts (&body body)
  "Runs BODY with interrupts of this thread deferred until it ends: an
interrupt-thread, which is how a time limit lands, waits.  For short
stretches that must not be left half done.

On SBCL, Clozure CL and Allegro CL the Lisp's own form holds the
interrupt for the whole of BODY.  ECL 26.5.5's mp:without-interrupts
lets a waiting interrupt in at the next generic-function call; so on
ECL, and on a Lisp with no such form, BODY also runs with
*interrupts-deferred?* true, which a time limit's interrupt looks at and
stands back from (call-with-deadline)."
  #+sbcl `(sb-sys:without-interrupts ,@body)
  #+ccl `(ccl:without-interrupts ,@body)
  #+allegro `(excl:with-delayed-interrupts ,@body)
  #+ecl `(let ((*interrupts-deferred?* t)) (mp:without-interrupts ,@body))
  #-(or sbcl ccl allegro ecl) `(let ((*interrupts-deferred?* t)) ,@body))

(defmacro with-uninterrupted-cleanup (protected-form &body cleanup-forms)
  "As unwind-protect, with CLEANUP-FORMS run where an interrupt of this
thread cannot cut them short.  On SBCL an interrupt-thread, which is how
a time limit lands, can arrive while an unwind-protect's cleanup runs
and throw out of it; there the whole form runs with interrupts deferred
and PROTECTED-FORM turns them back on for itself.  With a plain
unwind-protect no cleanup was seen cut short on Clozure CL or Allegro
CL (2026-11-20), and on those and the rest this is unwind-protect."
  #+sbcl `(sb-sys:without-interrupts
            (unwind-protect (sb-sys:with-local-interrupts ,protected-form)
              ,@cleanup-forms))
  #-sbcl `(unwind-protect ,protected-form ,@cleanup-forms))

;;;
;;; One iteration written two ways, kept together.
;;;
;;; New code leans to the do and map families; where more is warranted it
;;; writes loop or iterate, whichever says it better, and needs nothing
;;; from here.  This is for the site whose writer chose to write BOTH,
;;; side by side (optional: the user, 2026-11-23): the two forms live in
;;; one glisp:iterating, and a switch says which one runs.  A site
;;; written one way is not touched by the switch.
;;;

;; read by the macro while a file is being compiled, so it must exist then
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *iteration-arms* :both
    "Keyword, read when a glisp:iterating form is COMPILED.  :both (the
default) compiles both of its arms and leaves the choice to
*iteration-style* when the code runs.  :loop or :iterate compiles that
arm alone, and the other is not in the compiled code at all.  Bind it
around the compilation of a file to choose for that file."))

(defvar *iteration-style* :loop
  "Keyword, :loop (the default) or :iterate.  Which arm of a
glisp:iterating form runs, in code compiled with *iteration-arms* :both.
Code compiled with one arm does not read it.  A cached slot keeps the
value the style of its computation gave it: changing the style does not
recompute it.")

(defvar *iteration-sites-run* nil
  "Inside both-iteration-styles on this thread: a cons whose car counts
the glisp:iterating forms that have run.  NIL elsewhere.")

(define-condition iteration-styles-differ (error)
  ((form :initarg :form :reader iteration-styles-form)
   (by-loop :initarg :by-loop :reader iteration-styles-by-loop)
   (by-iterate :initarg :by-iterate :reader iteration-styles-by-iterate))
  (:report (lambda (condition stream)
             (format stream "The two arms differ for ~s: under :loop ~s, under :iterate ~s."
                     (iteration-styles-form condition)
                     (iteration-styles-by-loop condition)
                     (iteration-styles-by-iterate condition))))
  (:documentation "Signalled by both-iteration-styles when its form gave
different values under the two styles."))

(define-condition iteration-styles-untested (error)
  ((form :initarg :form :reader iteration-styles-form)
   (ran-by-loop :initarg :ran-by-loop :reader iteration-styles-ran-by-loop)
   (ran-by-iterate :initarg :ran-by-iterate :reader iteration-styles-ran-by-iterate))
  (:report (lambda (condition stream)
             (format stream "~s was not tested under both styles: ~a glisp:iterating form~:p ran under :loop and ~a under :iterate.  A value kept from an earlier computation (a cached slot of an object made before) is handed back without running either arm: make what the form reads inside the form.  Code compiled with one arm runs none."
                     (iteration-styles-form condition)
                     (iteration-styles-ran-by-loop condition)
                     (iteration-styles-ran-by-iterate condition))))
  (:documentation "Signalled by both-iteration-styles when the two styles did
not run the same glisp:iterating forms, or ran none: the comparison would
have compared a value with itself."))

(defmacro iterating (&key ((:loop loop-form) nil loop?) ((:iterate iterate-form) nil iterate?))
  "One iteration written two ways: LOOP-FORM, a whole form written with
loop, and ITERATE-FORM, the same written with iterate (iter:iter).  Which
is compiled, and which runs, *iteration-arms* and *iteration-style* say.
Both arms are always read.  For a site whose writer wrote both; a site
written one way is written plainly, without this.  Test a site with
both-iteration-styles.

  (glisp:iterating
    :loop    (loop for (key value) on plist by #'cddr
                   collect (cons key value))
    :iterate (iter:iter (iter:for (key value) on plist by #'cddr)
                        (iter:collect (cons key value))))"
  (unless (and loop? iterate?)
    (error "glisp:iterating wants both a :loop and an :iterate form; a site written one way needs no glisp:iterating."))
  (ecase *iteration-arms*
    (:loop loop-form)
    (:iterate iterate-form)
    (:both `(progn
              (when *iteration-sites-run* (incf (car *iteration-sites-run*)))
              (if (eq *iteration-style* :iterate) ,iterate-form ,loop-form)))))

(defun call-with-both-iteration-styles (thunk test form)
  (flet ((run (style)
           (let ((*iteration-style* style)
                 (*iteration-sites-run* (list 0)))
             (values (funcall thunk) (car *iteration-sites-run*)))))
    (multiple-value-bind (by-loop ran-by-loop) (run :loop)
      (multiple-value-bind (by-iterate ran-by-iterate) (run :iterate)
        (cond ((or (zerop ran-by-loop) (/= ran-by-loop ran-by-iterate))
               (error 'iteration-styles-untested
                      :form form :ran-by-loop ran-by-loop :ran-by-iterate ran-by-iterate))
              ((not (funcall test by-loop by-iterate))
               (error 'iteration-styles-differ
                      :form form :by-loop by-loop :by-iterate by-iterate))
              (t (values by-loop ran-by-loop)))))))

(defmacro both-iteration-styles (form &key (test '#'equalp))
  "Values: FORM's value, and how many glisp:iterating forms ran for it.
Evaluates FORM under each style and signals iteration-styles-differ when
the two values differ by TEST (equalp by default).  FORM must make what
it reads: a slot cached before, on an object made outside FORM, is handed
back without running either arm, and then the two styles are not both
tested.  That is noticed, and signalled as iteration-styles-untested,
whenever the two styles did not run the same number of glisp:iterating
forms, or ran none.  For code compiled with *iteration-arms* :both.

  (glisp:both-iteration-styles (the-object (make-object 'my-part) outline))"
  `(call-with-both-iteration-styles #'(lambda () ,form) ,test ',form))

(defmacro cas-svref (vector index old new)
  "Atomic compare-and-swap on (svref VECTOR INDEX): if it is EQ to OLD,
store NEW and return T, else return NIL.  Only where the Lisp has its own
(SBCL, Clozure CL, Allegro CL, ECL); test (featurep :glisp-cas-svref)
before using it.  Checked on each 2026-11-20: eight threads storing into
the same 2,000 slots each agreed on one winner in every slot."
  #+sbcl
  (let ((o (gensym "OLD")))
    `(let ((,o ,old))
       (eq ,o (sb-ext:compare-and-swap (svref ,vector ,index) ,o ,new))))
  #+ccl `(ccl::conditional-store (svref ,vector ,index) ,old ,new)
  #+allegro `(excl:atomic-conditional-setf (svref ,vector ,index) ,new ,old)
  #+ecl
  (let ((o (gensym "OLD")))
    `(let ((,o ,old))
       (eq ,o (mp:compare-and-swap (svref ,vector ,index) ,o ,new))))
  #-(or sbcl ccl allegro ecl)
  (declare (ignore vector index old new))
  #-(or sbcl ccl allegro ecl)
  (error "glisp:cas-svref has no definition on this Lisp."))

#+(or sbcl ccl allegro ecl)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew :glisp-cas-svref *features*))

(defmacro cas-car (cons old new)
  "Atomic compare-and-swap on (car CONS): if (car CONS) is EQ to OLD,
store NEW and return T, else return NIL.  Arguments are evaluated
once, in the order CONS, OLD, NEW."
  #+sbcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (sb-ext:compare-and-swap (car ,c) ,o ,new))))
  #+ccl
  `(ccl::%rplaca-conditional ,cons ,old ,new)
  #+allegro
  (let ((c (gensym "CONS")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,o ,old) (,n ,new))
       (excl:atomic-conditional-setf (car ,c) ,n ,o)))
  #+egcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (egcl-ext:cas (car ,c) ,o ,new))))
  #+ecl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (mp:compare-and-swap (car ,c) ,o ,new))))
  #+dotcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (dotcl:compare-and-swap (car ,c) ,o ,new))))
  #-(or allegro sbcl ccl egcl ecl dotcl)
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (when (eq (car ,c) ,o) (setf (car ,c) ,new) t))))

(defmacro cas-cdr (cons old new)
  "Atomic compare-and-swap on (cdr CONS): if (cdr CONS) is EQ to OLD,
store NEW and return T, else return NIL.  Arguments are evaluated
once, in the order CONS, OLD, NEW."
  #+sbcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (sb-ext:compare-and-swap (cdr ,c) ,o ,new))))
  #+ccl
  `(ccl::%rplacd-conditional ,cons ,old ,new)
  #+allegro
  (let ((c (gensym "CONS")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,o ,old) (,n ,new))
       (excl:atomic-conditional-setf (cdr ,c) ,n ,o)))
  #+egcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (egcl-ext:cas (cdr ,c) ,o ,new))))
  #+ecl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (mp:compare-and-swap (cdr ,c) ,o ,new))))
  #+dotcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (dotcl:compare-and-swap (cdr ,c) ,o ,new))))
  #-(or allegro sbcl ccl egcl ecl dotcl)
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (when (eq (cdr ,c) ,o) (setf (cdr ,c) ,new) t))))

(defmacro atomic-exchange-car (cons new)
  "Atomically store NEW into (car CONS), returning the previous value.
Implemented as a CAS retry loop over CAS-CAR."
  (let ((c (gensym "CONS")) (n (gensym "NEW")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,n ,new))
       (loop for ,o = (car ,c)
             when (cas-car ,c ,o ,n) return ,o))))

(defmacro atomic-push-car (item cons)
  "Atomically push ITEM onto the list held in (car CONS), returning the
new list head.  Lock-free CAS retry loop; safe against concurrent
ATOMIC-PUSH-CAR and ATOMIC-EXCHANGE-CAR on the same cell."
  (let ((c (gensym "CONS")) (i (gensym "ITEM")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,i ,item))
       (loop for ,o = (car ,c)
             for ,n = (cons ,i ,o)
             when (cas-car ,c ,o ,n) return ,n))))

;;
;; Real thread primitives for the structural thread-safety work.  The
;; legacy MAKE-LOCK / WITH-LOCK-HELD above remain no-op stubs for now:
;; of their remaining call sites, the per-sequence locks in
;; sequence.lisp were written expecting real locks but have only ever
;; run with the stubs, so activating those is a deliberate,
;; separately-tested change.  (*binding-lock* in vanilla-mixin was
;; activated 2026-07 as the R0 response-lock-retirement prerequisite,
;; via MAKE-RECURSIVE-LOCK / WITH-RECURSIVE-LOCK-HELD below.)  New code
;; should use the primitives below.
;;

(defun make-recursive-lock (name)
  "Return a recursive (reentrant) lock object named NAME, native to the
host Lisp.  On unsupported Lisps this degrades to a no-op token."
  #+sbcl (sb-thread:make-mutex :name name)
  #+ccl (ccl:make-lock name)
  #+allegro (mp:make-process-lock :name name)
  #+egcl (egcl-thread:make-mutex :name name :recursive t)
  #+ecl (mp:make-lock :name name :recursive t)
  #+dotcl (dotcl:make-recursive-lock name)
  #-(or sbcl ccl allegro egcl ecl dotcl) name)

(defmacro with-recursive-lock-held ((lock) &body body)
  "Evaluate BODY holding LOCK (made by MAKE-RECURSIVE-LOCK).  Reentrant
in the same thread on all supported Lisps."
  #+sbcl `(sb-thread:with-recursive-lock (,lock) ,@body)
  #+ccl `(ccl:with-lock-grabbed (,lock) ,@body)
  #+allegro `(mp:with-process-lock (,lock) ,@body)
  #+egcl `(egcl-thread:with-mutex (,lock) ,@body)
  #+ecl `(mp:with-lock (,lock) ,@body)
  #+dotcl (let ((l (gensym "LOCK")))
            `(let ((,l ,lock))
               (dotcl:acquire-lock ,l)
               (unwind-protect (progn ,@body) (dotcl:release-lock ,l))))
  #-(or sbcl ccl allegro egcl ecl dotcl) `(progn ,lock ,@body))

(defun current-thread ()
  "Return an object identifying the current thread (EQ-comparable)."
  #+sbcl sb-thread:*current-thread*
  #+ccl ccl:*current-process*
  #+allegro mp:*current-process*
  #+egcl (egcl-thread:current-thread)
  #+ecl mp:*current-process*
  #+dotcl (dotcl:current-thread)
  #-(or sbcl ccl allegro egcl ecl dotcl) nil)

(defun thread-yield ()
  "Politely yield the processor to other runnable threads."
  #+sbcl (sb-thread:thread-yield)
  #+ccl (ccl:process-allow-schedule)
  #+allegro (mp:process-allow-schedule)
  #+egcl (egcl-thread:thread-yield)
  #+ecl (mp:process-yield)
  #+dotcl (dotcl:thread-yield)
  #-(or sbcl ccl allegro egcl ecl dotcl) nil)



#+ccl
(eval-when (:compile-toplevel
            :load-toplevel
            :execute)
  (defclass gendl:gendl-development-system
      (ccl::lisp-development-system) ())
  (defclass gendl:gendl-runtime-system
      (ccl::lisp-development-system) ()))


;;
;; These seem to work only if you don't override
;; ccl:toplevel-function.  so for now, there is a need to replicate
;; what these are doing in said toplevel-function.
;;
#+ccl
(defmethod ccl:toplevel-function :before ((a gendl:gendl-development-system) init-file)
  (declare (ignore init-file))
  (unless (uiop:getenv "EMACS_GDL") (gendl::initialize :startup-banner? t))
  (when (fboundp 'gdl::*restart-init-function*)
    (funcall #'gdl::*restart-init-function*)))


#+ccl
(defmethod ccl:toplevel-function :before ((a gendl:gendl-runtime-system) init-file)
  (declare (ignore init-file))
  (unless (uiop:getenv "EMACS_GDL") (gendl::initialize :startup-banner? t))
  (when (fboundp 'gdl::*restart-init-function*)
    (funcall #'gdl::*restart-init-function*)))

#+sbcl
(defun set-init-hooks ()
  (pushnew #'(lambda()
               (unless (uiop:getenv "EMACS_GDL") (gendl::initialize :startup-banner? t))
               (when (fboundp 'gdl::*restart-init-function*)
                 (funcall #'gdl::*restart-init-function*))) sb-ext:*init-hooks*))
                           

(defun increment-object-counter ()
  (when (integerp gdl::*object-counter*)
    (incf gdl::*object-counter*)))
