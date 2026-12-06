;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gendl-skel; Base: 10 -*-

(in-package :gendl-skel)

;; The main assembly object that generates the entire project structure
(define-object assembly (base-object)
  :documentation (:description "Gendl project skeleton generator")

  :input-slots
  (("String. The name of the project" project-name "dummy-project")
   ("String. The base path where the project will be created"
    base-path "/projects/xfer/")
   ("String. System author written to author.sexp"
    author "Genworks User")
   ("String or NIL. System description written to description.sexp"
    description nil)
   ("List or string. System dependencies written to depends-on.sexp"
    depends-on '(:gendl))
   ("String. License written to license.sexp"
    license "AGPL-3.0-or-later")
   ("Boolean. Whether to create an init.lisp loader at the project root"
    include-init? t)
   ("String or NIL. Custom assembly.lisp source body"
    assembly-source nil)
   ("List. Symbols exported by source/package.lisp"
    exports '("assembly" "model")))

  :computed-slots
  ((parent-path (the base-path)))

  :objects
  ((project-dir :type 'project-directory
                :directory? t
                :pass-down (parent-path project-name base-path author description depends-on license include-init? assembly-source exports)))

  :functions
  ((write-to-disk!
    ()
    (when (probe-file (the project-dir full-path))
      (error "Project directory ~a exists. I cannot overwrite.
Please delete or pick a different name."
             (the project-dir full-path)))
    (the project-dir write-to-disk!))))

(defun %ensure-trailing-slash (path)
  (let ((s (namestring path)))
    (if (and (plusp (length s)) (char= (char s (1- (length s))) #\/))
        s
        (concatenate 'string s "/"))))

(defun gendl-skel (&key (project-name "gendl-try")
                        (base-path "/projects/xfer/tmp/")
                        (author "Genworks User")
                        description
                        (depends-on '(:gendl))
                        (license "AGPL-3.0-or-later")
                        (include-init? t)
                        assembly-source
                        (exports '("assembly" "model"))
                        (create-asd? t))
  "Create a standard Gendl cl-lite project directory tree under BASE-PATH."
  (let ((self (make-object 'assembly
                           :project-name project-name
                           :base-path (%ensure-trailing-slash base-path)
                           :author author
                           :description description
                           :depends-on depends-on
                           :license license
                           :include-init? include-init?
                           :assembly-source assembly-source
                           :exports exports)))
    (the write-to-disk!)
    (when create-asd?
      (cl-lite:cl-lite (the project-dir full-path) :create-asd-file? t))
    (format t "Done. Created ~a.~%~%" (the project-dir full-path))
    (the project-dir full-path)))
