;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gendl-skel; Base: 10 -*-

(in-package :gendl-skel)

;; The project directory object
(define-object project-directory (file-base)
  :documentation (:description "Represents the root project directory")

  :input-slots
  (("String. The name of the project" project-name)
   ("String. System author written to author.sexp" author "Genworks User")
   ("String or NIL. System description written to description.sexp" description nil)
   ("List or string. System dependencies written to depends-on.sexp" depends-on '(:gendl))
   ("String. License written to license.sexp" license "AGPL-3.0-or-later")
   ("Boolean. Whether to create an init.lisp loader at the project root" include-init? t)
   ("String or NIL. Custom assembly.lisp source body" assembly-source nil)
   ("List. Symbols exported by source/package.lisp" exports '("assembly" "model"))
   (name (the project-name))
   (directory? t))

  :objects
  ((source-dir :type 'source-directory
               :pass-down (project-name assembly-source exports))
   (author-file :type 'author-file
                :pass-down (project-name author))
   (description-file :type 'description-file
                     :pass-down (project-name description))
   (depends-on-file :type 'depends-on-file
                    :pass-down (project-name depends-on))
   (license-file :type 'license-file
                 :pass-down (project-name license))
   (ignore-list-file :type 'ignore-list-file
                     :pass-down (project-name))
   (init-file :type 'init-file
              :enabled? (the include-init?)
              :pass-down (project-name))))

;; The source directory object
(define-object source-directory (file-base)
  :documentation (:description "Represents the source directory")

  :input-slots
  ((name "source")
   (directory? t)
   ("String or NIL. Custom assembly.lisp source body" assembly-source nil)
   ("List. Symbols exported by source/package.lisp" exports '("assembly" "model")))

  :objects
  ((package-file :type 'package-file
                 :pass-down (project-name exports))
   (file-ordering :type 'file-ordering-file
                  :pass-down (project-name))
   (assembly-file :type 'assembly-file
                  :pass-down (project-name assembly-source))))

;; Metadata .sexp files (read by cl-lite to generate <project>.asd)
(define-object author-file (file-base)
  :documentation (:description "Represents the project author.sexp file")

  :input-slots
  ((name "author")
   (extension "sexp")
   (author "Genworks User"))

  :computed-slots
  ((file-content (format nil "~s~%" (the author)))))

(define-object description-file (file-base)
  :documentation (:description "Represents the project description.sexp file")

  :input-slots
  ((name "description")
   (extension "sexp")
   (description nil))

  :computed-slots
  ((file-content (format nil "~s~%"
                         (or (the description)
                             (format nil "~a Gendl system" (the project-name)))))))

(define-object depends-on-file (file-base)
  :documentation (:description "Represents the project depends-on.sexp file")

  :input-slots
  ((name "depends-on")
   (extension "sexp")
   (depends-on '(:gendl)))

  :computed-slots
  ((file-content (if (stringp (the depends-on))
                     (format nil "~a~%" (the depends-on))
                     (let ((*print-case* :downcase))
                       (format nil "~s~%" (the depends-on)))))))

(define-object license-file (file-base)
  :documentation (:description "Represents the project license.sexp file")

  :input-slots
  ((name "license")
   (extension "sexp")
   (license "AGPL-3.0-or-later"))

  :computed-slots
  ((file-content (format nil "~s~%" (the license)))))

(define-object ignore-list-file (file-base)
  :documentation (:description "Represents the project ignore-list.sexp file")

  :input-slots
  ((name "ignore-list")
   (extension "sexp"))

  :computed-slots
  ((file-content "(\"bin\" \"fasl\" \".git\" \"tmp\")
")))

;; The init.lisp file object
(define-object init-file (file-base)
  :documentation (:description "Represents the project init.lisp file")

  :input-slots
  ((name "init")
   (extension "lisp"))

  :computed-slots
  ((file-content (format nil ";;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gdl-user; Base: 10 -*-

(in-package :gdl-user)

;; Load Quicklisp
(load-quicklisp)

;; Define project path
(defparameter *~a-path* 
  (make-pathname :name nil :type nil
                :defaults (glisp:source-pathname)))

;; Generate/update the ASDF system definition if needed
(unless (probe-file (merge-pathnames \"~a.asd\" *~a-path*))
  (cl-lite:cl-lite *~a-path* :create-asd-file? t))

;; Add to Quicklisp's local projects
(pushnew *~a-path* ql:*local-project-directories* :test #'equalp)

;; Load the project
(ql:quickload :~a)

;; Create a default instance
(defparameter *~a* (make-object '~a:assembly))

;; Print success message
(format t \"~%~%~a project loaded successfully!~%\")
(format t \"A default instance has been created as *~a*~%\")
(format t \"Try: (theo *~a* <slot-name>)~%~%\")
" (the project-name) (the project-name) (the project-name) (the project-name) (the project-name)
  (the project-name) (the project-name) (the project-name)
  (the project-name) (the project-name) (the project-name)))))

;; The package.lisp file object
(define-object package-file (file-base)
  :documentation (:description "Represents the package.lisp file")

  :input-slots
  ((name "package")
   (extension "lisp")
   (exports '("assembly" "model")))

  :computed-slots
  ((export-forms (let ((*print-case* :downcase))
                   (format nil "~{#:~a~^ ~}"
                           (mapcar (lambda (sym) (string-downcase (string sym)))
                                   (the exports)))))
   (file-content (format nil ";;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gdl-user; Base: 10 -*-

(in-package :gdl-user)

(gdl:define-package :~a
  (:export ~a))
" (the project-name) (the export-forms)))))

;; The file-ordering.sexp file object
(define-object file-ordering-file (file-base)
  :documentation (:description "Represents the file-ordering.sexp file")

  :input-slots
  ((name "file-ordering")
   (extension "sexp"))

  :computed-slots
  ((file-content "(\"package\")
")))

;; The assembly.lisp file object
(define-object assembly-file (file-base)
  :documentation (:description "Represents the main assembly.lisp file")

  :input-slots
  ((name "assembly")
   (extension "lisp")
   (assembly-source nil))

  :computed-slots
  ((file-content
    (let ((custom (the assembly-source)))
      (if (and (stringp custom)
               (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) custom))))
          (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) custom)))
            (if (search "(in-package" trimmed :test #'char-equal)
                (format nil "~a~%" trimmed)
                (format nil ";;; -*- Mode: LISP; Syntax: Common-Lisp; Package: ~a; Base: 10 -*-

(in-package :~a)

~a
" (the project-name) (the project-name) trimmed)))
          (format nil ";;; -*- Mode: LISP; Syntax: Common-Lisp; Package: ~a; Base: 10 -*-

(in-package :~a)

(define-object assembly (base-object)
  :documentation (:description \"Main assembly for the ~a project\")

  :input-slots
  ((\"Number. Example parameter\" parameter-1 100)
   (\"String. Example parameter\" parameter-2 \"Default Value\"))

  :computed-slots
  ((example-computed-slot (+ (the parameter-1) 42)))

  :objects
  ((example-box :type 'geom-base:box
                :width (the parameter-1)
                :length (the parameter-1)
                :height 50
                :display-controls (list :color :green :transparency 0.3))))
" (the project-name) (the project-name) (the project-name)))))))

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
