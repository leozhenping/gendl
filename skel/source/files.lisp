;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gendl-skel; Base: 10 -*-

(in-package :gendl-skel)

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
