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
