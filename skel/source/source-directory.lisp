;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gendl-skel; Base: 10 -*-

(in-package :gendl-skel)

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
