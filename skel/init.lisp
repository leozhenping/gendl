;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: gdl-user; Base: 10 -*-

(in-package :gdl-user)

;; Load Quicklisp
(load-quicklisp)

;; Define project path
(defparameter *gendl-skel-path* 
  (make-pathname :name nil :type nil
                :defaults (glisp:source-pathname)))

;; cl-lite names the system, and its .asd, after this directory (skel
;; in a Gendl checkout); the package is gendl-skel either way.
(defparameter *gendl-skel-system*
  (car (last (pathname-directory *gendl-skel-path*))))

;; Generate the ASDF system definition if there is none yet
(unless (probe-file (merge-pathnames (format nil "~a.asd" *gendl-skel-system*)
                                     *gendl-skel-path*))
  (cl-lite *gendl-skel-path* :create-asd-file? t))

;; Make the system known to ASDF, then load it
(asdf:load-asd (merge-pathnames (format nil "~a.asd" *gendl-skel-system*)
                                *gendl-skel-path*))
(ql:quickload *gendl-skel-system*)

;; Print success message
(format t "~%~%Gendl-skel project loaded successfully!~%")
(format t "You can create a new project skeleton with:~%")
(format t "(theo (make-object 'gendl-skel:assembly :project-name \"my-project\") write-to-disk!)~%~%")
