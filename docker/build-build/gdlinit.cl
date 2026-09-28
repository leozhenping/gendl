(in-package :gdl-user)


;;
;; This is the master gdlinit.cl.  You may put custom commands here,
;; or in gdlinit.cl in the directory returned by (user-homedir-pathname).
;;

;;
;; Do the basic gdl initialization, including webserver and loading
;; solids modeling kernel.
;;
;; You will want to uncomment this if starting your image without
;; run-gdl.bat, which runs it automatically from the starting Slime
;; command prompt.
;;
;;(gdl:start-gdl!)
;;

(let ((patches-dir (merge-pathnames "patches/" glisp:*gdl-home*)))
  (when (probe-file patches-dir)
    (dolist (patch (sort (remove-if-not
			  #'(lambda(file)
			      (or (string-equal (pathname-type file) "lisp")
				  (string-equal (pathname-type file) "cl")
				  (string-equal (pathname-type file) "gdl")
				  (string-equal (pathname-type file) "gendl")))
			  (glisp:directory-list patches-dir)) #'string-lessp :key #'pathname-name))
      (load (compile-file patch)))))
