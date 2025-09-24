(in-package :gdl-user)


(in-package :gdl-user)

(defvar *gendl-source-dir*
  (make-pathname :defaults (glisp:source-pathname)
		 :name nil :type nil))

(dolist
    (source-file
     (list "gwl-graphics/gwl/source/renderers.lisp")
     (list "gwl-graphics/gwl/source/viewport-javascript-support.lisp")
     (list "gwl-graphics/gwl/source/viewport-html-div.lisp"))
  (print (load (compile-file
		(merge-pathnames source-file
				 *gendl-source-dir*)))))
			   
			   
