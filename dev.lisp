(in-package :gdl-user)


(in-package :gdl-user)

(defvar *gendl-source-dir*
  (make-pathname :defaults (glisp:source-pathname)
		 :name nil :type nil))

(dolist (source-file (list "gwl/ajax/source/base-ajax-sheet.lisp"
			   "gwl-graphics/gwl/source/viewport-html-div.lisp"
			   "gwl-graphics/gwl/source/viewport-javascript-support.lisp"
			   "gwl-graphics/svg/source/lenses.lisp"
			   ))
  (load (compile-file (merge-pathnames source-file *gendl-source-dir*))))
			   
			   
