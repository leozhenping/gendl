#-allegro
(in-package :cffi)

#-allegro
(defun %exe-path% ()
  #+sbcl (make-pathname :name nil :type nil :defaults sb-ext:*core-pathname*)
  #+ccl (make-pathname :name nil :type nil :defaults (first (ccl::command-line-arguments)))
  #+allegro (translate-logical-pathname "sys:")
  #+lispworks (make-pathname :name nil :type nil :defaults (first system:*line-arguments-list*)))

#-allegro
(pushnew (merge-pathnames "openssl-bin/" (%exe-path%)) cffi:*foreign-library-directories*)

