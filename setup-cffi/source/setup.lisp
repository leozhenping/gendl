(in-package :cffi)




#-allegro
(defun %exe-path% ()
  (let ((path
          #+sbcl (make-pathname :name nil :type nil :defaults sb-ext:*core-pathname*)
          #+ccl (make-pathname :name nil :type nil :defaults (first (ccl::command-line-arguments)))
          #+allegro (translate-logical-pathname "sys:")
          #+lispworks (make-pathname :name nil :type nil
                                     :defaults (first system:*line-arguments-list*))))
    (if (eql (first path) :relative)
        (merge-pathnames path #+ccl (ccl:current-directory)
                              #+sbcl (sb-ext:parse-native-namestring (sb-unix:posix-getcwd/))
                              #-(or ccl sbcl) (truename *default-pathname-defaults*))
        path)))

#-allegro
(let ((openssl-path (merge-pathnames "openssl-bin/" (%exe-path%))))
  (pushnew openssl-path  cffi:*foreign-library-directories*))

