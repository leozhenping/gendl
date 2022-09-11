(in-package :cl-user)

#-(or allegro (not windows))
(defun %exe-path% ()
  (let ((directory-pathname
          #+sbcl (make-pathname :name nil :type nil :defaults sb-ext:*core-pathname*)
          #+ccl (make-pathname :name nil :type nil :defaults (first (ccl::command-line-arguments)))
          #+allegro (translate-logical-pathname "sys:")
          #+lispworks (make-pathname :name nil :type nil
                                     :defaults (first system:*line-arguments-list*))))
    (if (eql (first (pathname-directory directory-pathname)) :relative)
        (merge-pathnames directory-pathname
                         #+ccl (ccl:current-directory)
                         #+sbcl (sb-ext:parse-native-namestring (sb-unix:posix-getcwd/))
                         #-(or ccl sbcl) (truename *default-pathname-defaults*))
        directory-pathname)))

#-(or allegro (not windows))
(let ((openssl-path (merge-pathnames "openssl-bin/" (%exe-path%))))
  (if (probe-file openssl-path)
      (progn
        (let ((path #+ccl (ccl:getenv "PATH") #-ccl (error "need getenv impl for ~a.~%"
                                                           (lisp-implementation-type)))
              (openssl-component (format nil "~a;" openssl-path)))
          (unless (search openssl-component path)
            #+ccl (ccl:setenv "PATH" (concatenate 'string openssl-component path))
            #-ccl (error "Need setenv impl for ~a.~%" (lisp-implementation-type))))
        (pushnew openssl-path  cffi:*foreign-library-directories* :test #'equalp))
      (warn "Openssl libs and binary are expected at ~s but were not found, so
they were not pushed onto cffi:*foreign-library-directories* and
subsequent load of zacl/zaserve may fail. You will want to put the
openssl binaries there or configure cffi yourself and hope that it
will find them when needed. Your cffi:*foreign-library-directories* is
currently:

 ~s.

"
            openssl-path cffi:*foreign-library-directories*)))

