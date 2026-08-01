(in-package :gdl-user)

;;
;; Loaded at docker image build time (see docker/Dockerfile) so that
;; the canonical->home quicklisp copy, local-project registration, and
;; ASDF cache setup are baked into the image rather than repeated at
;; every container start.  Mirrors the enterprise GDL image pattern
;; (gdl/docker/Dockerfile.enterprise).
;;

(defun %prewarm-quit (code)
  (cond ((find-package :uiop)
         (funcall (read-from-string "uiop:quit") code))
        (t #+ccl (ccl:quit code)
           #+sbcl (sb-ext:exit :code code))))

(handler-case
    (progn
      (gdl::initialize)
      (load-quicklisp)
      (format t "~&Quicklisp pre-warm complete.~%"))
  (error (e)
    (format t "~&Quicklisp pre-warm FAILED: ~a~%" e)
    (%prewarm-quit 1)))

(%prewarm-quit 0)
