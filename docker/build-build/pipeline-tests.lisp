(in-package :gdl-user)

;;; An unhandled error anywhere below is a failed run.  Without this the
;;; Lisp enters its debugger, reads the rest of this script as debugger
;;; input, and exits 0 at the end of it -- which quick-test took for a
;;; pass (pipeline 16464, where the regression system did not compile).
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format *error-output* "~&PIPELINE TESTS FAILED: ~a~%" condition)
        (finish-output *error-output*)
        #+ccl (ccl:quit 1)
        #+sbcl (sb-ext:exit :code 1 :abort t)
        #+allegro (excl:exit 1 :no-unwind t)))


(let ((tmp-regression (translate-logical-pathname "~/tmp/regression/")))
  (ensure-directories-exist tmp-regression)
  (when (probe-file tmp-regression) (uiop:delete-directory-tree tmp-regression :validate t))
  (glisp:copy-directory (or (probe-file "/src/gendl/regression/")
                            (probe-file "/opt/gendl-regression/")
                            (probe-file "~/genworks/gendl/regression/")
                            (probe-file "/home/builder/genworks/manager/git/all/gendl/regression/"))
                        tmp-regression)

  (print-variables tmp-regression))

(load-quicklisp)
(gdl:start-gdl!) 

(pushnew "~/tmp/regression/" ql:*local-project-directories* :test #'equalp)
(ql:register-local-projects)
(ql:quickload :regression)

(gdl-lift-utils:define-regression-tests)

;;(gdl-lift-utils:seed-all-test-data)

(gdl-lift-utils:run-regression-tests-pass-fail)
(print-variables gdl-lift-utils:*regression-test-report*)

(let ((string gdl-lift-utils:*regression-test-report*))
  (unless (and (<= (count #\Newline string) 1) (search "all passed!" string))
    #+ccl (ccl:quit 1)
    #+sbcl (sb-ext:exit :code 1)
    #+allegro (excl:exit 1 :no-unwind t)))
