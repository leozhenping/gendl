(in-package :gdl-user)


(glisp:copy-directory "/src/gendl/regression/" "~/regression/")
(load-quicklisp)
(pushnew "~/regression/" ql:*local-project-directories* :test #'equalp)
(ql:register-local-projects)
(ql:quickload :regression)
(gdl-lift-utils:define-regression-tests)
(gdl-lift-utils:run-regression-tests-pass-fail)
(print-variables gdl-lift-utils:*regression-test-report*)

(unless (search "all passed!" gdl-lift-utils:*regression-test-report*)
  ;;
  ;; FLAG -- make this into a quit-lisp function in glisp package. a
  ;;
  #+ccl (ccl:quit 1)
  #+sbcl (sb-ext:exit 1)
  #+allegro (excl:exit 1 :no-unwind t))







