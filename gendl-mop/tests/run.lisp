;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The MOP kernel's tests as one run with a verdict, for a pipeline:
;;;;
;;;;     gdl-ccl -n -b --load gendl-mop/tests/run.lisp
;;;;     gdl-sbcl --non-interactive --load gendl-mop/tests/run.lisp
;;;;
;;;; in a Gendl image (docker/mop-tests does this for the images a
;;;; pipeline has just built).  It loads smoke.lisp under :mop and
;;;; map.lisp under :classic and then :mop, the files beside this one,
;;;; and leaves the Lisp with status 0 only when every load finished,
;;;; each counted at least one check and none failed.  The last line it
;;;; prints on success is "gendl-mop tests: all passed", which the
;;;; caller looks for as well: a Lisp can exit 0 without getting there.
;;;; Anything else -- a failed check (the test files signal at their
;;;; end), an error while loading, a run that counted nothing -- is
;;;; status 1.

(in-package :gdl-user)

(defparameter *mop-tests-directory*
  (make-pathname :name nil :type nil :version nil
                 :defaults (or *load-truename* *default-pathname-defaults*)))

(defun mop-tests-quit (code)
  (finish-output *standard-output*)
  (finish-output *error-output*)
  (uiop:quit code))

(defun mop-tests-failed (condition)
  (format *error-output* "~&GENDL-MOP TESTS FAILED: ~a~%" condition)
  (mop-tests-quit 1))

;;; An error outside the handler below (the reader, the Lisp's own
;;; start) must not leave a debugger reading the rest of the input.
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (mop-tests-failed condition)))

(defun run-mop-test-file (name kernel package)
  "Load test file NAME under KERNEL and answer its count of checks.  The
file signals an error when a check failed; here that ends the run."
  (format t "~&~%====== ~a under ~s~%" name kernel)
  (handler-bind ((error #'mop-tests-failed))
    (let ((gdl:*kernel* kernel))
      (load (merge-pathnames name *mop-tests-directory*))))
  (let* ((package (or (find-package package)
                      (error "~a under ~s did not make package ~a" name kernel package)))
         (checks (symbol-value (find-symbol (symbol-name '#:*checks*) package)))
         (failures (symbol-value (find-symbol (symbol-name '#:*failures*) package))))
    (unless (and (integerp checks) (plusp checks) (eql failures 0))
      (mop-tests-failed
       (format nil "~a under ~s: ~s checks, ~s failures" name kernel checks failures)))
    checks))

(let ((smoke (run-mop-test-file "smoke.lisp" :mop :gendl-mop-test))
      (map-classic (run-mop-test-file "map.lisp" :classic :gendl-map-test-classic))
      (map-mop (run-mop-test-file "map.lisp" :mop :gendl-map-test-mop)))
  (format t "~&~%smoke.lisp under :mop: ~d checks~%~
             map.lisp under :classic: ~d checks~%~
             map.lisp under :mop: ~d checks~%~
             gendl-mop tests: all passed~%"
          smoke map-classic map-mop)
  (mop-tests-quit 0))
