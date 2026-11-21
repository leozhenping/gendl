;;;; impl-tests.lisp -- Gendl's regression suite built from this checkout
;;;; inside the Common Lisp Foundation's image of an implementation, loaded
;;;; through the bundled Quicklisp tree: the same tests
;;;; docker/build-build/pipeline-tests.lisp runs in the Gendl images.
;;;; docker/impl-tests starts it; CI runs it on ECL and dotcl, which Gendl
;;;; publishes no image for, and it runs on CCL and SBCL as well.
;;;;
;;;; Mounts (docker/impl-tests): /src/gendl the checkout, /src/quicklisp
;;;; the genworks/quicklisp tree, both read-only.  Exit 0 only when the
;;;; report says all passed, after writing /tmp/home/impl-tests-passed,
;;;; without which docker/impl-tests fails the run.

(defpackage :impl-tests (:use :cl))
(in-package :impl-tests)

(defun quit (code)
  (finish-output *standard-output*)
  (finish-output *error-output*)
  #+ecl (ext:quit code)
  #+dotcl (dotcl:quit code)
  #+sbcl (sb-ext:exit :code code :abort t)
  #+ccl (ccl:quit code))

;;; An unhandled error is a failed run, never a debugger reading the rest
;;; of this file as its input.
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format *error-output* "~&IMPL TESTS FAILED: ~a~%" condition)
        (quit 1)))

(defvar *t0* (get-internal-real-time))
(defun note (fmt &rest args)
  (format t "~&IMPL TESTS [~,1fs]: ~?~%"
          (/ (- (get-internal-real-time) *t0*) (float internal-time-units-per-second))
          fmt args)
  (finish-output))

(defun sym (name package) (intern name package))

(note "~a ~a" (lisp-implementation-type) (lisp-implementation-version))

;;; docker/impl-tests copied the bundled tree to ~/quicklisp/ and the
;;; regression tree to ~/tmp/regression/: Quicklisp writes into its tree,
;;; and nothing may be written to the mounts.
(defvar *home* (user-homedir-pathname))
(defvar *quicklisp* (merge-pathnames "quicklisp/" *home*))
(defvar *gendl* #p"/src/gendl/")
(defvar *regression* (merge-pathnames "tmp/regression/" *home*))

;;; The bundled setup.lisp takes an ASDF already loaded but does not
;;; REQUIRE one (that try is commented out there); on dotcl its fallback,
;;; compiling the tree's asdf.lisp, does not get far.
(require "asdf")
(load (merge-pathnames "setup.lisp" *quicklisp*))
(note "Quicklisp from ~a" *quicklisp*)

;;; dotcl needs ports of cffi, usocket, babel, flexi-streams,
;;; trivial-gray-streams and a few others that upstream does not carry
;;; yet; its author's dist supplies them.  Installed after the bundled
;;; dist, it is preferred for the projects it has and silent on the rest.
#+dotcl
(unless (funcall (sym "FIND-DIST" "QL-DIST") "dotcl")
  (funcall (sym "INSTALL-DIST" "QL-DIST") "https://dotcl.github.io/dist/dotcl.txt"
           :prompt nil :replace t)
  (note "dotcl dist installed"))

;;; Quicklisp prefers local projects to every dist, and the bundled
;;; tree's local-projects/ carries its own cffi, usocket, cl+ssl and the
;;; like, which do not know dotcl.  Each local project the dotcl dist
;;; also provides is set aside -- the copy in ~/quicklisp, never the
;;; mount -- except zacl and zaserve, Gendl's own forks, which carry the
;;; dotcl fixes and are under test here.
#+dotcl
(let* ((dist (funcall (sym "FIND-DIST" "QL-DIST") "dotcl"))
       (provided (mapcar (sym "PROJECT-NAME" "QL-DIST")
                         (funcall (sym "PROVIDED-RELEASES" "QL-DIST") dist))))
  (flet ((project-of (directory)
           ;; cffi-20260101-git => cffi, usocket-0.8.9 => usocket
           (let* ((name (car (last (pathname-directory directory))))
                  (parts (uiop:split-string name :separator "-")))
             (format nil "~{~a~^-~}"
                     (loop for part in parts
                           until (or (string= part "git") (digit-char-p (char part 0)))
                           collect part)))))
    (dolist (directory (uiop:subdirectories (merge-pathnames "local-projects/" *quicklisp*)))
      (let ((project (project-of directory)))
        (when (and (member project provided :test #'string-equal)
                   (not (member project '("zacl" "zaserve") :test #'string-equal)))
          (uiop:delete-directory-tree directory :validate t)
          (note "local project ~a set aside for the dotcl dist's" project)))))
  (funcall (sym "REGISTER-LOCAL-PROJECTS" "QL")))

;;; Gendl and the regression system from the checkout, by the ASDF source
;;; registry (register-local-projects would write into the read-only mount).
(asdf:initialize-source-registry
 `(:source-registry (:tree ,*regression*) (:tree ,*gendl*) :inherit-configuration))

(note "loading gendl")
(funcall (sym "QUICKLOAD" "QL") :gendl)
(note "gendl loaded")

(funcall (sym "START-GDL!" "GDL"))
;;; START-GDL! leaves *package* at GDL-USER, and LOAD reads the rest of
;;; this file in whatever *package* is.
(in-package :impl-tests)

;;; Everything loaded so far is immutable from here on, as the Gendl
;;; images declare their preloaded systems (gdl/program/load-ql.lisp).
;;; Gendl's initialization moves ASDF's output translations under a
;;; kb-structural/ (or kb-legacy/) directory
;;; (base/zzinit/source/initialize.lisp), so the fasls of every system
;;; compiled before that -- alexandria through cl+ssl, 192 files -- sit
;;; where ASDF no longer looks.  The first system loaded afterwards
;;; whose closure reaches them has ASDF recompile and reload them all
;;; over the running image; reloading aserve redefined the server's
;;; class and took its socket with it, and hey-now asked port NIL
;;; (pipeline 16664, test-ecl and test-dotcl, the day regression began
;;; to depend on gendl).
(dolist (system (uiop:symbol-call :asdf/operate :already-loaded-systems))
  (asdf:register-immutable-system system))
(note "~d loaded systems registered immutable"
      (length (uiop:symbol-call :asdf/operate :already-loaded-systems)))

(note "loading regression")
(funcall (sym "QUICKLOAD" "QL") :regression)

;;; LIFT (dev/port.lisp) has GET-BACKTRACE-AS-STRING for some Lisps --
;;; neither ECL nor dotcl -- and calls it when a test signals; undefined,
;;; the first erring test ends the run.
(let ((name (sym "GET-BACKTRACE-AS-STRING" "LIFT")))
  (unless (fboundp name)
    (setf (fdefinition name)
          (lambda (error)
            (with-output-to-string (s)
              (format s "~a~%" error)
              ;; dotcl:print-backtrace takes (&optional stream), no keywords
              #+dotcl
              (let ((*print-length* 5) (*print-level* 3))
                (dotcl:print-backtrace s)))))))

(funcall (sym "DEFINE-REGRESSION-TESTS" "GDL-LIFT-UTILS"))
(funcall (sym "RUN-REGRESSION-TESTS-PASS-FAIL" "GDL-LIFT-UTILS"))
(let ((report (symbol-value (sym "*REGRESSION-TEST-REPORT*" "GDL-LIFT-UTILS"))))
  (note "report: ~a" report)
  (dolist (kind '("LIST-FAILURES" "LIST-ERRORS"))
    (let ((name (find-symbol kind "GDL-LIFT-UTILS")))
      (when (and name (fboundp name))
        (note "~(~a~): ~s" kind (ignore-errors (funcall name))))))
  (let ((passed? (and (<= (count #\Newline report) 1) (search "all passed!" report))))
    ;; docker/impl-tests counts an exit 0 as a pass only with this file:
    ;; a Lisp can exit 0 without reaching this point.  Not writing it
    ;; fails the run there, so an error writing it is not one here.
    (when passed?
      (ignore-errors
       (with-open-file (s "/tmp/home/impl-tests-passed" :direction :output
                                                        :if-exists :supersede)
         (write-line "passed" s))))
    (quit (if passed? 0 1))))
