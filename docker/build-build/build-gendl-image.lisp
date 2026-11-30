;;;; Copyright 2026 Genworks International
;;;;
;;;; This source file is part of the General-purpose Declarative
;;;; Language project (Gendl).
;;;;
;;;; This source file contains free software: you can redistribute it
;;;; and/or modify it under the terms of the GNU Affero General Public
;;;; License as published by the Free Software Foundation, either
;;;; version 3 of the License, or (at your option) any later version.
;;;;
;;;; This source file is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;;; Affero General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU Affero General Public
;;;; License along with this source file.  If not, see
;;;; <http://www.gnu.org/licenses/>.

;;;; Phase 1 of the in-container Gendl image build (docker/Dockerfile):
;;;; compile Gendl and its dependencies from source into monolithic
;;;; fasl bundles, one per top-level system, and leave a manifest of
;;;; them in the staging directory for phase 2
;;;; (generate-gendl-image.lisp), which loads the bundles into a bare
;;;; Lisp and saves the executable.  Two phases so that the saved
;;;; image carries no ASDF and no Quicklisp: at run time load-ql.lisp
;;;; brings Quicklisp in from the bundled gdl/quicklisp/ tree, exactly
;;;; as the images built by the Genworks build manager always have.
;;;;
;;;; Runs in the Lisp of a cl-docker-images base image
;;;; (clfoundation/ccl, clfoundation/sbcl).  Inputs, as environment
;;;; variables with their defaults:
;;;;
;;;;   GENDL_SOURCE      /src/gendl/      this checkout
;;;;   QUICKLISP_SOURCE  /src/quicklisp/  the bundled Quicklisp tree
;;;;   GENDL_STAGING     /src/staging/    fasls and the manifests
;;;;
;;;; Any unhandled error ends the process with a non-zero status
;;;; (the debugger hook below), so that the docker build fails rather
;;;; than waits in a debugger.  The file is a sequence of top-level
;;;; forms on purpose: LOAD reads each one only after the previous
;;;; has run, so a form may name a package (asdf, ql, glisp) that an
;;;; earlier form brought in.

(in-package :cl-user)

#+sbcl (require :sb-posix)
#+sbcl (require :sb-bsd-sockets)
#+sbcl (require :sb-cltl2)
#+sbcl (require :sb-rotate-byte)

;;; CCL keeps :ipv6 (2026-11-26): usocket 0.8.9 and zacl listen on the
;;; IPv6 wildcard, which takes IPv4 connections too.  The build scripts
;;; had removed it since the CCL builds began, which compiled usocket's
;;; IPv4-only socket code into the image.

(defun %build-quit (code)
  (finish-output *standard-output*)
  (finish-output *error-output*)
  #+ccl (ccl:quit code)
  #+sbcl (sb-ext:exit :code code :abort t))

(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format *error-output* "~&BUILD FAILED: ~a~%" condition)
        (%build-quit 1)))

(defun %build-getenv (name default)
  (let ((val (#+ccl ccl:getenv #+sbcl sb-posix:getenv
              #-(or ccl sbcl) (error "Need getenv for ~a" (lisp-implementation-type))
              name)))
    (if (and val (plusp (length val))) val default)))

(defun %build-directory (name default)
  (let ((dir (%build-getenv name default)))
    (truename (ensure-directories-exist
               (pathname (if (char= (char dir (1- (length dir))) #\/) dir
                             (concatenate 'string dir "/")))))))

(defvar *gendl-source* (%build-directory "GENDL_SOURCE" "/src/gendl/"))
(defvar *quicklisp-source* (%build-directory "QUICKLISP_SOURCE" "/src/quicklisp/"))
(defvar *staging* (%build-directory "GENDL_STAGING" "/src/staging/"))

(format t "~&Gendl image build, phase 1 (compile) on ~a ~a~%  source: ~a~%  quicklisp: ~a~%  staging: ~a~%"
        (lisp-implementation-type) (lisp-implementation-version)
        *gendl-source* *quicklisp-source* *staging*)

(load (merge-pathnames "setup.lisp" *quicklisp-source*))

;;; Every fasl under the staging directory: the source trees stay
;;; clean, and the bundles' paths are known to phase 2 through the
;;; manifest written below.
(asdf:clear-output-translations)

(asdf:initialize-output-translations
 `(:output-translations
   (t (:function (lambda (path dir)
                   (declare (ignore dir))
                   (merge-pathnames (enough-namestring path "/")
                                    (merge-pathnames "fasls/" *staging*)))))
   :ignore-inherited-configuration :disable-cache))

;;; The Gendl source file types, ahead of any .asd that names them.
(defclass asdf/interface::gdl (asdf/lisp-action:cl-source-file) ((type :initform "gdl")))
(defclass asdf/interface::gendl (asdf/lisp-action:cl-source-file) ((type :initform "gendl")))
(defclass asdf/interface::lisp (asdf/lisp-action:cl-source-file) nil)

(pushnew *gendl-source* quicklisp-client:*local-project-directories* :test #'equal)

(quicklisp-client:register-local-projects)

;;; With Batten where Quicklisp can find it (its dist, or a local project),
;;; the image carries surf and the Batten kernel too, Batten its default
;;; geometry kernel; without it, the image is built as before.
;;;
;;; The smlib system rides along: surf on the geometry kernel library the
;;; Dockerfile builds, for exact solids.  Loading it opens no library.  A
;;; process that starts Gendl (start-gendl!) and finds the library makes
;;; that kernel its global one; where the library is absent the default
;;; stays as it was.  After batten-kernel, so that Batten is the default
;;; in the saved image.
(defparameter *needed-systems*
  (append (list :setup-cl+ssl :zacl :gendl)
          (when (or (asdf:find-system "batten" nil) (ql-dist:find-system "batten"))
            (list :batten-kernel))
          (list :smlib)))

(dolist (system *needed-systems*)
  (format t "~&Loading ~a...~%" system)
  (ql:quickload system))

;;; ONE monolithic bundle over all of them, so every fasl is in it once,
;;; in dependency order.  A monolithic bundle per system (as until
;;; 2026-10-26) carried each system's dependencies again, and phase 2
;;; loading the batten-kernel bundle after gendl's re-loaded base's
;;; fasls over gwl's: base's with-error-handling (no :timeout) replaced
;;; gwl's, and the regression suite no longer compiled.
;;; (defsystem does not evaluate its options, hence the eval)
(eval `(asdf:defsystem "gendl-image" :depends-on ,*needed-systems*))

(format t "~&Bundling ~{~a~^, ~} as one...~%" *needed-systems*)
(asdf:operate 'asdf:monolithic-compile-bundle-op "gendl-image")

(with-open-file (out (merge-pathnames "gendl-fasls.sexp" *staging*)
                     :direction :output :if-exists :supersede)
  (pprint (list (asdf:output-file 'asdf:monolithic-compile-bundle-op "gendl-image"))
          out))

;;; What the saved image will already contain, so that load-ql.lisp
;;; can register those systems as immutable and Quicklisp never tries
;;; to reload them over the running Gendl.
(with-open-file (out (merge-pathnames "already-loaded-systems.sexp" *staging*)
                     :direction :output :if-exists :supersede)
  (let ((*print-case* :downcase))
    (pprint (remove-if (lambda (name)
                         (member name '("deflate" "asdf" "quicklisp" "gendl-image") :test #'string-equal))
                       (asdf/operate:already-loaded-systems))
            out)))

;;; Where phase 2 finds swank-loader.lisp without ASDF.
(with-open-file (out (merge-pathnames "swank-loader.pathname" *staging*)
                     :direction :output :if-exists :supersede)
  (print (merge-pathnames "swank-loader.lisp" (glisp:system-home :swank)) out))

(format t "~&Phase 1 complete.~%")

(%build-quit 0)
