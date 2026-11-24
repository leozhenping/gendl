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

;;;; Phase 2 of the in-container Gendl image build (docker/Dockerfile):
;;;; in a bare Lisp -- no Quicklisp, no ASDF -- load the fasl bundles
;;;; phase 1 (build-gendl-image.lisp) compiled, load swank and its
;;;; contribs, and save the executable gdl-<impl> into the staging
;;;; directory.  The result is what the Genworks build manager's
;;;; "generate" step produces: a Gendl development image whose
;;;; Quicklisp arrives at run time through load-ql.lisp.
;;;;
;;;; Environment: GENDL_STAGING (default /src/staging/), where phase 1
;;;; left gendl-fasls.sexp, already-loaded-systems.sexp and
;;;; swank-loader.pathname, and where gdl-ccl or gdl-sbcl is written.
;;;;
;;;; A sequence of top-level forms, as in phase 1: a form may name a
;;;; package (gdl, swank) that an earlier form loaded.  An unhandled
;;;; error ends the process with a non-zero status.

(in-package :cl-user)

#+sbcl (require :sb-posix)
#+sbcl (require :sb-bsd-sockets)
#+sbcl (require :sb-cltl2)
#+sbcl (require :sb-rotate-byte)

#+ccl (setq *features* (delete :ipv6 *features*))
#+ccl (pushnew :ipv6-disabled *features*)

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

(defvar *staging*
  (let ((dir (%build-getenv "GENDL_STAGING" "/src/staging/")))
    (truename (pathname (if (char= (char dir (1- (length dir))) #\/) dir
                            (concatenate 'string dir "/"))))))

(format t "~&Gendl image build, phase 2 (generate) on ~a ~a~%  staging: ~a~%"
        (lisp-implementation-type) (lisp-implementation-version) *staging*)

(dolist (fasl (with-open-file (in (merge-pathnames "gendl-fasls.sexp" *staging*))
                (read in)))
  (format t "~&Loading ~a...~%" fasl)
  (load fasl))

(setf gdl::*already-loaded-systems*
      (with-open-file (in (merge-pathnames "already-loaded-systems.sexp" *staging*))
        (read in)))

(gendl::deinitialize)

;;; Swank, the way the build manager loads it: through swank-loader,
;;; with the contribs a Glime session expects already required.
(load (with-open-file (in (merge-pathnames "swank-loader.pathname" *staging*))
        (read in)))

(swank-loader:init :load-contribs t :quiet t)

(swank:swank-require
 '(swank-io-package::swank-indentation
   swank-io-package::swank-trace-dialog
   swank-io-package::swank-package-fu
   swank-io-package::swank-presentations
   swank-io-package::swank-macrostep
   swank-io-package::swank-fuzzy
   swank-io-package::swank-fancy-inspector
   swank-io-package::swank-c-p-c
   swank-io-package::swank-arglists
   swank-io-package::swank-repl))

;;; Glime's Lisp half (emacs/glime.lisp), compiled: a slime whose
;;; glime.el is of the same release then finds it here and sends
;;; nothing over the connection.
(let ((source (merge-pathnames "emacs/glime.lisp"
                               (pathname (%build-getenv "GENDL_SOURCE" "/src/gendl/")))))
  (format t "~&Compiling and loading ~a...~%" source)
  (multiple-value-bind (fasl warnings? failure?)
      (compile-file source :output-file (merge-pathnames "glime" *staging*))
    (declare (ignore warnings?))
    (when (or (null fasl) failure?)
      (error "~a did not compile." source))
    (load fasl)))

;;; A REPL created from a bare slime connection (not through the
;;; bundled emacs, which does this itself) shows the Gendl banner and
;;; starts the services.
(in-package :swank-repl)

(defparameter *create-repl-hook* nil)

(swank::add-hook *create-repl-hook*
                 (lambda (conn)
                   (and (not swank-loader:*started-from-emacs*)
                        (gendl::startup-banner :stream (swank::connection.user-output conn))
                        (gdl:start-gdl!))))

(defslimefun create-repl (target &key coding-system)
  (assert (eq target nil))
  (let ((conn *emacs-connection*))
    (initialize-streams-for-connection conn `(:coding-system ,coding-system))
    (with-struct* (connection. @ conn)
      (setf (@ env)
            `((*standard-input*  . ,(@ user-input))
              ,@(unless (globally-redirect-io-p)
                  `((*standard-output* . ,(@ user-output))
                    (*trace-output*    . ,(or (@ trace-output) (@ user-output)))
                    (*error-output*    . ,(@ user-output))
                    (*debug-io*        . ,(@ user-io))
                    (*query-io*        . ,(@ user-io))
                    (*terminal-io*     . ,(@ user-io))))))
      (maybe-redirect-global-io conn)
      (add-hook *connection-closed-hook* 'update-redirection-after-close)
      (typecase conn
        (multithreaded-connection
         (setf (mconn.repl-thread conn)
               (spawn-repl-thread conn "repl-thread"))))
      (swank::run-hook *create-repl-hook* conn)
      (list (package-name *package*)
            (package-string-for-prompt *package*)))))

(in-package :cl-user)

;;; No build-machine pathnames leak into the image.
(setq swank-loader::*fasl-directory* nil
      swank-loader::*source-directory* nil
      swank::*load-path* nil)

(defparameter *gendl-executable*
  (let* ((impl (string-downcase (lisp-implementation-type)))
         (impl (if (search "clozure" impl) "ccl" impl)))
    (merge-pathnames (format nil "gdl-~a" impl) *staging*)))

;;; The ICAD convention, image-wide: every image Genworks ships reads
;;; 0.1 as a double.  Loading Gendl as a library does not set this
;;; (base/source/genworks.lisp, set-default-float-format); the image
;;; build does, here, and the saved image carries it on every platform.
(glisp:set-default-float-format)

(format t "~&Saving ~a...~%" *gendl-executable*)

;;; The build's exit-on-error hook must not ride into the image: a
;;; running Gendl wants its debugger back.  (SBCL's --non-interactive
;;; disabled it for this process; the saved core gets it re-enabled.)
(setf *debugger-hook* nil)

#+sbcl
(sb-ext:enable-debugger)

(finish-output)

#+ccl
(ccl:save-application *gendl-executable*
                      :application-class 'gendl:gendl-development-system
                      :purify t
                      :prepend-kernel t)

#+sbcl
(glisp::set-init-hooks)

#+sbcl
(sb-ext:save-lisp-and-die *gendl-executable* :executable t)
