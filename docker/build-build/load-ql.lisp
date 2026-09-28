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

;;;; Shipped as gdl/program/load-ql.lisp in the Gendl images: what
;;;; gdl:load-quicklisp loads to bring the bundled Quicklisp into a
;;;; running image.  The canonical gdl/quicklisp/ tree is copied once
;;;; into the user's home (it must be writable), registered, and the
;;;; systems already in the image are declared immutable.

(in-package :gdl-user)

(let ((local-quicklisp-directory (merge-pathnames (format nil "quicklisp-gendl-~a/" *gendl-version*)
						  (user-homedir-pathname))))
  (unless (probe-file local-quicklisp-directory)
    (format t "~&~%Copying canonical Quicklisp directory into ~a so you'll have read/write permissions...~%" local-quicklisp-directory)
    (glisp:copy-directory *quicklisp-home*  local-quicklisp-directory))

  (format t "~&Setting gdl:*quicklisp-home* to ~a~%" local-quicklisp-directory)

  (setq *quicklisp-home* local-quicklisp-directory)

  (when (find-package :quicklisp)
    (setf (symbol-value (read-from-string "ql:*quicklisp-home*")) local-quicklisp-directory)))


;;
;; FLAG -- following should be unecessary if we are dumping the image with proper hooks -- learn how to do this!
;;
(when (find-package :asdf)
  (funcall (read-from-string "asdf:clear-source-registry"))
  (funcall (read-from-string "asdf:clear-configuration"))
  (setf (symbol-value (read-from-string "asdf:*user-cache*")) (funcall (read-from-string "uiop/configuration::compute-user-cache")))
  (funcall (read-from-string "asdf:initialize-output-translations")))


(format t "~&Setting up Quicklisp from ~a~%" *quicklisp-home*)
(load (merge-pathnames "setup.lisp" *quicklisp-home*))
(setq ql:*local-project-directories* (list (ql:qmerge "local-projects/")))
(ql:register-local-projects)

(let ((preloaded gdl::*already-loaded-systems*))
  (dolist (system preloaded)
    (asdf:register-immutable-system system)))

(in-package :asdf)

(defclass asdf::gdl (asdf::cl-source-file) ((type :initform "gdl")))
(defclass asdf::gendl (asdf::cl-source-file) ((type :initform "gendl")))
(defclass asdf::lisp (asdf::cl-source-file) ())


(defclass asdf::table (asdf::cl-source-file) ((type :initform "table")))

#+allegro
(defmethod perform ((o compile-op) (c asdf::table))
  (perform-peruse-file o c))

#+allegro
(defmethod perform ((o load-op) (c asdf::table))
    (perform-peruse-file o c))

#+allegro
(defun perform-peruse-file (o c)
  "Perform the perusal of icad-style catalog table."

  (declare (ignore o))

  (let ((input-file (slot-value c 'asdf/component:absolute-pathname)))

    (gendl::peruse-file input-file
			:load t)))
