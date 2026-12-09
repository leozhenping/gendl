;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :asdf) (require :asdf)))

(defvar *cl-lite-if-feature-trace* nil)

(defun %cl-lite-test-write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
    (write-string text out)))

(defun %cl-lite-test-delete-dir (dir)
  (when (probe-file dir)
    (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                :validate t :if-does-not-exist :ignore)))

(defun %cl-lite-if-feature-check ()
  (let* ((tmp-root (merge-pathnames
                    (format nil "cl-lite-if-feat-~d/" (get-universal-time))
                    (uiop:ensure-directory-pathname (glisp:temporary-folder))))
         (lisp-dir (merge-pathnames "lisp/" tmp-root)))
    (unwind-protect
         (progn
           (%cl-lite-test-write-text (merge-pathnames "system-name.sexp" tmp-root) (format nil "~s~%" "cl-lite-test-sys"))
           (%cl-lite-test-write-text (merge-pathnames "source-dirs.sexp" tmp-root) (format nil "(\"lisp\")~%"))
           (%cl-lite-test-write-text (merge-pathnames "around-compile.sexp" tmp-root) (format nil "nil~%"))
           (%cl-lite-test-write-text (merge-pathnames "description.sexp" tmp-root) (format nil "\"Temp test system\"~%"))
           (%cl-lite-test-write-text (merge-pathnames "author.sexp" tmp-root) (format nil "\"Genworks International\"~%"))
           (%cl-lite-test-write-text (merge-pathnames "license.sexp" tmp-root) (format nil "\"AGPL-3.0-or-later\"~%"))
           (%cl-lite-test-write-text (merge-pathnames "depends-on.sexp" tmp-root)
                                     (format nil "((:feature :cl-lite-dummy-present :cl-lite) (:feature :cl-lite-dummy-absent :nonexistent-sys-xyz))~%"))
           (%cl-lite-test-write-text (merge-pathnames "file-ordering.sexp" lisp-dir)
                                     (format nil "(\"core\" (\"only-a\" :if-feature :cl-lite-feat-a) (:file \"only-not-a\" :if-feature (:not :cl-lite-feat-a)))~%"))
           (%cl-lite-test-write-text (merge-pathnames "core.lisp" lisp-dir)
                                     (format nil "(in-package :gdl-lift-tests)~%(push :core *cl-lite-if-feature-trace*)~%"))
           (%cl-lite-test-write-text (merge-pathnames "only-a.lisp" lisp-dir)
                                     (format nil "(in-package :gdl-lift-tests)~%(push :only-a *cl-lite-if-feature-trace*)~%"))
           (%cl-lite-test-write-text (merge-pathnames "only-not-a.lisp" lisp-dir)
                                     (format nil "(in-package :gdl-lift-tests)~%(push :only-not-a *cl-lite-if-feature-trace*)~%"))

           ;; Generate .asd and inspect forms
           (let* ((asd-path (cl-lite:cl-lite tmp-root :create-asd-file? t))
                  (asd-text (with-open-file (in asd-path :external-format :utf-8)
                              (let ((buf (make-string (file-length in))))
                                (subseq buf 0 (read-sequence buf in)))))
                  (asdf:*central-registry* (cons tmp-root asdf:*central-registry*))
                  (on-trace nil)
                  (off-trace nil)
                  (direct-on nil)
                  (direct-off nil))
             ;; 1. Verify ASDF loading with :cl-lite-feat-a enabled vs absent
             (let ((*features* (list* :cl-lite-dummy-present :cl-lite-feat-a *features*))
                   (*cl-lite-if-feature-trace* nil))
               (asdf:clear-system :cl-lite-test-sys)
               (asdf:load-asd asd-path)
               (asdf:load-system :cl-lite-test-sys :force t)
               (setq on-trace (nreverse *cl-lite-if-feature-trace*)))
             (let ((*features* (cons :cl-lite-dummy-present (remove :cl-lite-feat-a *features*)))
                   (*cl-lite-if-feature-trace* nil))
               (asdf:clear-system :cl-lite-test-sys)
               (asdf:load-asd asd-path)
               (asdf:load-system :cl-lite-test-sys :force t)
               (setq off-trace (nreverse *cl-lite-if-feature-trace*)))
             ;; 2. Verify direct (cl-lite ...) compile-and-load honors :if-feature too
             (let ((*features* (cons :cl-lite-feat-a *features*))
                   (*cl-lite-if-feature-trace* nil))
               (cl-lite:cl-lite tmp-root :load-always? t)
               (setq direct-on (nreverse *cl-lite-if-feature-trace*)))
             (let ((*features* (remove :cl-lite-feat-a *features*))
                   (*cl-lite-if-feature-trace* nil))
               (cl-lite:cl-lite tmp-root :load-always? t)
               (setq direct-off (nreverse *cl-lite-if-feature-trace*)))
             (list :asd-name (file-namestring asd-path)
                   :has-if-a (not (null (search ":if-feature :cl-lite-feat-a" asd-text)))
                   :has-if-not-a (not (null (search ":if-feature (:not :cl-lite-feat-a)" asd-text)))
                   :has-feat-dep (not (null (search ":feature :cl-lite-dummy-present :cl-lite" asd-text)))
                   :asdf-on on-trace
                   :asdf-off off-trace
                   :direct-on direct-on
                   :direct-off direct-off)))
      (ignore-errors (asdf:clear-system :cl-lite-test-sys))
      (%cl-lite-test-delete-dir tmp-root))))

(define-object cl-lite-if-feature-test ()
  :computed-slots
  ((regression-test-data (%cl-lite-if-feature-check))))

(register-test-definition 'cl-lite-if-feature-test)
