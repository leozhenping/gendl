;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :cl-user)

;;;
;;; The around-compile hook of every cl-lite-generated system
;;; (:around-compile "gendl-asdf:around-compile" in the .asd, unless
;;; the codebase's around-compile.sexp says otherwise): a Gendl source
;;; file is compiled with *read-default-float-format* bound to
;;; double-float, the convention its float literals are written in
;;; (The ICAD System shipped its Lisp image set that way), without the
;;; image's global value being touched.  The global is set separately,
;;; and optionally, by glisp:ensure-default-float-format when base
;;; loads.  This package names no asdf symbol, per the contract below.
;;;

(defpackage :gendl-asdf (:use :cl) (:export #:around-compile))

;;; Defined once rather than with a toplevel defun: gdl:initialize
;;; re-keys the ASDF fasl cache, after which the first .asd that names
;;; gendl-asdf in :defsystem-depends-on has this file compiled again,
;;; and CCL warns of a duplicate definition when a defun it already
;;; loaded from this file is compiled from it a second time.
(eval-when (:load-toplevel :execute)
  (unless (fboundp 'gendl-asdf:around-compile)
    (setf (fdefinition 'gendl-asdf:around-compile)
          (lambda (thunk)
            "Calls THUNK, the compilation of one source file of a Gendl
codebase, with *read-default-float-format* bound to double-float."
            (let ((*read-default-float-format* 'double-float))
              (funcall thunk))))))

;;;
;;; Defines the ASDF component classes (asdf::gdl, asdf::gendl,
;;; asdf::lisp, asdf::table) which let ASDF parse .asd files carrying
;;; (:gdl ...) / (:gendl ...) components (e.g. apps/geysr/geysr.asd,
;;; reached via :defsystem-depends-on (:gendl-asdf)).
;;;
;;; BUNDLE-SAFETY CONTRACT [2026-08-04]: this file MUST NOT mention any
;;; symbol homed in an ASDF package at read time -- no asdf:: tokens
;;; anywhere.  When it is compiled and swept into a monolithic bundle
;;; fasl (asdf:monolithic-compile-bundle-op on :gendl does this once
;;; geysr is in the closure), that bundle is loaded into a BARE image
;;; with no ASDF (build-scripts/common/generate.lisp).  A literal
;;; asdf:: symbol gets dumped with its home package name
;;; (ASDF/INTERFACE under ASDF 3), and SBCL's fasl loader then dies
;;; with SIMPLE-PACKAGE-ERROR before any load-time package trickery
;;; can help -- this broke CI pipeline 15688.  CCL's loader is no more
;;; lenient (NO-SUCH-PACKAGE from %fasl-nvpackage): what looked like
;;; leniency was the cffi fork in genworks/quicklisp's local-projects,
;;; whose functions.lisp found asdf:load-op at run time; the day the
;;; fork was retired for the dist's cffi, the bare-image load died on
;;; cffi's own reference (pipeline 16272), and the patch came back as
;;; local-projects/cffi-20260101-git (LOCAL-PATCHES.md there).  The
;;; rule holds for every library in the bundles, not only this file.
;;; So every asdf symbol below
;;; is manufactured at load time from strings, and in an image without
;;; ASDF this file deliberately does nothing: the classes would be
;;; useless there anyway.  The previous fake-asdf-package /
;;; delete-package dance, which existed only to make asdf:: tokens
;;; READABLE in such images, is gone with the tokens themselves.
;;;

(eval-when (:load-toplevel :execute)
  (let* ((asdf-package (find-package :asdf))
         (cl-source-file (and asdf-package
                              (find-symbol "CL-SOURCE-FILE" asdf-package))))
    ;; Real ASDF only: cl-source-file is exported from asdf.  If asdf
    ;; is absent (bare image during a monolithic-bundle load), or is
    ;; some impostor package without cl-source-file, do nothing.
    (when cl-source-file
      (dolist (entry '(("GDL" "gdl") ("GENDL" "gendl")
                       ("LISP" nil) ("TABLE" "table")))
        (destructuring-bind (name type) entry
          (eval `(defclass ,(intern name asdf-package) (,cl-source-file)
                   ;; Slot name TYPE here is cl:type, matching the
                   ;; inherited file-component slot, so the :initform
                   ;; overrides the file extension as intended.
                   ,(when type `((type :initform ,type)))))))

      #+genworks-gdl
      (eval (read-from-string
             "(progn
                (defun asdf::perform-peruse-file (o c)
                  \"Perform the perusal of icad-style catalog table.\"
                  (declare (ignore o))
                  (let ((input-file (slot-value c 'asdf/component:absolute-pathname)))
                    (funcall (read-from-string \"gendl::peruse-file\") input-file
                             :load t)))
                (defmethod asdf:perform ((o asdf:compile-op) (c asdf::table))
                  (asdf::perform-peruse-file o c))
                (defmethod asdf:perform ((o asdf:load-op) (c asdf::table))
                  (asdf::perform-peruse-file o c)))")))))
