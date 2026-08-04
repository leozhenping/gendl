;;;; -*- coding: utf-8 -*-
;;
;; Copyright 2020, 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :cl-user)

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
;;; can help -- this broke CI pipeline 15688.  (CCL's loader happens to
;;; be lenient here; do not rely on that.)  So every asdf symbol below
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
