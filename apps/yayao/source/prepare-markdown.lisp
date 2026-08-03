;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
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

(in-package :common-lisp-user)

;;
;; INTERIM WORKAROUND -- delete this entire file once fixed upstream.
;;
;; 3bmd/printer.lisp contains:
;;
;;     (defvar *generate-header-ids* NIL ...)
;;
;; with an uppercase NIL. Under modern-mode Allegro CL the readtable-case
;; is :preserve, so that token reads as the symbol 3BMD::|NIL| rather than
;; CL:NIL, which is unbound. Loading 3bmd therefore aborts partway, leaving
;; the package present but its functions undefined -- a quiet failure that
;; only surfaces later at the first render call.
;;
;; Verified cold on genworks-gdl-enterprise-non-smp (Allegro,
;; :case-sensitive-lower, no 3bmd resident):
;;
;;   without shim: (ql:quickload "3bmd")
;;                   => "Attempt to take the value of the unbound
;;                       variable `3bmd::NIL'"
;;   with shim:    loads clean; *generate-header-ids* => NIL correctly.
;;
;; This CANNOT live in yayao's package.lisp or markdown.lisp, because ASDF
;; resolves :depends-on before loading any component of this system. The
;; shim has to run before 3bmd is loaded at all, which is why 3bmd is NOT
;; listed in this system's depends-on.isc and is instead loaded explicitly
;; below.
;;
;; Note the pre-created package survives 3bmd's own DEFPACKAGE: under
;; :preserve, "NIL" and CL:NIL's "nil" are distinct symbol-names, so
;; there is no conflict to resolve.
;;

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun %ensure-3bmd-loadable ()
    "Void. Pre-creates the :3bmd package with an uppercase NIL symbol bound to
CL:NIL, so that 3bmd's own source will load under a :preserve readtable.
No-op on implementations whose readtable-case is :upcase."
    (when (eq (readtable-case *readtable*) :preserve)
      (let* ((pkg (or (find-package :3bmd)
                      (make-package :3bmd :use '(:common-lisp))))
             (sym (intern "NIL" pkg)))
        (unless (boundp sym) (set sym nil))))
    (values))

  (%ensure-3bmd-loadable)

  (asdf:load-system "3bmd")
  (asdf:load-system "3bmd-ext-code-blocks")
  (asdf:load-system "3bmd-ext-tables")
  (asdf:load-system "3bmd-ext-definition-lists"))
