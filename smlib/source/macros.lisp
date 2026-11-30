;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;wrapper around inexplicable array type incompatibilities between allegro and cmucl
;;allegro seems to need an extra * in the type
(defmacro def-array-pointer-ref (ref-type array-type)
  ;; :execute too: a fasl loaded into EGCL without it leaves the type undefined
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     #-cmu
     (uffi:def-foreign-type ,ref-type (* ,array-type))
     #+cmu
     (uffi:def-foreign-type ,ref-type ,array-type)))


(defmacro with-smlib-lock (&body body)
  "Run BODY holding the kernel lock *smlib-lock* (recursive; parameters.lisp
says why)."
  `(bt:with-recursive-lock-held (*smlib-lock*) ,@body))



