;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.lisp)

;; Gendl's base defines COM.GENWORKS.LISP (nickname GLISP) with 130 exports;
;; a DEFPACKAGE here with three of them is a redefinition that SBCL rejects
;; as package variance and that dropped the GLISP nickname on CCL.  Add the
;; three names to the existing package instead -- as symbols the reader
;; produces, not strings: the Allegro build runs in modern mode
;; (case-sensitive-lower), where (intern "SMLIB-NAME") is a different
;; symbol from smlib-name and the export left the real one internal.
(eval-when (compile load eval)
  (export '(smlib-name unload-if-loaded e-foreign-pointer) :com.genworks.lisp))


(defun smlib-name ()
  #+mswindows "smlib.dll" #+(and mswindows x86-64) "smlib64.dll" 
  #+linux "smlib.so" #+(or linux86-64 (and linux (or x86-64 arm64 aarch64))) "smlib64.so" 
  #+macosx "smlib.dylib" #+(and macosx (or x64 64bit)) "smlib64.dylib")


(defun unload-if-loaded (lib-name lib-path)
  #+allegro (declare (ignore lib-name))
  #-allegro (declare (ignore lib-name lib-path))
  #+allegro 
  (when (member lib-path (ff:list-all-foreign-libraries) :test #'equalp)
    (progn
      (warn "The foreign library ~a is already loaded. 
    If you want to re-load it, please either exit & restart GDL, 
or unload the foreign library, and try again.~%" lib-path)) t))

(defun e-foreign-pointer (object)
  ; conditionalized etypecase to test for a foreign pointer
  ; used as the otherwise clause in a typecase and must result in
  ; etypecase behavior, i.e. must raise an non-correctable error
  ; if object is not a foreign pointer
  (etypecase object
    #+allegro (ff:foreign-pointer object)
    #+lispworks (fli::pointer object)
    ;; CFFI pointers: the uffi package is cffi-uffi-compat on SBCL, CCL and EGCL.
    #-(or allegro lispworks) (cffi:foreign-pointer object)))


