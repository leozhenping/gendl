;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

(defun solids-switched-off? ()
  "True when the environment variable GENDL_SOLIDS says this process is to
have no kernel with solids: none, false, 0 or nil, in either case.  Unset,
empty, or anything else (the Gendl images say smlib) leaves initialize to
look for the library."
  (let ((said (uiop:getenv "GENDL_SOLIDS")))
    (and said (member said '("none" "false" "0" "nil") :test #'string-equal) t)))

(defun initialize ()
  "Make the kernel of this system the global geometry kernel when its library
is found (library-path), and return true; return nil when it is not.

With no library, *geometry-kernel* is left to a kernel that needs none: the
one already in place, or the Batten kernel when that is loaded and nothing
but the skeleton kernel is set.  Objects can still be given another kernel
one by one, as their :geometry-kernel.

The environment variable GENDL_SOLIDS set to none (or false, 0, nil) keeps a
process off this kernel though its library is there: the library is not
looked for or opened, and the answer is nil, as if it were absent.  The
switch governs this function only, which is what start-gendl! calls;
(make-geometry-kernel :smlib) still makes the kernel on request.

This is for the start of a process, a saved image's included: a kernel made
before the image was saved holds a context of a process that is gone."
  (let ((lib-path (and (not (solids-switched-off?)) (library-path))))
    (cond (lib-path
           (make-geometry-kernel :smlib :lib-path lib-path)
           ;; The thread that runs the native frees (acl-compat.lisp).
           #+allegro (start-smlib-finalizer)
           ;; Kernel entry serialized (zzinit.lisp); idempotent, and it picks
           ;; up any method file loaded since.
           (when (fboundp 'specializer-direct-generic-functions)
             (serialize-kernel-access))
           (format t "~&Surface and solids geometry kernel: SMLib ~a, from ~a~%" *release* lib-path)
           t)
          (t
           (let ((batten (find-symbol (symbol-name '#:*batten-geometry-kernel*) :surf)))
             (when (and batten (boundp batten)
                        (or (null *geometry-kernel*)
                            (eq (class-of *geometry-kernel*) (find-class 'vanilla-geometry-kernel))))
               (setq *geometry-kernel* (symbol-value batten))))
           nil))))




						   
