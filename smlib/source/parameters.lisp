;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)


;; The kernel this system is written against: SMLib 10 as published in
;; NVIDIA's open-source usd-brep (release 1.0.2 as this is written; the
;; VERSION file beside a built library says which it was built from).
;; *release* names the directory the library is looked for in
;; (library-path, below); it has not moved with usd-brep's releases.
(defparameter *release* "10.0.1")

(defparameter *library-path* nil
  "Pathname of the kernel's library, for a library that is not in one of the
places library-path looks.  The environment variable GENDL_SMLIB_LIBRARY
names one too.")

(defparameter *library-directories* nil
  "Directories searched for the kernel's library ahead of the standard places.")

(defun library-path ()
  "The kernel's library, or nil when it is not found.  Looked for, in order: at
*library-path*; where the environment variable GENDL_SMLIB_LIBRARY says; in
each of *library-directories*; in geom-kernel/SMLib<release>/ under the Gendl
home directory and under the directory of the executable; and, in a source
checkout, where smlib/kernel/Makefile leaves it (smlib/kernel/out/)."
  (let ((name (glisp:smlib-name))
        (release-directory (format nil "geom-kernel/SMLib~a/" *release*))
        (named (uiop:getenv "GENDL_SMLIB_LIBRARY")))
    (flet ((in (home &optional (directory ""))
             (and home (probe-file (merge-pathnames name (merge-pathnames directory home))))))
      (or (and *library-path* (probe-file *library-path*))
          (and named (plusp (length named)) (probe-file named))
          (some #'in *library-directories*)
          (in glisp:*gdl-home* release-directory)
          (in glisp:*gdl-program-home* release-directory)
          (in glisp:*gendl-source-home* "smlib/kernel/out/")))))


(defparameter *debug?* nil)

(defparameter *correct-inside-out-solids?* t
  "Boolean.  When true, a brep that has just been sewn into one closed solid
and whose volume comes out negative is turned right side out
(correct-inside-out-brep, iw-methods.lisp).  The check costs one volume at
*inside-out-check-accuracy* for each sewn solid; nil goes without it.")

(defparameter *inside-out-check-accuracy* 1d-2
  "The relative accuracy the volume is asked for when only its sign is
wanted.")
(defparameter *iw-debug?* nil)

(defvar *smlib-geometry-kernel* nil
  "The SMLib kernel instance, set by (make-geometry-kernel :smlib) along with
surf:*geometry-kernel*.  SMLib's own helpers reach for this one, never the
global: an object may compute on SMLib while *geometry-kernel* is another
kernel, and the iw-context, arrays and copies it needs are SMLib's.")

;;
;; The kernel lock.  SMLib is not thread-safe: two threads inside it at
;; once -- two aserve workers each running a boolean in the one
;; IwContext -- take SIGSEGV on their first iteration.  Every generic
;; function with a method specialized on
;; geometry-kernel gets an :around method that holds this lock
;; (serialize-kernel-access, zzinit.lisp), and the finalizer thread
;; holds it around each native free.  It is recursive: kernel methods
;; call one another, and a slot demanded from inside one can run
;; another.
;;
(defparameter *smlib-lock* (bt:make-recursive-lock "smlib kernel lock"))

(defun make-weak-hash ()
  "A hash table whose keys (stacks addresses) do not keep their entries alive.
On the CFFI Lisps (SBCL, CCL, EGCL) trivial-garbage provides the weakness."
  #+(or allegro lispworks cmu)
  (make-hash-table #+allegro :weak-keys #+lispworks :weak-kind #+allegro t #+lispworks :key
                   #+cmu :weak-p #+cmu t)
  #-(or allegro lispworks cmu)
  (tg:make-weak-hash-table :weakness :key :test 'eql))

(defparameter *stacks-hash* (make-weak-hash))

;;
;; stacks address -> how many objects own it (2026-09-23).  A stacks
;; is shared many-to-one in places (every iso-curve of a surface,
;; both halves of a split surface, ...); clean-stacks freed it at the
;; FIRST owner's finalization and again at each of the others, and the
;; double N_EndNurbs corrupted the malloc heap under live curves --
;; the surface-path segfault under SMP.  Now
;; release-stacks frees it with the last owner.
;;
;; The key is the address as an integer (native-address, acl-compat.lisp),
;; never the pointer object: on SBCL two pointer objects to one stacks are
;; not EQL, and a table keyed by them would count each owner under an
;; entry of its own and free the stacks once for each (2026-12-05).
;;
(defparameter *stacks-owners* (make-hash-table :test #'eql))

(defvar *stacks-freed* 0
  "How many stacks release-stacks has freed in this process, each with its
last owner.  A test of the owner count looks for this variable and stands
aside where it is not defined.")


(defparameter *attribute-types-hash* 
    (let ((ht (make-hash-table))
	  (attribute-types (list :iw-ai-color 100   
				 :iw-ai-mark  101
				 :iw-ai-offsetmap 102
				 :iw-ai-generic 103
				 :iw-ai-unknown 104
				 :iw-ai-surfacemap 105
				 :iw-ai-tag 106
				 :iw-ai-fillet-edgemap 107
				 :iw-ai-fillet-vertmap 108
				 :iw-ai-fillet-regionmap 109
				 :iw-ai-fillet-edges 110
				 :iw-ai-all-fillet-edges 111
				 :iw-ai-mass-properties 201
				 :iw-ai-poly-errorbounds 301
				 :iw-ai-vertex-decimation-values 302
				 :iw-ai-quadric-vertex-values 303
				 :iw-ai-quadric-edge-values 304
				 :iw-ai-quadric-vertex-n-values 305
				 :iw-ai-poly-to-euvu 310
				 :iw-ai-mesh-attribute 311
				 :iw-ai-user-1  10000
				 :iw-ai-user-2  20000
				 :iw-ai-user-3  30000)))
      (mapc #'(lambda(key val) (setf (gethash key ht) val))
	    (plist-keys attribute-types) (plist-values attribute-types)) ht))


(defun attribute-type (key) (or (gethash key *attribute-types-hash*)
				(error "Attribute type %s not found.~%" key)))





