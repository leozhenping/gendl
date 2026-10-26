;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

;;;
;;; The kernel switch (2026-10-12).
;;;
;;; Gendl has two object kernels that read the same define-object
;;; source.  The CLASSIC kernel is the rest of base/: define-object
;;; expands into a defclass of metaclass gdl-class and a method per
;;; message on the generic functions gdl-slots::NAME and
;;; gdl-inputs::NAME.  The MOP kernel, system :gendl-mop, holds a
;;; definition as first-class metaobjects (its message specs are the
;;; class's direct slot definitions) and installs it at load time with
;;; ensure-object; gendl-mop/README.md is its reference.
;;;
;;; *kernel* says which one the four DEFINING macros expand for:
;;; define-object, define-object-amendment, define-format and
;;; define-lens.  Each kernel registers an expander per operator here
;;; (register-kernel); the classic kernel's are at the end of this
;;; file, the MOP kernel's in gendl-mop/source/.  The REFERENCE macros
;;; (the, the-object, the-child, write-the, write-env, format-slot ...)
;;; do not consult the switch: a MOP object answers the classic generic
;;; functions through bridge methods the MOP kernel installs as it
;;; defines each message (gendl-mop/source/bridge.lisp), so code
;;; compiled under either kernel reaches objects of either, and the
;;; sluice, the lenses and the REPL need no second spelling.
;;;
;;; Three ways to choose, from coarse to fine:
;;;
;;;   - an image: the environment variable GENDL_KERNEL (classic, mop
;;;     or dynamic), read by gdl:initialize into *kernel*;
;;;   - a session, a file or a system: bind or set *kernel* around the
;;;     compile or load, e.g. (let ((gdl:*kernel* :mop)) (load "app.lisp"));
;;;   - one definition: the :kernel clause, (define-object foo (bar)
;;;     :kernel :mop ...), which wins over *kernel*.
;;;
;;; The switch is read at MACROEXPANSION time, so a compiled file is
;;; bound to the kernel it was compiled under -- except under :dynamic,
;;; where the expansion is a call that reads *kernel* again when the
;;; fasl is LOADED and then runs the chosen kernel's expansion (the
;;; classic one through the compiler).  That is the run-time switch: a
;;; fasl compiled :dynamic serves either kernel, chosen by whoever
;;; loads it; :dynamic at load time means :classic.
;;;

(defvar *kernel* :classic
  "Keyword. Which object kernel the defining macros (define-object,
define-object-amendment, define-format, define-lens) expand for:
:classic, the default; :mop, the metaobject kernel (system :gendl-mop);
or :dynamic, an expansion that reads this variable again when it is
loaded and takes that kernel then (:dynamic at that point means
:classic).  Read at macroexpansion time, so a compiled file is bound to
the kernel it was compiled under unless it was compiled :dynamic.  A
single definition may name its kernel with a :kernel clause instead.")

(defvar *kernel-expanders* (make-hash-table :test 'equal)
  "(kernel . operator) -> a function of (name mixins spec-plist origin)
returning the form the defining macro OPERATOR expands to under KERNEL.")

(defparameter *kernel-operators* '(:define-object :define-object-amendment :define-format :define-lens)
  "The defining macros a kernel provides expanders for.")

(defun register-kernel (kernel &rest expanders)
  "Register the defining-macro expanders of KERNEL (a keyword), given as
a plist from operator -- :define-object, :define-object-amendment,
:define-format, :define-lens -- to a function of (name mixins spec-plist
origin) that returns the macro's expansion.  ORIGIN is the file being
compiled or loaded, or :toplevel.  May be called more than once for a
kernel; later registrations add to or replace earlier ones."
  (loop for (operator function) on expanders by #'cddr
        do (unless (member operator *kernel-operators*)
             (error "~s is not a kernel operator; the operators are ~s" operator *kernel-operators*))
           (setf (gethash (cons kernel operator) *kernel-expanders*) function))
  kernel)

(defun kernel-loaded-p (kernel)
  "Has KERNEL registered its define-object expander?"
  (and (gethash (cons kernel :define-object) *kernel-expanders*) t))

(defun kernel-expander (kernel operator)
  (or (gethash (cons kernel operator) *kernel-expanders*)
      (error "No ~s kernel provides ~s~:[~;; (ql:quickload :gendl-mop) loads the MOP kernel~].  Loaded kernels: ~s"
             kernel operator (eq kernel :mop)
             (let (kernels)
               (maphash #'(lambda (key value) (declare (ignore value)) (pushnew (car key) kernels))
                        *kernel-expanders*)
               kernels))))

(defun kernel-clause (spec-plist)
  "The kernel a definition's own :kernel clause names (nil when none),
and SPEC-PLIST without that clause."
  (let ((kernel (getf spec-plist :kernel)))
    (values kernel (if kernel (remove-plist-key spec-plist :kernel) spec-plist))))

(defun resolved-kernel (&optional (kernel *kernel*))
  "KERNEL with :dynamic read as :classic: the kernel a deferred
definition takes when it is loaded."
  (if (eq kernel :dynamic) :classic kernel))

(defun definition-origin ()
  "Where the definition being expanded comes from: the file being
compiled, else the file being loaded, else :toplevel."
  (or *compile-file-truename* *load-truename* :toplevel))

(defun kernel-expansion (operator name mixins spec-plist origin &optional kernel)
  "The form the defining macro OPERATOR expands to for NAME: the
expander of KERNEL (default *kernel*) applied, or, under :dynamic, a
form that applies the expander of whatever kernel is in force when it
is loaded."
  (let ((kernel (or kernel *kernel*)))
    (case kernel
      (:dynamic `(define-dynamically ,operator ',name ',mixins ',spec-plist ',origin))
      (t (funcall (kernel-expander kernel operator) name mixins spec-plist origin)))))

(defun define-dynamically (operator name mixins spec-plist origin)
  "The load-time half of a :dynamic expansion: expand OPERATOR NAME
under the kernel *kernel* names now (:classic when it is still
:dynamic), compile that expansion and run it.  Returns what the
expansion returns (the class, for a define-object)."
  (let ((*kernel* (resolved-kernel)))
    (funcall (compile nil `(lambda () ,(kernel-expansion operator name mixins spec-plist origin))))))

(defun set-kernel-from-environment ()
  "Set *kernel* from the environment variable GENDL_KERNEL -- classic,
mop or dynamic -- when it is set; called by gdl:initialize.  A value
naming a kernel that is not loaded, or no kernel at all, is refused
with a warning and *kernel* is left as it was."
  (let ((value (uiop:getenv "GENDL_KERNEL")))
    (when (and value (plusp (length value)))
      (let ((kernel (intern (string-upcase value) :keyword)))
        (cond ((not (member kernel '(:classic :mop :dynamic)))
               (warn "GENDL_KERNEL=~a names no kernel (classic, mop or dynamic); *kernel* stays ~s." value *kernel*))
              ((and (eq kernel :mop) (not (kernel-loaded-p :mop)))
               (warn "GENDL_KERNEL=mop, but the gendl-mop system is not in this image; *kernel* stays ~s." *kernel*))
              (t (setq *kernel* kernel)))))))

;;;
;;; What make-object and the aggregate macros ask of a kernel at run
;;; time, by the class of the object in hand rather than by *kernel*.
;;;

(defgeneric kernel-make-object (class &rest inputs)
  (:documentation "The work of make-object for CLASS (a class
metaobject) with INPUTS, the keyword/value pairs make-object was given.
The classic kernel's method, on gdl-class and as the default, is in
rest/source/make-part.lisp; the method for gdl-format-class makes a
format instance, which is what with-format needs; the MOP kernel adds
a method on its metaclass."))

(defmethod kernel-make-object ((class gdl-format-class) &rest inputs)
  (apply #'make-instance class inputs))

(defgeneric kernel-aggregate-p (object)
  (:documentation "Is OBJECT a sequence aggregate (the value of an
:objects message with :sequence), of whichever kernel?  list-elements
and its kin ask, to choose between list-elements and children.  The
classic answer, in rest/source/aggregate.lisp, is (typep object
'quantification); the MOP kernel adds its own."))

;;;
;;; The classic kernel's expanders: the macros as they stood before the
;;; switch, renamed %define-object% and friends.
;;;

(register-kernel :classic
                 :define-object
                 #'(lambda (name mixins spec-plist origin)
                     (declare (ignore origin))
                     `(%define-object% ,name ,mixins ,@(merge-common-keys spec-plist)))
                 :define-object-amendment
                 #'(lambda (name mixins spec-plist origin)
                     (declare (ignore origin))
                     `(%define-object-amendment% ,name ,mixins ,@(merge-common-keys spec-plist)))
                 :define-format
                 #'(lambda (name mixins spec-plist origin)
                     (declare (ignore origin))
                     `(%define-format% ,name ,mixins ,@spec-plist))
                 :define-lens
                 #'(lambda (format-and-object mixins spec-plist origin)
                     (declare (ignore origin))
                     `(%define-lens% ,format-and-object ,mixins ,@spec-plist)))
