;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)


(defclass gdl-class (standard-class)
  ((messages :accessor messages :initform nil)
   (gdl-documentation :accessor gdl-documentation :initform nil)
   (required-input-slots :accessor required-input-slots :initform nil)
   (optional-input-slots :accessor optional-input-slots :initform nil)
   (defaulted-input-slots :accessor defaulted-input-slots :initform nil)
   (computed-slots :accessor computed-slots :initform nil)
   (query-slots :accessor query-slots :initform nil)
   (settable-computed-slots :accessor settable-computed-slots :initform nil)
   (uncached-computed-slots :accessor uncached-computed-slots :initform nil)
   (settable-optional-input-slots :accessor settable-optional-input-slots :initform nil)
   (settable-defaulted-input-slots :accessor settable-defaulted-input-slots :initform nil)
   (functions :accessor functions :initform nil)
   (methods :accessor methods :initform nil)
   (cached-functions :accessor cached-functions :initform nil)
   (cached-methods :accessor cached-methods :initform nil)
   (objects :accessor objects :initform nil)
   (objects-cache :accessor objects-cache :initform nil)
   (quantified-objects :accessor quantified-objects :initform nil)
   (hidden-objects :accessor hidden-objects :initform nil)
   (hidden-objects-cache :accessor hidden-objects-cache :initform nil)
   (quantified-hidden-objects :accessor quantified-hidden-objects :initform nil)
   (trickle-down-slots :accessor trickle-down-slots :initform nil)
   ;;(trickle-down-effective :accessor trickle-down-effective :initform nil)
   (trickle-down-cache :accessor trickle-down-cache :initform nil)
   (settable-slots :accessor settable-slots :initform nil)
   (settable-cache :accessor settable-cache :initform nil)
   (settable-table :accessor settable-table :initform nil
                   :documentation "The hash table of this class's settable messages, as %settable-slots% answers it; built once, cleared with the other caches.")
   (message-documentation :accessor message-documentation :initform nil)
   
   (message-source :accessor message-source :initform nil)
   (message-source-copy :accessor message-source-copy :initform nil)
   (message-source-changed :accessor message-source-changed :initform nil)
   
   (format-functions :accessor format-functions :initform nil)
   
   (child-inputs :accessor child-inputs :initform nil)
   
   ))



(defclass gdl-format-class (standard-class)
  ((gdl-documentation :accessor gdl-documentation :initform nil)
   (format-functions :accessor format-functions :initform nil)
   (output-functions :accessor output-functions :initform (make-hash-table))
   (view-documentation :accessor view-documentation :initform (make-hash-table))))


(defclass gdl-skin-class (standard-class) ())

(defmethod glisp:validate-superclass  ((class gdl-class) (superclass standard-class)) t)
(defmethod glisp:validate-superclass  ((class gdl-format-class) (superclass standard-class)) t)
(defmethod glisp:validate-superclass  ((class gdl-skin-class) (superclass standard-class)) t)

;; Clasp 3.0.1's REINITIALIZE-INSTANCE :AFTER on a class finalizes it at
;; once, even while a superclass is still forward-referenced (ECL's
;; finalizes only when none is), so redefining an object whose superclass
;; is defined later -- gwl's form-elements before its ajax files -- fails
;; with "Cannot compute class precedence list for forward-referenced
;; class".  On Clasp, a Gendl class waits for its ancestors instead, and is
;; finalized as usual once they exist.
#+clasp
(progn
  (defun forward-referenced-ancestor-p (class)
    (some (lambda (super)
            (or (typep super 'clos:forward-referenced-class)
                (forward-referenced-ancestor-p super)))
          (clos:class-direct-superclasses class)))
  (defmethod clos:finalize-inheritance :around ((class gdl-class))
    (unless (forward-referenced-ancestor-p class) (call-next-method)))
  (defmethod clos:finalize-inheritance :around ((class gdl-format-class))
    (unless (forward-referenced-ancestor-p class) (call-next-method)))
  (defmethod clos:finalize-inheritance :around ((class gdl-skin-class))
    (unless (forward-referenced-ancestor-p class) (call-next-method))))


(defmethod clear-caches ((class gdl-class))
  (setf (trickle-down-cache class) nil
	(settable-cache class) nil
	(settable-table class) nil
	(objects-cache class) nil
	(hidden-objects-cache class) nil))

(defun class-settable-messages (class)
  "The messages CLASS itself declares that may be set: its :settable
slots, and every input slot -- required, optional and defaulting --
whether or not declared :settable (the MAP's rule, since 2026-10-29;
before, only :settable slots and required inputs were)."
  (append (settable-slots class)
          (required-input-slots class)
          (optional-input-slots class)
          (defaulted-input-slots class)))


;; Every gdl-class instance made so far, so that clearing their caches
;; (clear-metaclass-caches, after each define-object) walks the classes and
;; not every symbol of every package (2026-10-21).  A class stays here once
;; made, as (find-class name) keeps it anyway; one left behind by
;; (setf (find-class name) nil) only has its empty caches cleared again.
(defvar *gdl-classes* (make-hash-table :test #'eq)
  "gdl-class instance -> t, every one initialized so far.")

(defmethod initialize-instance :after ((class gdl-class) &rest initargs)
  (declare (ignore initargs))
  (setf (gethash class *gdl-classes*) t))
  
  


(defun %install-standard-documentation (class-name)
  "Copy this class's gdl metaclass documentation into standard CL
documentation locations: (documentation class t) gets the :description
from the object-level documentation plist (which also serves
(documentation name 'type)), and each locally-documented message's
method specialized on this class gets the message docstring.  Purely
additive -- never clobbers anything with nil -- and harmless to call
repeatedly.  Called from the tail of the define-object expansion so
standard tools (describe, Declt, SLIME) see gdl documentation."
  (let ((class (find-class class-name nil)))
    (when (typep class 'gdl-class)
      (let* ((plist (gdl-documentation class))
             (description (and (consp plist) (getf plist :description))))
        (when (stringp description)
          (setf (documentation class t) description)))
      (let ((ht (message-documentation class)))
        (when (hash-table-p ht)
          (maphash
           #'(lambda (message doc)
               (when (stringp doc)
                 (let ((gf-sym (find-symbol (symbol-name message) :gdl-slots)))
                   (when (and gf-sym (fboundp gf-sym))
                     (let ((gf (symbol-function gf-sym)))
                       (when (typep gf 'generic-function)
                         (dolist (method (glisp:generic-function-methods gf))
                           (when (member class (glisp:gl-method-specializers method))
                             (setf (documentation method t) doc)))))))))
           ht))))
    class-name))
