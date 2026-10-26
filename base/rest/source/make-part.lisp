;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defparameter *warn-on-invalid-toplevel-inputs?* t)

(defun make-part (&rest args)
  (apply #'make-object args))


;;
;; FLAG -- cache the computation of input-slots based on type, and
;; look up input-slots on subsequent calls. Then reactivate this
;; make-object.
;;

#+nil
(defun make-object (object-type &rest args)
  "GDL Object. Instantiates an object with specified initial values for input-slots.

:arguments (object-name \"Symbol. Should name a GDL object type.\"
            arguments \"spliced-in plist. A plist of keyword symbols and values for initial `input-slots`.\")"
  (let (*notify-cons*
        (keys (plist-keys args))
        (vals (plist-values args)))
    (let ((object (apply #'make-instance 
                         object-type 
                         :allow-other-keys t
                         (list :%name% (list (format nil "~a" object-type) nil t)
			       :%parent% (list nil nil t)))))
      (let ((input-slots 
	     (append (the-object object (message-list :category :required-input-slots))
		     (the-object object (message-list :category :optional-input-slots))
		     (the-object object (message-list :category :settable-optional-input-slots))
		     (the-object object (message-list :category :defaulted-input-slots))
		     (the-object object (message-list :category :settable-defaulted-input-slots)))))
	(mapc #'(lambda(key val)
		  (if (member key input-slots)
		      (setf (slot-value object (glisp:intern key :gdl-acc))
			    (list val nil t))
		      (when *warn-on-invalid-toplevel-inputs?*
			(warn "~&~%~s is not a defined input-slot for ~s. 
The argument ~s, and its value ~s, have been ignored
 [you may (setq *warn-on-invalid-toplevel-inputs?* nil) to suppress this warning).~%~%"
			      key object-type key val)))) keys vals))
      
      (setf (gdl-acc::%root% object) object
            (gdl-acc::%toplevel-inputs% object) args) object)))




(defun make-object (object-type &rest args)
  "GDL Object. Instantiates an object with specified initial values for input-slots.

:arguments (object-name \"Symbol. Should name a GDL object type.\"
            arguments \"spliced-in plist. A plist of keyword symbols and values for initial `input-slots`.\")

The work is done by kernel-make-object (base/macros/source/kernel.lisp),
chosen by the metaclass of the type: the classic kernel's method is below,
the MOP kernel's is in gendl-mop/, a format's makes a format instance."
  (apply #'kernel-make-object
         (if (typep object-type 'class) object-type (find-class object-type))
         args))


(defmethod kernel-make-object ((class t) &rest args)
  "The classic kernel's make-object: a make-instance with every input
given as a set value, the root and the toplevel inputs recorded, then
initialize-instance!."
  (let (*notify-cons*
        (keys (plist-keys args))
        (vals (plist-values args)))
    (let ((object (apply #'make-instance 
                         class
                         :allow-other-keys t ;; FLAG -- tell me again why we should allow other keys? 
                         (append (list :%name% (list (format nil "~a" (class-name class)) nil t)
                                       :%parent% (list nil nil t)
				       :%god-parents% (getf args :god-parents))
                                 (mapcan #'(lambda(key val)
					     (unless (eql key :god-parents)
                                               (list key (list val nil t))))
                                         keys vals)))))
      
      (setf (gdl-acc::%root% object) object
            (gdl-acc::%toplevel-inputs% object) args)

      (the-object object initialize-instance!) object)))



(defun make-object-internal (object-type &rest args)
  (let ((object (apply #'make-instance object-type :allow-other-keys t args)))
    (the-object object initialize-instance!) object))


(defun make-canonical-part (&rest args)
  (apply #'make-object args))

(defun make-self (object-type &rest args)
  (setf (symbol-value 'self) (apply #'make-object object-type args)))
 


