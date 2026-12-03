;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

(defparameter *these-features* (list :smlib))
(glisp:set-features *these-features*)

;; start-gendl! calls the initialize function of each loaded feature on
;; this list: here, the making of the kernel when its library is found
;; (initialize.lisp).  At the end of the list, after the systems below it.
(unless (member :smlib gdl::*features-to-initialize*)
  (setq gdl::*features-to-initialize*
        (append gdl::*features-to-initialize* (list :smlib))))


;;
;; Serialize entry to the kernel (2026-09-23; *smlib-lock* in
;; parameters.lisp says why).  Runs here, the last file loaded, and
;; again from initialize; idempotent, so a reload costs nothing.
;;

(defvar *serialized-generic-functions* (make-hash-table :test #'eq)
  "Generic function -> the argument positions already given a locking :around method.")

(defun kernel-specializer-positions (gf class)
  "The argument positions at which some primary method of GF specializes on CLASS."
  (remove-duplicates
   (loop for method in (generic-function-methods gf)
         when (null (method-qualifiers method))
           append (loop for specializer in (method-specializers method)
                        for position from 0
                        when (eq specializer class) collect position))))

(defun install-kernel-lock (gf position)
  "Add to GF an :around method, specialized on geometry-kernel at POSITION and
congruent with GF's lambda list, that runs the next method under *smlib-lock*,
after the pending native frees when the call is an outermost one."
  (let* ((lambda-list (generic-function-lambda-list gf))
         (required (loop for item in lambda-list
                         until (member item lambda-list-keywords) collect item))
         (n-optional (length (loop for item in (rest (member '&optional lambda-list))
                                   until (member item lambda-list-keywords) collect item)))
         (rest? (or (member '&rest lambda-list) (member '&key lambda-list)))
         (args (loop for nil in required collect (gensym "ARG")))
         (optionals (loop repeat n-optional collect (gensym "OPT")))
         (specialized (loop for arg in args for i from 0
                            collect (if (= i position) `(,arg geometry-kernel) arg))))
    (funcall
     (compile nil
              `(lambda ()
                 (defmethod ,(generic-function-name gf) :around
                     (,@specialized
                      ,@(when optionals `(&optional ,@optionals))
                      ,@(when rest? '(&rest rest)))
                   (declare (ignorable ,@args ,@optionals ,@(when rest? '(rest))))
                   ;; At the outermost entry, with the lock held and no
                   ;; kernel call of any thread under way, do the native
                   ;; frees that finalizers have noted (acl-compat.lisp).
                   (with-smlib-lock
                     (if *in-kernel?*
                         (call-next-method)
                         (progn (free-pending-natives)
                                (let ((*in-kernel?* t)) (call-next-method)))))))))))

(defun serialize-kernel-access ()
  "Give every generic function with a method specialized on geometry-kernel an
:around method holding *smlib-lock*, once per specialized position.  Returns
the number of methods installed this time."
  (let ((class (find-class 'geometry-kernel)) (count 0))
    (dolist (gf (specializer-direct-generic-functions class) count)
      (dolist (position (kernel-specializer-positions gf class))
        (unless (member position (gethash gf *serialized-generic-functions*))
          (install-kernel-lock gf position)
          (push position (gethash gf *serialized-generic-functions*))
          (incf count))))))

;; EGCL's MOP (closer-mop's egcl arm) has no specializer-direct-generic-functions
;; yet: the lock cannot be installed there, and kernel entry is unserialized.
;; The bare name: package.lisp imports it from mop on Allegro and c2mop
;; elsewhere, and a c2mop: prefix does not even READ on Allegro.
(if (fboundp 'specializer-direct-generic-functions)
    (serialize-kernel-access)
    (warn "SMLib: this Lisp's MOP cannot enumerate the kernel's generic functions; kernel entry is NOT serialized across threads."))

