;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Linearization is a MOP hook, so the choice Rideau argues for (C3:
;;;; local order + extended precedence + monotonicity) is one special
;;;; variable away from CLOS's own.  Written from the published
;;;; description of C3 (merge of the parents' lists and the parent
;;;; list, taking the first head that is in no tail).

(in-package :gendl-mop)

(defvar *linearization* :clos
  ":clos uses the standard CLOS class precedence algorithm, as the
classic kernel does; :c3 uses C3.  Takes effect at the next finalization of a
gmop-class; bind it before defining the classes it should govern.")

(defun c3-merge (lists)
  (let ((lists (remove nil lists))
        (result nil))
    (loop
      (when (null lists) (return (nreverse result)))
      (let ((head (first (find-if (lambda (candidate)
                                    (notany (lambda (l) (member candidate (rest l))) lists))
                                  lists :key #'first))))
        (unless head
          (error "C3 linearization: inconsistent precedence among ~s" lists))
        (push head result)
        (setf lists (remove nil (mapcar (lambda (l) (if (eq (first l) head) (rest l) l))
                                        lists)))))))

(defun c3-precedence-list (class)
  (let ((parents (class-direct-superclasses class)))
    (cons class (c3-merge (append (mapcar (lambda (p)
                                            (cond ((typep p 'gmop-class)
                                                   (c3-precedence-list p))
                                                  (t
                                                   ;; Allegro leaves standard-object unfinalized until asked
                                                   (unless (class-finalized-p p) (finalize-inheritance p))
                                                   (class-precedence-list p))))
                                          parents)
                                  (list (copy-list parents)))))))

(defmethod compute-class-precedence-list ((class gmop-class))
  (ecase *linearization*
    (:clos (call-next-method))
    (:c3 (c3-precedence-list class))))
