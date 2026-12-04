;;;;  -*- Coding: utf-8-unix -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; describe_object, gendl_messages and gendl_check read a type's messages
;; from the gdl-class metaclass tables, without making an object.  A type
;; of the MOP kernel is no gdl-class (its class is a gendl-mop:gmop-class)
;; and keeps no such tables, so for it they ask a prototype object.  When
;; they asked only the tables, such a type described as its bare name and
;; listed no messages.
;;
;; The probe is defined when the test runs, so that this file compiles
;; where the MOP kernel is not loaded; there every case answers as below
;; unasked.  :messages is the number gendl_messages lists for the probe:
;; its own two and the 37 of the MOP kernel's base object.  It changes
;; when that base object gains or loses a message, and the seed with it.
;;

(defun describe-mop-kernel-cases ()
  (if (not (gdl::kernel-loaded-p :mop))
      (list :type-known t :inputs-described t :computed-described t
            :own-rows-documented t :messages 39)
      (progn
        (eval '(define-object describe-mop-kernel-probe ()
                :kernel :mop
                :input-slots (("Number. The a." a 1))
                :computed-slots (("Number. Twice a." b (* 2 (the a))))))
        (let ((text (string-downcase
                     (gendl-lisply:describe-object-type "describe-mop-kernel-probe"
                                                        :package :gwl-lift-tests)))
              (rows (gendl-lisply:gendl-messages :type "describe-mop-kernel-probe"
                                                 :package :gwl-lift-tests)))
          (flet ((has (word) (and (search word text) t))
                 (row (name) (find name rows :key #'(lambda (row) (getf row :name)) :test #'string-equal)))
            (list :type-known (and (gendl-lisply::%gendl-type-p 'describe-mop-kernel-probe) t)
                  :inputs-described (and (has "optional inputs:") (has "- a -- number. the a."))
                  :computed-described (has "- b -- number. twice a.")
                  :own-rows-documented
                  (and (equal (getf (row "a") :documentation) "Number. The a.")
                       (equal (getf (row "b") :documentation) "Number. Twice a.")
                       (equal (getf (row "a") :defined-in) "describe-mop-kernel-probe"))
                  :messages (length rows)))))))

(define-object describe-mop-kernel (base-object)
  :computed-slots
  ((regression-test-data (describe-mop-kernel-cases))))

(register-test-definition 'describe-mop-kernel)
