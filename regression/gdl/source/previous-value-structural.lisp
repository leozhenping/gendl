;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; With *remember-previous-slot-values?* (or an object's
;;; remember-children?), a sequence that is resized keeps the members it
;;; had, and a child whose type changes is the same object re-classed.
;;; Both come from previous-value, asked from inside the slot's own
;;; computation.  Under structural thread safety the slot's cell then
;;; holds that computation's marker, and until 2026-11-20 previous-value
;;; answered nil there: the resized sequence started from new members
;;; and the child was made anew, with whatever had been set on them
;;; lost.
;;;
;;; The test sets a slot on a member and on a child, resizes the
;;; sequence and changes the child's type, and reports whether the same
;;; objects came back with what was set on them.

(define-object previous-value-kid ()
  :input-slots ((note 0 :settable)))

(define-object previous-value-other-kid (previous-value-kid))

(define-object previous-value-tree ()
  :input-slots ((n 3 :settable)
                (kind 'previous-value-kid :settable))
  :objects ((kids :type 'previous-value-kid
                  :sequence (:size (the n)))
            (part :type (the kind))))

(defun previous-value-cases ()
  "Plist: whether member 0 and the child are the same objects after the
resize and the change of type, the notes they then answer, and the
sequence's new size."
  (let ((gdl::*notify-cons* nil)        ; the caller is a computed slot
        (*remember-previous-slot-values?* t))
    (let* ((tree (make-object 'previous-value-tree))
           (member (the-object tree (kids 0)))
           (part (the-object tree part)))
      (the-object member (set-slot! :note 7))
      (the-object part (set-slot! :note 9))
      (the-object tree (set-slot! :n 5))
      (the-object tree (set-slot! :kind 'previous-value-other-kid))
      (let ((member-after (the-object tree (kids 0)))
            (part-after (the-object tree part)))
        (list :member-kept (eq member member-after)
              :member-note (the-object member-after note)
              :part-kept (eq part part-after)
              :part-reclassed (typep part-after 'previous-value-other-kid)
              :size (length (the-object tree kids list-elements)))))))


(define-object previous-value-structural ()
  :computed-slots
  ((regression-test-data (previous-value-cases))))

(register-test-definition 'previous-value-structural)
