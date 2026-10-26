;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; define-object-amendment merges into the class as it stands when the
;;; amendment LOADS (base/macros/source/define-object-amendment.lisp,
;;; 2026-10-26).  Before, the merged message lists and the slots of the
;;; amendment's defclass were fixed when it was compiled, so a fasl
;;; compiled against an older state of the class put that state back:
;;; a slot its define-object had gained since, or one another amendment
;;; compiled separately had added, was dropped with its accessor.
;;;
;;; A compiled fasl holds the macro's expansion, so each scene takes an
;;; amendment's expansion first, changes the class, and only then
;;; evaluates the expansion it took -- what loading that stale fasl does.

(defun amendment-load-order-values (type messages)
  "Each message's value on a fresh TYPE, or :missing where it fails."
  (let ((object (make-object type)))
    (mapcar #'(lambda (message)
                (list message
                      (handler-case (the-object object (evaluate message))
                        (error () :missing))))
            messages)))

(defun amendment-load-order-results ()
  ;; A stale amendment: compiled when the class had only x, loaded after
  ;; its define-object gained z.
  (eval '(define-object alo-target () :computed-slots ((x 1))))
  (let ((stale (macroexpand '(define-object-amendment alo-target ()
                              :computed-slots ((y 2))))))
    (eval '(define-object alo-target () :computed-slots ((x 1) (z 3))))
    (eval stale))
  ;; Two amendments of one class, the second compiled before the first
  ;; was loaded.
  (eval '(define-object alo-pair () :computed-slots ((b 1))))
  (let ((second (macroexpand '(define-object-amendment alo-pair ()
                               :computed-slots ((q 3))))))
    (eval '(define-object-amendment alo-pair () :computed-slots ((p 2))))
    (eval second))
  (list :stale-amendment (amendment-load-order-values 'alo-target '(:x :z :y))
        :separate-amendments (amendment-load-order-values 'alo-pair '(:b :p :q))))

(define-object amendment-load-order ()
  :computed-slots
  ((regression-test-data (amendment-load-order-results))))

(register-test-definition 'amendment-load-order)
