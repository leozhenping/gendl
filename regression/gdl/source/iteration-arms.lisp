;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; glisp:iterating holds one iteration written two ways, with loop and
;;; with iterate, for a site whose writer chose to write both.
;;; glisp:*iteration-arms* says which is compiled (:both by default) and,
;;; in code compiled with both, glisp:*iteration-style* which one runs.
;;; glisp:both-iteration-styles is the test of a site: it evaluates a form
;;; under each style and signals when the values differ, or when the two
;;; styles did not both run the site (a slot cached before is handed back
;;; without running either arm).
;;;
;;; The sites here are inside compiled define-object bodies: a computed
;;; slot, a child's input using the-child, and a function.  Two more have
;;; arms that differ on purpose.  This file is compiled with both arms.

(define-object iteration-arms-kid (base-object)
  :input-slots ((n 0)))

(define-object iteration-arms-probe (base-object)
  :input-slots ((count 4))
  :computed-slots
  ((squares (glisp:iterating
              :loop    (loop for i from 0 below (the count) collect (* i i))
              :iterate (iter:iter (iter:for i from 0 below (the count))
                                  (iter:collect (* i i)))))
   (planted (glisp:iterating
              :loop    (loop for i from 0 below (the count) collect i)
              :iterate (iter:iter (iter:for i from 0 below (the count))
                                  (iter:collect (* 10 i))))))
  :objects
  ((kids :type 'iteration-arms-kid
         :sequence (:size (the count))
         :n (glisp:iterating
              :loop    (loop for j from 0 to (the-child index) sum j)
              :iterate (iter:iter (iter:for j from 0 to (the-child index))
                                  (iter:sum j)))))
  :functions
  ((scaled (factor)
           (glisp:iterating
             :loop    (loop for i from 0 below (the count)
                            collect (* factor (the (kids i) n)))
             :iterate (iter:iter (iter:for i from 0 below (the count))
                                 (iter:collect (* factor (the (kids i) n))))))
   (planted-function ()
                     (glisp:iterating
                       :loop    (loop for i from 0 below (the count) collect i)
                       :iterate (iter:iter (iter:for i from 0 below (the count))
                                           (iter:collect (* 10 i)))))))

(defmacro iteration-arms-verdict (&body body)
  "What both-iteration-styles did in BODY: :agreed, :differ or :untested."
  `(handler-case (progn ,@body :agreed)
     (glisp:iteration-styles-differ () :differ)
     (glisp:iteration-styles-untested () :untested)))

(defun iteration-arms-cases ()
  (flet ((fresh () (make-object 'iteration-arms-probe))
         (kids-n (probe) (mapsend (list-elements (the-object probe kids)) :n)))
    (list
     ;; each style gives the same answers at the three real sites
     :by-loop (let ((glisp:*iteration-style* :loop) (probe (fresh)))
                (list (the-object probe squares) (kids-n probe) (the-object probe (scaled 2))))
     :by-iterate (let ((glisp:*iteration-style* :iterate) (probe (fresh)))
                   (list (the-object probe squares) (kids-n probe) (the-object probe (scaled 2))))
     ;; the helper, on forms that make what they read: values and sites run
     :slot (multiple-value-list (glisp:both-iteration-styles (the-object (fresh) squares)))
     :child-input (multiple-value-list (glisp:both-iteration-styles (kids-n (fresh))))
     :function (multiple-value-list (glisp:both-iteration-styles (the-object (fresh) (scaled 2))))
     ;; arms that differ are caught, in a slot and in a function
     :planted-slot (iteration-arms-verdict
                     (glisp:both-iteration-styles (the-object (fresh) planted)))
     :planted-function (let ((probe (fresh)))
                         (iteration-arms-verdict
                           (glisp:both-iteration-styles (the-object probe planted-function))))
     ;; one object, its slot cached by the first style: not taken for agreement
     :planted-slot-one-object (let ((probe (fresh)))
                                (iteration-arms-verdict
                                  (glisp:both-iteration-styles (the-object probe planted))))
     ;; a slot that had already answered before the helper was called
     :slot-cached-before (let ((probe (fresh)))
                           (the-object probe squares)
                           (iteration-arms-verdict
                             (glisp:both-iteration-styles (the-object probe squares))))
     ;; a form with no paired site in it
     :no-site (iteration-arms-verdict (glisp:both-iteration-styles (+ 1 2)))
     ;; a set recomputes under whichever style is current
     :after-set (let ((probe (fresh)))
                  (the-object probe squares)
                  (the-object probe (set-slot! :count 3))
                  (let ((glisp:*iteration-style* :iterate)) (the-object probe squares)))
     ;; the compile-time choice: one arm alone, or both
     :expands-to-loop-arm (let ((glisp:*iteration-arms* :loop))
                            (equal (macroexpand-1 '(glisp:iterating :loop (list :a) :iterate (list :b)))
                                   '(list :a)))
     :expands-to-iterate-arm (let ((glisp:*iteration-arms* :iterate))
                               (equal (macroexpand-1 '(glisp:iterating :loop (list :a) :iterate (list :b)))
                                      '(list :b)))
     ;; a form with one arm is refused: a site written one way needs none of this
     :one-arm (handler-case (progn (macroexpand-1 '(glisp:iterating :loop (list :a))) :taken)
                (error () :refused)))))

(define-object iteration-arms ()
  :computed-slots
  ((regression-test-data (iteration-arms-cases))))

(register-test-definition 'iteration-arms)
