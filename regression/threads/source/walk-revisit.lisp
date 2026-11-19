;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A set invalidates its dependants in one walk, and the walk keeps a
;;; list of the slots it has done so as to visit each once.  Under
;;; structural thread safety other threads read beside the walk.  One of
;;; them may start to recompute a slot the walk has just invalidated and
;;; read, for it, a slot the walk has not reached yet: an old value.  When
;;; the walk reaches that slot it finds the edge back to the slot being
;;; recomputed.  Until 2026-11-19 it skipped that edge, the slot being on
;;; its list, and the slot was then published from an old value with
;;; nothing left to invalidate it: a sum over 1,000 children, read by four
;;; threads during 300 sets, ended stale about one run in six on CCL.
;;;
;;; The test is exact and uses no threads.  It makes the walk's first
;;; visit to a slot, puts the slot's cell in each state another thread, or
;;; this one, can have left it in by the time the walk meets the slot
;;; again, makes the second visit, and reports what the cell then holds.
;;; Before the change the first two cases answered :left.

(define-object walk-revisit-probe ()
  :input-slots ((state 1))
  :computed-slots ((total (* 2 (the state)))))


(defun walk-revisit-case (occupy)
  "Keyword.  Demands the probe's total, makes a walk's first visit to it,
calls OCCUPY on the slot's value cell, makes the walk's second visit, and
answers what the cell holds: :invalidated, :claimed (a computing marker)
or :value."
  (let* ((probe (make-object 'walk-revisit-probe))
         (slot 'gdl-acc::total))
    (the-object probe total)
    (let ((cell (slot-value probe slot))
          (gdl::*unbound-slots* (glisp:make-sans-value-equalp-hash-table)))
      (glisp:with-recursive-lock-held (gdl::*structural-binding-lock*)
        (gdl::%unbind-dependent-slots--structural% probe slot)
        (funcall occupy cell)
        (gdl::%unbind-dependent-slots--structural% probe slot))
      (let ((occupant (car cell)))
        (cond ((eq occupant 'gdl-rule::%unbound%) :invalidated)
              ((gdl::%computing-marker%-p occupant) :claimed)
              (t :value))))))


(defun walk-revisit-cases ()
  "Plist of the five cases, each with what the cell holds after the
walk's second visit."
  (list
   ;; Another thread has begun to recompute the slot: its claim is taken,
   ;; so that its publish fails and it computes again.
   :claimed-by-another
   (walk-revisit-case
    #'(lambda (cell)
        (setf (car cell) (gdl::%make-computing-marker% :another-thread))))
   ;; Another thread has recomputed the slot and published: the value is
   ;; invalidated again.
   :published-by-another
   (walk-revisit-case
    #'(lambda (cell)
        (setf (cdr cell) (list nil)
              (car cell) 99)))
   ;; Nobody has touched it: it stays invalidated.
   :untouched
   (walk-revisit-case #'(lambda (cell) (declare (ignore cell)) nil))
   ;; This thread itself is computing it, further up its own stack: the
   ;; claim is left alone, as on a first visit.
   :claimed-by-this-thread
   (walk-revisit-case
    #'(lambda (cell)
        (setf (car cell) (gdl::%make-computing-marker% (glisp:current-thread)))))
   ;; It has been set by hand: a set slot keeps its value through a walk.
   :set-by-hand
   (walk-revisit-case
    #'(lambda (cell)
        (setf (cdr cell) (list nil t)
              (car cell) 7)))))


(define-object walk-revisit ()
  :computed-slots
  ((regression-test-data (walk-revisit-cases))))

(register-test-definition 'walk-revisit)
