;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A set invalidates everything that depends on the slot in one walk.
;;; A time limit (glisp:with-deadline) interrupts its thread wherever the
;;; thread is; until 2026-11-20 that could be part-way through a walk,
;;; and the dependants the walk had not reached yet stayed bound to
;;; values worked out from the old setting, with nothing left to reach
;;; them.  A walk, and the set that ends it, now run with interrupts
;;; deferred: the limit lands when they are done.
;;;
;;; The test sets one slot that every child of a wide tree depends on,
;;; under a time limit that is a fraction of the time one such set takes,
;;; so that it lands inside the walk, several times over with different
;;; fractions; after each set, cut short or not, every child must be in
;;; step with whatever the slot now holds.

(define-object set-under-deadline-kid ()
  :computed-slots ((total (+ (the parent s) (the index)))))

(define-object set-under-deadline-tree ()
  :input-slots ((size 20000))
  :computed-slots ((s 0 :settable))
  :objects ((kids :type 'set-under-deadline-kid
                  :sequence (:size (the size)))))

(defun set-under-deadline-cases (&key (kids 20000) (rounds 10))
  "Plist: rounds made; children; and, summed over the rounds, children
whose total was not in step with the slot after the set."
  (let* ((gdl::*notify-cons* nil)       ; the caller is a computed slot
         (tree (make-object 'set-under-deadline-tree :size kids))
         (out-of-step 0)
         (unlimited 0))
    (flet ((bind-all ()
             ;; every child bound to the present setting
             (dotimes (n kids) (the-object tree (kids n) total))))
      ;; How long one set takes with no limit on it: the limits are
      ;; fractions of that, so that they land inside the walk.
      (bind-all)
      (let ((start (get-internal-real-time)))
        (the-object tree (set-slot! :s -1))
        (setq unlimited (/ (- (get-internal-real-time) start)
                           (float internal-time-units-per-second))))
      (dotimes (round rounds)
        (bind-all)
        (handler-case
            (glisp:with-deadline ((max 0.001 (* unlimited (/ (1+ (mod round 5)) 6))))
              (the-object tree (set-slot! :s (1+ round))))
          (bt2:timeout () nil))
        (let ((s (the-object tree s)))
          (dotimes (n kids)
            (unless (eql (the-object tree (kids n) total) (+ s n))
              (incf out-of-step))))))
    (list :rounds rounds :children kids :children-out-of-step out-of-step)))


(define-object set-under-deadline ()
  :computed-slots
  ((regression-test-data (set-under-deadline-cases))))

(register-test-definition 'set-under-deadline)
