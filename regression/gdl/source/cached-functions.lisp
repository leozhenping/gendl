;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Cached functions: (name :cached (lambda-list) body) under :functions,
;;; and the :cached-equal, :cached-eql, :cached-eq and :cached-= variants
;;; (base/expanders/source/functions.lisp).  The body runs once per
;;; distinct key -- the whole argument list under :cached (equalp) and
;;; :cached-equal, the first argument alone under the eql, eq and =
;;; variants -- and the table lives in the message's slot, demanded
;;; like a computed slot: whatever the body reads is recorded against
;;; the message, a change to it empties the table, and whatever called
;;; the function is invalidated with it, on a cache hit as on a miss.
;;;
;;; Each check counts evaluations of the bodies.  Until 2026-10-01: a
;;; body returning NIL ran on every call, only the first of several
;;; values came back, a :cached-= function failed on every call (= is
;;; no hash-table test), a :cached-eql function of two arguments
;;; answered from its first argument alone, and the cached functions
;;; were in no category of the message list.  Threads are checked in
;;; threads/source/cached-function-threads.lisp.

(defparameter *cached-function-evaluations* (make-hash-table :test #'equal))

(defun cached-function-evaluated! (key)
  (incf (gethash key *cached-function-evaluations* 0)))

(defun cached-function-evaluations (key)
  (gethash key *cached-function-evaluations* 0))


(define-object cached-function-child ()
  :input-slots ((size 2 :settable)))


(define-object cached-function-probe ()
  :input-slots ((x 1 :settable) (scale 10 :settable) (row-count 3 :settable))

  :computed-slots ((x2 (* 2 (the x)))
                   (via-plus (list :plus (the (plus 5))))
                   (via-indirect (list :indirect (the (indirect))))
                   (via-rows (list :rows (the (row-sizes)))))

  :objects ((child :type 'cached-function-child)
            (rows :type 'cached-function-child
                  :sequence (:size (the row-count))
                  :size (* 10 (the-child index))))

  :functions
  ((plus :cached (a) (cached-function-evaluated! :plus) (+ a (the x)))
   (scaled :cached () (cached-function-evaluated! :scaled) (* 2 (the scale)))
   (with-tolerance :cached (&key (tolerance 1/100))
                   (cached-function-evaluated! :with-tolerance) (list tolerance (the scale)))
   (pair :cached (a b) (cached-function-evaluated! :pair) (list a b))
   (pair-equal :cached-equal (a b) (cached-function-evaluated! :pair-equal) (list a b))
   (by-identity :cached-eql (thing) (cached-function-evaluated! :by-identity) (list thing))
   (by-number :cached-= (n) (cached-function-evaluated! :by-number) (* n 2))
   (nothing :cached (a) (cached-function-evaluated! :nothing) (when (> a (the scale)) a))
   (several :cached (a) (cached-function-evaluated! :several) (values a (* 2 a) (the scale)))
   (indirect :cached () (cached-function-evaluated! :indirect) (+ 100 (the x2)))
   (child-size :cached () (cached-function-evaluated! :child-size) (the child size))
   (row-sizes :cached () (cached-function-evaluated! :row-sizes)
              (mapcar #'(lambda(row) (the-object row size)) (list-elements (the rows))))
   (fibonacci :cached (n) (cached-function-evaluated! :fibonacci)
              (if (< n 2) n (+ (the (fibonacci (- n 1))) (the (fibonacci (- n 2))))))))


(defun cached-function-memoization ()
  "Once per distinct argument list: positional, none, keyword; a NIL
result is a result; a recursive function fills its own table."
  (clrhash *cached-function-evaluations*)
  (let ((o (make-object 'cached-function-probe)))
    (list :positional (list (the-object o (plus 1)) (the-object o (plus 1)) (the-object o (plus 2))
                            (cached-function-evaluations :plus))
          :no-arguments (list (the-object o (scaled)) (the-object o (scaled))
                              (cached-function-evaluations :scaled))
          ;; The key is the argument list as given: an omitted keyword
          ;; and the same value passed explicitly are two keys.
          :keyword (list (the-object o (with-tolerance)) (the-object o (with-tolerance))
                         (the-object o (with-tolerance :tolerance 1/100))
                         (the-object o (with-tolerance :tolerance 1/50))
                         (the-object o (with-tolerance :tolerance 1/50))
                         (cached-function-evaluations :with-tolerance))
          :nil-result (list (the-object o (nothing 1)) (the-object o (nothing 1)) (the-object o (nothing 1))
                            (cached-function-evaluations :nothing))
          ;; All the values, on the call that computes them and on a hit.
          :multiple-values (list (multiple-value-list (the-object o (several 3)))
                                 (multiple-value-list (the-object o (several 3)))
                                 (cached-function-evaluations :several))
          :recursive (list (the-object o (fibonacci 30)) (the-object o (fibonacci 30))
                           (cached-function-evaluations :fibonacci)))))


(defun cached-function-keys ()
  "What makes two calls the same call, variant by variant."
  (clrhash *cached-function-evaluations*)
  (let ((o (make-object 'cached-function-probe))
        (thing (list 1)))
    (list :equalp (list (the-object o (pair "a" 1)) (the-object o (pair "A" 1.0)) (the-object o (pair "a" 2))
                        (cached-function-evaluations :pair))
          :equal (list (the-object o (pair-equal "a" 1)) (the-object o (pair-equal "A" 1))
                       (the-object o (pair-equal "a" 1))
                       (cached-function-evaluations :pair-equal))
          :eql (list (the-object o (by-identity thing)) (the-object o (by-identity thing))
                     (the-object o (by-identity (list 1)))
                     (cached-function-evaluations :by-identity))
          := (list (the-object o (by-number 2)) (the-object o (by-number 2.0d0)) (the-object o (by-number 3))
                   (cached-function-evaluations :by-number))
          ;; An eql-family function of more than one argument would
          ;; answer from its first argument alone: refused when expanded.
          :eql-of-two-arguments
          (handler-case (progn (macroexpand '(define-object cached-function-refused ()
                                              :functions ((two :cached-eql (a b) (list a b)))))
                               :accepted)
            (error () :refused)))))


(defun cached-function-dependencies ()
  "Recomputed after a change to what the body read, directly, through
a computed slot, in a child, and in a sequence that changes size; the
callers follow, whether they met the table first or found it made."
  (clrhash *cached-function-evaluations*)
  (let ((o (make-object 'cached-function-probe)))
    ;; The table is made by a direct call; VIA-PLUS then meets a hit.
    (the-object o (plus 5))
    (let ((before (list (the-object o via-plus) (the-object o via-indirect)
                        (the-object o (child-size)) (the-object o via-rows)
                        (the-object o (scaled)))))
      (the-object o (set-slot! :x 2))
      (let ((after-x (list (the-object o via-plus) (the-object o via-indirect)
                           (cached-function-evaluations :plus) (cached-function-evaluations :indirect)
                           (the-object o (scaled)) (cached-function-evaluations :scaled))))
        (the-object o child (set-slot! :size 7))
        (let ((after-child (list (the-object o (child-size)) (cached-function-evaluations :child-size))))
          (the-object o (set-slot! :row-count 5))
          (let ((after-rows (list (the-object o via-rows) (cached-function-evaluations :row-sizes))))
            (the-object o (rows 1) (set-slot! :size 99))
            (list :before before
                  :after-x after-x
                  :after-child after-child
                  :after-row-count after-rows
                  :after-row-size (list (the-object o via-rows) (cached-function-evaluations :row-sizes)))))))))


(defun cached-function-status-and-restore ()
  "slot-status of a cached function, restore-slot-default! of what it
read and of the function itself, and restore-tree!."
  (clrhash *cached-function-evaluations*)
  (let ((o (make-object 'cached-function-probe)) (status nil))
    (push (the-object o (slot-status :plus)) status)
    (the-object o via-plus)
    (push (the-object o (slot-status :plus)) status)
    (the-object o (set-slot! :x 4))
    (push (the-object o (slot-status :plus)) status)
    (let ((set (list (the-object o via-plus) (the-object o (slot-status :plus)))))
      (the-object o (restore-slot-default! :x))
      (let ((restored (list (the-object o x) (the-object o via-plus) (cached-function-evaluations :plus))))
        ;; Not set, so a plain restore leaves it alone; :force? empties it.
        (the-object o (restore-slot-default! :plus))
        (let ((unforced (list (the-object o (slot-status :plus)) (the-object o via-plus)
                              (cached-function-evaluations :plus))))
          (the-object o (restore-slot-default! :plus :force? t))
          (let ((forced (list (the-object o (slot-status :plus)) (the-object o (slot-status :via-plus))
                              (the-object o via-plus) (cached-function-evaluations :plus))))
            (the-object o (set-slot! :x 3))
            (the-object o child (set-slot! :size 5))
            (let ((set-again (list (the-object o via-plus) (the-object o (child-size)))))
              (the-object o restore-tree!)
              (list :status (reverse status)
                    :while-set set
                    :restored restored
                    :restore-unforced unforced
                    :restore-forced forced
                    :set-again set-again
                    :after-restore-tree (list (the-object o x) (the-object o via-plus)
                                              (the-object o (child-size)))))))))))


(defun cached-function-definitions ()
  "The message list, define-object-amendment adding a cached function
to a type with a live instance, and the type redefined under one."
  (eval '(define-object cached-function-amendable ()
          :input-slots ((x 1 :settable))
          :computed-slots ((caller (the (twice 1))))
          :functions ((twice :cached (a) (cached-function-evaluated! :twice) (* 2 (+ a (the x)))))))
  (clrhash *cached-function-evaluations*)
  (let ((o (make-object 'cached-function-amendable)))
    (let ((listed (list (and (member :twice (the-object o (message-list :category :functions))) t)
                        (and (member :twice (the-object o message-list)) t)))
          (first-value (the-object o caller)))
      (eval '(define-object-amendment cached-function-amendable ()
              :functions ((thrice :cached (a) (cached-function-evaluated! :thrice) (* 3 (+ a (the x)))))))
      (let ((amended (list (the-object o (thrice 1)) (the-object o (thrice 1))
                           (cached-function-evaluations :thrice)
                           (and (member :thrice (the-object o (message-list :category :functions))) t))))
        (the-object o (set-slot! :x 2))
        (let ((amended-after-set (list (the-object o (thrice 1)) (cached-function-evaluations :thrice)
                                       (the-object o (twice 1)) (the-object o caller))))
          ;; Redefined with a new body while O lives: as for a computed
          ;; slot, what O had computed stands until something it read
          ;; changes (or update! is called).
          (eval '(define-object cached-function-amendable ()
                  :input-slots ((x 1 :settable))
                  :computed-slots ((caller (the (twice 1))))
                  :functions ((twice :cached (a) (cached-function-evaluated! :twice) (* 20 (+ a (the x)))))))
          (let ((redefined (list (the-object o (twice 1)) (the-object o caller))))
            (the-object o update!)
            (let ((updated (list (the-object o x) (the-object o (twice 1)) (the-object o caller))))
              (the-object o (set-slot! :x 4))
              (list :listed listed
                    :first-value first-value
                    :amended amended
                    :amended-after-set amended-after-set
                    :redefined-stands redefined
                    :redefined-after-update updated
                    :redefined-after-set (list (the-object o (twice 1)) (the-object o caller))
                    :fresh-instance (the-object (make-object 'cached-function-amendable) (twice 1))))))))))


(define-object cached-functions ()
  :computed-slots
  ((regression-test-data
    (list :memoization (cached-function-memoization)
          :keys (cached-function-keys)
          :dependencies (cached-function-dependencies)
          :status-and-restore (cached-function-status-and-restore)
          :definitions (cached-function-definitions)))))

(register-test-definition 'cached-functions)
