;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The model kernel-costs.lisp times, and the measures taken on it.
;;;; Compiled by that file once for each kernel, with gdl:*kernel* bound,
;;;; into a package named for the kernel; not meant to be loaded alone.
;;;;
;;;; Three types, no geometry:
;;;;
;;;;   bench-node   two inputs and a few computed slots in a short chain
;;;;                (gamma reads alpha and beta, beta reads alpha, alpha
;;;;                reads the inputs), and one plain function;
;;;;   bench-link   a chain: each link has one child link a level lower
;;;;                and passes its settable ORIGIN down; REACH at the top
;;;;                reads through every level to the bottom;
;;;;   bench-fan    a wide tree: a sequence of bench-nodes, each given the
;;;;                fan's settable SEED; TOTAL sums a slot of every child.
;;;;
;;;; The measures, each in nanoseconds an operation:
;;;;
;;;;   empty-loop          the timing loop with no message in it;
;;;;   cold-send           the first demand of a computed slot that reads
;;;;                       nothing, on a new object;
;;;;   cold-chain          the first demand of GAMMA on a new object: five
;;;;                       slots computed, five dependencies recorded;
;;;;   cached-send         a slot already computed, asked again from
;;;;                       outside any computation;
;;;;   dependent-read      a slot already computed, asked again from
;;;;                       inside another slot's computation, so the
;;;;                       dependency is looked at each time;
;;;;   function-send       a plain (uncached) function of one argument;
;;;;   make-object         a new root object with two inputs given;
;;;;   deep-build-demand   a chain of 1,000 levels made and REACH demanded
;;;;                       at the top, for each level;
;;;;   deep-set            ORIGIN set at the top of a demanded chain, which
;;;;                       invalidates every level, for each level;
;;;;   deep-redemand       REACH demanded again after that, for each level;
;;;;   wide-build-demand   a fan of 10,000 children made and TOTAL
;;;;                       demanded, for each child;
;;;;   wide-set            SEED set on a demanded fan, for each child;
;;;;   wide-redemand       TOTAL demanded again after that, for each child;
;;;;
;;;; and in bytes kept: a new bench-node, a bench-node with GAMMA
;;;; demanded, and one child of a demanded fan (its share of the sequence
;;;; included).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter cl-user::*kernel-costs-package*
    (concatenate 'string (symbol-name '#:gendl-kernel-costs-) (symbol-name gdl:*kernel*)))
  (unless (find-package cl-user::*kernel-costs-package*)
    (let ((package (make-package cl-user::*kernel-costs-package* :use (list :common-lisp))))
      (shadowing-import (list 'gdl:the) package)
      (use-package :gdl package))))

(in-package #.cl-user::*kernel-costs-package*)

(define-object bench-node ()
  :input-slots ((seed 1 :settable) (offset 0) (read-count 1))
  :computed-slots
  ((solo 17)
   (alpha (+ (the seed) (the offset)))
   (beta (* 2 (the alpha)))
   (gamma (+ (the alpha) (the beta)))
   (many-reads (let ((sum 0))
                 (dotimes (n (the read-count))
                   (setq sum (logand (+ sum (the alpha)) #xffffff)))
                 sum)))
  :functions
  ((twice (number) (* 2 number))))

(define-object bench-link ()
  :input-slots ((level 0) (origin 1 :settable))
  :computed-slots
  ((reach (if (zerop (the level))
              (the origin)
              (1+ (the below reach)))))
  :objects
  ((below :type 'bench-link
          :level (1- (the level))
          :origin (the origin))))

(define-object bench-fan ()
  :input-slots ((fan-size 10) (seed 1 :settable))
  :computed-slots
  ((total (sum-elements (the nodes) (the-element gamma))))
  :objects
  ((nodes :type 'bench-node
          :sequence (:size (the fan-size))
          :seed (the seed)
          :offset (the-child index))))

;;; the same answers under either kernel, asked before anything is timed

(defun answers ()
  (let ((node (make-object 'bench-node :seed 3 :offset 4 :read-count 10))
        (link (make-object 'bench-link :level 1000))
        (fan (make-object 'bench-fan :fan-size 100 :seed 2)))
    (list (the-object node solo)
          (the-object node gamma)
          (the-object node many-reads)
          (the-object node (twice 21))
          (progn (the-object node (set-slot! :seed 10)) (the-object node gamma))
          (the-object link reach)
          (progn (the-object link (set-slot! :origin 5)) (the-object link reach))
          (the-object link below below level)
          (the-object fan total)
          (progn (the-object fan (set-slot! :seed 7)) (the-object fan total))
          (the-object fan nodes number-of-elements)
          (the-object fan (nodes 99) gamma))))

;;; the measures

(defparameter *deep-levels* gendl-kernel-costs:*deep-levels*)
(defparameter *wide-children* gendl-kernel-costs:*wide-children*)

(defun new-nodes (count)
  (let ((nodes (make-array count)))
    (dotimes (n count nodes)
      (setf (svref nodes n) (make-object 'bench-node :seed n :offset 1)))))

(defun demanded-link ()
  (let ((link (make-object 'bench-link :level *deep-levels*)))
    (the-object link reach)
    link))

(defun demanded-fan ()
  (let ((fan (make-object 'bench-fan :fan-size *wide-children*)))
    (the-object fan total)
    fan))

(defun measures ()
  '(:empty-loop :cold-send :cold-chain :cached-send :dependent-read :function-send
    :make-object :deep-build-demand :deep-set :deep-redemand
    :wide-build-demand :wide-set :wide-redemand
    :bytes-new-node :bytes-demanded-node :bytes-wide-child))

(defun run-measure (kernel key)
  (flet ((timing (operations setup run)
           (gendl-kernel-costs:measure kernel key operations setup run))
         (bytes (count make)
           (gendl-kernel-costs:measure-bytes kernel key count make)))
    (ecase key
      (:empty-loop
       (let ((count (gendl-kernel-costs:scaled 5000000)))
         (timing count
                 (lambda () (list 3))
                 (lambda (cell)
                   (let ((sum 0))
                     (declare (fixnum sum))
                     (dotimes (n count sum)
                       (setq sum (logand (+ sum (cl:the fixnum (car cell))) #xffffff))))))))
      (:cold-send
       (let ((count (gendl-kernel-costs:scaled 20000)))
         (timing count
                 (lambda () (new-nodes count))
                 (lambda (nodes)
                   (dotimes (n count) (the-object (svref nodes n) solo))))))
      (:cold-chain
       (let ((count (gendl-kernel-costs:scaled 20000)))
         (timing count
                 (lambda () (new-nodes count))
                 (lambda (nodes)
                   (dotimes (n count) (the-object (svref nodes n) gamma))))))
      (:cached-send
       (let ((count (gendl-kernel-costs:scaled 5000000)))
         (timing count
                 (lambda ()
                   (let ((node (make-object 'bench-node :seed 3 :offset 4)))
                     (the-object node gamma)
                     node))
                 (lambda (node)
                   (let ((sum 0))
                     (declare (fixnum sum))
                     (dotimes (n count sum)
                       (setq sum (logand (+ sum (cl:the fixnum (the-object node gamma)))
                                         #xffffff))))))))
      (:dependent-read
       (let ((count (gendl-kernel-costs:scaled 1000000)))
         (timing count
                 (lambda ()
                   (let ((node (make-object 'bench-node :seed 3 :offset 4 :read-count count)))
                     (the-object node alpha)
                     (the-object node read-count)
                     node))
                 (lambda (node) (the-object node many-reads)))))
      (:function-send
       (let ((count (gendl-kernel-costs:scaled 5000000)))
         (timing count
                 (lambda () (make-object 'bench-node))
                 (lambda (node)
                   (let ((sum 0))
                     (declare (fixnum sum))
                     (dotimes (n count sum)
                       (setq sum (logand (+ sum (cl:the fixnum (the-object node (twice 3))))
                                         #xffffff))))))))
      (:make-object
       (let ((count (gendl-kernel-costs:scaled 50000)))
         (timing count
                 (lambda () nil)
                 (lambda (state)
                   (declare (ignore state))
                   (new-nodes count)))))
      (:deep-build-demand
       (let ((trees (gendl-kernel-costs:scaled 10)))
         (timing (* trees *deep-levels*)
                 (lambda () nil)
                 (lambda (state)
                   (declare (ignore state))
                   (dotimes (n trees) (demanded-link))))))
      (:deep-set
       (let ((link (demanded-link)) (origin 1))
         (timing *deep-levels*
                 (lambda () (the-object link reach) link)
                 (lambda (link) (the-object link (set-slot! :origin (incf origin)))))))
      (:deep-redemand
       (let ((link (demanded-link)) (origin 1))
         (timing *deep-levels*
                 (lambda () (the-object link (set-slot! :origin (incf origin))) link)
                 (lambda (link) (the-object link reach)))))
      (:wide-build-demand
       (timing *wide-children*
               (lambda () nil)
               (lambda (state)
                 (declare (ignore state))
                 (demanded-fan))))
      (:wide-set
       (let ((fan (demanded-fan)) (seed 1))
         (timing *wide-children*
                 (lambda () (the-object fan total) fan)
                 (lambda (fan) (the-object fan (set-slot! :seed (incf seed)))))))
      (:wide-redemand
       (let ((fan (demanded-fan)) (seed 1))
         (timing *wide-children*
                 (lambda () (the-object fan (set-slot! :seed (incf seed))) fan)
                 (lambda (fan) (the-object fan total)))))
      (:bytes-new-node
       (let ((count 20000))
         (bytes count (lambda () (new-nodes count)))))
      (:bytes-demanded-node
       (let ((count 20000))
         (bytes count
                (lambda ()
                  (let ((nodes (new-nodes count)))
                    (dotimes (n count nodes) (the-object (svref nodes n) gamma)))))))
      (:bytes-wide-child
       (bytes *wide-children* #'demanded-fan)))))
