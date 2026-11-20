;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; When a member of a sequence reads a slot of an object outside the
;;; sequence, the kernel also records that slot on the sequence's
;;; number-of-elements, so that a change in the number of members
;;; invalidates it and what depends on it.  Under structural thread
;;; safety that edge was pushed onto whatever tail number-of-elements'
;;; cell had.  When number-of-elements had been invalidated and not yet
;;; asked for again, there was no log to push onto and the edge was
;;; dropped, so the next change in the number of members did not reach
;;; the slot (2026-11-20).  The edge is now recorded on the log of a
;;; bound number-of-elements, which is asked for again if need be.
;;;
;;; The test resizes the sequence, makes a member read the outside slot
;;; again before anything asks the new size, resizes once more, and
;;; reports whether the member's slot was reached.

(define-object aggregate-edge-kid ()
  :computed-slots ((reads (the parent p))))

(define-object aggregate-edge-tree ()
  :input-slots ((n 3 :settable)
                (p 1 :settable))
  :objects ((kids :type 'aggregate-edge-kid
                  :sequence (:size (the n)))))

(defun aggregate-edge-state (object slot)
  "Keyword: :invalidated or :bound, for the cell of SLOT in OBJECT."
  (let ((cell (slot-value object slot)))
    (if (and (consp cell) (eq (car cell) 'gdl-rule::%unbound%))
        :invalidated
        :bound)))

(defun aggregate-edge-cases ()
  "Plist: the state of the member's slot after the second resize, and
what it answers then."
  (let ((gdl::*notify-cons* nil))       ; the caller is a computed slot
    (let* ((tree (make-object 'aggregate-edge-tree))
           (member (the-object tree (kids 0))))
      (the-object member reads)
      (the-object tree p)
      ;; number-of-elements invalidated, and not asked for again
      (the-object tree (set-slot! :n 4))
      ;; the member reads p again, bound: the edge goes on
      ;; number-of-elements
      (the-object tree (set-slot! :p 2))
      (the-object member reads)
      ;; the number of members changes again
      (the-object tree kids number-of-elements)
      (the-object tree (set-slot! :n 5))
      (list :reads-after-resize (aggregate-edge-state member 'gdl-acc::reads)
            :reads (the-object member reads)))))


(define-object aggregate-edge ()
  :computed-slots
  ((regression-test-data (aggregate-edge-cases))))

(register-test-definition 'aggregate-edge)
