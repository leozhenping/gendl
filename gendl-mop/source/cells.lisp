;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Cells: the per-instance memo of one message's value, with the
;;;; dependency edges that make invalidation work.  A cell is the
;;;; "target" side of a message on one instance; the specification
;;;; side is the chain of message-specs in specs.lisp.
;;;;
;;;; The classic kernel keeps the same information in the slot's value: a
;;;; list (value notify-list settable?) once demanded, the symbol
;;;; %unbound% before, a one-element (%unbound%) list once
;;;; invalidated; the notify list is the dependents, recorded by
;;;; add-notify-cons while *notify-cons* names the demanding slot.
;;;; Here the cell is a structure and the demanding slot is
;;;; *current-cell*, but the discipline is the same.

(in-package :gendl-mop)

(defstruct (cell (:constructor %make-cell (owner name)))
  owner                 ; the instance
  name                  ; the message keyword
  (state :unbound)      ; :unbound, the thread computing it, or the value held:
                        ; (value . :computed) or (value . :set).  See cell-status.
  value                 ; while being computed, the cell whose computation started this one's
  chain                 ; the class-level spec chain the value was computed under
  (dependents nil)      ; cells whose value was computed by reading this one
  (dependencies nil)    ; cells this one read while computing
  (computed-once nil))  ; has ever held a value: :unbound then means invalidated

;;; Cells and threads (2026-12-05).
;;;
;;; A cell's state is ONE slot, and a value is in it together with the
;;; word that says it is one: a reader takes the state in a single read and
;;; has either a value that was the cell's at that moment or no value.
;;; Until this date the word and the value were two slots, written one
;;; after the other and read one after the other with nothing between.
;;;
;;; Every CHANGE of a cell is made holding *cells-lock*: making an
;;; instance's cell (instance-cell, metaclass.lisp), taking a cell to
;;; compute it (claim-cell), giving it the value computed (publish-cell),
;;; giving it up (abandon-cell), setting it, invalidating it, and adding a
;;; dependency edge.  Reads take no lock.  So of several threads that ask
;;; for a cell with no value, one takes it and computes and the others wait
;;; for its value; until this date each could find it unclaimed, claim it
;;; and compute it (of 300 rounds of eight threads asking one new object
;;; for one slot, the slot was computed more than once in 293 or more, on
;;; SBCL and CCL).
;;;
;;; The lock is one for the image and recursive: invalidation walks from
;;; cell to cell with it held.  It is never held while a message's body
;;; runs.

(defvar *cells-lock* (glisp:make-recursive-lock "gendl-mop cells")
  "Held for every change of any cell: see \"Cells and threads\" in cells.lisp.")

(defmacro with-cells-lock (&body body)
  `(glisp:with-recursive-lock-held (*cells-lock*) ,@body))

(defun cell-status (cell)
  ":unbound, :computed or :set, or the thread that is computing CELL."
  (let ((state (cell-state cell)))
    (if (consp state) (cdr state) state)))

(defvar *current-cell* nil
  "The cell being computed, if any.  Every memoized read inside its
dynamic extent records an edge from the read cell to this one.")

(defun note-dependency (cell)
  "CELL was just read while *CURRENT-CELL* is computing: link them."
  (let ((reader *current-cell*))
    (when (and reader
               (not (eq reader cell))
               ;; the edge is usually there already, and is then left alone
               (not (member reader (cell-dependents cell) :test #'eq)))
      (with-cells-lock
        (pushnew reader (cell-dependents cell))
        (pushnew cell (cell-dependencies reader))))))

(defun claim-cell (cell class-chain)
  "True when this thread has taken CELL to compute it: CELL had no value
and no thread computing it, and now has this one.  CLASS-CHAIN is the
chain the value will be computed under."
  (with-cells-lock
    (when (eq (cell-state cell) :unbound)
      (setf (cell-chain cell) class-chain
            ;; until there is a value, who asked: signal-circular-message
            ;; follows these to name every message on the way round
            (cell-value cell) *current-cell*
            (cell-state cell) (glisp:current-thread))
      t)))

(defun publish-cell (cell value)
  "True when VALUE, which this thread computed for CELL, is now CELL's
value.  It is not when the cell is no longer this thread's: it was
invalidated or set while the value was being computed, and what was
computed may be from what has changed since."
  (with-cells-lock
    (when (eq (cell-state cell) (glisp:current-thread))
      (setf (cell-value cell) nil
            (cell-computed-once cell) t
            (cell-state cell) (cons value :computed))
      t)))

(defun abandon-cell (cell)
  "Give CELL up, uncomputed, if it is still this thread's."
  (with-cells-lock
    (when (eq (cell-state cell) (glisp:current-thread))
      (setf (cell-state cell) :unbound
            (cell-value cell) nil))))

(defun invalidate-cell (cell &key force)
  "Forget CELL's value and, transitively, every value computed from
it.  A :set value survives unless FORCE (restore-slot-default!, or a
redefinition that removes the message); its dependents go either way,
as the classic kernel's unbind-dependent-slots keeps a set slot's value and
clears its notify list.  A cell that a thread is computing is taken from
that thread: what it computes will not be the cell's value (publish-cell)."
  (with-cells-lock
    (when (and (eq (cell-status cell) :set) (not force))
      (invalidate-dependents cell)
      (return-from invalidate-cell nil))
    (unless (eq (cell-state cell) :unbound)
      (setf (cell-state cell) :unbound
            (cell-value cell) nil)
      ;; unhook from what we read
      (dolist (dep (cell-dependencies cell))
        (setf (cell-dependents dep) (delete cell (cell-dependents dep))))
      (setf (cell-dependencies cell) nil)
      (invalidate-dependents cell))
    t))

(defun invalidate-dependents (cell)
  "Take down what read CELL, leaving CELL itself alone."
  (with-cells-lock
    (let ((dependents (cell-dependents cell)))
      (setf (cell-dependents cell) nil)
      (dolist (d dependents) (invalidate-cell d :force t)))))

(defun set-cell (cell value class-chain)
  "Give CELL the value VALUE as one set by hand, whatever it holds and
whoever is computing it, and forget everything computed from the old one."
  (with-cells-lock
    (invalidate-cell cell :force t)
    (setf (cell-value cell) nil
          (cell-computed-once cell) t
          (cell-chain cell) class-chain
          (cell-state cell) (cons value :set))))

(defun cell-fresh-p (cell)
  (consp (cell-state cell)))

(defun cell-computing-p (cell)
  "True while CELL is being computed.  Its state is then the thread that
computes it, which is how a demand tells a circular reference (its own
thread) from another thread at work on the same cell."
  (let ((state (cell-state cell)))
    (not (or (keywordp state) (consp state)))))
