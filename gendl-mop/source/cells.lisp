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
  (state :unbound)      ; :unbound | :computed | :set, or the thread computing it
  value                 ; while being computed, the cell whose computation started this one's
  chain                 ; the class-level spec chain the value was computed under
  (dependents nil)      ; cells whose value was computed by reading this one
  (dependencies nil)    ; cells this one read while computing
  (computed-once nil))  ; has ever held a value: :unbound then means invalidated

(defvar *current-cell* nil
  "The cell being computed, if any.  Every memoized read inside its
dynamic extent records an edge from the read cell to this one.")

(defun note-dependency (cell)
  "CELL was just read while *CURRENT-CELL* is computing: link them."
  (let ((reader *current-cell*))
    (when (and reader (not (eq reader cell)))
      (pushnew reader (cell-dependents cell))
      (pushnew cell (cell-dependencies reader)))))

(defun invalidate-cell (cell &key force)
  "Forget CELL's value and, transitively, every value computed from
it.  A :set value survives unless FORCE (restore-slot-default!, or a
redefinition that removes the message); its dependents go either way,
as the classic kernel's unbind-dependent-slots keeps a set slot's value and
clears its notify list."
  (when (and (eq (cell-state cell) :set) (not force))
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
  t)

(defun invalidate-dependents (cell)
  "Take down what read CELL, leaving CELL itself alone."
  (let ((dependents (cell-dependents cell)))
    (setf (cell-dependents cell) nil)
    (dolist (d dependents) (invalidate-cell d :force t))))

(defun cell-fresh-p (cell)
  (member (cell-state cell) '(:computed :set)))

(defun cell-computing-p (cell)
  "True while CELL is being computed.  Its state is then the thread that
computes it, which is how a demand tells a circular reference (its own
thread) from another thread at work on the same cell."
  (not (keywordp (cell-state cell))))
