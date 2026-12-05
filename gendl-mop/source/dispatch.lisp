;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Message passing.  SEND is the one entry point: it finds the
;;;; message's chain (the instance's own spec, if any, then the class
;;;; chain), and runs it by category.  The surface macros THE,
;;;; THE-OBJECT and THE-CHILD are gdl's, with the classic kernel's
;;;; expansion (gdl-slots::foo self), which reaches a MOP object through
;;;; the bridge methods of bridge.lisp; so a message is as callable from
;;;; data (an agent over lisply, through SEND) as from source.
;;;;
;;;; The classic kernel's counterpart: (the foo) expands to (gdl-slots::foo
;;;; self), a generic function with one method per class that defines
;;;; foo, each method's body wrapped in with-dependency-tracking; an
;;;; input's method asks the parent through gdl-inputs::foo (parent
;;;; name child), a method per :objects clause that mentions foo.

(in-package :gendl-mop)

(define-condition no-such-message (error)
  ((object :initarg :object :reader condition-object)
   (message :initarg :message :reader condition-message))
  (:report (lambda (c s)
             (format s "~s has no message ~s" (condition-object c) (condition-message c)))))

(define-condition required-input (error)
  ((object :initarg :object :reader condition-object)
   (message :initarg :message :reader condition-message))
  (:report (lambda (c s)
             (format s "~s requires input ~s, and nothing supplies it"
                     (condition-object c) (condition-message c)))))

;;; The classic kernel's gdl:circular-reference under this kernel's name:
;;; the same report, naming every message on the way round, and the same
;;; readers (gdl:circular-reference-chain).  This kernel signals it for
;;; every circular reference and always names the whole way round,
;;; whatever gdl:*compile-circular-reference-detection?* and
;;; gdl:*run-with-circular-reference-detection?* say: a cell knows that it
;;; is being computed, and while it is, its value slot holds the cell that
;;; asked for it, so neither costs anything to keep.  With
;;; gdl:*run-with-circular-reference-detection?* true the functions on the
;;; way round are named as well, as in the classic kernel with its two
;;; switches (noting-computation).
(define-condition circular-message (gdl:circular-reference)
  ((cell :initarg :cell :reader condition-cell)))

(defmacro noting-computation ((object name) &body body)
  "BODY, the computation of the message NAME of OBJECT, which is added to
gdl's list of the computations in progress while
gdl:*run-with-circular-reference-detection?* is true."
  (let ((run (gensym "RUN")))
    `(flet ((,run () ,@body))
       (declare (dynamic-extent #',run))
       (if gdl:*run-with-circular-reference-detection?*
           (let ((gdl::*till-now* (cons (list ,object ,name) gdl::*till-now*)))
             (,run))
           (,run)))))

(defmethod gdl::circular-reference-place ((object gmop-object))
  (values (%name object) (%index object)))

(defun signal-circular-message (cell)
  "CELL was demanded by the thread that is computing it.  The cells
between are found by following each computing cell back to the one whose
computation started it; a cached function's table on the way is not a
computation, and the way is then known only as far as it.  Where gdl's
list of the computations in progress is kept and has all of those, the
way is read from it, functions included."
  (let ((between nil) (complete? t) (count 0) (reader *current-cell*))
    (loop
      (when (eq reader cell) (return))
      (unless (cell-p reader) (setq complete? nil) (return))
      (push (list (cell-owner reader) (cell-name reader)) between)
      (cond ((and (cell-computing-p reader) (< (incf count) 1000))
             ;; a computing cell's value is the cell that asked for it
             (setq reader (cell-value reader)))
            (t (setq complete? nil) (return))))
    (let* ((way (cons (list (cell-owner cell) (cell-name cell)) between))
           (noted (and gdl::*till-now*
                       (gdl::%till-now-way% (cell-owner cell) (cell-name cell)))))
      (when (and noted (every (lambda (slot) (member slot noted :test #'equal)) way))
        (setq way noted complete? t))
      (error 'circular-message :cell cell :chain way :complete? complete?))))

;;; The classic kernel's gdl:non-settable-slot under this kernel's
;;; name, read by the readers its other conditions have.  Signalled
;;; through gdl's %note-non-settable-set%, which counts the attempt in
;;; gdl:*non-settable-sets*, calls gdl:*non-settable-set-hook*, and
;;; refuses (the default, gdl:*override-non-settables?* nil) or warns
;;; and lets the set go ahead (t), as in the classic kernel.
(define-condition not-settable (non-settable-slot)
  ((object :initarg :object :reader condition-object)
   (message :initarg :slot :reader condition-message)))

;;; Settability is dispatched on the class of the message's effective
;;; slot definition (metaclass.lisp): a non-settable message is refused
;;; by the type of its slot definition.  An instance's own spec, which
;;; is outside the class, is judged by settable-spec-p.
(defgeneric refuse-non-settable (esd object name value)
  (:documentation "Return when the set of NAME on OBJECT may go ahead; signal through gdl's non-settable protocol otherwise."))

(defmethod refuse-non-settable ((esd settable-message-effective-slot-definition) object name value)
  (declare (ignore object name value))
  nil)

(defmethod refuse-non-settable ((esd non-settable-message-effective-slot-definition) object name value)
  (%note-non-settable-set% object name value *override-non-settables?* 'not-settable))

;; a definition finalized before the two classes existed (a warm image
;; that loaded this file over an older one): judged by its chain
(defmethod refuse-non-settable ((esd message-effective-slot-definition) object name value)
  (unless (settable-spec-p (first (message-chain esd)))
    (%note-non-settable-set% object name value *override-non-settables?* 'not-settable)))

(defmethod refuse-non-settable ((esd null) object name value)
  (declare (ignore object name value))
  nil)

(defun find-chain (object name)
  "The specs that define NAME on OBJECT, most specific first: the
instance's own spec, then the class chain.  Second value: the class
chain alone (what cells are stamped with)."
  (let* ((esd (class-message (class-of object) name))
         (class-chain (and esd (message-chain esd)))
         (own (cdr (assoc name (%own-specs object)))))
    (values (if own (cons own class-chain) class-chain) class-chain)))

(defun run-chain (object chain args)
  "Call the first spec of CHAIN with the rest as its CALL-NEXT-MESSAGE."
  (let ((spec (first chain)))
    (cond ((null spec)
           (error 'no-such-message :object object :message :call-next-message))
          ((null (message-function spec))   ; an input with no default
           (run-chain object (rest chain) args))
          (t (apply (message-function spec)
                    object
                    (lambda (&rest next-args) (run-chain object (rest chain) next-args))
                    args)))))

(defun chain-has-function-p (chain)
  (some #'message-function chain))

;;; inputs: supplied by the parent (or make-object), given through the
;;; parent's :parameters plist, trickled down, or defaulted

(defun supplied-input (object name)
  (getf (%supplied-inputs object) name :none))

(defun parameter-input (object name)
  "The value the :parameters plist of the parent's clause gives NAME, or :none."
  (if (or (eq name :%parameters%)
          (eq (supplied-input object :%parameters%) :none))
      :none
      (getf (send object :%parameters%) name :none)))

(defun trickle-down-source (object name)
  "The nearest ancestor whose class trickles NAME down, or nil."
  (loop for ancestor = (%parent object) then (%parent ancestor)
        while ancestor
        when (member name (class-trickle-down-messages (class-of ancestor)))
          return ancestor))

(defun compute-input (object name chain)
  "The classic kernel's order: what the parent's clause (or make-object)
supplies; else its :parameters plist; else, for an input with a
default and no :defaulting, the default; else a trickle-down from the
nearest ancestor that lists the name; else the default of a :defaulting
input; else nil for an :optional-input; else required-input."
  (let* ((spec (first chain))
         (supplied (supplied-input object name))
         (has-default (chain-has-function-p chain)))
    (when (eq supplied :none)
      (let ((parameter (parameter-input object name)))
        (unless (eq parameter :none)
          (setf supplied (let ((v parameter)) (lambda () v))))))
    (cond ((not (eq supplied :none)) (funcall supplied))
          ((and has-default (not (message-defaulting-p spec)))
           (run-chain object chain nil))
          (t
           (let ((source (trickle-down-source object name)))
             (cond (source (send source name))
                   (has-default (run-chain object chain nil))
                   ((eq (message-category spec) :optional-input) nil)
                   (t (error 'required-input :object object :message name))))))))

;;; the memoized value of a value-, object- or cached-function message

(defun cache-table-test (spec)
  (let ((test (message-cached-p spec)))
    (if (eq test '=) 'equalp test)))

(defun compute-cell (cell chain)
  "Compute the value of CELL, which this thread has just taken with
claim-cell, and make it the cell's.  Two values: the value, and true when
it is now the cell's (publish-cell).  Left by an error or a throw, the
cell is given up."
  (let ((name (cell-name cell)) (object (cell-owner cell)) (computed? nil))
    (unwind-protect
         (let ((value (let ((*current-cell* cell))
                        (noting-computation (object name)
                          (ecase (message-category (first chain))
                            ((:input :optional-input) (compute-input object name chain))
                            (:computed (run-chain object chain nil))
                            ((:object :hidden-object) (instantiate-child object name (first chain)))
                            ;; a cached function's memo table, made once
                            ;; and emptied by invalidation like any value;
                            ;; every thread that calls the function reads it
                            (:function (make-shared-table :test (cache-table-test (first chain)))))))))
           (setq computed? t)
           (values value (publish-cell cell value)))
      (unless computed? (abandon-cell cell)))))

(defparameter *lost-claim-limit* 3
  "How many times in one demand a value is computed and then found not to
be its cell's, the cell having been invalidated or set meanwhile, before
the value last computed is answered as it is, unpublished.")

(defun cell-value-of (object name chain class-chain)
  (let ((cell (instance-cell object name)) (lost 0))
    (note-dependency cell)
    (loop
      ;; One read: a state that holds a value holds it whole (cells.lisp).
      (let ((state (cell-state cell)))
        (cond ((consp state) (return (car state)))
              ;; No value and no thread computing it: this thread takes it,
              ;; unless another gets there first, which the next turn sees.
              ((eq state :unbound)
               (when (claim-cell cell class-chain)
                 (multiple-value-bind (value published?) (compute-cell cell chain)
                   ;; Not published: the cell was invalidated or set while
                   ;; this thread computed.  Ask again, for what the cell
                   ;; holds now or to compute it from what is there now;
                   ;; but not for ever (a computation that sets what it
                   ;; reads would go round without end).
                   (when (or published? (>= (incf lost) *lost-claim-limit*))
                     (return value)))))
              ;; being computed: by this thread, a circular reference
              ((eq state (glisp:current-thread)) (signal-circular-message cell))
              ;; by another thread: wait for its value.  Until 2026-12-04
              ;; this too was signalled as circular.
              (t (glisp:thread-yield)))))))

(defun cached-call (object name chain class-chain spec args)
  "A :cached function: its memo table is the message's cell, keyed by
the first argument (:cached-eql, -eq, -=) or the whole argument list
(:cached, :cached-equal); what the body reads is recorded against the
table's cell, so any change empties the table, as in the classic kernel.
The table is read with no lock and stored into holding the cells' lock;
the body runs with no lock held, so two threads that ask for one key not
yet there may both run it, and both then answer what the first of them
stored (cells.lisp, \"Tables and threads\")."
  (let* ((table (cell-value-of object name chain class-chain))
         (key (if (member (message-cached-p spec) '(eql eq =)) (first args) args)))
    (multiple-value-bind (values found)
        (reading-shared-table (*cells-lock*) (gethash key table))
      (values-list
       (if found
           values
           (let ((computed (let ((*current-cell* (instance-cell object name)))
                             (multiple-value-list
                              (noting-computation (object name)
                                (run-chain object chain args))))))
             (with-cells-lock
               (multiple-value-bind (values found) (gethash key table)
                 (if found
                     values
                     (setf (gethash key table) computed))))))))))

(defun send (object message &rest args)
  "Send MESSAGE (a keyword or symbol) to OBJECT with ARGS.  Value
messages memoize; functions apply; object messages yield the child,
or with one argument an element of a sequence child.  An OBJECT of the
classic kernel is sent the message through its generic function
gdl-slots::MESSAGE, so SEND reaches objects of either kernel."
  (let ((name (message-keyword message)))
    (unless (typep object 'gmop-object)
      (return-from send (apply (glisp:intern name :gdl-slots) object args)))
    (multiple-value-bind (chain class-chain) (find-chain object name)
      (when (null chain)
        ;; Not a message of this type: the nearest ancestor that
        ;; trickles the name down answers it (the MAP's part/whole
        ;; defaulting; the classic kernel's method on gdl-basis does the
        ;; same), the dependency recorded on the ancestor's cell.
        (let ((source (trickle-down-source object name)))
          (if source
              (return-from send (apply #'send source name args))
              (error 'no-such-message :object object :message name))))
      (let ((spec (first chain)))
        (case (message-category spec)
          (:function
           (if (message-cached-p spec)
               (cached-call object name chain class-chain spec args)
               (noting-computation (object name)
                 (run-chain object chain args))))
          (t
           (let ((value (if (and (message-uncached-p spec) (null args))
                            (run-chain object chain nil)
                            (cell-value-of object name chain class-chain))))
             (cond ((null args) value)
                   ((typep value 'sequence-aggregate) (apply #'send value :element args))
                   (t (error "~s ~s takes no arguments" object name))))))))))

(defun settable-class-chain (object name value warn-on-non-toplevel?)
  "What set-slot! checks before it sets: the message NAME exists on
OBJECT and is settable, with the warning of a set from inside a
computation.  Answers the class chain the cell is to be stamped with."
  (multiple-value-bind (chain class-chain) (find-chain object name)
    (unless chain (error 'no-such-message :object object :message name))
    (let ((own (cdr (assoc name (%own-specs object)))))
      (if own
          (unless (settable-spec-p own)
            (%note-non-settable-set% object name value *override-non-settables?* 'not-settable))
          (refuse-non-settable (class-message (class-of object) name) object name value)))
    (when (and warn-on-non-toplevel? *current-cell*)
      (warn "set-slot! of ~s ~s from inside the computation of ~s ~s: dependency tracking cannot see it"
            object name (cell-owner *current-cell*) (cell-name *current-cell*)))
    class-chain))

(defun set-slot! (object message value &key (remember? t) (warn-on-non-toplevel? t))
  "Give MESSAGE on OBJECT the value VALUE, and forget everything that
was computed from the old one.  The message must be settable, by the
class of its effective slot definition or, for an instance's own spec,
settable-spec-p; otherwise gdl's non-settable protocol refuses it, or
with gdl:*override-non-settables?* true warns and goes on."
  (declare (ignore remember?))
  (let* ((name (message-keyword message))
         (class-chain (settable-class-chain object name value warn-on-non-toplevel?)))
    (set-cell (instance-cell object name) value class-chain)
    value))

(defun set-slot-if-unchanged! (object message old value)
  "As set-slot!, but only when the value MESSAGE has on OBJECT is still
OLD, the very object: true when the set was made.  The look and the set
are one step under the cells' lock, so a value worked out from OLD is
never set over a value another thread has set meanwhile; the caller reads
again and tries again."
  (let* ((name (message-keyword message))
         (class-chain (settable-class-chain object name value t))
         (cell (instance-cell object name)))
    (with-cells-lock
      (let ((state (cell-state cell)))
        (when (and (consp state) (eq (car state) old))
          (set-cell cell value class-chain)
          t)))))

(defun set-slots! (object plist &rest keys)
  (loop for (message value) on plist by #'cddr
        do (apply #'set-slot! object message value keys))
  (values))

(defun restore-slot-default! (object message &key force?)
  "Undo SET-SLOT!: the message computes again from its specification.
As in the classic kernel, a slot that was not set is left alone unless FORCE?."
  (let ((cell (reading-shared-table (*cells-lock*)
                (gethash (message-keyword message) (%cells object)))))
    (when (and cell (or force? (eq (cell-status cell) :set)))
      (invalidate-cell cell :force t))
    nil))

(defun slot-status (object message)
  "The classic kernel's slot-status: :unbound (never demanded), :invalidated,
:evaluated, :set, or :toplevel (a root's input, given to make-object)."
  (let ((cell (reading-shared-table (*cells-lock*)
                (gethash (message-keyword message) (%cells object)))))
    (cond ((null cell) :unbound)
          ((eq (cell-status cell) :set) :set)
          ((eq (cell-status cell) :computed)
           (if (and (null (%parent object))
                    (not (eq (supplied-input object (cell-name cell)) :none)))
               :toplevel
               :evaluated))
          ((cell-computed-once cell) :invalidated)
          (t :unbound))))

(defun update! (object)
  "The classic kernel's update!: forget every value computed on OBJECT, and
whatever was computed from them anywhere, so the next demand runs the
current definitions; set values are kept.  The walk over the object's
cells holds the cells' lock, so no cell is added under it."
  (with-cells-lock
    (maphash (lambda (name cell)
               (declare (ignore name))
               (if (eq (cell-status cell) :set)
                   (invalidate-dependents cell)
                   (invalidate-cell cell :force t)))
             (%cells object)))
  (values))

(defun follow-root-path (object path)
  "The object PATH (a root-path, as the root-path message gives it:
from the object up to the root) leads to from OBJECT."
  (reduce (lambda (acc step)
            (if (consp step)
                (send acc (first step) (second step))
                (send acc step)))
          (reverse path) :initial-value object))
