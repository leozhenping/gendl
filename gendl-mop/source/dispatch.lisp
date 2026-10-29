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

(define-condition circular-message (error)
  ((cell :initarg :cell :reader condition-cell))
  (:report (lambda (c s)
             (format s "~s ~s depends on itself"
                     (cell-owner (condition-cell c)) (cell-name (condition-cell c))))))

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

(defun compute-cell (cell chain class-chain)
  (let ((name (cell-name cell)) (object (cell-owner cell)))
    (when (eq (cell-state cell) :computing)
      (error 'circular-message :cell cell))
    (setf (cell-state cell) :computing
          (cell-chain cell) class-chain)
    (let ((ok nil))
      (unwind-protect
           (let ((value (let ((*current-cell* cell))
                          (ecase (message-category (first chain))
                            ((:input :optional-input) (compute-input object name chain))
                            (:computed (run-chain object chain nil))
                            ((:object :hidden-object) (instantiate-child object name (first chain)))
                            ;; a cached function's memo table, made once
                            ;; and emptied by invalidation like any value
                            (:function (make-hash-table :test (cache-table-test (first chain))))))))
             (setf (cell-value cell) value
                   (cell-state cell) :computed
                   (cell-computed-once cell) t
                   ok t)
             value)
        (unless ok (setf (cell-state cell) :unbound))))))

(defun cell-value-of (object name chain class-chain)
  (let ((cell (instance-cell object name)))
    (note-dependency cell)
    (if (cell-fresh-p cell)
        (cell-value cell)
        (compute-cell cell chain class-chain))))

(defun cached-call (object name chain class-chain spec args)
  "A :cached function: its memo table is the message's cell, keyed by
the first argument (:cached-eql, -eq, -=) or the whole argument list
(:cached, :cached-equal); what the body reads is recorded against the
table's cell, so any change empties the table, as in the classic kernel."
  (let* ((table (cell-value-of object name chain class-chain))
         (key (if (member (message-cached-p spec) '(eql eq =)) (first args) args)))
    (multiple-value-bind (values found) (gethash key table)
      (values-list
       (if found
           values
           (setf (gethash key table)
                 (let ((*current-cell* (instance-cell object name)))
                   (multiple-value-list (run-chain object chain args)))))))))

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
               (run-chain object chain args)))
          (t
           (let ((value (if (and (message-uncached-p spec) (null args))
                            (run-chain object chain nil)
                            (cell-value-of object name chain class-chain))))
             (cond ((null args) value)
                   ((typep value 'sequence-aggregate) (apply #'send value :element args))
                   (t (error "~s ~s takes no arguments" object name))))))))))

(defun set-slot! (object message value &key (remember? t) (warn-on-non-toplevel? t))
  "Give MESSAGE on OBJECT the value VALUE, and forget everything that
was computed from the old one.  The message must be settable, by the
class of its effective slot definition or, for an instance's own spec,
settable-spec-p; otherwise gdl's non-settable protocol refuses it, or
with gdl:*override-non-settables?* true warns and goes on."
  (declare (ignore remember?))
  (let* ((name (message-keyword message))
         (chain (find-chain object name)))
    (unless chain (error 'no-such-message :object object :message name))
    (let ((own (cdr (assoc name (%own-specs object)))))
      (if own
          (unless (settable-spec-p own)
            (%note-non-settable-set% object name value *override-non-settables?* 'not-settable))
          (refuse-non-settable (class-message (class-of object) name) object name value)))
    (when (and warn-on-non-toplevel? *current-cell*)
      (warn "set-slot! of ~s ~s from inside the computation of ~s ~s: dependency tracking cannot see it"
            object name (cell-owner *current-cell*) (cell-name *current-cell*)))
    (let ((cell (instance-cell object name)))
      (invalidate-cell cell :force t)
      (setf (cell-value cell) value
            (cell-state cell) :set
            (cell-computed-once cell) t
            (cell-chain cell) (nth-value 1 (find-chain object name)))
      value)))

(defun set-slots! (object plist &rest keys)
  (loop for (message value) on plist by #'cddr
        do (apply #'set-slot! object message value keys))
  (values))

(defun restore-slot-default! (object message &key force?)
  "Undo SET-SLOT!: the message computes again from its specification.
As in the classic kernel, a slot that was not set is left alone unless FORCE?."
  (let ((cell (gethash (message-keyword message) (%cells object))))
    (when (and cell (or force? (eq (cell-state cell) :set)))
      (invalidate-cell cell :force t))
    nil))

(defun slot-status (object message)
  "The classic kernel's slot-status: :unbound (never demanded), :invalidated,
:evaluated, :set, or :toplevel (a root's input, given to make-object)."
  (let ((cell (gethash (message-keyword message) (%cells object))))
    (cond ((null cell) :unbound)
          ((eq (cell-state cell) :set) :set)
          ((eq (cell-state cell) :computed)
           (if (and (null (%parent object))
                    (not (eq (supplied-input object (cell-name cell)) :none)))
               :toplevel
               :evaluated))
          ((cell-computed-once cell) :invalidated)
          (t :unbound))))

(defun update! (object)
  "The classic kernel's update!: forget every value computed on OBJECT, and
whatever was computed from them anywhere, so the next demand runs the
current definitions; set values are kept."
  (maphash (lambda (name cell)
             (declare (ignore name))
             (if (eq (cell-state cell) :set)
                 (invalidate-dependents cell)
                 (invalidate-cell cell :force t)))
           (%cells object))
  (values))

(defun follow-root-path (object path)
  "The object PATH (a root-path, as the root-path message gives it:
from the object up to the root) leads to from OBJECT."
  (reduce (lambda (acc step)
            (if (consp step)
                (send acc (first step) (second step))
                (send acc step)))
          (reverse path) :initial-value object))
