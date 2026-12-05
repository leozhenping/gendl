;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Children.  An :objects clause is a nested specification: the
;;;; parent's clause supplies the child's inputs, as thunks evaluated
;;;; in the parent's context (SELF the parent, CHILD the child), and
;;;; memoized in the child's own cells, so dependency tracking crosses
;;;; the parent/child boundary with no special case.
;;;;
;;;; The classic kernel does the same with a gdl-inputs::foo method per clause
;;;; keyword, specialized on (parent-class (eql 'child-name) t), run
;;;; inside the child's own with-dependency-tracking; the child's cell
;;;; depends on what the parent's expression read, not the parent's
;;;; child slot, which is why a child survives a change to its inputs.

(in-package :gendl-mop)

(defun resolve-class (designator)
  (etypecase designator
    (class designator)
    (symbol (find-class designator))
    (string (find-class (read-from-string designator)))))

(define-condition cross-kernel-child (error)
  ((parent :initarg :parent :reader condition-parent)
   (name :initarg :name :reader condition-name)
   (class :initarg :class :reader condition-class))
  (:report (lambda (c s)
             (format s "~s: child ~s is of type ~s, which is not a MOP type; a MOP object's children are MOP objects (one tree, one kernel)"
                     (condition-parent c) (condition-name c) (class-name (condition-class c))))))

(defun make-child (parent name class inputs &key index aggregate pseudo-inputs)
  (unless (typep class 'gmop-class)
    (error 'cross-kernel-child :parent parent :name name :class class))
  (let ((child (make-instance class :parent parent :name name :index index :aggregate aggregate)))
    (setf (%supplied-inputs child)
          (loop for (key . fn) in inputs
                append (list key (let ((fn fn))
                                   (lambda () (funcall fn parent child))))))
    ;; pseudo-inputs: the clause may pass names the class does not
    ;; declare; they become inputs of this instance alone
    (dolist (pseudo pseudo-inputs)
      (let ((key (message-keyword pseudo)))
        (ensure-message-bridge key)
        (unless (class-message class key)
          (push (cons key (make-instance 'message-spec :message key :category :input
                                                       :origin (list :pseudo-input name)))
                (%own-specs child)))))
    child))

(defun instantiate-child (parent name spec)
  "The value of an :object message: a child instance, or an aggregate
of them when the clause has :sequence (:size n) or (:indices list).
The :type form is evaluated here, inside the object cell, so a type
change rebuilds the child; the size or index list is evaluated in the
aggregate's own cell, so a size change keeps the aggregate and the
elements already made, as the classic kernel's standard-sequence keeps its
array across a change of number-of-elements."
  (let ((class (resolve-class (funcall (message-child-type spec) parent)))
        (inputs (message-child-inputs spec))
        (pseudo (message-pseudo-inputs spec)))
    (flet ((maker (aggregate index)
             (make-child parent name class inputs
                         :index index :aggregate aggregate :pseudo-inputs pseudo)))
      (cond ((message-child-size spec)
             (let ((size-fn (message-child-size spec)))
               (make-instance 'sequence-aggregate
                              :parent parent :name name
                              :supplied-inputs (list :number-of-elements
                                                     (lambda () (funcall size-fn parent)))
                              :element-maker #'maker)))
            ((message-child-indices spec)
             (let ((indices-fn (message-child-indices spec)))
               (make-instance 'variable-sequence-aggregate
                              :parent parent :name name
                              :supplied-inputs (list :element-index-list
                                                     (lambda () (funcall indices-fn parent)))
                              :element-maker #'maker)))
            (t (make-child parent name class inputs :pseudo-inputs pseudo))))))

;;; A sequence of children.  Its messages (number-of-elements,
;;; list-elements, element, first, last ...) are attached in
;;; builtins.lisp; here only the storage.

(defclass sequence-aggregate (gmop-object)
  ((%element-maker% :initarg :element-maker :reader %element-maker)
   ;; index -> element: read by any thread, stored into holding the cells'
   ;; lock (cells.lisp, "Tables and threads")
   (%elements% :initform (make-shared-table :test 'eql) :reader %elements))
  (:metaclass gmop-class))

(defclass variable-sequence-aggregate (sequence-aggregate)
  ()
  (:metaclass gmop-class))

(defgeneric element-index-valid-p (aggregate index)
  (:documentation "Does AGGREGATE currently have an element at INDEX?"))

(defmethod element-index-valid-p ((aggregate sequence-aggregate) index)
  (and (integerp index) (< -1 index (send aggregate :number-of-elements))))

(defmethod element-index-valid-p ((aggregate variable-sequence-aggregate) index)
  (and (member index (send aggregate :element-index-list)) t))

(defun aggregate-element (aggregate index)
  "The element of AGGREGATE at INDEX, made when first asked for.  It is
made with no lock held and stored holding the cells' lock after a second
look, so every thread that asks for one index is given one object: of two
threads that both made one, the first to store has its element kept, and
the other's, which nothing has seen, is dropped."
  (unless (element-index-valid-p aggregate index)
    (error "~s has no element ~s" aggregate index))
  (let ((elements (%elements aggregate)))
    (or (reading-shared-table (*cells-lock*) (gethash index elements))
        (let ((made (funcall (%element-maker aggregate) aggregate index)))
          (with-cells-lock
            (or (gethash index elements)
                (setf (gethash index elements) made)))))))

(defun aggregate-made-indices (aggregate)
  "The indices AGGREGATE has made elements for, whether or not it still
has them as elements."
  (with-cells-lock
    (loop for index being the hash-keys of (%elements aggregate) collect index)))

(defun aggregate-forget-element (aggregate index)
  "Drop the element AGGREGATE made for INDEX, if any."
  (with-cells-lock
    (remhash index (%elements aggregate))))

(defun change-element-index-list (aggregate change)
  "Set the element-index-list of AGGREGATE, a variable sequence, to what
the function CHANGE answers for the list it has now, and answer the new
list.  CHANGE may signal an error, and may be called more than once: when
another thread has set the list between the reading and the setting, the
list is read again and CHANGE asked again, so of two threads that each
insert an index neither undoes the other's."
  (loop
    (let* ((old (send aggregate :element-index-list))
           (new (funcall change old)))
      (when (set-slot-if-unchanged! aggregate :element-index-list old new)
        (return new)))))
