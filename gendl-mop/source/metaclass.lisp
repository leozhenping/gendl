;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The metaclass.  A Gendl-MOP object type is a CLOS class of
;;;; metaclass GMOP-CLASS whose direct slot definitions are message
;;;; specs.  CLOS's own COMPUTE-SLOTS gathers, for each message name,
;;;; the direct specs along the class precedence list, most specific
;;;; first: that list is the message's inheritance chain (mixin
;;;; composition over the linearized ancestry), and it is all the
;;;; "method dispatch" a message ever needs.  Values live in cells on
;;;; the instance (cells.lisp), reached through SLOT-VALUE-USING-CLASS,
;;;; so (slot-value obj 'gdl-acc::foo) and (the foo) are the same thing.
;;;;
;;;; The classic kernel's gdl-class carries the same facts as lists of
;;;; symbols per category (computed-slots, required-input-slots,
;;;; objects, trickle-down-slots ...) filled in by the define-object
;;;; expansion; the dispatch lives in generic functions gdl-slots::foo
;;;; with a method per defining class.  Here the per-class lists are
;;;; the direct slot definitions and the dispatch is the chain.

(in-package :gendl-mop)

;;; Allegro's file compiler makes a class of a non-standard metaclass
;;; at compile time, so the metaclass and what its initforms call must
;;; exist then too.
(eval-when (:compile-toplevel :load-toplevel :execute)

(defun make-weak-key-table ()
  (make-hash-table :test 'eq
                   #+ccl :weak #+ccl :key
                   #+sbcl :weakness #+sbcl :key
                   #+egcl :weakness #+egcl :key
                   #+dotcl :weakness #+dotcl :key
                   #+allegro :weak-keys #+allegro t))

(defclass gmop-class (standard-class)
  ((message-table :initform nil :accessor %message-table
                  :documentation "keyword -> effective slot definition, rebuilt at finalization.")
   (message-order :initform nil :accessor %message-order
                  :documentation "The message keywords in definition order, the most specific class's first.")
   (instances :initform (make-weak-key-table) :reader class-instances
              :documentation "Live instances, weakly held, so a redefinition can find them.
Stored into and walked holding the cells' lock, and never read otherwise.")
   (clauses :initarg :clauses :initform nil :accessor class-clauses
            :documentation "The define-object clauses as last given: the class's own spec, as data.")
   (direct-trickle-down :initarg :trickle-down :initform nil :accessor class-direct-trickle-down)
   (doc-plist :initarg :doc-plist :initform nil :accessor class-doc-plist)))

(defmethod validate-superclass ((class gmop-class) (super standard-class)) t)

) ; eval-when

(defclass message-direct-slot-definition (message-spec standard-direct-slot-definition) ())

;;; A clause's documentation string reaches the spec's own slot through
;;; the :documentation initarg, which the standard slot definition takes
;;; too.  Some implementations keep that initarg for themselves and do
;;; not pass it on to a subclass's slots, leaving the spec's own slot
;;; empty; the standard reader still has the string there.
(defmethod spec-documentation :around ((spec message-direct-slot-definition))
  (or (call-next-method) (documentation spec t)))

(defclass message-effective-slot-definition (standard-effective-slot-definition)
  ((chain :initform nil :accessor message-chain
          :documentation "The direct specs for this message, most specific first.")))

;;; Settability is a property of the effective slot definition's CLASS,
;;; decided from the most specific spec when the class is finalized:
;;; the MAP's settable and non-settable slot supertypes.  set-slot! and
;;; (setf slot-value) dispatch on it (dispatch.lisp, refuse-non-settable),
;;; so a message that is not settable is refused by the type of its
;;; slot definition and not by a table consulted at run time.
(defclass settable-message-effective-slot-definition (message-effective-slot-definition) ())
(defclass non-settable-message-effective-slot-definition (message-effective-slot-definition) ())

(defmethod direct-slot-definition-class ((class gmop-class) &rest initargs)
  (if (getf initargs :category)
      (find-class 'message-direct-slot-definition)
      (call-next-method)))

(defvar *direct-slotds-being-merged* nil)

(defmethod effective-slot-definition-class ((class gmop-class) &rest initargs)
  (declare (ignore initargs))
  ;; the direct definitions come most specific first, so the first
  ;; message spec is the one that answers the message
  (let ((spec (find-if (lambda (d) (typep d 'message-spec)) *direct-slotds-being-merged*)))
    (cond ((null spec) (call-next-method))
          ((settable-spec-p spec) (find-class 'settable-message-effective-slot-definition))
          (t (find-class 'non-settable-message-effective-slot-definition)))))

(defmethod compute-effective-slot-definition ((class gmop-class) name direct-slotds)
  (declare (ignore name))
  (let* ((*direct-slotds-being-merged* direct-slotds)
         (esd (call-next-method)))
    (when (typep esd 'message-effective-slot-definition)
      (setf (message-chain esd)
            (remove-if-not (lambda (d) (typep d 'message-spec)) direct-slotds)))
    esd))

;;; A class's message table is filled before the class has it and never
;;; changed after: a redefinition makes a new one.  So it is read with no
;;; lock on any Lisp, and two threads that both rebuild it leave two tables
;;; that say the same, of which the class keeps the one stored last.
(defun rebuild-message-table (class)
  (let ((table (make-hash-table :test 'eq))
        (order nil))
    (dolist (esd (class-slots class))
      (when (typep esd 'message-effective-slot-definition)
        (setf (gethash (message-name (first (message-chain esd))) table) esd)))
    ;; Definition order, as the classic kernel's message-list gives it: the
    ;; class's own messages in clause order, then each superclass's.
    (dolist (c (class-precedence-list class))
      (when (typep c 'gmop-class)
        (dolist (d (class-direct-slots c))
          (when (typep d 'message-spec)
            (pushnew (message-name d) order)))))
    (setf (%message-order class) (nreverse order)
          (%message-table class) table)))

(defmethod finalize-inheritance :after ((class gmop-class))
  (rebuild-message-table class))

(defun class-message-table (class)
  ;; a class met before it is finalized is finalized as a definition is
  ;; made, one thread at a time
  (unless (class-finalized-p class)
    (with-definitions-lock
      (unless (class-finalized-p class) (finalize-inheritance class))))
  (or (%message-table class) (rebuild-message-table class)))

(defun class-message (class name)
  "The effective slot definition of message NAME on CLASS, or nil."
  (values (gethash name (class-message-table class))))

(defun class-message-order (class)
  (class-message-table class)
  (%message-order class))

(defun class-trickle-down-messages (class)
  "The messages CLASS trickles down to its descendants: the
:trickle-down-slots of it and its mixins, and, as in the classic kernel,
every :objects and :hidden-objects message of theirs."
  (let ((names nil))
    (dolist (c (class-precedence-list class) names)
      (when (typep c 'gmop-class)
        (dolist (n (class-direct-trickle-down c)) (pushnew n names))
        (dolist (d (class-direct-slots c))
          (when (and (typep d 'message-spec) (object-category-p (message-category d)))
            (pushnew (message-name d) names)))))))

(defun all-subclasses (class)
  "CLASS and every class under it, each once."
  (let ((seen nil))
    (labels ((walk (c)
               (unless (member c seen)
                 (push c seen)
                 (mapc #'walk (class-direct-subclasses c)))))
      (walk class))
    seen))

;;; The root of every object: the real CLOS slots an instance needs
;;; underneath its messages.  Its messages (parent, root, children,
;;; set-slot! ...) are attached in builtins.lisp by AMEND-OBJECT, as a
;;; first exercise of the run-time surface.  The classic kernel's counterpart
;;; is vanilla-mixin, mixed into every define-object automatically; here
;;; ensure-object appends gmop-object the same way.

(defclass gmop-object ()
  (;; read by any thread while another, holding the cells' lock, adds a
   ;; cell: a shared table (cells.lisp, "Tables and threads")
   (%cells% :initform (make-shared-table :test 'eq)
            :reader %cells)
   (%parent% :initarg :parent :initform nil :accessor %parent)
   (%name% :initarg :name :initform nil :accessor %name)
   (%index% :initarg :index :initform nil :accessor %index)
   (%aggregate% :initarg :aggregate :initform nil :accessor %aggregate
                :documentation "For an element of a sequence, the aggregate that holds it.")
   (%supplied-inputs% :initarg :supplied-inputs :initform nil :accessor %supplied-inputs
                      :documentation "plist keyword -> thunk, from the parent's clause or make-object.")
   (%own-specs% :initform nil :accessor %own-specs
                :documentation "alist keyword -> message-spec: this instance's private amendments."))
  (:metaclass gmop-class))

(defmethod initialize-instance :after ((object gmop-object) &key)
  (with-cells-lock
    (setf (gethash object (class-instances (class-of object))) t)))

(defmethod print-object ((object gmop-object) stream)
  (print-unreadable-object (object stream)
    (format stream "~a" (class-name (class-of object)))
    (cond ((null (%parent object)) (format stream " root"))
          (t (format stream " ~a~@[[~a]~]" (%name object) (%index object))))))

(defun instance-cell (object name)
  "OBJECT's cell for the message NAME, made when first asked for.  Made
holding the cells' lock, after a second look: two threads that both find
none must come away with the same cell, or each would compute into its
own and one of the two, with its dependency edges, would be lost."
  (let ((cells (%cells object)))
    (or (reading-shared-table (*cells-lock*) (gethash name cells))
        (with-cells-lock
          (or (gethash name cells)
              (setf (gethash name cells) (%make-cell object name)))))))

;;; (slot-value obj 'gdl-acc::foo) == (the foo); (setf slot-value) == set-slot!;
;;; slot-boundp == "has a value memoized"; slot-makunbound == restore-slot-default!.

(defmethod slot-value-using-class ((class gmop-class) (object gmop-object)
                                   (esd message-effective-slot-definition))
  (send object (message-keyword (slot-definition-name esd))))

(defmethod (setf slot-value-using-class) (value (class gmop-class) (object gmop-object)
                                          (esd message-effective-slot-definition))
  (set-slot! object (message-keyword (slot-definition-name esd)) value))

(defmethod slot-boundp-using-class ((class gmop-class) (object gmop-object)
                                    (esd message-effective-slot-definition))
  ;; SHARED-INITIALIZE asks this of every slot in CLASS-SLOTS order, and
  ;; the order is the implementation's: dotcl, like Closette, puts the
  ;; most specific class's slots first, so a message slot is asked about
  ;; before gmop-object's %cells% has its table.  No table, no value.
  (let ((cell (and (slot-boundp object '%cells%)
                   (reading-shared-table (*cells-lock*)
                     (gethash (message-keyword (slot-definition-name esd)) (%cells object))))))
    (and cell (cell-fresh-p cell) t)))

(defmethod slot-makunbound-using-class ((class gmop-class) (object gmop-object)
                                        (esd message-effective-slot-definition))
  (restore-slot-default! object (message-keyword (slot-definition-name esd)) :force? t)
  object)
