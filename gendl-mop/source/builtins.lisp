;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The messages every object answers (the classic kernel's vanilla-mixin,
;;;; base/rest/source/vanilla-mixin.lisp), attached to the root class
;;;; at load time through the run-time surface itself; and the
;;;; messages of the two sequence aggregates (standard-sequence and
;;;; variable-sequence there, base/rest/source/sequence.lisp).  The
;;;; amendments name their kernel, since this file loads under
;;;; whatever gdl:*kernel* the image has.

(in-package :gendl-mop)

(defun hidden-child-p (child)
  (and (typep child 'gmop-object) (send child :hidden?)))

(define-object-amendment gmop-object ()
  :kernel :mop
  :input-slots
  (("Plist. What the parent's :parameters clause supplied; an input not
given any other way is looked up here." %parameters% nil)
   ("Boolean. A child answering t is left out of its parent's children." hidden? nil)
   ("Keyword or symbol. The name the parent's clause gave this object, or
its type for a root." name-for-display (if (the parent) (the name) (the type)))
   ("String. The name for display, and the index of an element."
    strings-for-display (format nil "~a~@[ ~a~]" (the name-for-display) (the index))))

  :computed-slots
  (("The object this one is a child of, or nil." parent (%parent self))
   ("The top of the tree." root (if (the parent) (the parent root) self))
   ("Boolean. True for the object at the top of the tree." root? (null (the parent)))
   ("Keyword. The name the parent's clause gave this object." name (%name self))
   ("The index of an element of a sequence, else nil." index (%index self))
   ("Symbol. The object's type." type (class-name (class-of self)))
   ("For an element of a sequence, the aggregate holding it." aggregate (%aggregate self))
   (first? (and (the aggregate) (eql (the index) (the aggregate first-index))))
   (last? (and (the aggregate) (eql (the index) (the aggregate last-index))))
   ("The next element of the sequence this one is in, or nil."
    next (and (the aggregate) (the aggregate (element-after (the index)))))
   ("The previous element of the sequence this one is in, or nil."
    previous (and (the aggregate) (the aggregate (element-before (the index)))))
   ("List. The way from this object up to the root: a name, or (name index) for an element, per step."
    root-path (when (the parent)
                (cons (if (the index) (list (the name) (the index)) (the name))
                      (the parent root-path))))
   ("List of objects. Every child from :objects, in definition order, sequences flattened into their elements, hidden? children left out."
    children (loop for name in (message-list self :categories '(:object))
                   for child = (send self name)
                   if (typep child 'sequence-aggregate)
                     append (remove-if #'hidden-child-p (the-object child list-elements))
                   else unless (hidden-child-p child) collect child))
   ("List of objects. Every child from :hidden-objects, sequences flattened."
    hidden-children (loop for name in (message-list self :categories '(:hidden-object))
                          for child = (send self name)
                          if (typep child 'sequence-aggregate)
                            append (the-object child list-elements)
                          else collect child))
   ("Boolean. True when this object has no children." leaf? (null (the children)))
   ("List of objects. The leaves of the tree under this object, itself if a leaf."
    leaves (if (the leaf?) (list self) (loop for child in (the children) append (the-object child leaves))))
   ("List of symbols. The direct superclasses of this object's type."
    direct-mixins (mapcar #'class-name (class-direct-superclasses (class-of self))))
   ("List of symbols. Every superclass of this object's type, most specific first."
    all-mixins (mapcar #'class-name (rest (class-precedence-list (class-of self)))))
   ("Plist. The :documentation of this object's type." documentation (class-doc-plist (class-of self))))

  :functions
  (("List of keywords. The messages this object answers, as the classic
message-list answers: :category one of the classic names or their aliases
(:required-input-slots, :optional-input-slots, :settable-optional-input-slots,
:defaulted-input-slots, :settable-defaulted-input-slots, :computed-slots,
:settable-computed-slots, :uncached-computed-slots, :functions, :objects,
:quantified-objects, :hidden-objects, :quantified-hidden-objects,
:trickle-down-slots) or :all; :message-type :global or :local;
:base-part-type; :return-category?; :sort-order; :filter."
    message-list (&key (category :all) (message-type :global) return-category?
                       base-part-type (sort-order :unsorted) (filter :normal))
    (classic-message-list self :category category :message-type message-type
                               :return-category? return-category? :base-part-type base-part-type
                               :sort-order sort-order :filter filter))
   (evaluate (message &rest args) (apply #'send self message args))
   (set-slot! (message value &rest keys) (apply #'set-slot! self message value keys))
   (set-slots! (plist &rest keys) (apply #'set-slots! self plist keys))
   (toggle-slot! (message) (set-slot! self message (not (send self message))))
   (restore-slot-default! (message &rest keys) (apply #'restore-slot-default! self message keys))
   (restore-slot-defaults! (messages &rest keys)
    (dolist (message messages) (apply #'restore-slot-default! self message keys)))
   (update! () (update! self))
   (slot-status (message) (slot-status self message))
   (slot-source (message) (message-source self message))
   (message-source (message) (message-source self message))
   (slot-documentation (message) (message-documentation self message))
   (message-documentation (message) (message-documentation self message))
   (follow-root-path (path) (follow-root-path self path))
   (mixins (&key (local? t)) (if local? (the direct-mixins) (the all-mixins)))))

;;; Sequences.  Elements are made on demand and kept across a change of
;;; size or index list; an element's parent is the aggregate's parent
;;; and its name the clause's, as in the classic kernel.

(defmethod gdl::kernel-aggregate-p ((object sequence-aggregate)) t)

(define-object-amendment sequence-aggregate ()
  :kernel :mop
  :input-slots
  ((number-of-elements 0))
  :computed-slots
  ((list-elements (loop for i below (the number-of-elements) collect (aggregate-element self i)))
   (first-index 0)
   (last-index (1- (the number-of-elements)))
   (first (aggregate-element self (the first-index)))
   (last (aggregate-element self (the last-index))))
  :functions
  ((element (index) (aggregate-element self index))
   (get-member (index) (aggregate-element self index))
   (element-after (index)
    (and (< (1+ index) (the number-of-elements)) (aggregate-element self (1+ index))))
   (element-before (index)
    (and (plusp index) (aggregate-element self (1- index))))
   ;; the indices are listed holding the cells' lock and judged after, with
   ;; none held: judging one asks the sequence a message
   (instantiated-indices ()
    (remove-if-not (lambda (index) (element-index-valid-p self index))
                   (aggregate-made-indices self)))))

(define-object-amendment variable-sequence-aggregate ()
  :kernel :mop
  :input-slots
  ((element-index-list nil :settable))
  :computed-slots
  ((number-of-elements (length (the element-index-list)))
   (list-elements (mapcar (lambda (index) (aggregate-element self index)) (the element-index-list)))
   (first-index (first (the element-index-list)))
   (last-index (first (last (the element-index-list)))))
  :functions
  ((element-after (index)
    (let ((tail (member index (the element-index-list))))
      (and (second tail) (aggregate-element self (second tail)))))
   (element-before (index)
    (let ((position (position index (the element-index-list))))
      (and position (plusp position)
           (aggregate-element self (nth (1- position) (the element-index-list))))))
   (exists? (index) (and (member index (the element-index-list)) t))
   ;; Each works the new list out from the list as it stands and sets it
   ;; only if no other thread has set one meanwhile
   ;; (change-element-index-list): until 2026-12-05 two threads that each
   ;; inserted an index could both start from one list, and the second set
   ;; undid the first.
   (insert! (index)
    (change-element-index-list
     self (lambda (indices)
            (when (member index indices)
              (error "~s already has an element ~s" self index))
            (append indices (list index)))))
   (delete! (index)
    (prog1 (change-element-index-list
            self (lambda (indices)
                   (unless (member index indices)
                     (error "~s has no element ~s" self index))
                   (remove index indices)))
      (aggregate-forget-element self index)))
   (reset! () (restore-slot-default! self :element-index-list))))
