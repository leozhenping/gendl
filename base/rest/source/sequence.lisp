;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)


(define-object standard-sequence (quantification)
  :documentation (:description "A standard sequence quantification is generated as a result of specifying 
<tt>:sequence (:size [number-expression]))</tt> in an <tt>:objects</tt> specification. Unlike a variable-sequence 
quantification (specified with <tt>:sequence (:indices ...))</tt>), elements cannot be surgically inserted or 
deleted from a standard sequence. If a value upon which the [number-expression] depends becomes modified,
each member of the sequence will be reinstantiated as it is demanded.")

  :input-slots
  (number-of-elements
   child-types)
               
  :computed-slots
  (
   (safe-list-elements (multiple-value-bind (list error)
                           (ignore-errors
                            (let ((result-list nil)
                                  (array (the :array))
                                  (child-types (the child-types)))
                              (dotimes (n (length array) (nreverse result-list))
                                (multiple-value-bind (object error) 
                                    (ignore-errors (%standard-sequence-member% self array n child-types))
                                  (let 
                                      ((child (cond ((typep error 'error)
                                                     (list :object-key (list (make-keyword (the %name%)) n)
                                                           :error error))
                                                    ((typep object 'null-object)
                                                     nil)
                                                    (t object))))
                                    (when child (push child result-list)))))))
                         (if (typep error 'error)
                             (list (list :object-key (make-keyword (format nil "~a[agg]" (the %name%)))
                                         :error error))
                           list)))

   (list-elements-uncached (let ((result-list nil)
                                 (array (the :array))
                                 (child-types (the child-types)))
			     (dotimes (n (length array) (nreverse result-list))
			       (let ((object (%standard-sequence-member% self array n child-types)))
				 (when (not (typep object 'null-object))
				   (push  object result-list))))) :uncached)

   ;; The array is read once: a member is looked up in the array this
   ;; computation began with, so a resize under it cannot send an index
   ;; past the end of a newer array.  (A computation that overlapped the
   ;; resize is invalidated by it and not published.)
   (list-elements (let ((result-list nil)
                        (array (the :array))
                        (child-types (the child-types)))
                    (dotimes (n (length array) (nreverse result-list))
                      (let ((object (%standard-sequence-member% self array n child-types)))
                        (when (not (typep object 'null-object))
                          (push  object result-list))))))
   
   (array
    (let ((number-of-elements (the number-of-elements)))
      (when (or (not (integerp number-of-elements))
                (minusp number-of-elements))
        (error "
The number of elements specified for a ':sequence (:size ...)' 
must evaluate to a non-negative integer. 

In ~s, it evaluated to ~s.

" 
               (append '(the :root) (symbols-as-keywords (reverse (the :root-path))) )
               number-of-elements))
      
      (let* ((current-array (previous-value self :array))
             (child-types (the child-types))
             (new-array (make-array (list number-of-elements) :initial-element nil)))
        
        (dotimes (n (min (length current-array) (length new-array)) new-array)
          (setf (aref new-array n) (aref current-array n))
          (let ((child-type (if (atom child-types) child-types
                              (or (nth n child-types) (first (last child-types))))))
            (when (and (aref new-array n)
                       (not (eql (class-of (aref new-array n)) child-type)))
              (change-class (aref new-array n) child-type)))))))
        
   (first (the (:get-member 0)))
   (last  (the (:get-member (1- (length (the :array)))))))
  
  :functions
  ((instantiated-indices
    ()
    (let (result (array (the :array)))
      (dotimes (n (the :number-of-elements) (nreverse result))
        (when (aref array n) (push n result)))))
   
   (get-member 
    (index)
    (let ((child-types (the child-types))
	  (array (the array)))
      
      (typecase index
	(number
	 (if (>= index (length array))
	     (ecase *out-of-bounds-sequence-reference-action*
	       (:error
		(error "Attempt to access element index ~a in sequence which only has ~a elements, 

the root-path to the sequence is ~s." 
		       index (length array) (cons 'the (reverse (the root-path)))))
	       (:warn
		(warn "Attempt to access element index ~a in sequence which only has ~a elements -- 

the root-path to the sequence is ~s.

  *********** returning nil ************. 

" 
		      index (length array) (cons 'the (reverse (the root-path)))))
	       (:silent nil))
	     (%standard-sequence-member% self array index child-types)))
	(keyword
	 (ecase index
	   (:first (the :first))
	   (:last  (the :last)))))))))


;; FLAG -- this needs a lot of work -- have to truly get rid of
;; members when deactivated, and not answer for indexes which are not
;; present.
;;
(define-object variable-sequence (quantification)
  :documentation (:description "A variable-sequence quantification is generated as a result of specifying 
<tt>:sequence (:indices ...))</tt> in an <tt>:objects</tt> specification. Unlike a normal sequence quantification (specified
with <tt>:sequence (:size ...))</tt>), elements can be surgically inserted and deleted from a variable-sequence.")
                       
  :input-slots
  (:element-index-list
   :child-types)

  :computed-slots
  (;; A real lock since 2026-11-20 (glisp:make-lock made none): insert!,
   ;; delete! and reset! hold it, and so does the making of a member.
   (lock (glisp:make-recursive-lock (format nil "sequence lock for ~s" (the root-path))))

   (ht (progn (the :child-types)
              ;;
              ;; FLAG -- consider increasing initial size or rehash-size
              ;;
              ;; Read by every thread that asks a member, and stored into
              ;; by insert!, delete! and the making of a member.
              (let ((ht (make-hash-table :size (length (the :element-index-list))
                                         #+(or sbcl egcl ecl dotcl) :synchronized #+(or sbcl egcl ecl dotcl) t)))
                (dolist (index (the :element-index-list) ht)
                  (setf (gethash index ht) nil)))) :settable)

   (safe-list-elements (multiple-value-bind (list error)
                           (ignore-errors
                            (let ((result-list nil)
                                  (ht (the ht))
                                  (child-types (the child-types))
                                  (lock (the lock)))
                              (dolist (n (the element-index-list) (nreverse result-list))
                                (multiple-value-bind (object error) 
                                    (ignore-errors (%variable-sequence-member% self ht lock n child-types :skip))
                                  (let 
                                      ((child (cond ((typep error 'error)
                                                     (list :object-key (list (make-keyword (the %name%)) n)
                                                           :error error))
                                                    ((typep object 'null-object)
                                                     nil)
                                                    (t object))))
                                    (when child (push child result-list)))))))
                         (if (typep error 'error)
                             (list (list :object-key (make-keyword (format nil "~a[agg]" (the %name%)))
                                         :error error))
                           list)))
   
   ;; An index deleted while this computation runs is passed over: the
   ;; delete invalidates this computation, which is then not published.
   (list-elements (let ((ht (the ht))
                        (child-types (the child-types))
                        (lock (the lock)))
                    (remove nil
                            (mapcar #'(lambda(index)
                                        (%variable-sequence-member% self ht lock index child-types :skip))
                                    (the :element-index-list)))))

   (number-of-elements (length (the :element-index-list)))
   
   (first (the (:get-member (first (the :element-index-list)))))
   (last  (the (:get-member (first (last (the :element-index-list)))))))
  
  :functions
  ((exists? (index) (gethash index (the ht)))

   ("Void. Resets the variable sequence to its default list of indices (i.e. clears out any inserted or deleted elements and 
re-evaluates the expression to compute the original list of indices)"
    reset!
    ()
    (glisp:with-recursive-lock-held ((the lock))
      (the (restore-slot-default! :element-index-list))
      (the (restore-slot-default! :ht))))
   
   (instantiated-indices () (remove-if-not #'(lambda(index)
                                               (second (multiple-value-list (gethash index (the :ht)))))
                                           (the :element-index-list)))
   
   (get-member 
    (index)
    
    (%variable-sequence-member% self (the ht) (the lock) index (the :child-types) :error))

   (deactivate! (index) (the (:delete! index)))
   
   ("Void. Deletes the element identified with the given index.

:arguments (index \"Integer, Symbol, or other object matching with <tt>eql</tt>. The identifier used when the element was initialized or inserted.\")"
    delete!
    (index)
    (glisp:with-recursive-lock-held ((the lock))
      (the (:set-slot! :ht (the :ht) :remember? nil))
      (remhash index (the ht))
      (the (:modify-attribute! :element-index-list
			       (remove index (the :element-index-list))))))
   
   (activate! (index) (the (:insert! index)))
   
   

   ("Void. Inserts a new element identified with the given index.

:arguments (index \"Integer, Symbol, or other object matching with <tt>eql</tt>. The identifier to be used to access this element.\")"
    insert!
    (index)
    ;; The test and the change are made under one hold of the lock, so
    ;; two inserts of one index cannot both pass the test.
    (glisp:with-recursive-lock-held ((the lock))
      (multiple-value-bind (value found?) 
          (gethash index (the ht))
        (declare (ignore value))
        (if (not found?)
            (progn
              (setf (gethash index (the ht)) nil)
              (the (set-slot! :ht (the ht) :remember? nil))
              (the (set-slot! :element-index-list
                              (append (the element-index-list) (list index)))))
            (error "The element ~a is already active in ~s" index self)))))))



(define-object radial-sequence (standard-sequence)
  :documentation (:description "A radial sequence quantification is generated as a result of specifying 
<tt>:sequence (:radial [number-expression]))</tt> in an <tt>:objects</tt> specification.")

               
  :computed-slots
  (

   
   )
  
  :functions
  (
   
   
   ))


(define-object matrix-sequence (standard-sequence)
  :documentation (:description "A matrix sequence quantification is
generated as a result of specifying <tt>:sequence (:matrix
direction-keyword number direction-keyword number))</tt> in an
<tt>:objects</tt> specification. The direction-keywords can be one of
<tt>:lateral</tt>, <tt>:longitudinal</tt>, and <tt>:vertical</tt>. The
items will be arranged spread out evenly in the directions specified.
Centers can also be provided explicitly based on the indices.  The
indices to a matrix sequence consist of a list of numbers rather than
a single number as with a normal sequence.")


               
  :computed-slots
  ((safe-list-elements (multiple-value-bind (list error)
                           (ignore-errors
                            (let ((result-list nil)
                                  (array (the array))
                                  (child-types (the child-types)))
                              (dotimes (m (array-dimension array 0) (nreverse result-list))
                                (dotimes (n (array-dimension array 1))
                                  (multiple-value-bind (object error) 
                                      (ignore-errors (%matrix-sequence-member% self array m n child-types))
                                    (let 
                                        ((child (cond ((typep error 'error)
                                                       (list :object-key (list (make-keyword (the %name%)) m n)
                                                             :error error))
                                                      ((typep object 'null-object)
                                                       nil)
                                                      (t object))))
                                      (when child (push child result-list))))))))
                         (if (typep error 'error)
                             (list (list :object-key (make-keyword (format nil "~a[agg]" (the %name%)))
                                         :error error))
                           list)))

   
   
   
   (list-elements (let ((result-list nil)
                        (array (the array))
                        (child-types (the child-types)))
                    (dotimes (m (array-dimension array 0) (nreverse result-list))
                      (dotimes (n (array-dimension array 1))
                        (let ((object (%matrix-sequence-member% self array m n child-types)))
                          (when (not (typep object 'null-object))
                            (push  object result-list)))))))
   
   
   (array 
    (let ((standard-axes '(:longitudinal :lateral :vertical))
          (number-of-elements (the number-of-elements)))
      (when (not (listp number-of-elements))
        (error " 
Matrix quantification needs two direction keywords each with
a value evaluating to a number."))
      (let ((axis-1 (first number-of-elements))
            (rows (second number-of-elements))
            (axis-2 (third number-of-elements))
            (columns (fourth number-of-elements)))
        
        (when (not (and (member axis-1 standard-axes)
                        (integerp rows)
                        (member axis-2 standard-axes)
                        (integerp columns)))
          (error "

Malformed Matrix Sequence"))
        
        (the :child-types)
        
        (make-array (list rows columns) :initial-element nil))))
   
   
   (first (the (get-member 0 0)))
   (last (the (get-member (1- (second (the number-of-elements)))
                          (1- (fourth (the number-of-elements)))))))

  
  :functions
  (
   (get-member 
    (row column)
    (let ((child-types (the child-types))
          (array (the array)))
      (typecase row
        (number
         (%matrix-sequence-member% self array row column child-types))
        (keyword
         (ecase row
           (:first (the :first))
           (:last  (the :last)))))))))   



(defun previous-value (object slot)
  "The value SLOT of OBJECT held before it was last invalidated, when that
was remembered (*remember-previous-slot-values?*, remember-children?);
otherwise nil.  Asked from inside the slot's own computation (a
sequence's array, a child made on demand).  Under structural thread
safety that computation holds the cell, whose car is then its own
marker, not %unbound%; until 2026-11-20 this answered nil there, and a
resized sequence or a remade child started from nothing."
  (let ((slot (glisp:intern slot :gdl-acc)))
    (let ((value (slot-value object slot)))
      (when (and (consp value)
                 (let ((occupant (first value)))
                   (or (eq occupant 'gdl-rule::%unbound%)
                       (and (%computing-marker%-p occupant)
                            (eq (%computing-marker%-owner occupant)
                                (glisp:current-thread))))))
        (fourth value)))))


;;; Members are made on first demand.  Two threads asking for the same
;;; member at once each made one, and each went on with its own
;;; (2026-11-20).  A member is now made outside any lock (making one
;;; runs its initialize-instance!) and kept only if no other thread has
;;; stored one in its place meanwhile; the one stored is the one every
;;; asker gets.

(defun %new-sequence-member% (self child-type index)
  (make-object-internal child-type
                        :%name% (list (glisp:intern (symbol-name (the-object self :name-for-display))
                                                    :gdl-acc)
                                      nil t)
                        :%parent% (list (the-object self :parent) nil t)
                        :%root% (gdl-acc::%root% self)
                        :%aggregate% (list self nil t)
                        :%index% (list index nil t)))

(defun %standard-sequence-member% (self array index child-types)
  "The member INDEX of the standard sequence SELF, from ARRAY, made and
stored there if it is not yet.  The store is a compare-and-swap on the
array's slot where the Lisp has one (glisp:cas-svref), else made under a
lock: under a lock, threads making the same members at once waited on
each other, about a millisecond and a half a member on Allegro CL with
eight of them (2026-11-20)."
  (or (aref array index)
      (let ((new (%new-sequence-member%
                  self
                  (if (atom child-types)
                      child-types
                      (or (nth index child-types) (first (last child-types))))
                  index)))
        (flet ((store-under-lock ()
                 (glisp:with-recursive-lock-held ((%slot-init-lock self))
                   (or (aref array index)
                       (setf (aref array index) new)))))
          #+glisp-cas-svref
          (if (simple-vector-p array)
              (progn (glisp:cas-svref array index nil new)
                     (svref array index))
              (store-under-lock))
          #-glisp-cas-svref
          (store-under-lock)))))

(defun %matrix-sequence-member% (self array row column child-types)
  "The member at ROW and COLUMN of the matrix sequence SELF, from ARRAY,
made and stored there if it is not yet."
  (or (aref array row column)
      (let ((new (%new-sequence-member%
                  self
                  (if (atom child-types) child-types (first child-types))
                  (list row column))))
        (glisp:with-recursive-lock-held ((%slot-init-lock self))
          (or (aref array row column)
              (setf (aref array row column) new))))))

(defun %variable-sequence-member% (self ht lock index child-types missing)
  "The member INDEX of the variable sequence SELF, from HT, made and
stored there if it is active and not made yet.  For an index that is not
active: an error when MISSING is :error, nil when it is :skip."
  (multiple-value-bind (value found?) (gethash index ht)
    (cond (value value)
          ((not found?)
           (if (eq missing :error)
               (error "The element ~a is not active in ~s" index self)
               nil))
          (t
           (let ((new (%new-sequence-member% self child-types index)))
             ;; under the lock insert! and delete! hold, so an index
             ;; deleted meanwhile is not brought back
             (glisp:with-recursive-lock-held (lock)
               (multiple-value-bind (value found?) (gethash index ht)
                 (cond (value value)
                       (found? (setf (gethash index ht) new))
                       ((eq missing :error)
                        (error "The element ~a is not active in ~s" index self))
                       (t nil)))))))))
