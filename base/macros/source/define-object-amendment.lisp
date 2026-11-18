;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defmacro define-object-amendment (name mixin-list &rest spec-plist)
  "Supplements or alters an existing GDL object definition. Syntax is similar to that for `define-object`.
Note that there is currently no way to undefine messages defined with this macro, other than redefining the 
original object or restarting the GDL session. Support for surgically removing messages will be added in a
future GenDL release.

An instance made before an amendment (or before its define-object was
compiled again) keeps what it has already computed.  Its children,
hidden-children, leaves and every other cached slot answer as they did
until (the update!) is called on it or on an object above it in its
tree.  A new message answers by name at once, so until then such an
instance can reach a child that its children does not list, and after
a child is removed it still lists one it can no longer reach.  Setting
an input does not bring it up to date: that recomputes what depends on
the input, not what the definition changed.  An instance made
afterwards is current, and so is one that had not been asked yet.  The
sluice calls update! on the models of its open pages when their
definitions are compiled again; anything else you have kept, you
update.

The expansion is the current kernel's (gdl:*kernel*, or the amendment's
own :kernel clause; base/macros/source/kernel.lisp).  The classic
expansion is %define-object-amendment%."  
  (multiple-value-bind (kernel spec-plist) (kernel-clause spec-plist)
    (kernel-expansion :define-object-amendment name mixin-list spec-plist (definition-origin) kernel)))


;;
;; An amendment's expansion calls amend-class-lists and
;; redefine-amended-class when it LOADS, so that what it merges into is
;; the class as it stands then.  Until 2026-10-26 the merge was done
;; while the macro expanded, and its result was written into the
;; expansion: the class's message lists, its superclasses and the slots
;; of its defclass, all as they were when the amendment was COMPILED.
;; Loaded into an image where the class had changed since -- its
;; define-object recompiled with a new slot, or another amendment of it
;; compiled separately -- the amendment put the old lists back, and its
;; defclass dropped the newer slots and their accessors, so those
;; messages failed with no applicable method.  Which messages survived
;; depended on what had been compiled when.
;;

(defun amended-superclass-names (class mixin-list)
  "List of symbols.  The direct superclass names of CLASS with MIXIN-LIST
merged in, as an amendment redefines it.

vanilla-mixin goes LAST, as define-object puts it, and is left out when
another super already inherits it.  A type defined with no mixins has
(vanilla-mixin) as its direct supers, and an amendment that appended a
mixin AFTER it made an inconsistent class precedence list and left the
class broken -- its gdl-acc accessors no longer applied until the type
was defined again (found 2026-10-10)."
  (let* ((merged (remove-duplicates
                  (append (glisp:direct-superclass-names class) mixin-list)
                  :from-end t))
         (others (remove 'vanilla-mixin merged)))
    (if (or (not (member 'vanilla-mixin merged))
            (some #'(lambda(mixin)
                      (let ((class (find-class mixin nil)))
                        (and class
                             (member (find-class 'vanilla-mixin)
                                     (all-superclasses class)))))
                  others))
        others
        (append others (list 'vanilla-mixin)))))

(defun amend-class-lists (class &rest lists)
  "Void.  Merge an amendment's names into CLASS's message lists as they
stand now.  LISTS is a plist from each list's accessor name, as a
keyword (:computed-slots ...), to the amendment's names for it."
  (macrolet ((merge-lists (&rest accessors)
               `(progn
                  ,@(mapcar #'(lambda(accessor)
                                `(setf (,accessor class)
                                       (remove-duplicates
                                        (append (,accessor class)
                                                (getf lists ,(intern (symbol-name accessor) :keyword))))))
                            accessors))))
    (merge-lists messages required-input-slots optional-input-slots defaulted-input-slots
                 computed-slots query-slots settable-computed-slots uncached-computed-slots
                 settable-optional-input-slots settable-defaulted-input-slots
                 functions methods cached-functions cached-methods
                 objects quantified-objects hidden-objects quantified-hidden-objects
                 trickle-down-slots settable-slots)))

(defun redefine-amended-class (name mixin-list)
  "Void.  Redefine the class NAME, amended with MIXIN-LIST, with a slot
for every message its lists name now."
  (let* ((class (find-class name))
         (slots (remove-duplicates
                 (append (make-standard-slots)
                         (make-accessible-slots (computed-slots class))
                         (make-accessible-slots (query-slots class))
                         (make-accessible-slots (settable-computed-slots class))
                         (make-accessible-slots (uncached-computed-slots class))
                         (make-accessible-slots (objects class))
                         (make-accessible-slots (quantified-objects class))
                         (make-accessible-slots (hidden-objects class))
                         (make-accessible-slots (quantified-hidden-objects class))
                         (make-accessible-slots (cached-functions class))
                         (make-accessible-slots (cached-methods class))
                         (make-accessible-slots (required-input-slots class) :inputs? t)
                         (make-accessible-slots (optional-input-slots class) :inputs? t)
                         (make-accessible-slots (settable-optional-input-slots class) :inputs? t)
                         (make-accessible-slots (defaulted-input-slots class) :inputs? t)
                         (make-accessible-slots (settable-defaulted-input-slots class) :inputs? t))
                 :key #'first)))
    (eval `(defclass ,name ,(amended-superclass-names class mixin-list) ,slots
             (:metaclass gdl-class)))))


(defmacro %define-object-amendment% (name mixin-list 
                                     &key input-slots 
                                       computed-slots
                                       objects
                                       hidden-objects
                                       functions
                                       methods
                                       documentation
                                       trickle-down-slots
                                       query-slots)

  (check-syntax name input-slots computed-slots objects hidden-objects 
                functions methods documentation trickle-down-slots query-slots)

  (clear-metaclass-caches)

  (with-gdl-message-symbols
      ()
      (let ((message-ht (make-hash-table :size (length messages))))
        (dolist (message messages)
          (push message (gethash message message-ht)))
        (let ((duplicates (let (duplicates)
                            (maphash #'(lambda(key val)
                                         (if (consp (rest val)) 
                                             (push key duplicates))) message-ht) duplicates)))
          (let ((duplicates (remove-if #'(lambda(dup) (member dup method-syms)) duplicates)))
            (when duplicates
              (error "duplicate slot name~p: ~{~a~^, ~}" 
                     (length duplicates) (sort duplicates #'string-lessp :key #'symbol-name))))))


      (let* ((supers (amended-superclass-names (find-class name) mixin-list))
	     (class (gensym)))

        (reserved-word-warning-or-error name messages supers)

        `(let ((,class (find-class ',name)))
	   ,(when (and *compile-documentation-database?* documentation)
              `(when *load-documentation-database?*
	         (setf (gdl-documentation ,class) ',documentation)))

           ;; The class's lists, its superclasses and its defclass come
           ;; from the class as it stands when this LOADS, not as it
           ;; stood when it was compiled (see amend-class-lists).
           (amend-class-lists ,class
                              :messages ',messages
                              :required-input-slots ',required-input-slot-syms
                              :optional-input-slots ',optional-input-slot-syms
                              :defaulted-input-slots ',defaulted-input-slot-syms
                              :computed-slots ',computed-slot-syms
                              :query-slots ',query-slot-syms
                              :settable-computed-slots ',settable-computed-slot-syms
                              :uncached-computed-slots ',uncached-computed-slot-syms
                              :settable-optional-input-slots ',settable-input-slot-syms
                              :settable-defaulted-input-slots ',settable-defaulted-input-slot-syms
                              :functions ',function-syms
                              :methods ',method-syms
                              :cached-functions ',cached-function-syms
                              :cached-methods ',cached-method-syms
                              :objects ',object-syms
                              :quantified-objects ',quantified-object-syms
                              :hidden-objects ',hidden-object-syms
                              :quantified-hidden-objects ',quantified-hidden-object-syms
                              :trickle-down-slots ',(append object-syms quantified-object-syms hidden-object-syms
                                                            quantified-hidden-object-syms trickle-down-slot-syms)
                              :settable-slots ',(append required-input-slot-syms settable-input-slot-syms
                                                        settable-defaulted-input-slot-syms settable-computed-slot-syms))

           ;; So that the defclass below reaches every class under this
           ;; one (see glisp:finalize-class-tree).
           (glisp:finalize-class-tree ,class)
         
           (eval-when (:compile-toplevel :load-toplevel :execute) (glisp:begin-redefinitions-ok))

           (redefine-amended-class ',name ',mixin-list)
           

           (eval-when (:compile-toplevel  :load-toplevel :execute) (glisp:end-redefinitions-ok))
       
           
           ;;
           ;; FLAG -- make sure these next two are ok. 
           ;;
           ,@(message-generics (set-difference messages (append method-syms cached-method-syms)))
                 
           ,(input-slots-generics (append (group-remark-strings (remove-if-not #'(lambda(item)
                                                                                   (or (symbolp item) (stringp item)))
                                                                               input-slots))
                                          (remove-if-not #'consp input-slots)))


           ;; FLAG -- consider pre-cooking these expression lists
           ;;
       
           ,@(input-slots-section name (group-remark-strings (remove-if-not #'(lambda(item)
                                                                                (or (symbolp item) (stringp item)))
                                                                            input-slots)))

       
           ,@(optional-input-slots-section 
              name (remove-if-not #'(lambda(slot) (and (consp slot) (null (rest (rest (strip-strings slot))))))
                                  input-slots))

           ,@(optional-input-slots-section 
              name (remove-if-not 
                    #'(lambda(slot) 
                        (and (consp slot) 
                             (member :settable (rest (rest (strip-strings slot))))
                             (not (member :defaulting (rest (rest (strip-strings slot)))))))
                    input-slots))

           ,@(optional-input-slots-section 
              name (remove-if-not #'(lambda(slot) 
                                      (and (consp slot) 
                                           (member :defaulting (rest (rest (strip-strings slot))))
                                           (not (member :settable (rest (rest (strip-strings slot)))))))
                                  input-slots) t)
       
           ,@(optional-input-slots-section
              name (remove-if-not 
                    #'(lambda(slot) 
                        (and (consp slot) 
                             (member :settable (rest (rest (strip-strings slot))))
                             (member :defaulting (rest (rest (strip-strings slot))))))
                    input-slots) t)
              
           ,@(computed-slots-section 
              name (remove-if-not #'(lambda(slot) (and (consp slot) (null (rest (rest (strip-strings slot))))))
                                  computed-slots))
           
           ,@(functions-section 
              name (mapcar #'(lambda(slot)
                               (if (stringp (first slot))
                                   (list (first slot) (second slot) nil (third slot))
                                   (list (first slot) nil (second slot))))
                           (remove-if-not #'(lambda(slot) (and (consp slot) (eql (first (rest (rest (strip-strings slot))))
                                                                                 :uncached)))
                                          computed-slots)))
           
           ,@(computed-slots-section 
              name (remove-if-not #'(lambda(slot)
                                      (and (consp slot) (eql (first (rest (rest (strip-strings slot)))) 
                                                             :settable)))
                                  computed-slots))
       
           ,@(computed-slots-section name query-slots :query? t)
       
           ,@(objects-section name objects) ,@(objects-section name hidden-objects) 
       
           ,@(functions-section name functions)
       
           ,@(methods-section name methods)
       
           ,@(trickle-down-slots-section 
              (append object-syms quantified-object-syms hidden-object-syms 
                      quantified-hidden-object-syms trickle-down-slot-syms))

	   #+nil
           (defmethod gdl-rule::%object-keywords%
               ((,self-arg ,name))
             (remove-duplicates
              (append ',object-syms ',quantified-object-syms
                      (when (next-method-p) (call-next-method)))))

           
	   (eval-when (:load-toplevel)
	     (let ((class (find-class ',name)))
	       (dolist (super (cons class (all-superclasses class)))
	         (let ((ht (or (gethash super *class-used-by-hash*)
			       (setf (gethash super *class-used-by-hash*)
				     (glisp:make-sans-value-hash-table)))))
		   (setf (gethash class ht) t)))
	       (maphash #'(lambda(key value)
			    (declare (ignore value))
			    (setf (gethash key *message-list-hashes*) nil))
		        (gethash class *class-used-by-hash*))))


	   (clear-metaclass-caches)))))

