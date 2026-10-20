;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)




(defun all-inputs (symbol)
  (cond ((atom symbol)
         (all-inputs-single symbol))
        ((consp symbol)
         (remove-duplicates
          (apply #'append
                 (mapcar #'(lambda(sym)
                             (let ((all (all-inputs-single sym)))
                               (when (consp all) all)))
                         symbol))))
        (t (error "symbol is ~s which doesn't compute.~%" symbol))))


(defun all-inputs-single (symbol)
  (let ((class (find-class symbol nil))
        (gdl-class (find-class 'gdl-class)))
    (if class 
        (let ((supers (remove-if-not #'(lambda(class)
                                         (eql (class-of class) gdl-class))
                                     (cons class (find-all-superclasses class)))))
          (apply #'append
                 (mapcar #'(lambda(super)
                             (append (required-input-slots super)
                                     (optional-input-slots super)
                                     (defaulted-input-slots super)
                                     (settable-optional-input-slots super)
                                     (settable-defaulted-input-slots super))) 
                         supers)))
      :no-class)))


(defun message-list (self category depth base-part-type)
  
  (setq category (normalize-category-name category))
  (let* ((method (nth depth (compute-applicable-methods 
                             #'gdl-rule::%message-list% 
                             (list self t t t))))

         (class (first (glisp:gl-method-specializers method)))
         
         (base-superclasses (when base-part-type
                              (cons (find-class base-part-type)
                                    (find-all-superclasses (find-class base-part-type))))))
    (when (or (null base-part-type)
              (not (member class base-superclasses))
              ;;(not (eql base-part-type type))
              )
      
      (let ((unfiltered
             (case category
               (:all 
                (mapcan #'(lambda(cat)
                            (mapcan #'(lambda(message)
                                        (list message cat))
                                    (let ((keys 
					   (if *sort-children?*
					       (safe-sort (mapcar #'symbol-keyword 
								  (category-messages cat class))
							  #'string<)
					       (mapcar #'symbol-keyword 
								  (category-messages cat class)))))
                                      keys)))
                        *message-categories*))
               (otherwise (let ((messages (mapcar #'symbol-keyword 
                                                  (category-messages category class))))
                            (mapcan #'(lambda(message)
                                        (list message category))
                                    messages))))))
        (let ((messages (plist-keys unfiltered))
              (cats (plist-values unfiltered)))
          (mapcar #'(lambda(mess cat) (list mess cat)) messages cats))))))


(defun category-messages (category class)
  "List of symbols. The messages CLASS itself defines in CATEGORY.  A
cached function is listed among the :functions: the class keeps it in
a list of its own, and without this it was in no category at all, so
the message list, the inspector and describe_object left it out."
  (if (eql category :functions)
      ;; An amendment can make a plain function cached: then it is in both.
      (remove-duplicates (append (functions class) (cached-functions class)) :from-end t)
      (funcall (glisp:intern (symbol-name category) :gdl) class)))


(defun normalize-category-name (name)
  (ecase name
    ((:all :required-input-slots :optional-input-slots :settable-optional-input-slots
      :defaulted-input-slots :settable-defaulted-input-slots :computed-slots :query-slots 
      :settable-computed-slots :uncached-computed-slots 
      :functions :objects :quantified-objects :hidden-objects 
      :quantified-hidden-objects :trickle-down-slots) name)
    (:modifiable-required-inputs :required-input-slots)
    (:optional-inputs :optional-input-slots)
    (:modifiable-optional-inputs :settable-optional-input-slots)
    (:defaulted-inputs :defaulted-input-slots)
    (:modifiable-defaulted-inputs :settable-defaulted-input-slots)
    (:attributes :computed-slots)
    (:query-attributes :query-slots)
    (:modifiable-attributes :settable-computed-slots)
    (:uncached-attributes :uncached-computed-slots)
    (:methods :functions)
    (:parts :objects)
    (:quantified-parts :quantified-objects)
    (:pseudo-parts :hidden-objects)
    (:quantified-pseudo-parts :quantified-hidden-objects)
    (:descendant-attributes :trickle-down-slots)))

(defun old-category-name (name)
  (ecase name 
    (:all name)
    (:required-input-slots :required-inputs)
    (:optional-input-slots :optional-inputs )
    (:defaulted-input-slots :defaulted-inputs )
    (:computed-slots :attributes )
    (:query-slots :query-attributes )
    (:settable-computed-slots :modifiable-attributes )
    (:uncached-computed-slots :uncached-attributes )
    (:functions :methods )
    (:objects :parts )
    (:quantified-objects :quantified-parts )
    (:hidden-objects :pseudo-parts )
    (:quantified-hidden-objects :quantified-pseudo-parts )
    (:trickle-down-slots :descendant-attributes )
    ((:required-inputs :optional-inputs :defaulted-inputs
      :attributes :query-attributes :modifiable-attributes
      :methods :parts :quantified-parts :pseudo-parts
      :quantified-pseudo-parts :descendant-attributes :uncached-attributes) name)))

     

(defun get-remarks (message-list)
  (let (result-list on-remark?  on-message?
        (current-remark-string nil))
    (dolist (element message-list (nreverse result-list))
      (cond ((eql element :remark) (setq on-remark? t))
            (on-remark?  
             (setq current-remark-string (if current-remark-string
                                             (string-append current-remark-string element)
                                           element))
             (setq on-remark? nil on-message? t))
            
            (on-message?  
             (push element result-list)
             (push current-remark-string result-list)
             (setq current-remark-string nil on-message? nil))))))


(defparameter *reserved-words-hash* (make-hash-table))


;;
;; FLAG -- consider a scheme for controlling the overriding of your
;; own mixins as well, perhaps allowing for a list of
;; overridable-slots.
;;

(defun reserved-words-for (mixins)
  (apply #'append
	 (mapcar 
	  #'(lambda(mixin)
	      (when (member (glisp:intern (package-name (symbol-package mixin)) :keyword) *packages-to-lock*)
		(or (gethash mixin *reserved-words-hash*)
		    (setf (gethash mixin *reserved-words-hash*)
			  (mapcar 
			   #'(lambda(word) (glisp:intern word :gdl-acc))
			   (set-difference 
			    (the-object (make-object mixin) message-list)
			    (append
			     (the-object (make-object mixin) (message-list :category :hidden-objects))
			     (the-object (make-object mixin) (message-list :category :functions))
			     (the-object (make-object mixin) (message-list :category :required-input-slots))
			     (the-object (make-object mixin) (message-list :category :optional-input-slots))
			     (the-object (make-object mixin) (message-list :category :settable-optional-input-slots))
			     (the-object (make-object mixin) (message-list :category :defaulted-input-slots))
			     (the-object (make-object mixin) (message-list :category :settable-defaulted-input-slots)))))))))
	  mixins)))


(defun reserved-word-warning-or-error (name messages mixins)
  (unless (and (atom name) (member (glisp:intern (package-name (symbol-package name)) :keyword) *packages-to-lock*))
    (let* ((reserved-words (reserved-words-for mixins))
	   (reserved-violations (intersection messages reserved-words))
	   (length (length reserved-violations)))
      (when reserved-violations 
        (let ((is-or-are (if (= length 1) "is" "are"))
              (s-or-blank (if (= length 1) "" "s"))
              (a-or-blank (if (= length 1) "a " "")))
                               
          (funcall (if *error-on-reserved-words?*
                       #'error
                     #'warn)
                   "The symbol~a listed below ~a ~areserved word~a and should not be used as ~a 
GDL message name~a or child object input name~a. 

~a.

~{ ~a~^~%~}


"
                   s-or-blank
                   is-or-are
                   a-or-blank
                   s-or-blank
                   a-or-blank
                   s-or-blank
                   s-or-blank
                   (if *error-on-reserved-words?*
                       "You can override this error (AT YOUR OWN RISK) 
by setting *error-on-reserved-words?* to nil."
                     "NOTE that you are getting a warning instead of an error because
*error-on-reserved-words?* is changed from its default of t and set to nil. This is RISKY
and you should proceed this way only if you really know what you are doing.")
                   (safe-sort reserved-violations #'string-lessp :key #'string)))))))


(defmacro expand-defclass-metaclass (name supers slots-body)
  `(defclass ,name ,supers (,@slots-body) (:metaclass gdl-class)))


(defmacro with-gdl-message-symbols ((&rest specs) &rest body)
  
  `(let ((messages (mapcan #'(lambda(section)
                               (mapcar #'(lambda(item)
                                           (make-rule-symbol (if (symbolp item) item (first-symbol item))))
                                       (remove-if-not #'(lambda(item)
                                                          (or (consp item) (symbolp item))) section)))
                           (list input-slots computed-slots objects hidden-objects functions methods)))

         (required-input-slot-syms (mapcar #'make-rule-symbol (remove-if-not #'symbolp input-slots)))
        
         (optional-input-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                           (remove-if-not #'(lambda(slot) 
                                                              (and (consp slot) (null (rest (rest (strip-strings slot)))))) 
                                                          input-slots)))
        
         (defaulted-input-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                            (remove-if-not 
                                             #'(lambda(slot) 
                                                 (and (consp slot) 
                                                      (member :defaulting (rest (rest (strip-strings slot))))
                                                      (not (member :settable (rest (rest (strip-strings slot)))))))
                                             input-slots)))
        
         (settable-input-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                           (remove-if-not 
                                            #'(lambda(slot) 
                                                (and (consp slot) 
                                                     (member :settable (rest (rest (strip-strings slot))))
                                                     (not (member :defaulting (rest (rest (strip-strings slot)))))))
                                            input-slots)))
        
        
         (settable-defaulted-input-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                                     (remove-if-not 
                                                      #'(lambda(slot) 
                                                          (and (consp slot) 
                                                               (member :settable (rest (rest (strip-strings slot))))
                                                               (member :defaulting (rest (rest (strip-strings slot))))))
                                                      input-slots)))
        
         (computed-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                     (remove-if-not #'(lambda(slot) (and (consp slot) (null (rest (rest (strip-strings slot)))))) 
                                                    computed-slots)))
        
         (query-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol) query-slots))
        
         (trickle-down-slot-syms (mapcar #'make-rule-symbol (remove-if-not #'symbolp trickle-down-slots)))
        
         (settable-computed-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                              (remove-if-not #'(lambda(slot)
                                                                 (and (consp slot) 
                                                                      (member :settable (rest (rest (strip-strings slot))))))
                                                             computed-slots)))
         
         (uncached-computed-slot-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                              (remove-if-not #'(lambda(slot)
                                                                 (and (consp slot) 
                                                                      (member :uncached (rest (rest (strip-strings slot))))))
                                                             computed-slots)))
         
         
        
         (function-syms (mapcar (compose #'make-rule-symbol #'first-symbol) 
                                (remove-if #'(lambda(function)
                                               (member (second (strip-strings function)) 
                                                       (list :cached :cached-eql :cached-= :cached-eq 
                                                             :cached-equal :cached-equalp)))
                                           functions)))

         (method-syms (mapcar (compose #'make-rule-symbol #'first-symbol) 
                              (remove-if #'(lambda(method)
                                             (member (second (strip-strings method)) 
                                                     (list :cached :cached-eql :cached-= :cached-eq 
                                                           :cached-equal :cached-equalp))) methods)))

        
         (cached-function-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                       (remove-if-not #'(lambda(function)
                                                          (member (second (strip-strings function)) 
                                                                  (list :cached :cached-eql :cached-= :cached-eq 
                                                                        :cached-equal :cached-equalp)))
                                                      functions)))

         (cached-method-syms (mapcar (compose #'make-rule-symbol #'first-symbol)
                                     (remove-if-not #'(lambda(method)
                                                        (member (second (strip-strings method)) 
                                                                (list :cached :cached-eql :cached-= :cached-eq 
                                                                      :cached-equal :cached-equalp)))
                                                    methods)))
         
         
         (object-syms 
          (mapcar (compose #'make-rule-symbol #'first-symbol) 
                  (remove-if #'(lambda(part) 
                                 (intersection (list :quantify :sequence)
                                               (plist-keys (rest (strip-strings part))))
                                 ) 
                             objects)))
        
         (quantified-object-syms 
          (mapcar (compose #'make-rule-symbol #'first-symbol)
                  (remove-if-not #'(lambda(part) 
                                     (intersection (list :quantify :sequence)
                                               (plist-keys (rest (strip-strings part))))
                                     ) 
                                 objects)))
        
         (hidden-object-syms 
          (mapcar (compose #'make-rule-symbol #'first-symbol) 
                  (remove-if #'(lambda(part) 
                                 (intersection (list :quantify :sequence)
                                               (plist-keys (rest (strip-strings part))))
                                 ) 
                             hidden-objects)))
        
         (quantified-hidden-object-syms 
          (mapcar (compose #'make-rule-symbol #'first-symbol)
                  (remove-if-not #'(lambda(part) 
                                     (intersection (list :quantify :sequence)
                                               (plist-keys (rest (strip-strings part))))
                                     )
                                 hidden-objects)))
         

	 ,@(when (getf specs :new)
             `((old-message-keys '+old-message-keys+)
               (new-message-keys '+new-message-keys+)
               (symbol-arg '+symbol-arg+)
               (symbols-arg '+symbols-arg+)
               (non-settables-arg '+non-settables-arg+)
               (ht-arg '+ht-arg+)
               (message-arg '+message-arg+)
               (depth-arg '+depth-arg+)
               (category-arg '+category-arg+)
               (message-type-arg '+message-type-arg+)
               (base-part-type-arg '+base-part-type-arg+)
               (class-arg '+class-arg+)))


	 
         ;;,@
	 #+nil
	 (when (getf specs :new)
             `((old-message-keys (gensym))
               (new-message-keys (gensym))
               (symbol-arg (gensym))
               (symbols-arg (gensym))
               (non-settables-arg (gensym))
               (ht-arg (gensym))
               (message-arg (gensym))
               (depth-arg (gensym))
               (category-arg (gensym))
               (message-type-arg (gensym))
               (base-part-type-arg (gensym))
               (class-arg (gensym)))))
     ,@body))
