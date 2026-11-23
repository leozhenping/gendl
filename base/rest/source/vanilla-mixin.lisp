;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defun vanilla-finalization (obj)
  (format t "Finalizing ~s...~%" obj))

(defmethod gdl-slots::object-keywords ((basis t) &rest args)
  (declare (ignorable args) (optimize (speed 2)(debug 3)(safety 1))))

(defmethod gdl-slots::object-keywords ((basis gdl-basis) &rest args)
  (declare (ignorable args) (optimize (speed 2)(debug 3)(safety 1))))


(defun gdl-rule::%trickle-down-try% (self)
  (let ((self-class (class-of self)))
    (or (gdl::trickle-down-cache self-class)
	(setf (gdl::trickle-down-cache self-class)
	      (let ((classes
		      (remove-if-not #'(lambda(cla) (eql (class-of cla)
							 (find-class 'gdl-class)))
		      		     (cons (class-of self)
					   (mapcar #'find-class (the all-mixins))))))
		(let* ((trickles
			 (remove-duplicates
			  (apply #'append
				 (mapcar #'(lambda(class)
					     (trickle-down-slots class))
					 classes))))
		       (ht (glisp:make-sans-value-hash-table :size (length trickles))))
		  (dolist (trickle trickles ht)
		    (setf (gethash (make-keyword trickle) ht) t))))))))

(defun class-child-keywords (self hidden?)
  "List of keywords, fresh.  The messages of SELF that are child objects,
sequences among them; with HIDDEN?, its hidden ones instead.

The answer is the same for every instance of a class, so it is kept
with the class, in the metaclass's objects-cache and
hidden-objects-cache, which clear-metaclass-caches empties after every
define-object and define-object-amendment.  The cache is a cons of the
generation the list was worked out in (*metaclass-cache-generation*) and
the list, so that a class with no child objects is remembered as well:
that is most primitives.  It is believed only in its own generation.
Several threads may fill a class's cache at once, with no lock: each
works out the same list and the last one stored stays.  A thread that
was working its list out from the old definitions while a define-object
cleared the caches stores it carrying the old generation, and the next
caller works it out again; before 2026-11-18 that list stayed as the
class's until the next define-object of any class.  A class
clear-metaclass-caches would not clear (any metaclass but gdl-class
itself) is asked every time, as every class was before."
  (let ((class (class-of self)))
    (flet ((ask ()
             (if hidden?
                 (append (the-object self (message-list :category :hidden-objects))
                         (the-object self (message-list :category :quantified-hidden-objects)))
                 (append (the-object self (message-list :category :objects))
                         (the-object self (message-list :category :quantified-objects))))))
      (if (eq (class-of class) (find-class 'gdl-class))
          ;; The generation is read before the cache and before asking.
          (let* ((generation *metaclass-cache-generation*)
                 (cache (if hidden? (hidden-objects-cache class) (objects-cache class))))
            (unless (and cache (eq (car cache) generation))
              (setq cache (cons generation (ask)))
              (if hidden?
                  (setf (hidden-objects-cache class) cache)
                  (setf (objects-cache class) cache)))
            (copy-list (cdr cache)))
          (ask)))))

(defparameter *binding-lock* (glisp:make-recursive-lock "binding-lock")
  "Real recursive lock (R0, response-lock retirement prerequisite):
serializes the set-slot!/set-slots! bodies, including the root's
%version-tree% bookkeeping (push/nconc + sort + getf setf), which is not
thread-safe on its own.  This was a no-op stub lock through 2026-07; the
gwl response lock incidentally serialized it until structural mode made
concurrent sets reachable.")

(defparameter *structural-binding-lock*
  (glisp:make-recursive-lock "structural-binding-lock")
  "Serializes structural-mode setter/invalidation walks.  The demand
path never takes this lock.")

(defvar *pending-remote-unbinds* :none
  "Inside a walk on this thread: the list of (object slot) for the remote
objects the walk reached, which are told once the walk is over.
Outside one: :none.")

(defun %call-as-walk% (function)
  "Calls FUNCTION as one walk: under *structural-binding-lock*, with
interrupts of this thread deferred, so that a time limit cannot leave a
set or an invalidation half made (until 2026-11-20 it could: the
dependants not yet reached stayed bound to old values with nothing left
to reach them).  A walk calls no application code.  The requests that
tell remote objects of the change are made afterwards, outside the walk:
outside its lock, with interrupts as they were, and able to start walks
of their own.  Inside a walk already running on this thread FUNCTION is
simply called."
  (if (listp *pending-remote-unbinds*)
      (funcall function)
      (let ((remotes nil))
        (multiple-value-prog1
            (let ((*pending-remote-unbinds* nil))
              (multiple-value-prog1
                  (glisp:with-recursive-lock-held (*structural-binding-lock*)
                    (glisp:without-interrupts (funcall function)))
                (setq remotes (reverse *pending-remote-unbinds*))))
          (dolist (remote remotes)
            (the-object (first remote) (unbind-remote-slot (second remote))))))))

(defmacro %with-walk% (&body body)
  "BODY as one walk (%call-as-walk%).  Inside a walk already running on
this thread, which is every step of a walk but its first, BODY is run
as it stands."
  `(flet ((%walk-body% () ,@body))
     (declare (dynamic-extent #'%walk-body%))
     (if (listp *pending-remote-unbinds*)
         (%walk-body%)
         (%call-as-walk% #'%walk-body%))))

(define-object vanilla-mixin* ()
  
  :no-vanilla-mixin? t
  
  :documentation (:description "Vanilla-Mixin is automatically
inherited by every object created in GDL. It provides basic messages
which are common to all GDL objects defined with the define-object
macro, unless `:no-vanilla-mixin? t` is specified at the
toplevel of the define-object form.  It is never named in a mixin
list: define-object adds it by itself.")
  
  :input-slots
  (
   (remember-children? nil)
   
   (remote-id nil :settable)
   
   (quantify-box (or (the parent) self))
   
   (transitory-slots nil)
   ;;(%name% :toplevel :settable) ;; :settable causes issues with expanded input methods
   (%name% :toplevel) 
   (%parent% nil)
   (%aggregate% nil)
   (%index% nil :settable)
   
   ("String or List of Strings. Determines how the name of objects of
this type will be printed in most places.  This defaults to the
name-for-display (generally the part's name as specified in its
parent), followed by an index number if the part is an element of a
sequence."  strings-for-display (format
                                 nil "~a~a~a" (the :name-for-display)
                                 (if (the :index) " " "")
                                 (or (the :index) "")))
   (parent-tree nil)
   
   ("List of GDL Instances. Additional objects to display in Tatu
    tree. Typically this would be a subset of
    hidden-children. Defaults to NIL."  
    visible-children nil)
   
   
   
   
   ("GDL Instance. The root-level node in this object's \"tree\" (instance hierarchy)."
    root (if (the :parent) (the :parent :root) self))
   
   ("Boolean. Indicates whether the object should effectively be a hidden-object even if specified in :objects. Default is nil." 
    hidden? nil)

   (display-controls nil)

   (color-hex (let ((color-symbol (getf (the display-controls) :color)))
                (when color-symbol (if (eql (aref (format nil "~a" color-symbol) 0) #\#)
                                       color-symbol
                                     (gethash color-symbol *color-table*)))))

   

   ("List of GDL Instances. All objects from the :objects specification, including elements of sequences
 as flat lists. Any children which throw errors come back as a plist with error information"
    safe-children (remove-if #'(lambda(obj) 
                                 (and (typep obj 'vanilla-mixin) (the-object obj hidden?)))
                             (mapcan #'(lambda (part-keyword)
                                         (multiple-value-bind (part error)
                                             (ignore-errors (the (evaluate part-keyword)))
                                           (cond ((typep error 'error)
                                                  (list (list :object-key part-keyword :error error)))
                                                 (;;(typep part 'null-object)
                                                  (the-object part null-part?)
                                                  nil)
                                                 ((typep part 'quantification)
                                                  (copy-list (the-object part safe-list-elements)))
                                                 (t (list part)))))
                                     (the :%object-keywords%)))))


  :computed-slots
  ((object-unique-id (let ((id (glisp:increment-object-counter)))
		       (when *track-object-lifecycles?*
			 (setf (gethash id *object-weak-hash*) self))
		       id))
   
   (null-part? (typep self 'null-part))
   
   ("Symbol. The GDL Type of this object."
    type (class-name (class-of self)))
   
   ("GDL Instance. The parent of this object, or NIL if this is the root object."
    parent (the :%parent%))
   
   ("List of GDL Objects. A Collection of the leaf nodes of the given object."
    leaves (maptree self #'identity #'(lambda(object)(the-object object leaf?))))
   
   ("List of GDL Objects. A Collection of the leaf nodes of the given object."
    leaves-uncached (maptree self #'identity #'(lambda(object)(the-object object leaf?)) #'never :children-uncached) :uncached)
   
   (viewable-slots nil)
   
   (query-plist nil :settable)
   (%parameters% (when (the parent) 
                   (gdl-inputs::%parameters% (the parent) 
                                             (the %name%) 
                                             self)))
   
   ;;(%trickle-down-slots% (gdl-rule::%trickle-down-slots% self))

   (%trickle-down-slots% (gdl-rule::%trickle-down-try% self) :uncached)

   ;; the class's table (define-object's %settable-slots% method):
   ;; uncached, so an instance never keeps a copy the class has moved on from
   (%settable-slots% (gdl-rule::%settable-slots% self) :uncached)

   #+nil
   (%object-keywords% (mapcar #'make-keyword (the object-keywords)))

   ;;
   #+nil
   (%object-keywords% (let ((unsorted
                              (mapcar #'make-keyword (gdl-rule::%object-keywords% self))))
                        (if *sort-children?* (sort unsorted #'string-lessp) unsorted)))

   #+nil
   (%object-keywords% (safe-sort (append (the (message-list :category :objects))
                                         (the (message-list :category :quantified-objects)))
                                 #'string-lessp))


   ;; The names of an object's children are its class's to say, so they
   ;; are kept with the class (class-child-keywords, above this
   ;; definition) and each instance reads them from there.  Until
   ;; 2026-11-17 every instance ran message-list twice here: about a
   ;; millisecond for each object of a tree, and most of what `leaves'
   ;; and `children' cost.  The variants above stay as the record of
   ;; what was tried before.
   (%object-keywords% (let ((unsorted (class-child-keywords self nil)))
                        (if *sort-children?* (safe-sort unsorted #'string-lessp) unsorted)))
                          
   

   ;;(%hidden-object-keywords% (mapcar #'make-keyword (gdl-rule::%hidden-object-keywords% self)))
   #+nil
   (%hidden-object-keywords% (safe-sort (append (the (message-list :category :hidden-objects))
                                                (the (message-list :category :quantified-hidden-objects)))
                                        #'string-lessp))

   (%hidden-object-keywords% (let ((unsorted (class-child-keywords self t)))
                               (if *sort-children?* (safe-sort unsorted #'string-lessp) unsorted)))


   ("Keyword symbol. The part's simple name, derived from its object specification in the parent or from
  the type name if this is the root instance."
    name-for-display (make-keyword (the %name%))) ;;(gdl-acc::%name% self)

   
   (%name-for-display% (make-keyword (the %name%)))
   
   ("List of Symbols. Lists the direct superclasses of the type of this object."
    direct-mixins (the (mixins :local? t)))
   
   ("List of Symbols. Lists all the superclasses of the type of this object."
    all-mixins (the (mixins :local? nil)))
   
   
   
   ("GDL Instance. In an element of a sequence, this is the container object which holds all elements."
    aggregate (the :%aggregate%))
   
   ("Integer. Sequential index number for elements of a sequence, NIL for singular objects."
    index (the :%index%))
   
   ("List of GDL Instances. All objects from the :objects specification, including elements of sequences
 as flat lists."
    children-uncached (remove-if #'(lambda(obj) 
                            (and (typep obj 'vanilla-mixin) (the-object obj hidden?)))
                        (mapcan #'(lambda (part-keyword)
                                    (let ((part (the (evaluate part-keyword))))
                                      (when (not (the-object part null-part?))
                                        (if (typep part 'quantification)
                                            (the-object part list-elements-uncached)
                                          (list part)))))
                                (the :%object-keywords%))) :uncached)

   ("List of GDL Instances. All objects from the :objects specification, including elements of sequences
 as flat lists."
    children (remove-if #'(lambda(obj) 
                            (and (typep obj 'vanilla-mixin) (the-object obj hidden?)))
                        (mapcan #'(lambda (part-keyword)
                                    (let ((part (the (evaluate part-keyword))))
                                      (when (not (the-object part null-part?))
                                        (if (typep part 'quantification)
                                            (copy-list (list-elements (the-object part)))
                                            ;;(list-elements (the-object part))
                                            
                                          (list part)))))
                                (the :%object-keywords%))))
   
   
   
   
   #+nil
   ("Boolean. T if this object has no children, NIL otherwise."
    leaf? (null (the :children-uncached)))
   
   ("Boolean. T if this object has no children, NIL otherwise."
    leaf? (null (the :children)))
   
   ("List of GDL Instances. All objects from the :hidden-objects specification, including elements of sequences
 as flat lists."
    hidden-children (mapcan #'(lambda (part-keyword)
                                (let ((part (the (evaluate part-keyword))))
                                  (if (typep part 'quantification)
                                      (copy-list (list-elements (the-object part)))
                                    (list part))))
                            (remove-if #'(lambda(key) (member (make-keyword key) (the %internal-hidden-object-keywords%)))
                                       (the :%hidden-object-keywords%))))
   
   
   ("List of GDL Instances. All objects from the :hidden-objects specification, including elements of sequences
 as flat lists. Any children which throw errors come back as a plist with error information"
    safe-hidden-children (remove-if #'(lambda(obj) 
                                 (and (typep obj 'vanilla-mixin) (the-object obj hidden?)))
                             (mapcan #'(lambda (part-keyword)
                                         (multiple-value-bind (part error)
                                             (ignore-errors (the (evaluate part-keyword)))
                                           (cond ((typep error 'error)
                                                  (list (list :object-key part-keyword :error error)))
                                                 (;;(typep part 'null-object)
                                                  (the-object part null-part?)
                                                  nil)
                                                 ((typep part 'quantification)
                                                  (copy-list (the-object part safe-list-elements)))
                                                 (t (list part)))))
                                     (the :%hidden-object-keywords%))))
   
   
   (%internal-hidden-object-keywords% nil)
   
   
 
   
   
   ("Boolean. T iff this part has NIL as its parent and therefore is the root node."
    root? (null (the :parent)))
   
   ("List of Symbols or of Pairs of Symbol and Integer. Indicates the path through
the instance hierarchy from the root to this object. Can be used in conjunction with
the `follow-root-path` GDL function to return the actual instance."
    root-path (when (the :parent)
                (cons (if (the :index)
                          (cons (the :%name-for-display%) (ensure-list (the :index)))
                        (the :%name-for-display%))
                      (the :parent :root-path))))
   
   ("List of Symbols or of Pairs of Symbol and Integer. Indicates the path through
the instance hierarchy from the local root to this object. Can be used in conjunction with
the `follow-root-path` GDL function to return the actual instance."
    root-path-local (unless (eql self (the root))
                      (cons (if (the :index)
                                (cons (the :%name-for-display%) (ensure-list (the :index)))
                              (the :%name-for-display%))
                            (the :parent :root-path-local))))
   
   
   (root-path-string (replace-substring
                      (replace-substring
                       (replace-substring (format nil "~a" (the root-path)) " " "_") "(" "_") ")" "_"))

   
   ("Boolean. For elements of sequences, T iff there is no previous element."
    first? (when (the index) (= (the :index) 0)))
   
   ("Boolean. For elements of sequences, T iff there is no next element."
    last? (when (the index) (= (the :index) (1- (the :aggregate :number-of-elements)))))
   
   ("GDL Instance. For elements of sequences, returns the next part in the sequence."
    next (when (the index) (the :aggregate (:get-member (1+ (the :index))))))
   
   ("GDL Instance. For elements of sequences, returns the previous part in the sequence."
    previous (when (the index) (the :aggregate (:get-member (1- (the :index))))))
   
   ;;(finalization #'vanilla-finalization)
   
   )

  :functions
  ((object-keywords
    ()
    (declare (optimize (speed 2)(debug 3)(safety 1)))
    (let* ((my-class (class-of self))
           (superclass-objects (call-next-method))
           (current-messages (messages my-class))
           (remaining-from-supers
             (set-difference superclass-objects current-messages)))
      (remove-duplicates
       (append (objects my-class) (quantified-objects my-class)
               remaining-from-supers))))


   ("Void. Sets giving slot to its boolean opposite.
&args (slot \"Keyword symbol. Name of the slot as a keyword symbol.\")"
    toggle-slot! (slot) (the (set-slot! slot (not (the (evaluate slot))))))

   (initialize-instance! ())
      
   (ignore-messages-from ())
   
   ("Void. Restores all settable-slots in this instance to their default values."
    restore-all-defaults!
    ()
    
    (maphash #'(lambda(key val) 
                 (declare (ignore val))
                 (unless (member key *identity-messages*)
                   (the (restore-slot-default! key))))
             (the %settable-slots%)))


   (restore-node!
    ()
    (let ((settables (let (result)
                       (maphash #'(lambda(key val) 
                                    (declare (ignore val)) (push key result)) (the %settable-slots%))
                       (nreverse result))))
      (the (restore-slot-defaults! (set-difference settables *identity-messages*)))))

   ("Multiple Values: Total root-paths affected and total slots
affected.  Reverts any \"remembered\" bashed slots, starting from the
root, to their default values. Note that any call to `set-slot!` or
`set-slots!` or any use of web form-controls will result in
\"remembered values\". Note that there is a `:remember?` keyword
argument to `set-slot!` which defaults to `t` but if you specify it as
`nil`, you can bash values without having them \"remembered\" and such
slots would not be affected by this function." restore-root! (&key root-paths-to-ignore)
        (let ((root-paths 0)(messages 0))
          (dolist (entry (gdl-acc::%version-tree% (the root)))
            (destructuring-bind (root-path &rest plist) entry
              (when (and plist (not (member root-path root-paths-to-ignore :test #'equalp)))
                (incf root-paths)
                (let ((node (with-error-handling () (the root (follow-root-path root-path)))))
                  (when node
                    (dolist (key (plist-keys plist))
                      (incf messages)
                      (with-error-handling () (the-object node (restore-slot-default! key)))))))))
          (glisp:with-recursive-lock-held (*binding-lock*)
            (setf (gdl-acc::%version-tree% (the root)) nil))
          (values root-paths messages)))

   
   ;;
   ;; restore-tree! has been sunsetted. 
   ;;
   ("Void. Restores all settable-slots in this instance, and
recursively in all descendant instances, to their default values."
     restore-tree!
     (&key (quick? t)
           (keep-function #'always)
           (prune-function #'never)
           (child-function (lambda(node) (the-object node safe-children))))

     (let ((node (if (and (the parent) (the parent root?)
                          (defaulting (the parent root-object-object))
                          (eql (the parent root-object-object) self))
                     (the parent) self)))
       (if quick?
           (progn
             (glisp:with-recursive-lock-held (*binding-lock*)
               (setf (gdl-acc::%version-tree% node) nil))
             (the-object node (update! :immune-message-keys (list :root-object-object
                                                                  :root-object-type)))
             (unless (eql self node) (the-object node root-object-object update!)))
           (maptree  self 
                     (lambda(node) (when (typep node 'gdl::gdl-basis) (the-object node restore-node!)))
                     keep-function
                     prune-function
                     child-function))))
   
   ;;
   ;; FLAG -- remove this defunct version. 
   ;; 
   #+nil
   ("Void. Restores all settable-slots in this instance, and recursively in all descendant instances,
to their default values."
      restore-tree!
      (&key (quick? t)
            (keep-function #'always)
            (prune-function #'never)
            (child-function (lambda(node) (the-object node safe-children))))
      (if quick?
          (progn
            (setf (gdl-acc::%version-tree% self) nil)
            (the update!))
          (maptree  self 
                    (lambda(node) (when (typep node 'gdl::gdl-basis) (the-object node restore-node!)))
                    keep-function
                    prune-function
                    child-function)))
   
   
   ("GDL Instance. Using this instance as the root, follow the reference chain
represented by the given path.
:arguments (path \"List of Symbols or Pairs of Symbol and Integer\")"
    follow-root-path
    (path)
    ;; Each step is sent as a message, with its index, if it has one,
    ;; passed as it stands.  Until 2026-11-20 the path was spliced into
    ;; a the-object form and handed to eval, which evaluated whatever
    ;; stood in an index position as Lisp; and a path may come from a
    ;; request.
    (let ((object self))
      (dolist (step (reverse path) object)
        (setq object
              (if (consp step)
                  (the-object object ((evaluate (first step)) (:apply (rest step))))
                  (the-object object (evaluate step)))))))

   
   ("List of Symbols. Returns the names of the immediate superclasses of this object.

:&key ((local? t) \"Boolean. Indicates whether to give only direct mixins 
or all mixins from the entire inheritance hierarchy.\")"
    mixins (&key (local? t)) 
    (mapcar #'class-name (find-all-superclasses (class-of self) local?)))
      

   ("NIL. Restores the value of the given slot to its default, thus \"undoing\" any forcibly set value
 in the slot. Any dependent slots in the tree will respond accordingly when they are next demanded. 
 Note that the slot must be specified as a keyword symbol (i.e. prepended with a colon (\":\")), 
 otherwise it will be evaluated as a variable according to normal Lisp functional evaluation rules.
 :arguments (slot \"Keyword Symbol\")
 :key (force? \"Boolean. Specify as t if you want to force non-settable slots to recompute (e.g. 
reading from databases or external files). Defaults to nil.\")"
    restore-slot-default!
    (attribute &key (force? *force-restore-slot-default?*))
    (when (or force? (eql (the (slot-status attribute)) :set))
      (%note-set-inside-computation% :restore-slot-default! self attribute)
      ;; Under the lock set-slot! takes: the two edit the same
      ;; version tree, and until 2026-11-20 restore held nothing.
      (glisp:with-recursive-lock-held (*binding-lock*)
        (let (*leaf-resets*)
          (let ((slot (glisp:intern (symbol-name attribute) :gdl-acc)))
            (unless (eq (first (ensure-list (slot-value self slot))) 'gdl-rule::%unbound%)
              (if *run-with-structural-thread-safety?*
                  ;; The structural walk keeps a settable slot's pinned
                  ;; value in place by design (it is the legacy
                  ;; clear-the-notify-list); a restore must ALSO
                  ;; invalidate the cell itself, on the same cons, under
                  ;; the binding lock -- the setter's discipline with
                  ;; %unbound% published in place of a value.  Until
                  ;; 2026-09-09 this branch skipped the unbind on the
                  ;; strength of a comment, and restore-slot-default! was
                  ;; a no-op for every set slot in structural mode.
                  (%with-walk%
                    (let ((cell (slot-value self slot)))
                      (if (consp cell)
                          (%restore-slot-in-cell% self slot cell)
                          (unbind-dependent-slots self slot))))
                  (progn
                    (unbind-dependent-slots self slot)
                    (setf (slot-value self slot)
                          (if (or *remember-previous-slot-values?* (the remember-children?))
                              (list 'gdl-rule::%unbound% nil nil (first (slot-value self slot)))
                              'gdl-rule::%unbound%))))))
          (let ((root (let ((maybe-root (the :root)))
                        (if (the-object maybe-root root?)
                            maybe-root
                            (the-object maybe-root parent))))
              
                ;;(root-path (remove :root-object-object (the root-path)))
                (root-path (the root-path))
              
                )
            ;;
            ;; FLAG -- this pushnew should never be necessary...
            ;;
            (pushnew (list root-path)
                     (gdl-acc::%version-tree% root) :test #'equalp :key #'(lambda(item) (list (first item))))
            (setf (rest (assoc root-path (gdl-acc::%version-tree% root) :test #'equalp)) 
                  (remove-plist-key  (rest (assoc root-path
                                                  (gdl-acc::%version-tree% root) :test #'equalp)) attribute))

            (setf (gdl-acc::%version-tree% root)
                  (double-length-sort (gdl-acc::%version-tree% root))))

          (when *eager-setting-enabled?*
            (dolist (reset *leaf-resets*)
              (the-object (first reset) (evaluate (second reset)))))))))
   
   
   (restore-attribute-default! (attribute) (the (restore-slot-default! attribute)))

   ("nil. Restores the value of the given slots to their defaults, thus \"undoing\" any forcibly set values
 in the slots. Any dependent slots in the tree will respond accordingly when they are next demanded. 
 Note that the slots must be specified as keyword symbols (i.e. prepended with colons (\":\")), 
 otherwise they will be evaluated as variables according to normal Lisp functional evaluation rules.

:arguments (slots \"List of Keyword Symbols\")
 
:&key ((force? *force-restore-slot-default?*) \"Boolean. Indicates whether the slot values should be unbound, regardless of whether it had actually been bashed previously.\")

"

    restore-slot-defaults!
    (attribute-list &key (force? *force-restore-slot-default?*))
    (mapc #'(lambda (attribute) (the (:restore-slot-default! attribute :force? force?)))
          attribute-list))
   
   (restore-attribute-defaults! (attribute-list) 
                                (the (restore-slot-defaults! attribute-list)))


   (set-slot-if-needed!
    (slot value &key (ensure-lists? *ensure-lists-when-bashing?*) (infer-types? t))
    (when *debug?* (print-variables slot value infer-types?))
    (let ((current (the (evaluate slot)))
          (remember? (not (member slot (the transitory-slots)))))
      
      (when (typep current 'pathname) (setq current (format nil "~a" current)))
      
      (if infer-types?
          (etypecase current
            (string (let ((new value))
                      (when *debug?* (print-variables current value new))
                      (unless (string= new current) 
                        (the (set-slot! slot new :remember? remember?)))))
            (keyword (let ((new (make-keyword value)))
                       (when *debug?* (print-variables current value new))
                       (unless (eql new current) 
                         (the (set-slot! slot new :remember? remember?)))))
            (list (let ((new 
                         (cond ((and (null current)
                                     (eql (read-safe-string value) t)) t)
                               (ensure-lists? (ensure-list value))
                               (t value))))
                    (when *debug?* (print-variables current value new))
                    (unless (equalp new current) (the (set-slot! slot new)))))
            (number (let ((new (or (let ((result (ignore-errors 
                                                  (read-safe-string value))))
                                     (when (numberp result) result)) 0)))
                      (when *debug?* (print-variables current value new))
                      (unless (= new current) 
                        (the (set-slot! slot new :remember? remember?)))))
            (symbol (let ((new (ignore-errors (read-safe-string value))))
                      (when *debug?* (print-variables current value new))
                      (unless (eql new current) 
                        (the (set-slot! slot new :remember? remember?))))))
        (let ((equality-function (if (and (stringp value) (stringp current))
                                     #'string= #'equalp)))
          (unless (funcall equality-function value current)
            (the (set-slot! slot value :remember? remember?)))))))


;;
;; FLAG -- %version-tree%'s structure has an external consumer: do not
;; change its shape without telling the application developers who read it.
;;



   ("NIL. Forcibly sets the value of the given slot to the given value. The slot must be defined
as `:settable` for this to work properly. Any dependent slots in the tree will 
respond accordingly when they are next demanded. Note that the slot must be specified as a keyword 
symbol (i.e. prepended with a colon (\":\")), otherwise it will be evaluated as a variable according 
to normal Lisp functional evaluation rules.

<p>
Note also that this should not be called, directly or indirectly, from
inside a cached computation: the body of a computed slot, a child's
input, a cached function, or a function one of those calls. A
computation that changes the model while it works its answer out
leaves the dependency records in a state nothing else produces. Every
such call is counted in `*sets-inside-computations*` (listed by
`sets-inside-computations`) and handed to
`*set-inside-computation-hook*`, and is warned of as
`*set-inside-computation-warnings*` says. Set slots from a function
called from outside any computation.
</p>
 :arguments (slot \"Keyword Symbol\"
             value \"Lisp Object. (e.g. Number, String, List, etc.)\")

 :&key ((remember? t) \"Boolean. Determines whether to save in current version-tree.\"
        (warn-on-non-toplevel? t) \"Boolean. NIL declines the warning for a call made from inside a cached computation; the call is still counted.\"
        (override-non-settable? *override-non-settables?*) \"Boolean. For a slot that is not settable: nil (the default since 2026-10-29) refuses the set with a continuable error of type `non-settable-slot`; t sets it after a `non-settable-slot-warning`.  Every such attempt is counted in `*non-settable-sets*` and reported to `*non-settable-set-hook*`.\")"
    set-slot!
    (attribute value &key (remember? t) (warn-on-non-toplevel? t) (override-non-settable? *override-non-settables?*)
               (re-sort? t) (keys-to-ignore (list :%primary?%)) (keys-to-forget (list :query-plist :cookies-received :view-toggle)))

    (when (member attribute keys-to-forget) (setq remember? nil))
    
    (unless (member attribute keys-to-ignore)
      (unless (or (gethash attribute (the %settable-slots%))
                  (member attribute (the (message-list :category :required-input-slots))))
        ;; counted, handed to *non-settable-set-hook*, then refused
        ;; (non-settable-slot, continuable) or, with override, warned
        (%note-non-settable-set% self attribute value override-non-settable?))
    
      ;; Counted and handed to *set-inside-computation-hook* whenever a
      ;; cached computation is running on this thread; the warning is the
      ;; caller's to decline, the count is not.
      (%note-set-inside-computation% :set-slot! self attribute warn-on-non-toplevel?)
      (glisp:with-recursive-lock-held (*binding-lock*)
        (unless (eql attribute :%primary?%)
          (when (not *run-with-dependency-tracking?*)
            (error "Dependency Tracking must be enabled in order to forcibly
set slot values. 

Please setq the variable `*run-with-dependency-tracking?*' to T,
make a fresh root-level object, and start again."))
          (let (*leaf-resets*)
            (let ((slot (glisp:intern (symbol-name attribute) :gdl-acc)))
              (%set-slot-value% self slot value))
            (when remember?
              (let ((root (let ((maybe-root (the :root)))
                            (if (the-object maybe-root root?)
                                maybe-root
                                (the-object maybe-root parent))))
                    (root-path (the root-path)
                               ;;(remove :root-object-object (the root-path))
                               ;;(the root-path)
                               ))

                (cond ((and (gdl-acc::%version-tree% root)
                            (not (find root-path (gdl-acc::%version-tree% root)
                                       :test #'equalp :key #'first)))
                       (nconc (gdl-acc::%version-tree% root)
                              (list (list root-path))))
                      ((null (gdl-acc::%version-tree% root))
                       (setf (gdl-acc::%version-tree% root) 
                             (list (list root-path)))))

                (when (the primary?)
                  (setf (getf (rest (assoc root-path (gdl-acc::%version-tree% root) :test #'equalp)) :%primary?%)
                        t))
              
                (when re-sort?
                  
                  (setf (gdl-acc::%version-tree% root)
                        (double-length-sort (gdl-acc::%version-tree% root)))
                
                  (let ((non-root (remove nil (gdl-acc::%version-tree% root) :key #'first))
                        (root-list (find nil (gdl-acc::%version-tree% root) :key #'first)))
                    (let ((primaries (remove-if-not #'(lambda(item)
                                                        (or (getf (rest item) :%primary?%)
                                                            (getf (rest item) :element-index-list)))
                                                    non-root))
                          (non-primaries (remove-if #'(lambda(item)
                                                        (or (getf (rest item) :%primary?%)
                                                            (getf (rest item) :element-index-list)))
                                                    non-root)))
                      (setf (gdl-acc::%version-tree% root)
                            (cons (or root-list (list nil))
                                  (append primaries non-primaries))))))
            
                (setf (getf (rest (assoc root-path (gdl-acc::%version-tree% root) :test #'equalp)) attribute)
                      value)))
      
            (when *eager-setting-enabled?*
              (dolist (reset *leaf-resets*)
                (the-object (first reset) (evaluate (second reset))))))))))
   
   ;;
   ;; FLAG -- remove this defunct version. 
   ;;
   #+nil
   ("NIL. Forcibly sets the value of the given slot to the given value. The slot must be defined
as `:settable` for this to work properly. Any dependent slots in the tree will 
respond accordingly when they are next demanded. Note that the slot must be specified as a keyword 
symbol (i.e. prepended with a colon (\":\")), otherwise it will be evaluated as a variable according 
to normal Lisp functional evaluation rules.

<p>
Note also that this must not be called (either directly or indirectly)
from within the body of a Gendl computed-slot. The caching and
dependency tracking mechanism in Gendl will not work properly if this
is called from the body of a computed-slot, and furthermore a runtime
error will be generated.
</p>
 :arguments (slot \"Keyword Symbol\"
             value \"Lisp Object. (e.g. Number, String, List, etc.)\")

 :&key ((remember? t) \"Boolean. Determines whether to save in current version-tree.\"
        (warn-on-non-toplevel? t) \"Boolean. Determines whether to warn if this is called from the body of a cached slot.\" )"
    set-slot!
    (attribute value &key (remember? t) (warn-on-non-toplevel? t) (override-non-settable? *override-non-settables?*))

    (unless (or (gethash attribute (the %settable-slots%))
                (member attribute (the (message-list :category :required-input-slots))))
      (let ((message (format nil "The slot ~s is not settable in ~a of type ~a." 
                             attribute
                             (cons 'the (reverse (the root-path))) 
                             (the type))))
        (if override-non-settable? 
            (warn (format nil "~a Setting it anyway... 
To get a continuable error instead, use :override-non-settable? t or 
globally (setq *override-non-settables?* t).

Note that this behavior may change to error by default in a future GDL release.

" 
                          message))
            (cerror  "Set the slot anyway." message))))
    
    (when (and warn-on-non-toplevel?
               *notify-cons*)
      (warn "It is not recommended to call set-slot! from within dependency-tracking context, e.g. from the body of a computed-slot. 

THIS CAN LEAD TO INCONSISTENT DEPENDENCY-TRACKING!!!

Set-slot was called on 

  ~s 

with value 

  ~s

from 

  ~s.~%"
                               (cons 'the (append (reverse (the root-path))
                                                  (list (make-keyword attribute))))
                               value
                               (cons 'the (append (reverse (the-object (first *notify-cons*) root-path))
                                                  (list (make-keyword (second *notify-cons*)))))))
    (glisp:with-recursive-lock-held (*binding-lock*)
      (unless (eql attribute :%primary?%)
        (when (not *run-with-dependency-tracking?*)
          (error "Dependency Tracking must be enabled in order to forcibly
set slot values. 

Please setq the variable `*run-with-dependency-tracking?*' to T,
make a fresh root-level object, and start again."))
        (let (*leaf-resets*)
          (let ((slot (glisp:intern (symbol-name attribute) :gdl-acc)))
            (%set-slot-value% self slot value))
          (when remember?
            (let ((root (let ((maybe-root (the :root)))
                          (if (the-object maybe-root root?)
                              maybe-root
                              (the-object maybe-root parent))))
                  (root-path (the root-path)
                    ;;(remove :root-object-object (the root-path))
                    ;;(the root-path)
                    ))

              (pushnew (list root-path)
                       (gdl-acc::%version-tree% root)
                       :test #'equalp
                       :key #'(lambda(item) (list (first item))))

          
              (setf (gdl-acc::%version-tree% root)
                    (sort (gdl-acc::%version-tree% root)
                          #'(lambda(item1 item2)
                              (< (length (first item1)) (length (first item2))))))
          
              (when (the primary?)
                (setf (getf (rest (assoc root-path (gdl-acc::%version-tree% root) :test #'equalp)) :%primary?%)
                      t))

              (let ((non-root (remove nil (gdl-acc::%version-tree% root) :key #'first))
                    (root-list (find nil (gdl-acc::%version-tree% root) :key #'first)))
                (let ((primaries (remove-if-not #'(lambda(item)
                                                    (getf (rest item) :%primary?%))
                                                non-root))
                      (non-primaries (remove-if #'(lambda(item)
                                                    (getf (rest item) :%primary?%))
                                                non-root)))
                  (setf (gdl-acc::%version-tree% root)
                        (cons (or root-list (list nil))
                              (append primaries non-primaries)))))
            
              (setf (getf (rest (assoc root-path (gdl-acc::%version-tree% root) :test #'equalp)) attribute)
                    value)))
      
          (when *eager-setting-enabled?*
            (dolist (reset *leaf-resets*)
              (the-object (first reset) (evaluate (second reset)))))))))

   
   (modify-attribute!
    (attribute value &key (remember? t))
    (the (:set-slot! attribute value :remember? remember?)))

   
   ("NIL. Forcibly sets the value of the given slots to the given values. The slots must be defined
as `:settable` for this to work properly. Any dependent slots in the tree will 
respond accordingly when they are next demanded. Note that the slots must be specified as a keyword 
symbols (i.e. prepended with a colon (\":\")), otherwise they will be evaluated as variables according 
to normal Lisp functional evaluation rules.
 :arguments (slots-and-values \"Plist. Contains alternating slots and values to which they are to be set.\"
             warn-on-non-toplevel? \"Boolean. Indicates whether a warning should be issued for calling from inside the body of a cached slot. Default is t.\")"
    set-slots!
    (keys-and-values &key (remember? t) (warn-on-non-toplevel? t))
    (mapc #'(lambda (key value)
              (the (:set-slot! key value :remember? remember? :warn-on-non-toplevel? warn-on-non-toplevel?)))
          (plist-keys keys-and-values) (plist-values keys-and-values)))
   
   (modify-attributes!
    (keys-and-values &key (remember? t))
    (the (:set-slots! keys-and-values :remember? remember?)))

   
   ("Plist. Returns the `:documentation` plist which has been specified the 
specific part type of this instance."
    documentation () (gdl-documentation (class-of self)))
   
   (part-documentation () (the documentation))

   
   ("Body of GDL code, in list form. 

:arguments (slot \"Keyword Symbol. Names the slot for which documentation is being requested.\")"
    slot-source
    (message)
    (gdl-rule::%message-source% self message))

   
   ("Plist of Symbols and Strings. Returns the part types and slot documentation which has been
  specified for the given slot, from most specific to least specific in the CLOS inheritance order.
Note that the slot must be specified as a keyword symbol (i.e. prepended with a colon (\":\")), 
otherwise it will be evaluated as a variable according to normal Lisp functional evaluation rules.
:arguments (slot \"Keyword Symbol. Names the slot for which documentation is being requested.\")"
    slot-documentation
    (message)
    (gdl-rule::%message-remarks% self message))
   
   ("String. This is synonymous with `slot-documentation`"
    message-documentation (message) (the (slot-documentation message)))
   
   (message-remarks (message) (the (slot-documentation message)))

   (reference-chain
    (reference-chain)
    (the (:follow-root-path
          (mapcar #'(lambda (component) (list component 0)) reference-chain))))


   ("List of Keyword Symbols. Returns the messages (slots, objects, and functions) of this object, according to the filtering criteria as specified by the arguments.
:&key ((category :all) \"Keyword. Either `:all` or the individual category of 
                         messages to be returned. This can be one of:
                           


                           
- :computed-slots
                           
- :settable-computed-slots
                           
- :required-input-slots
                           
- :optional-input-slots
                           
- :defaulted-input-slots
                           
- :query-slots
                           
- :functions
                           
- :objects
                           
- :quantified-objects
                           
- :hidden-objects
                           
- :quantified-hidden-objects

\"
             (message-type :global) \"Keyword Symbol, :local or :global. Indicates whether to return messages
only from the local specific part type, or from all superclasses (mixins) as well.\"
             (return-category? nil) \"Boolean. Indicates whether or not the category of each message should be
returned before each message in the returned list.\"
             (base-part-type nil) \"Symbol naming a GDL Part Type. Indicates a \"base\" part from which no messages
should be returned, nor should messages be returned from superclasses (mixins) of this base part. If NIL (the default),
messages are considered from all superclasses.\"
             (sort-order :unsorted) \"Keyword Symbol. One of: `:unsorted`, `:by-category`, or 
`:by-name`.\"
             (filter :normal) \"Function Object of two arguments or `:normal`. If a function object,
applies this function to each returned category and message keyword, and filters out all pairs for which
the function returns NIL. If `:normal` (the default), then no filtering is done.\")"
    message-list
    (&key (category :all) (message-type :global) return-category? base-part-type
          (sort-order :unsorted) (filter :normal))
    (let ((unfiltered
           (gdl-rule::%message-list% self :all message-type base-part-type)))
      (let* ((whittled (remove-duplicates unfiltered :key #'first :from-end t))
             (chiseled (case category
                         (:all whittled)
                         (otherwise (let ((category (normalize-category-name category)))
                                      (remove-if-not #'(lambda(pair) (eql (second pair) category)) whittled)))))

             (filtered (if (functionp filter)
                           (remove-if-not #'(lambda(message-and-category)
                                              (apply filter (reverse message-and-category)))
                                          chiseled) chiseled)))
        (let ((sorted
               (ecase sort-order
                 (:unsorted filtered)
                 (:by-name (sort filtered #'string-lessp :key #'first))
                 (:by-category (sort filtered #'string-lessp :key #'second)))))
          (if return-category? (flatten-pairs sorted) (mapcar #'first sorted))))))



   ("Void. Uncaches all cached data in slots and objects throughout the instance 
tree from this node, forcing all code to run again the next time values are 
demanded. This is useful for updating an existing model or part of an existing 
model after making changes and recompiling/reloading the code of the underlying 
definitions.  Any set (modified) slot values will, however, be preserved 
by the update.

Nothing else brings an existing instance up to date with a definition
that has changed since the instance first answered: not asking again,
and not setting an input, which recomputes only what depends on that
input."
    update!
    (&key (replace-bashed-values? t) immune-message-keys)
    (%note-set-inside-computation% :update! self nil)
    (let ((all-messages (the (:message-list)))
          (methods (the (:message-list :category :functions)))
          (immune-messages (append (list :object-unique-id)
                                   (ensure-list immune-message-keys)))
          (true-root (if (and (the root parent) (the root parent root?)
                              (defaulting (the root parent root-object-object))
                              (eql (the root parent root-object-object) self))
                         (the root parent) (the root))))
      (let ((cached-messages 
             (set-difference all-messages (append methods immune-messages))))
        
        (dolist (key cached-messages)
          (let ((key (glisp:intern (symbol-name key) :gdl-acc)))
            (unbind-dependent-slots self key :updating? t))))
      (let* ( ;;(root-path (remove :root-object-object (the root-path))) 
             (root-path (the root-path))
             (root-path-length (length root-path))
             (version-tree
              (when replace-bashed-values?
                (remove-if-not #'(lambda(node) 
                                   (let ((local-root-path (first node)))
                                     (and (> (length local-root-path) root-path-length)
                                          (equalp (subseq local-root-path
                                                          (- (length local-root-path) 
                                                             root-path-length))
                                                  root-path))))
                               (gdl-acc::%version-tree% true-root)))))

        (dolist (version-node version-tree (values))
          (let ((root true-root)
                (root-path (first version-node)) (value-plist (rest version-node)))
            (mapc #'(lambda(key value)
                      
                      (when (not (eql value 'gdl-acc::%default%))
                        ;;
                        ;; FLAG - make this into a more specific error check for 
                        ;;        nonexistence of the object (e.g. not handled error).
                        ;;
                         
                        (with-error-handling (:timeout nil)
                          (the-object root (:follow-root-path root-path) 
                                      (:set-slot! key value :re-sort? nil)))))
                  (plist-keys value-plist) (plist-values value-plist)))))))
   

   ;;
   ;; FLAG -- remove this defunct version. 
   ;;
   #+nil
   ("Void. Uncaches all cached data in slots and objects throughout the instance 
tree from this node, forcing all code to run again the next time values are 
demanded. This is useful for updating an existing model or part of an existing 
model after making changes and recompiling/reloading the code of the underlying 
definitions.  Any set (modified) slot values will, however, be preserved 
by the update."
     update!
     (&key (replace-bashed-values? t) immune-message-keys)
     (let ((all-messages (the (:message-list)))
           (methods (the (:message-list :category :functions)))
           (immune-messages (append (list :$$ta2 :$$ta2-object 
                                          :$$tatu :$$tatu-object)
                                    (ensure-list immune-message-keys)))
           (true-root (if (and (the root parent) (the root parent root?)
                               (defaulting (the root parent root-object-object))
                               (eql (the root parent root-object-object) self))
                          (the root parent) (the root))))
       (let ((cached-messages 
              (set-difference all-messages (append methods immune-messages))))
        
         (dolist (key cached-messages)
           (let ((key (glisp:intern (symbol-name key) :gdl-acc)))
             (unbind-dependent-slots self key :updating? t))))
       (let* ( ;;(root-path (remove :root-object-object (the root-path))) 
              (root-path (the root-path))
              (root-path-length (length root-path))
              (version-tree
               (when replace-bashed-values?
                 (remove-if-not #'(lambda(node) 
                                    (let ((local-root-path (first node)))
                                      (and (> (length local-root-path) root-path-length)
                                           (equalp (subseq local-root-path
                                                           (- (length local-root-path) 
                                                              root-path-length))
                                                   root-path))))
                                (gdl-acc::%version-tree% true-root)))))

         (dolist (version-node version-tree (values))
           (let ((root true-root)
                 (root-path (first version-node)) (value-plist (rest version-node)))
             (mapc #'(lambda(key value)
                      
                       (when (not (eql value 'gdl-acc::%default%))
                         ;;
                         ;; FLAG - make this into a more specific error check for 
                         ;;        nonexistence of the object (e.g. not handled error).
                         ;;
                         
                         (with-error-handling (:timeout nil)
                           (the-object root (:follow-root-path root-path) 
                                       (:set-slot! key value :re-sort? nil)))))
                   (plist-keys value-plist) (plist-values value-plist)))))))

   
   (active-inputs
    ()
    (let ((inputs (append (the (message-list :category :optional-input-slots))
                          (the (message-list :category :settable-optional-input-slots))
                          (the (message-list :category :settable-defaulted-input-slots))
                          (the (message-list :category :required-input-slots))
                          (the (message-list :category :defaulted-input-slots)))) result)
      (mapc #'(lambda (slot)
                (unless (member slot '(:%name% :%parent% :%aggregate% :%index% :$$tatu-object))
                  (let ((contents (funcall (read-from-string (format nil "gdl-acc::~a" slot)) self)))
                    (when (and (consp contents) (third contents))
                      (push slot result) (push (readable-expression (first contents) self) result))))) inputs)
      (nreverse result)))
   


   ("Void. Writes a file containing the toplevel inputs and modified settable-slots starting from the root of the 
 current instance. Typically this file can be read back into the system using the `read-snapshot` function.

 :&key ((filename \"/tmp/snap.gdl\") \"String or pathname. The target file to be written.\"
       (root-paths-to-ignore nil) \"List of root-paths or nil. Any objects with matching root-path will be ignored for the snapshot write.\"
       )"
    write-snapshot
    (&key (filename "/tmp/snap.gdl") (root-paths-to-ignore nil))

    
    (let (*print-level*
          (root-object-object? (and (the parent) (the parent root?)
                                    (defaulting (the parent root-object-object))
                                    (eql (the parent root-object-object) self))))
       
      (let ((root (if root-object-object? (the root parent) (the root))))

        ;;
        ;; Should always be sorted now. 
        ;;
        #+nil
        (setf (gdl-acc::%version-tree% root)
              (sort (gdl-acc::%version-tree% root)
                    #'(lambda(item1 item2)
                        (< (length (first item1)) (length (first item2))))))
         
        (let* ((root-object-entry (when root-object-object?
                                    (find :root-object-object (gdl-acc::%version-tree% root) 
                                          :key #'(lambda(item) (first (first item))))))
               (version-tree (if root-object-entry
                                 (cons root-object-entry
                                       (remove :root-object-object (gdl-acc::%version-tree% root) 
                                               :key #'(lambda(item) (first (first item)))))
                                 (gdl-acc::%version-tree% root))))
         
          (with-open-file (out filename :direction :output :if-exists :supersede :if-does-not-exist :create)
            (print `(in-package ,(make-keyword (package-name *package*))) out)
            (mapcar #'(lambda(node)
                        (let ((root-path (first node)) (value-plist (rest node)))
                         
                          (unless (or (member root-path root-paths-to-ignore :test #'equalp)
                                      (and root-object-object? 
                                           (not (eql (lastcar root-path) :root-object-object))))

                            (when (or (and root-object-object? (null (rest root-path)))
                                      (and (not root-object-object?) (null root-path)))
                              (setq root-path (the type)))

                            (when (and root-object-object? (consp root-path) (consp (rest root-path)))
                              (setq root-path (butlast root-path)))
                           
                            (let ((keys (plist-keys value-plist)) (values (plist-values value-plist)))
                              (let ((snap (cons root-path 
                                                (append (when (atom root-path)
                                                          (let (result)
                                                            (let* ((toplevel-inputs 
                                                                    (remove-plist-key (the root active-inputs)
                                                                                      :remote-id))
                                                                   (toplevel-input-keys (plist-keys toplevel-inputs))
                                                                   (toplevel-input-values (plist-values toplevel-inputs)))
                                                              (mapc #'(lambda(key value) 
                                                                        (when (not (member key keys)) 
                                                                          (push key result) (push value result)))
                                                                    toplevel-input-keys toplevel-input-values))
                                                            (nreverse result)))
                                                        (mapcan #'(lambda(key val)
                                                                    (let ((expression (readable-expression val self)))
                                                                      (unless (eql expression :%unreadable%)
                                                                        (list key expression))))
                                                                keys values))))) (print snap out))))))
                
                    (or version-tree (list nil)))))))
    filename)
   

   ;;
   ;; FLAG -- remove this defunct version. 
   ;;
   #+nil
   ("Void. Writes a file containing the toplevel inputs and modified settable-slots starting from the root of the 
current instance. Typically this file can be read back into the system using the <tt>read-snapshot</tt> function.

:&key ((filename \"/tmp/snap.gdl\") \"String or pathname. The target file to be written.\"
       (root-paths-to-ignore nil) \"List of root-paths or nil. Any objects with matching root-path will be ignored for the snapshot write.\"
       )"
    write-snapshot
    (&key (filename "/tmp/snap.gdl") (root-paths-to-ignore nil))
    (let (*print-level*)
      (with-open-file (out filename :direction :output :if-exists :supersede :if-does-not-exist :create)
        (print `(in-package ,(make-keyword (package-name *package*))) out)
        (mapcar #'(lambda(node)
                    (let ((root-path (or (first node) (the type))) (value-plist (rest node)))
                      (unless (member root-path root-paths-to-ignore :test #'equalp)
                        (let ((keys (plist-keys value-plist)) (values (plist-values value-plist)))
                          (let ((snap (cons root-path 
                                            (append (when (atom root-path)
                                                      (let (result)
                                                        (let* ((toplevel-inputs 
                                                                (remove-plist-key (the root active-inputs)
                                                                                  :remote-id))
                                                               (toplevel-input-keys (plist-keys toplevel-inputs))
                                                               (toplevel-input-values (plist-values toplevel-inputs)))
                                                          (mapc #'(lambda(key value) 
                                                                    (when (not (member key keys)) 
                                                                      (push key result) (push value result)))
                                                                toplevel-input-keys toplevel-input-values))
                                                        (nreverse result)))
                                                    (mapcan #'(lambda(key val)
                                                                (let ((expression (readable-expression val self)))
                                                                  (unless (eql expression :%unreadable%)
                                                                    (list key expression))))
                                                            keys values))))) (print snap out))))))


                (or (gdl-acc::%version-tree% (the root)) (list nil)))))
    filename)
   
   

   
   
   ("Keyword symbol. Describes the current status of the requested slot:




- `:unbound`: it has never been demanded.

- `:invalidated`: it was demanded at some point, but something
    it depends on has been modified since; it is currently unbound and
    will be re-evaluated on next demand.

- `:evaluated`: it has been demanded and it is currently bound to the default
value based on the code.

- `:set`: (for :settable slots only, which includes all required :input-slots) 
it has been modified and is currently bound to the value to which it was explicitly set.

- `:toplevel`: (for root-level object only) its value was passed into the root-level 
object as a toplevel input at the time of object instantiation.

"

    slot-status 
    (slot)
    (let ((slot-value (funcall (glisp:intern (symbol-name slot) :gdl-acc) self)))
      (cond ((eq slot-value 'gdl-rule::%unbound%) :unbound)
            ((eql (first (ensure-list slot-value)) 'gdl-rule::%unbound%) :invalidated)
            ((and (consp slot-value) (null (third slot-value))) :evaluated)
            ((let ((toplevel-value (getf (gdl-acc::%toplevel-inputs% self) slot)))
               (and toplevel-value (equalp toplevel-value (first slot-value)))) :toplevel)
            (t :set))))
   
   (show-dependency-tree
    (slot)
    (let* ((slot-value (funcall (glisp:intern (symbol-name slot) :gdl-acc) self))
           (notify-cons (when (consp slot-value) (second slot-value))))
      (mapcar #'(lambda(notify-cons-pair)
                  (let ((object (first notify-cons-pair))
                        (message-key (make-keyword (second notify-cons-pair))))
                    (list (the-object object root-path)
                          message-key
                          (the-object object (show-dependency-tree message-key)))))
              notify-cons)))

   ;;
   ;; The following are defined here to avoid compiler warnings
   ;; because they are referenced as special-cases in core functions
   ;; and methods.
   ;;
   
   (unbind-remote-slot 
    (slot)
    (declare (ignore slot))
    (warn "this is only defined for remote-object.~%"))
   
   (primary? 
    ()
    nil)
   
   ))

(defmethod print-object ((object vanilla-mixin) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~a"
	    (theo object object-unique-id))))

#+nil
(defmethod print-object ((object vanilla-mixin) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~a (~a)"
	    (theo object object-unique-id)
	    (with-output-to-string(ss)(call-next-method object ss)))))
	    
  

(define-object vanilla-mixin (vanilla-mixin* gdl-basis)
  :no-vanilla-mixin? t)


(defmethod readable-expression ((object vanilla-mixin) &optional self)
  (if (same-tree? object self)
      `(the :root (follow-root-path ',(the-object object root-path)))
    (error "~s appears to be a GDL object from a different object hierarchy from the current
object ~s. GDL currently does not support writing out and reading back in GDL objects from
a separate object hierarchy." object self)))

(defclass base-gdl-ui ()())

(defvar *ui-server* (make-instance 'base-gdl-ui))


(defmethod restore-ui-object ((ui-server base-gdl-ui) object) (declare (ignore object)))

(defparameter *unbound-slots* nil)

(defun unbind-dependent-slots (object slot &key updating?)
  (let ((*unbound-slots* (glisp:make-sans-value-equalp-hash-table)))
    (%unbind-dependent-slots% object slot :updating? updating?)))

;;
;; Current one which works for production uses. This still needs to be
;; fixed because it's not respecting the global
;; *remember-previous-slot-values?*. 
;;
;;
;; Structural thread-safety (PROTOTYPE): setter/invalidation side.
;;
;; Race D root cause: the legacy setter/invalidator REPLACES a slot's
;; value cons, so edges recorded on the old cons after the walk are
;; orphaned with it, and readers sit bound-stale forever.  The
;; structural path below preserves cell identity: it claims the cell
;; with a %computing-marker% (so demanders wait out the walk instead
;; of reading mid-set), detaches the notify log with an atomic
;; exchange, walks and drains it (in-flight pushers are finite: each
;; pushes once, fails its read re-validation in
;; %demand-value-structurally%, and retries into the wait path),
;; finalizes the legacy invalidated shape on the SAME cons, and
;; releases the claim by CAS.  Stealing an in-flight compute marker
;; makes that compute's publish CAS fail, forcing a fresh recompute
;; from post-set inputs.  All walks are serialized under one real
;; recursive lock -- the rare path (design doc section 5 point 3);
;; referencing never takes it.
;;


(defun %walk-notify-edges% (edges updating?)
  (if (hash-table-p edges)
      (maphash #'(lambda (node messages)
		   (dolist (message messages)
		     (%unbind-dependent-slots% node message :updating? updating?)))
	       edges)
      (dolist (notify-cons edges)
	(destructuring-bind (node . messages) notify-cons
	  (dolist (message messages)
	    (%unbind-dependent-slots% node message :updating? updating?))))))

(defun %drain-and-walk-notify-log% (cell updating?)
  "Repeatedly detach CELL's notify log with an atomic exchange and walk
the detached edges until the log stays empty.  A non-cons tail (an
already-finalized invalidated cell, e.g. (gdl-rule::%unbound%) with nil
cdr) has no log to drain.  Returns T iff any edge was walked."
  (let ((walked-any? nil))
    (loop
       (let ((tail (cdr cell)))
	 (unless (consp tail) (return walked-any?))
	 (let ((edges (glisp:atomic-exchange-car tail nil)))
	   (if edges
	       (progn (setq walked-any? t)
		      (%walk-notify-edges% edges updating?))
	       (return walked-any?)))))))

(defun %peek-remember-children?% (object)
  "Non-blocking read of OBJECT's remember-children?.  The walker must
never DEMAND a slot while holding claim markers: a demander computing
that slot may be waiting on a marker in the walker's chain, and the
resulting wait cycle deadlocks (observed at 8+ concurrent referencers).
If the slot is not currently bound to a plain value, fall back to NIL
(no history), the common default."
  (let ((cell (and (slot-exists-p object 'gdl-acc::remember-children?)
		   (slot-value object 'gdl-acc::remember-children?))))
    (and (consp cell)
	 (let ((v (car cell)))
	   (and (not (eq v 'gdl-rule::%unbound%))
		(not (%computing-marker%-p v))
		v)))))

(defun %revived-in-walk?% (object slot)
  "True when the cell of SLOT in OBJECT, already invalidated by the walk
now running, must be invalidated again: since that visit another thread
has claimed it for computing, or has published a value in it.

A walk takes many steps, and demanders run beside it.  One of them may
start to recompute a slot the walk has just invalidated and read, for
it, a slot the walk has not reached yet: an old value, with nothing to
make the read fail.  When the walk does reach that slot it finds the
demander's edge, and until 2026-11-19 it skipped the edge, the dependant
being on its list of slots done; the dependant was then published from
an old value and nothing would invalidate it (a sum over 1,000 children
ended stale in about one run in six on CCL, four threads reading during
300 sets).  Stealing the claim, or invalidating the value published,
sends the demander round again.

NIL for a cell still invalidated; for one this thread itself holds (the
slot being set, or a computation further up this thread's own stack);
and for a slot set by hand, which keeps its value through a walk."
  (and (slot-exists-p object slot)
       (let ((cell (slot-value object slot)))
	 (and (consp cell)
	      (let ((occupant (car cell)))
		(cond ((eq occupant 'gdl-rule::%unbound%) nil)
		      ((%computing-marker%-p occupant)
		       (not (eq (%computing-marker%-owner occupant)
				(glisp:current-thread))))
		      (t (not (and (consp (cdr cell)) (third cell))))))))))

(defun %unbind-dependent-slots--structural% (object slot &key updating?)
  "Cell-identity-preserving invalidation (Race D, invalidator side).
Runs only under *structural-binding-lock*, so there is exactly one
walker at a time and any marker it meets belongs to a demander (whose
publish will fail and retry after the steal).  The claim is released
on ALL exits -- a leaked marker would strand every future demander.

A cell this walk has already visited is visited again when it has come
back to life since (%revived-in-walk?%)."
  (when (or (not (gethash (list object slot) *unbound-slots*))
	    (%revived-in-walk?% object slot))
    (setf (gethash (list object slot) *unbound-slots*) t)
    (if (slot-exists-p object slot)
	(let ((cell (slot-value object slot)))
	  ;; A bare %unbound% symbol is virgin: nothing can depend on it.
	  (when (consp cell)
	    (let ((marker (%make-computing-marker% (glisp:current-thread)))
		  (captured nil)
		  (released? nil))
	      	      ;; Claim, stealing whatever occupies the car -- EXCEPT a
	      ;; marker owned by this very thread.  An own-thread marker
	      ;; means this cell is mid-compute somewhere up our own
	      ;; stack: the invalidation was triggered from within the
	      ;; cell's own computation (e.g. a set-slot! side effect
	      ;; during a render, as in gwl's register-html-section! --
	      ;; read-then-set of %html-section-root-paths% from inside
	      ;; main-div).  Stealing it would fail that computation's
	      ;; publish and send it into an infinite recompute /
	      ;; re-invalidate cycle (livelock, found on the
	      ;; krishna-iast flag-T deploy 2026-07-23).  Skipping nets
	      ;; out to the legacy unbind-then-overwrite semantics for
	      ;; self-invalidation: the in-flight computation publishes
	      ;; its value (computed from pre-set reads) and, like
	      ;; legacy, is left valid but unregistered in the set
	      ;; slot's rebuilt log until its next invalidation
	      ;; re-records the edge.  A mid-compute cell's notify
	      ;; position is not yet a log (the tail is rebuilt at
	      ;; publish), so there is nothing to drain on the skipped
	      ;; cell either.  Markers owned by OTHER threads are still
	      ;; stolen -- that is the real Race D case.
	      ;; Claimed inside the unwind-protect that releases the claim:
	      ;; see %demand-value-structurally%.
	      (glisp:with-uninterrupted-cleanup
	           (progn
	             (loop
		        (setq captured (car cell))
		        (when (and (%computing-marker%-p captured)
			           (eq (%computing-marker%-owner captured)
				       (glisp:current-thread)))
		          (return-from %unbind-dependent-slots--structural% nil))
		        (when (glisp:cas-car cell captured marker) (return)))
		     (let* ((was-unbound? (eq captured 'gdl-rule::%unbound%))
			    (stolen-compute? (%computing-marker%-p captured))
			    (settable? (and (consp (cdr cell)) (third cell)))
			    (walked-any? (%drain-and-walk-notify-log% cell updating?)))
		       (when (and *eager-setting-enabled?* (not walked-any?) (not was-unbound?))
		         (push (list object slot) *leaf-resets*))
		       (cond
		         ;; Settable slots keep their pinned value; legacy just
		         ;; clears the notify list, which the drain already did.
		         ((and settable? (not stolen-compute?) (not was-unbound?))
			  (glisp:cas-car cell marker captured)
			  (setq released? t))
		         ;; Already-invalidated cells: leave shape and history alone.
		         (was-unbound?
			  (glisp:cas-car cell marker 'gdl-rule::%unbound%)
			  (setq released? t))
		         ;; Bound (or mid-compute) dependants: invalidate in place,
		         ;; reproducing the legacy invalidated shapes on this cons.
		         (t
			  (setf (cdr cell)
			        (if (and (not (%peek-remember-children?% object))
				         (or updating? (not *remember-previous-slot-values?*)))
				    nil
				    (list nil nil (if stolen-compute? nil captured))))
			  (glisp:cas-car cell marker 'gdl-rule::%unbound%)
			  (setq released? t)))))
		(unless released?
		  (glisp:cas-car cell marker 'gdl-rule::%unbound%))))))
	(when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
	  ;; told once the walk is over, outside its lock (%call-as-walk%)
	  (if (listp *pending-remote-unbinds*)
	      (push (list object slot) *pending-remote-unbinds*)
	      (the-object object (unbind-remote-slot slot)))))))

(defun %set-slot-value-in-cell% (self slot cell value)
  (let ((marker (%make-computing-marker% (glisp:current-thread)))
	(released? nil))
    ;; Claim, stealing an in-flight default compute if necessary.
    (glisp:with-uninterrupted-cleanup
	 (progn
           ;; Claimed inside the unwind-protect that releases the
           ;; claim: see %demand-value-structurally%.
           (loop
              (let ((current (car cell)))
	        (when (glisp:cas-car cell current marker) (return))))
	   (let ((*unbound-slots* (glisp:make-sans-value-equalp-hash-table)))
	     ;; Never revisit the cell we hold.
	     (setf (gethash (list self slot) *unbound-slots*) t)
	     (let ((walked-any? (%drain-and-walk-notify-log% cell nil)))
	       (when (and *eager-setting-enabled?* (not walked-any?))
		 (push (list self slot) *leaf-resets*))))
	   ;; Finalize the settable shape and publish on the same cons.
	   (setf (cdr cell) (list nil t))
	   (glisp:cas-car cell marker value)
	   (setq released? t))
      (unless released?
	(glisp:cas-car cell marker 'gdl-rule::%unbound%)))))


(defun %restore-slot-in-cell% (self slot cell)
  "Invalidate a set slot's cell in place (restore-slot-default! in
structural mode): claim the cell, drain and walk its dependants while it
is held, then publish the invalidated shape on the SAME cons -- the
1-element (%unbound%) list, or (%unbound% nil nil old) when previous
values are remembered.  Runs under *structural-binding-lock*."
  (let ((marker (%make-computing-marker% (glisp:current-thread)))
	(captured nil)
	(released? nil))
    (glisp:with-uninterrupted-cleanup
	 (progn
           ;; Claimed inside the unwind-protect that releases the
           ;; claim: see %demand-value-structurally%.
           (loop
              (setq captured (car cell))
              (when (glisp:cas-car cell captured marker) (return)))
	   (let ((*unbound-slots* (glisp:make-sans-value-equalp-hash-table)))
	     (setf (gethash (list self slot) *unbound-slots*) t)
	     (let ((walked-any? (%drain-and-walk-notify-log% cell nil)))
	       (when (and *eager-setting-enabled?* (not walked-any?))
		 (push (list self slot) *leaf-resets*))))
	   (setf (cdr cell)
		 (if (or *remember-previous-slot-values?* (%peek-remember-children?% self))
		     (list nil nil (if (%computing-marker%-p captured) nil captured))
		     nil))
	   (glisp:cas-car cell marker 'gdl-rule::%unbound%)
	   (setq released? t))
      (unless released?
	(glisp:cas-car cell marker 'gdl-rule::%unbound%)))))






(defun %set-slot-value% (self slot value)
  "Assign VALUE to SLOT of SELF, invalidating dependants first.  Legacy
mode: unbind, then replace the slot's value cons.  Structural mode:
serialize under *structural-binding-lock*, claim the existing cell in
place so demanders wait out the walk, drain and walk dependants, then
publish the new value on the SAME cons (Race D, setter side)."
  (if (not *run-with-structural-thread-safety?*)
      (progn (unbind-dependent-slots self slot)
	     (setf (slot-value self slot) (list value nil t)))
      (%with-walk%
	(let ((cell (slot-value self slot)))
	  (if (not (consp cell))
	      ;; Never demanded (bare symbol): no dependants can exist.
	      ;; Box under the striped init lock to coordinate with any
	      ;; concurrent first demand.
	      (glisp:with-recursive-lock-held ((%slot-init-lock self))
		(let ((cell2 (slot-value self slot)))
		  (if (consp cell2)
		      (%set-slot-value-in-cell% self slot cell2 value)
		      (setf (slot-value self slot) (list value nil t)))))
	      (%set-slot-value-in-cell% self slot cell value))))))



(defun %unbind-dependent-slots% (object slot &key updating?)
  (if *run-with-structural-thread-safety?*
      (%with-walk%
	(%unbind-dependent-slots--structural% object slot :updating? updating?))
      (let ((current (gethash (list object slot) *unbound-slots*)))
	(unless current
	  (setf (gethash (list object slot) *unbound-slots*) t)
	  (if (slot-exists-p object slot)
	      (let ((slot-value (slot-value object slot)))
		(when (not (eq (first (ensure-list slot-value)) 'gdl-rule:%unbound%))
		  (when (and *eager-setting-enabled?* (null (second slot-value)))
		    (push (list object slot) *leaf-resets*))

		  (let ((list-or-hash (second slot-value)))
		    (if (listp list-or-hash)
			(mapc #'(lambda(notify-cons)
				  (destructuring-bind (node . messages) notify-cons
				    (mapc #'(lambda(message)
					      (%unbind-dependent-slots% node message
									:updating? updating?))
					  messages))) list-or-hash)
			(maphash #'(lambda(node messages)
				     (mapc #'(lambda(message)
					       (%unbind-dependent-slots%  node message
									  :updating? updating?))
					   messages)) list-or-hash)))

		  (if (third slot-value)
		      (setf (second (slot-value object slot)) nil)
		      (setf (slot-value object slot)
			    (if (and (not (the-object object remember-children?))
				     (or updating? (not *remember-previous-slot-values?*)))
				(list 'gdl-rule::%unbound%) ;; [2026-07-20] 1-elt list = invalidated (vs bare symbol = virgin); transparent to all (first (ensure-list ...)) readers
				(list 'gdl-rule::%unbound% nil nil (first (slot-value object slot))))))))
	      (when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
		(the-object object (unbind-remote-slot slot))))))))


;;
;; Broken one originally released with 1596:
;;
#+nil
(defun %unbind-dependent-slots% (object slot &key updating?)
  (let ((current (gethash (list object slot) *unbound-slots*)))
    (unless current
      (setf (gethash (list object slot) *unbound-slots*) t)
      (if (slot-exists-p object slot)
          (let ((slot-value (slot-value object slot)))
            (when (not (eq (first (ensure-list slot-value)) 'gdl-rule:%unbound%))
              (when (and *eager-setting-enabled?* (null (second slot-value)))
                (push (list object slot) *leaf-resets*))
              (let ((list-or-hash (second slot-value)))
                (if (listp list-or-hash)
                    (mapc #'(lambda(notify-cons)
                              (destructuring-bind (node . messages) notify-cons
                                (mapc #'(lambda(message) 
                                          (%unbind-dependent-slots% node message 
                                                                    :updating? updating?)) 
                                      messages))) list-or-hash)
                    (maphash #'(lambda(node messages)
                                 (mapc #'(lambda(message) 
                                           (%unbind-dependent-slots%  node message 
                                                                      :updating? updating?)) 
                                       messages)) list-or-hash)))
              (if (third slot-value)
                  (setf (second (slot-value object slot)) nil)
                  (setf (slot-value object slot)
                        (if (or updating? (not (the-object object remember-children?))
                                (not *remember-previous-slot-values?*))
                            'gdl-rule::%unbound%
                            (list 'gdl-rule::%unbound% nil nil (first (slot-value object slot))))))))
          (when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
            (the-object object (unbind-remote-slot slot)))))))


;;
;; Old broken ones. 
;;
#+nil
(defun %unbind-dependent-slots% (object slot &key updating?)
  
  (let ((current (gethash (list object slot) *unbound-slots*)))
    (unless current
      (setf (gethash (list object slot) *unbound-slots*) t)
      (if (slot-exists-p object slot)
          (let ((slot-value (slot-value object slot)))
            (when (not (eq (first (ensure-list slot-value)) 'gdl-rule::%unbound%))
              (when (and *eager-setting-enabled?* (null (second slot-value)))
                (push (list object slot) *leaf-resets*))
              (mapc #'(lambda(notify-cons)
                        (destructuring-bind (node . messages) notify-cons
                          (mapc #'(lambda(message) 
                                    (%unbind-dependent-slots% node message :updating? updating?)) messages)))
                    (second (slot-value object slot)))
              (setf (second (slot-value object slot)) nil)
              (when (not (third slot-value))
                (setf (slot-value object slot) 
                  (if (or updating? (not *remember-previous-slot-values?*))
                      'gdl-rule::%unbound%
                    (list 'gdl-rule::%unbound% nil nil (first (slot-value object slot))))))))
        (when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
          (the-object object (unbind-remote-slot slot)))))))

;;
;; FLAG -- merge this version back in when we have adaptive Abstract Associative Map
;;
#+nil
(defun %unbind-dependent-slots% (object slot &key updating?)
  
  (let ((current (gethash (list object slot) *unbound-slots*)))
    (unless current
      (setf (gethash (list object slot) *unbound-slots*) t)
      (if (slot-exists-p object slot)
          (let ((slot-value (slot-value object slot)))
            (when (not (eq (first (ensure-list slot-value)) 'gdl-rule::%unbound%))
              (when (and *eager-setting-enabled?* (null (second slot-value)))
                (push (list object slot) *leaf-resets*))
              
              
              (let ((notify-ht (second (slot-value object slot))))
                (when notify-ht
                  (maphash #'(lambda(node messages)
                               (mapc #'(lambda(message) 
                                         (%unbind-dependent-slots%  node message :updating? updating?)) messages))
                           notify-ht)))
              
              (setf (second (slot-value object slot)) nil)
              (when (not (third slot-value))
                (setf (slot-value object slot) 
                  (if (or updating? (not *remember-previous-slot-values?*))
                      'gdl-rule::%unbound%
                    (list 'gdl-rule::%unbound% nil nil (first (slot-value object slot))))))))
        (when nil (typep object 'gdl-remote)
          (the-object object (unbind-remote-slot slot)))))))
    

(define-format base-format ()
  :slots ((foreground-color nil) (background-color nil) 
          (if-exists *with-format-if-exists*)
          (if-does-not-exist *with-format-if-does-not-exist*)
          (direction *with-format-direction)
          (external-format *with-format-external-format*)
          (element-type *with-format-element-type*))
  
  :functions
  ((initialize-output ())
   
   (finalize-output ())
   
   (:newline-out
    ()
    (format *stream* "~%"))

   (:f 
    (number &optional columns fraction-columns)
    (let ((format-str (format nil "~~~{~a~^,~}f"
                              (remove nil (list columns fraction-columns)))))
      (format *stream* format-str number)))
   
   (:line-feed 
    ()
    (format *stream* "~%"))
   
   (:a
    (&rest strings)
    (mapcar #'(lambda(string) (format *stream* "~a" string)) strings))))


(define-lens (base-format vanilla-mixin)()
  :output-functions
  ((cad-output-tree
    ()
    (if (the leaf?)
        (write-the cad-output)
      (mapc #'(lambda(child) (write-the-object child cad-output-tree)) (the children))))
   
   (cad-output ())))


(defun flatten-pairs (pair-list)
  (let (result)
    (dolist (pair pair-list (nreverse result))
      (push (first pair) result)
      (push (second pair) result))))



(define-object root-path-container ()
  :input-slots (root-path))

;;
;; FLAG -- stub -- to be redefined in gwl.
;;
(define-object remote-object ())


