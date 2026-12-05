;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The run-time definition protocol beneath gdl:define-object.  Under
;;;; the MOP kernel (gdl:*kernel* :mop, or a :kernel :mop clause) the
;;;; macro expands to one call of ENSURE-OBJECT, which parses the
;;;; clauses, as data, into message specs and calls ENSURE-CLASS.
;;;; Nothing here expands into DEFCLASS or DEFMETHOD; every operation
;;;; is a function on data, callable at run time.  The expanders are
;;;; registered with gdl:register-kernel at the end of this file.
;;;;
;;;; The clause grammar is the classic kernel's (base/macros/source/
;;;; define-object.lisp and base/expanders/): a leading string in any
;;;; item is its documentation, and in :input-slots a string may also
;;;; precede a bare symbol; (name default :settable :defaulting) on
;;;; inputs, (name expr :settable) or (name expr :uncached) on computed
;;;; slots, (name (lambda-list) body) or (name :cached (lambda-list)
;;;; body) on functions and methods, and on objects :type (defaulting
;;;; to a type named like the child), :sequence (:size n) or (:indices
;;;; list), :parameters plist, :pass-down (names), :pseudo-inputs
;;;; (names).  :query-slots, :sequence (:matrix ...) and (:radial ...)
;;;; are refused, as the open-source Gendl refuses them.  The classic
;;;; kernel's define-object-macro-toplevel extensions are not read.

(in-package :gendl-mop)

(defun strip-strings (list)
  (if (stringp (first list)) (strip-strings (rest list)) list))

(defun item-documentation (item)
  (and (consp item) (stringp (first item)) (first item)))

(defun item-name (item)
  "The message keyword an item of any clause names."
  (message-keyword (first (strip-strings (if (consp item) item (list item))))))

(defun parse-slot-item (item category origin &optional documentation)
  "One entry of :input-slots or :computed-slots -> spec plist."
  (let ((documentation (or (item-documentation item) documentation))
        (item (if (consp item) (strip-strings item) (list item))))
    (destructuring-bind (name &optional (default nil defaultp) &rest options) item
      (make-spec-plist name category
                       :body (and defaultp (list default))
                       :settable (and (member :settable options) t)
                       :defaulting (and (member :defaulting options) t)
                       :uncached (and (member :uncached options) t)
                       :origin origin :documentation documentation))))

(defun parse-slot-items (items category origin)
  "A whole :input-slots or :computed-slots list, where a string may
precede the item it documents."
  (let ((pending nil) (specs nil))
    (dolist (item items (nreverse specs))
      (if (stringp item)
          (setf pending item)
          (progn (push (parse-slot-item item category origin pending) specs)
                 (setf pending nil))))))

(defun cache-test-of (option)
  (ecase option
    ((:cached :cached-equalp) 'equalp)
    (:cached-= '=)
    (:cached-eq 'eq)
    (:cached-eql 'eql)
    (:cached-equal 'equal)))

(defun parse-function-item (item origin &optional (category :function))
  "One entry of :functions, :methods or :output-functions -> spec plist:
(name (lambda-list) body...) or (name :cached (lambda-list) body...)."
  (let ((documentation (item-documentation item))
        (item (strip-strings item)))
    (destructuring-bind (name second &rest rest) item
      (if (keywordp second)
          (make-spec-plist name category
                           :body (rest rest) :lambda-list (first rest)
                           :cached (cache-test-of second)
                           :origin origin :documentation documentation)
          (make-spec-plist name category
                           :body rest :lambda-list second
                           :origin origin :documentation documentation)))))

(defparameter *object-clause-keys* '(:type :sequence :parameters :pass-down :pseudo-inputs)
  "The keywords of an :objects item that are not inputs of the child.")

(defun parse-object-item (item category origin)
  (let ((documentation (item-documentation item))
        (item (strip-strings item)))
    (destructuring-bind (name &rest plist) item
      (let* ((type (if (getf plist :type)
                       (getf plist :type)
                       ;; the classic kernel: a child with no :type is of the type named like it
                       `',(intern (symbol-name name) (or (symbol-package name) *package*))))
             (sequence (getf plist :sequence))
             (inputs (append (loop for (key form) on plist by #'cddr
                                   unless (member key *object-clause-keys*)
                                     append (list key form))
                             (loop for key in (getf plist :pass-down)
                                   append (list (message-keyword key) `(the ,key)))
                             (and (getf plist :parameters)
                                  (list :%parameters% (getf plist :parameters))))))
        (when (and sequence (not (member (first sequence) '(:size :indices))))
          (error "~s: :sequence ~s is not supported; :size and :indices are (the open-source Gendl refuses :matrix and :radial the same way)"
                 name sequence))
        (make-spec-plist name category
                         :body plist
                         :child-type type
                         :child-size (and (eq (first sequence) :size) (second sequence))
                         :child-indices (and (eq (first sequence) :indices) (second sequence))
                         :child-inputs inputs
                         :pseudo-inputs (getf plist :pseudo-inputs)
                         :origin origin :documentation documentation)))))

(defparameter *non-message-clauses* '(:trickle-down-slots :documentation :no-vanilla-mixin? :query-slots :kernel)
  "The define-object clause keys whose items are not messages.")

(defun clause-message-names (clauses)
  "Every message name the CLAUSES define, in order."
  (loop for (key items) on clauses by #'cddr
        unless (member key *non-message-clauses*)
          append (mapcar #'item-name (remove-if #'stringp items))))

(defun parse-clauses (clauses origin)
  "define-object clauses -> (values direct-slot-plists trickle-down doc-plist)."
  (let ((slots nil) (trickle nil) (doc nil))
    (loop for (key items) on clauses by #'cddr
          do (case key
               (:documentation (setf doc items))
               (:input-slots
                (setf slots (append slots (parse-slot-items items :input origin))))
               (:computed-slots
                (setf slots (append slots (parse-slot-items items :computed origin))))
               ((:functions :methods)
                (setf slots (append slots (mapcar (lambda (i) (parse-function-item i origin)) items))))
               (:objects
                (setf slots (append slots (mapcar (lambda (i) (parse-object-item i :object origin)) items))))
               (:hidden-objects
                (setf slots (append slots (mapcar (lambda (i) (parse-object-item i :hidden-object origin)) items))))
               (:trickle-down-slots
                (setf trickle (mapcar #'message-keyword (remove-if #'stringp items))))
               (:query-slots
                (error "~s: :query-slots are not supported, as in the open-source Gendl" (first origin)))
               (:no-vanilla-mixin? nil)     ; every type here descends from gmop-object
               (:kernel nil)                ; read by the macro; nothing to do here
               (t (error "~s: ~s is not a define-object clause" (first origin) key))))
    (let ((names (mapcar (lambda (plist) (getf plist :message)) slots)))
      (let ((duplicates (remove-duplicates
                         (remove-if (lambda (n) (= 1 (count n names))) names))))
        (when duplicates
          (error "~s: duplicate message name~p ~{~s~^, ~}" (first origin) (length duplicates) duplicates))))
    (values slots trickle doc)))

(defun reconcile-instances (class)
  "After CLASS was (re)defined: in every live instance of it or of a
subclass, keep the cells whose definition did not change and
invalidate the rest, dependents included.  Done holding the definitions'
lock, and each class's instances walked holding the cells' lock inside it:
no instance is added to the class's table and no cell to an instance
during the walk."
  (with-definitions-lock
    (dolist (c (all-subclasses class))
      (when (typep c 'gmop-class)
        (unless (class-finalized-p c) (finalize-inheritance c))
        (rebuild-message-table c)
        (with-cells-lock
          (maphash (lambda (instance present)
                     (declare (ignore present))
                     (maphash (lambda (name cell)
                                (let ((esd (class-message c name)))
                                  (cond ((null esd) (invalidate-cell cell :force t))
                                        ((chain-equivalent-p (cell-chain cell) (message-chain esd))
                                         (setf (cell-chain cell) (message-chain esd)))
                                        (t (invalidate-cell cell)))))
                              (%cells instance)))
                   (class-instances c)))))))

(defun existing-plain-slots (name)
  "The ordinary CLOS slots a class defined with DEFCLASS carries (the
root's %cells% and friends), as plists, so a redefinition through
ENSURE-CLASS keeps them beside the message specs."
  (let ((class (find-class name nil)))
    (when (and class (typep class 'gmop-class))
      (loop for d in (class-direct-slots class)
            unless (typep d 'message-spec)
              collect (list* :name (slot-definition-name d)
                             :initargs (slot-definition-initargs d)
                             :readers (slot-definition-readers d)
                             :writers (slot-definition-writers d)
                             :allocation (slot-definition-allocation d)
                             (let ((initfunction (slot-definition-initfunction d)))
                               (and initfunction
                                    (list :initform (slot-definition-initform d)
                                          :initfunction initfunction))))))))

(defun ensure-object (name mixins clauses &key (origin :runtime))
  "Define or redefine object type NAME from CLAUSES (the define-object
clause list, as data).  Returns the class.  Live instances keep every
value whose definition is unchanged.  As the classic kernel mixes vanilla-mixin
into every type, gmop-object is appended to MIXINS unless one of them
already descends from it.  Before the bodies are compiled, every message
the clauses name gets its bridge to the classic kernel's generic
function (bridge.lisp), as the classic expansion makes its generics
before its methods.  The whole is done holding the definitions' lock, so
definitions are made one after the other (cells.lisp, \"Tables and
threads\"); threads that are sending messages meanwhile are not held up
by it, and what they compute beside a redefinition is not guarded."
  (let ((existing (find-class name nil)))
    (when (and existing (not (typep existing 'gmop-class)))
      (error "~s is already a class of metaclass ~a (the classic kernel, if gdl-class); a type ~
              cannot change kernels in place, since CLOS refuses to change a class's metaclass.  ~
              (setf (find-class '~s) nil) first, or use another name."
             name (class-name (class-of existing)) name)))
  (with-definitions-lock
    (ensure-message-bridges (clause-message-names clauses))
    (multiple-value-bind (slots trickle doc) (parse-clauses clauses (list name origin))
      (let* ((root (find-class 'gmop-object))
             (supers (mapcar #'resolve-class mixins))
             ;; the root goes last, and only when no other mixin brings it
             (supers (if (eq name 'gmop-object)
                         supers
                         (let ((others (remove root supers)))
                           (if (some (lambda (c) (subtypep c root)) others)
                               others
                               (append others (list root))))))
             (class (ensure-class name
                                  :metaclass 'gmop-class
                                  :direct-superclasses supers
                                  :direct-slots (append (existing-plain-slots name) slots)
                                  :trickle-down trickle
                                  :clauses clauses
                                  :doc-plist doc)))
        (reconcile-instances class)
        class))))

;;; amendments: adding to, replacing in, or removing from a live definition

(defun remove-named-items (items names)
  "ITEMS without those naming a message in NAMES, and without the
documentation string that preceded any of them."
  (let ((result nil) (pending nil))
    (dolist (item items (nreverse result))
      (cond ((stringp item) (setf pending item))
            ((member (item-name item) names) (setf pending nil))
            (t (when pending (push pending result) (setf pending nil))
               (push item result))))))

(defun merge-clauses (old new)
  "NEW's items are appended to OLD's; a message NEW defines leaves every
clause kind it was in, so an amendment can change a computed slot into
a function.  :trickle-down-slots are unioned, :documentation replaced."
  (let* ((merged (copy-list old))
         (new-names (loop for (key items) on new by #'cddr
                          unless (member key '(:trickle-down-slots :documentation))
                            append (mapcar #'item-name (remove-if #'stringp items)))))
    (loop for (key items) on merged by #'cddr
          unless (member key '(:trickle-down-slots :documentation))
            do (setf (getf merged key) (remove-named-items items new-names)))
    (loop for (key items) on new by #'cddr
          do (setf (getf merged key)
                   (case key
                     (:documentation items)
                     (:trickle-down-slots (union (getf merged key) items))
                     (t (append (getf merged key) items)))))
    merged))

(defun amend-object (name &rest clauses)
  "Mix CLAUSES into the existing definition of NAME (the classic kernel's
define-object-amendment), at run time, keeping the rest.  :mixins
among the clauses names superclasses to add, as the amendment's
mixin list does there; :origin says where the amendment came from.
The type's clauses are read and the amended type defined in one hold of
the definitions' lock: of two amendments made at once, the second is
worked out from the type the first left."
  (with-definitions-lock
    (let* ((class (find-class name))
           (new-mixins (getf clauses :mixins))
           (origin (getf clauses :origin :amendment))
           (clauses (loop for (key items) on clauses by #'cddr
                          unless (member key '(:mixins :origin))
                            append (list key items))))
      (ensure-object name
                     (remove-duplicates
                      (append (mapcar #'class-name (class-direct-superclasses class)) new-mixins)
                      :from-end t)
                     (merge-clauses (class-clauses class) clauses)
                     :origin origin))))

(defun define-message (name kind message &rest definition)
  "Add or replace one message: (define-message 'orbit :computed-slots
'period-hours '(/ (the period) 3600))."
  (amend-object name kind (list (cons message definition))))

(defun remove-message (name message)
  ;; one hold of the definitions' lock, as amend-object
  (with-definitions-lock
    (let* ((class (find-class name))
           (key (message-keyword message))
           (clauses (loop for (kind items) on (class-clauses class) by #'cddr
                          append (list kind
                                       (if (member kind '(:trickle-down-slots :documentation))
                                           items
                                           (remove-named-items items (list key)))))))
      (ensure-object name (mapcar #'class-name (class-direct-superclasses class)) clauses
                     :origin :amendment))))

(defun override-message (object kind message &rest definition)
  "Give OBJECT alone a definition of MESSAGE, over its class's: the
instance as prototype.  KIND is :computed-slots, :input-slots or
:functions; DEFINITION as in the clause."
  (let* ((key (message-keyword message))
         (origin (list :instance object))
         (plist (progn
                  (ensure-message-bridge key)
                  (ecase kind
                    (:computed-slots (parse-slot-item (cons message definition) :computed origin))
                    (:input-slots (parse-slot-item (cons message definition) :input origin))
                    ((:functions :methods) (parse-function-item (cons message definition) origin)))))
         (spec (make-spec plist)))
    ;; The new list of own specs is worked out from the old one: under the
    ;; cells' lock, or of two overrides of one object made at once one
    ;; would be left out.  The list is replaced whole, so a reader with no
    ;; lock has the old one or the new.
    (with-cells-lock
      (setf (%own-specs object) (cons (cons key spec) (remove key (%own-specs object) :key #'car)))
      (let ((cell (gethash key (%cells object))))
        (when cell (invalidate-cell cell :force t))))
    spec))

(defun mix-objects (&rest mixins)
  "An anonymous object type composed of MIXINS, made at run time."
  (ensure-object (gensym "MIXED-") mixins nil :origin :runtime))

(defun make-object (type &rest inputs)
  "A root instance of TYPE (a name or class) with INPUTS as keyword/value
pairs.  gdl:make-object reaches this through kernel-make-object for any
type of metaclass gmop-class."
  (let ((object (make-instance (resolve-class type))))
    (setf (%supplied-inputs object)
          (loop for (key value) on inputs by #'cddr
                append (list (message-keyword key) (let ((v value)) (lambda () v)))))
    object))

(defmethod gdl::kernel-make-object ((class gmop-class) &rest inputs)
  (apply #'make-object class inputs))

;;; introspection

(defun message-list (type &key (categories '(:input :optional-input :computed :function :object :hidden-object)))
  "The messages of TYPE (a name, class or instance) in CATEGORIES, in
definition order: the type's own first, then its mixins'; an instance's
own specs last."
  (let* ((class (if (typep type 'gmop-object) (class-of type) (resolve-class type)))
         (table (class-message-table class))
         (names nil))
    (dolist (name (class-message-order class))
      (let ((esd (gethash name table)))
        (when (and esd (member (message-category (first (message-chain esd))) categories))
          (push name names))))
    (when (typep type 'gmop-object)
      (dolist (own (reverse (%own-specs type)))
        (when (member (message-category (cdr own)) categories)
          (pushnew (car own) names))))
    (nreverse names)))

(defun message-spec (type message)
  "The effective chain for MESSAGE on TYPE (a name, class or instance), most specific first."
  (if (typep type 'gmop-object)
      (find-chain type (message-keyword message))
      (let ((esd (class-message (resolve-class type) (message-keyword message))))
        (and esd (message-chain esd)))))

(defun message-source (type message)
  "Where MESSAGE comes from, as a list of (origin category body), most specific first."
  (mapcar (lambda (spec)
            (list (message-origin spec) (message-category spec)
                  (if (message-lambda-list spec)
                      (cons (message-lambda-list spec) (message-body spec))
                      (message-body spec))))
          (message-spec type message)))

(defun message-documentation (type message)
  "The documentation strings given for MESSAGE along the chain, most
specific first, in the classic kernel's shape: a flat list of
defining-class, string, defining-class, string ... (what its
slot-documentation and message-documentation answer, and what the
inspector and describe_object read with SECOND)."
  (loop for spec in (message-spec type message)
        when (spec-documentation spec)
          append (list (first (message-origin spec)) (spec-documentation spec))))

;;; The classic message-list, which the sluice, describe_object and
;;; most of gwl ask of every node: the message's category under the classic names, the local or
;;; global sweep, the base-part-type cut, and the classic post-processing.

(defun classic-category (spec)
  "The classic kernel's category name for SPEC, in the vocabulary of
message-list's :category."
  (flet ((quantified? () (or (message-child-size spec) (message-child-indices spec))))
    (ecase (message-category spec)
      (:input (cond ((null (message-body spec)) :required-input-slots)
                    ((and (message-settable-p spec) (message-defaulting-p spec)) :settable-defaulted-input-slots)
                    ((message-settable-p spec) :settable-optional-input-slots)
                    ((message-defaulting-p spec) :defaulted-input-slots)
                    (t :optional-input-slots)))
      (:optional-input :optional-input-slots)
      (:computed (cond ((message-uncached-p spec) :uncached-computed-slots)
                       ((message-settable-p spec) :settable-computed-slots)
                       (t :computed-slots)))
      ((:function :output) :functions)
      (:object (if (quantified?) :quantified-objects :objects))
      (:hidden-object (if (quantified?) :quantified-hidden-objects :hidden-objects)))))

(defun message-pairs (object &key (message-type :global) base-part-type trickle-downs?)
  "(message category) pairs for OBJECT, most specific first, as the
classic %message-list% collects them: the instance's own specs, then
each class of the precedence list in its definition order (the
object's own class only under :local), leaving out BASE-PART-TYPE and
its superclasses.  A class's :trickle-down-slots are listed, last,
only when TRICKLE-DOWNS? (the classic :all sweep leaves that category
out; gdl::*message-categories*)."
  (let* ((class (class-of object))
         (excluded (let ((base (and base-part-type (find-class base-part-type nil))))
                     (when base
                       (unless (class-finalized-p base) (finalize-inheritance base))
                       (class-precedence-list base))))
         (pairs nil))
    (dolist (own (reverse (%own-specs object)))
      (push (list (car own) (classic-category (cdr own))) pairs))
    (dolist (c (if (eq message-type :local) (list class) (class-precedence-list class)))
      (when (and (typep c 'gmop-class) (not (member c excluded)))
        (dolist (d (class-direct-slots c))
          (when (typep d 'message-spec)
            (push (list (message-name d) (classic-category d)) pairs)))
        (when trickle-downs?
          (dolist (name (class-direct-trickle-down c))
            (push (list name :trickle-down-slots) pairs)))))
    (nreverse pairs)))

(defun classic-message-list (object &key (category :all) (message-type :global) return-category?
                                           base-part-type (sort-order :unsorted) (filter :normal))
  "The classic kernel's message-list for OBJECT, argument for argument
(base/rest/source/vanilla-mixin.lisp): CATEGORY one of its names or
their aliases (gdl::normalize-category-name), or :all; MESSAGE-TYPE
:global or :local; BASE-PART-TYPE a type whose messages, and whose
superclasses' messages, are left out; RETURN-CATEGORY? to interleave
each message's category after it; SORT-ORDER :unsorted, :by-name or
:by-category; FILTER a function of (category message) admitting a
pair, or :normal."
  (let* ((category (if (eq category :all) :all (gdl::normalize-category-name category)))
         (whittled (remove-duplicates (message-pairs object :message-type message-type
                                                           :base-part-type base-part-type
                                                           :trickle-downs? (eq category :trickle-down-slots))
                                      :key #'first :from-end t))
         (chiseled (if (eq category :all)
                       whittled
                       (remove-if-not (lambda (pair) (eq (second pair) category)) whittled)))
         (filtered (if (functionp filter)
                       (remove-if-not (lambda (pair) (apply filter (reverse pair))) chiseled)
                       chiseled))
         (sorted (ecase sort-order
                   (:unsorted filtered)
                   (:by-name (sort (copy-list filtered) #'string-lessp :key #'first))
                   (:by-category (sort (copy-list filtered) #'string-lessp :key #'second)))))
    (if return-category?
        (loop for (message category) in sorted append (list message category))
        (mapcar #'first sorted))))

(defun describe-messages (type &optional (stream *standard-output*))
  (dolist (name (message-list type))
    (let ((chain (message-spec type name)))
      (format stream "~&~s ~(~s~)~@[ :settable~]~{~&    ~s~}~%"
              name (message-category (first chain)) (message-settable-p (first chain))
              (mapcar (lambda (s) (list (first (message-origin s)) (message-body s))) chain)))))

;;; The MOP kernel's expanders for gdl:define-object and
;;; gdl:define-object-amendment (base/macros/source/kernel.lisp): one
;;; call each, the clauses quoted as data.  The format and lens
;;; expanders are registered in lenses.lisp.  Registered at compile
;;; time too, so a file that both loads this kernel and defines under
;;; it compiles in one go.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (register-kernel :mop
                   :define-object
                   #'(lambda (name mixins clauses origin)
                       `(ensure-object ',name ',mixins ',clauses :origin ',origin))
                   :define-object-amendment
                   #'(lambda (name mixins clauses origin)
                       `(amend-object ',name :mixins ',mixins :origin ',origin
                                      ,@(mapcar #'(lambda (x) `',x) clauses)))))
