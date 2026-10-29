;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Message specifications: the first-class "specification" of one
;;;; message (Rideau's term), as data.  A define-object clause becomes
;;;; a list of these; a class's direct slot definitions ARE these (see
;;;; metaclass.lisp); an instance can carry its own.  The body is kept
;;;; as a form, so a spec can be printed, compared, copied, shipped
;;;; over lisply and re-created; the function is derived from it.
;;;;
;;;; The classic kernel keeps the body form too, in the class's message-source
;;;; table (slot-source reads it), but dispatches through a compiled
;;;; method per message; here the spec is the only copy and the
;;;; function hangs off it.

(in-package :gendl-mop)

(defvar *message-compiler* #'compile
  "How a message body becomes a function.  COMPILE by default; bind to
an interpreter's lambda-coercer (or to (lambda (name form) (coerce form
'function)) on Lisps whose COERCE evaluates) to keep the native
compiler out of the loop entirely.  Called with NIL and a lambda form.")

(defun message-keyword (designator)
  "The keyword naming a message: FOO, :FOO and gmop-acc::FOO all name :FOO."
  (if (keywordp designator)
      designator
      (intern (symbol-name designator) :keyword)))

(defun message-slot-name (designator)
  "The symbol the message's slot is named by: in gdl-acc, where the
classic kernel names its slots too, so (slot-value obj 'gdl-acc::foo)
and format-slot spell the same on an object of either kernel.  (A
keyword will not do: a slot name may not be a constant on SBCL.)"
  (intern (symbol-name designator) :gdl-acc))

(defclass message-spec ()
  ((name :initarg :message :reader message-name
         :documentation "The message's keyword.")
   (slot-name :initarg :name :initform nil :reader message-slot
              :documentation "The slot's symbol (gmop-acc), when this spec is a slot definition.")
   (category :initarg :category :reader message-category
             :documentation "One of :input :optional-input :computed :function :object :hidden-object :output.")
   (body :initarg :body :initform nil :reader message-body
         :documentation "The source form (a value form, or for :function a (lambda-list . body), or for :object the clause plist).")
   (lambda-list :initarg :lambda-list :initform nil :reader message-lambda-list)
   (function :initarg :function :initform nil :accessor message-function
             :documentation "For value messages (lambda (self next)); for functions (lambda (self next . args)).")
   (settable :initarg :settable :initform nil :reader message-settable-p)
   (defaulting :initarg :defaulting :initform nil :reader message-defaulting-p)
   (uncached :initarg :uncached :initform nil :reader message-uncached-p)
   (cached :initarg :cached :initform nil :reader message-cached-p
           :documentation "For :function: nil, or the test its memo table is keyed by (:cached, :cached-eql ...).")
   (child-type :initarg :child-type :initform nil :reader message-child-type
               :documentation "For :object: (lambda (self)) -> class designator.")
   (child-size :initarg :child-size :initform nil :reader message-child-size
               :documentation "For :object with :sequence (:size n): (lambda (self)) -> n.")
   (child-indices :initarg :child-indices :initform nil :reader message-child-indices
                  :documentation "For :object with :sequence (:indices list): (lambda (self)) -> list.")
   (child-inputs :initarg :child-inputs :initform nil :reader message-child-inputs
                 :documentation "For :object: alist keyword -> (lambda (self child)).")
   (pseudo-inputs :initarg :pseudo-inputs :initform nil :reader message-pseudo-inputs)
   (origin :initarg :origin :initform nil :reader message-origin
           :documentation "Where this spec came from: the defining class name, and a file or :runtime.")
   (documentation :initarg :documentation :initform nil :reader spec-documentation
                  :documentation "The clause's leading string, as the classic kernel's slot-documentation reads it.")))

(defun settable-spec-p (spec)
  "The classic kernel's rule, the MAP's since 2026-10-29: :settable slots,
and every input, required, optional or defaulting."
  (or (message-settable-p spec)
      (member (message-category spec) '(:input :optional-input))))

(defmethod print-object ((spec message-spec) stream)
  (print-unreadable-object (spec stream :type t)
    (format stream "~s ~s~@[ from ~s~]"
            (message-category spec) (message-name spec)
            (first (message-origin spec)))))

(defun value-category-p (category)
  (member category '(:input :optional-input :computed)))

(defun object-category-p (category)
  (member category '(:object :hidden-object)))

(defun compile-form (lambda-form)
  (funcall *message-compiler* nil lambda-form))

(defun message-lambda (form &optional lambda-list)
  "Wrap FORM as the function a value- or function-message runs.  SELF
is the instance; CALL-NEXT-MESSAGE (gdl:call-next-message) reaches the
next spec in the chain (the inherited definition: Rideau's SUPER
argument).  THE and its kin inside FORM are gdl's macros, so a body
compiles to the classic generic-function calls and bridge.lisp makes
those reach a MOP object."
  `(lambda (self %next ,@lambda-list)
     (declare (ignorable self %next))
     (flet ((call-next-message (&rest args) (apply %next args)))
       (declare (ignorable #'call-next-message))
       ,form)))

(defun spec-equivalent-p (a b)
  "Would A and B compute the same thing?  Compared by source, so a
redefinition that re-reads an unchanged clause disturbs nothing.
Documentation and origin do not count."
  (and (eq (message-category a) (message-category b))
       (equal (message-body a) (message-body b))
       (equal (message-lambda-list a) (message-lambda-list b))
       (eq (message-settable-p a) (message-settable-p b))
       (eq (message-defaulting-p a) (message-defaulting-p b))
       (eq (message-uncached-p a) (message-uncached-p b))
       (eq (message-cached-p a) (message-cached-p b))
       (equal (message-pseudo-inputs a) (message-pseudo-inputs b))))

(defun chain-equivalent-p (chain-a chain-b)
  (and (= (length chain-a) (length chain-b))
       (every #'spec-equivalent-p chain-a chain-b)))

(defun make-spec-plist (name category &key body lambda-list settable defaulting uncached cached
                                             child-type child-size child-indices child-inputs
                                             pseudo-inputs origin documentation)
  "The initargs of one message spec, as a plist a class's :direct-slots
can take.  Functions are derived here, once, from the forms."
  (let* ((key (message-keyword name))
         (function
           (ecase category
             ((:input :optional-input)
              (and body (compile-form (message-lambda (first body)))))
             (:computed (compile-form (message-lambda (first body))))
             ((:function :output) (compile-form (message-lambda `(progn ,@body) lambda-list)))
             ((:object :hidden-object) nil))))
    (flet ((thunk-of (form) (and form (compile-form `(lambda (self) (declare (ignorable self)) ,form)))))
      (list :name (message-slot-name key) :message key
            :category category :body body :lambda-list lambda-list
            :function function
            :settable settable :defaulting defaulting :uncached uncached :cached cached
            :child-type (thunk-of child-type)
            :child-size (thunk-of child-size)
            :child-indices (thunk-of child-indices)
            :child-inputs (loop for (k form) on child-inputs by #'cddr
                                collect (cons k (compile-form
                                                 `(lambda (self child)
                                                    (declare (ignorable self child))
                                                    ,form))))
            :pseudo-inputs pseudo-inputs
            :origin origin :documentation documentation))))

(defun make-spec (plist)
  "A free-standing message-spec (not a slot definition) from a spec plist."
  (apply #'make-instance 'message-spec plist))
