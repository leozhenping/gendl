;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)




;;
;; Versioning convention: EVEN numbers are official stable releases
;; (master branch, e.g. 1598); ODD numbers are unstable development
;; HEAD builds on the devo branch between releases (e.g. 1599).
;; Bump to the next even number when cutting an official release.
;;
(defparameter *gendl-version* "1599")

(defparameter *gendl-patch-level* "001")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (not (boundp '*production-build?*)) (defvar *production-build?* nil)))

;;
;; FLAG this belongs in :geom-base.
;;
(defparameter *curve-chords* 50 
  "Integer. The number of chords to use per Bezier curve when rendering 
curves as a sequence of straight chords (e.g. in VRML).")


(defparameter *compiling-changes* nil)

(defvar *load-source-code-database?* t ;;(not *production-build?*)
  "Boolean. Determines whether pre-compiled source code 
information will be loaded from compiled files. Defaults to T.")


(defvar *load-documentation-database?* t ;;t ;;(not *production-build?*)
  "Boolean. Determines whether pre-compiled documentation strings
information will be loaded from compiled files. Defaults to T.")

(defvar *compile-source-code-database?* t ;;(not *production-build?*)
  "Boolean. Determines whether source code information
information will be compiled into compiled files. Defaults to T.")

(defvar *compile-documentation-database?* t ;;t ;;(not *production-build?*)
  "Boolean. Determines whether documentation strings 
information will be compiled into compiled files. Defaults to T.")

(defparameter *retain-object-identity-on-type-change?* t)

(defparameter *dummy-version* (list 0))

(defparameter *notify-cons* nil)

(defparameter *root-checking-enabled?* t
  "Boolean. Determines whether dependency-tracking carries over between objects which
do not share a common root. Default is T which means dependency-tracking does <b>not</b>
carry over (the checking prevents it).")


(defparameter *till-now* nil)


(defvar *compile-circular-reference-detection?* nil
  "Boolean. This is a compile-time switch. Determines whether object definitions are compiled to keep
the list of the computations in progress, slots and functions, when
<tt>*run-with-circular-reference-detection?*</tt> is true. Defaults to NIL.

Neither switch is needed for a circular reference to be caught where structural thread safety is
compiled in (the default): a slot whose value needs itself, directly or through other slots,
signals <tt>gdl:circular-reference</tt>, an error that names the slots on the way round (see
<tt>*slot-reentry-limit*</tt>). The two switches together add the functions on the way round to
that error, and give the same error in definitions compiled without structural thread safety,
where a circular reference otherwise recurses until the stack runs out. They cost a cons for each
computation, and in those definitions a walk of the list at every reference.")


(defvar *run-with-circular-reference-detection?* nil
  "Boolean. This is a runtime switch. When true, code compiled with
<tt>*compile-circular-reference-detection?*</tt> keeps the list of the computations in progress,
so that a <tt>gdl:circular-reference</tt> error names the functions on the way round as well as
the slots. It does nothing for code compiled without that switch, and a circular reference is
caught and its slots named whatever it is. Under the MOP kernel (<tt>*kernel*</tt> :mop) this
switch alone does it, nothing being compiled in. Defaults to NIL. See
<tt>*compile-circular-reference-detection?*</tt>.")

;;(defvar *compile-circular-reference-detection?* t)
;;(defvar *run-with-circular-reference-detection?* t)

(defvar *compile-dependency-tracking?* t
  "Boolean. This is a compile-time switch. Determines whether the system keeps track of object and message 
dependencies at runtime, thereby enabling the modification of messages and subsequent proper 
demand-driven recomputation of other messages in the object hierarchy. This switch must
be set at the beginning of a session before comiling all code; switching it in the middle 
of a session (especially from NIL to T) will have unpredictable effects and very likely will 
result in incorrect operation. Defaults to T.")

(defvar *run-with-dependency-tracking?* t
  "Boolean. This is a runtime switch. Determines whether the system keeps track of object and message 
dependencies at runtime, thereby enabling the modification of messages and subsequent proper 
demand-driven recomputation of other messages in the object hierarchy. This switch must
be set at the beginning of a session; switching it in the middle of a session (especially
from NIL to T) will have unpredictable effects and very likely will result in incorrect
operation. Defaults to T.")

(defvar *compile-structural-thread-safety?* t
  "Boolean. This is a compile-time switch, mirroring *compile-dependency-tracking?*.
When non-nil at the time dependency-tracked slot accessors are compiled, the
generated demand code uses the structural thread-safety discipline from
tmp/gendl-kb-referencing-thread-safety-design.md: a compute-once placeholder
claimed by CAS so exactly one thread computes a virgin/invalidated slot
(Race A), with dependency edges recorded through the append-only atomic
notify log in ADD-NOTIFY-CONS (Races B/C).  Defaults to T (production
adoption 2026-07).  MUST travel together with
*run-with-structural-thread-safety?*: code compiled with this flag T but
run with the runtime flag NIL is an untested mixed mode (structural demand
template over legacy notify seeding; list-form seeding can hash-promote and
Race C returns).  For a legacy build (e.g. the CI legacy regression), setq
BOTH flags NIL before a from-source compile.")

(defvar *run-with-structural-thread-safety?* t
  "Boolean. Runtime switch, mirroring *run-with-dependency-tracking?*.  When
non-nil, ADD-NOTIFY-CONS records dependency edges by lock-free atomic push
onto the slot's notify list (an append-only log in degenerate-alist form:
one (object message) entry per edge, duplicates tolerated, deduplication
implicit in the idempotence of invalidation) instead of the legacy
non-atomic assoc/pushnew mutation with list-to-hash promotion.  Defaults to
T (production adoption 2026-07) and MUST match
*compile-structural-thread-safety?*: do NOT turn this off in an image whose
code was compiled with that flag T -- that is the untested mixed mode
described there, and rollback from a structural build is redeploying a
legacy-compiled image, never a runtime-flag flip.  Legacy-compiled code
running with this flag on falls back to the legacy path for hash-promoted
notify cells (mixed mode tolerated but untested).")



(defvar *undeclared-parameters-enabled?* nil ;;t
  "Boolean. This is a compile-time switch. Determines whether the system will handle inputs passed
to child parts through :parameters plists, where the input is not declared in any other 
part as either an input-slot or computed-slot. If you leave this as NIL when compiling
your application you may see an improvement in runtime performance of up to 10% as 
compared to applications compiled with it set to T. Defaults to NIL.")


(defparameter *debug?* nil)

(defparameter *debug-object* nil)

(defparameter *report-gdl-redefinitions?* t)

(defparameter *allowed-part-documentation-keywords* 
    (list :author :purpose :description :examples :example))

(defparameter *message-categories*
    (list :required-input-slots :optional-input-slots :settable-optional-input-slots
          :defaulted-input-slots :settable-defaulted-input-slots :computed-slots :settable-computed-slots 
          :uncached-computed-slots
          :objects :quantified-objects :hidden-objects :quantified-hidden-objects 
	  :functions :query-slots))

(defparameter *allowed-define-object-toplevel-keywords*
  (list :input-slots :computed-slots :objects :hidden-objects :functions
	:methods :trickle-down-slots :cached-functions :cached-methods 
	:documentation :no-vanilla-mixin? :query-slots))

(defparameter *define-object-toplevel-macros* (make-hash-table))

(defparameter *stream* nil)

(defparameter *colors-default* (list :foreground :black :background :white)
  "Plist. Should contain keys of at least `:foreground` and `:background`, whose
values are a color indicator for the default foreground and background of graphics viewports. The
 default is `:black` for foreground, and `:white` for background.")


(defparameter *%format%* nil)

;;(defvar args-arg (gensym))
;;(defvar parent-arg (gensym))
;;(defvar part-arg (gensym))
;;(defvar val-arg (gensym))
;;(defvar self-arg (gensym))

(defvar args-arg '+args-arg+)
(defvar parent-arg '+parent-arg+)
(defvar part-arg '+part-arg+)
(defvar val-arg '+val-arg+)
(defvar self-arg '+self-arg+)



(defparameter *error-on-not-handled?* t)

(glisp:define-constant +reserved-words+
    (mapcar #'(lambda(symbol)
                (glisp:intern symbol :gdl-acc))
            '(aggregate 
              children 
              ;;documentation 
              first 
              first? 
              follow-root-path 
              hidden-children 
              index 
              last 
              last? 
              leaf? 
              message-list 
              mixins 
              next 
              parent
              parent-tree 
              previous 
              restore-slot-default! 
              root 
              root-path 
              root? 
              set-slot! 
              set-slots! 
              slot-documentation 
              type 
              update!
              color-decimal
              edge-center
              face-center
              face-normal-vector
              local-center
              obliqueness
              vertex)))

(defparameter *error-on-reserved-words?* t)



(defparameter *compile-for-dgdl?* nil "Boolean. Determines whether
  global methods are defined during compilation to allow calling any
  message on a gdl remote-object. This functionality is not available
  in the base by itself, it requires the :gwl system as well. 
  Defaults to nil.")


(defparameter *gs-path* nil)



(defparameter *sort-children?* nil
  "Boolean. Determine whether to sort child objects in lexigraphical
  order. Defaults to nil, which is the behavior previous to gdl1585.")

(defparameter *already-loaded-systems* nil)
(defparameter *packages-to-lock* (list :gendl :geom-base :cl-lite :gwl :gwl-graphics 
					      :geysr :sluice :robot :tree :yayao :surf :smlib
					      :genworks-gdl))

(defvar *quicklisp-home* nil)


(defparameter *class-used-by-hash* (make-hash-table :size 100))

(defparameter *message-list-hashes* (make-hash-table :size 100))

(defparameter *object-counter* 0)


