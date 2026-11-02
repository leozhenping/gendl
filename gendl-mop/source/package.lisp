;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; The MOP kernel's package.  It defines no surface syntax of its
;;;; own: define-object, the, the-object, make-object,
;;;; with-format and the rest are gdl's, and gdl:*kernel* (or a
;;;; definition's :kernel clause) says which kernel a defining macro
;;;; expands for (base/macros/source/kernel.lisp).  What this package
;;;; exports is the run-time surface: the definition protocol as
;;;; functions on data, the introspection, message passing as plain
;;;; functions, the metaobjects, the knobs and the conditions.

(defpackage #:gendl-mop
  (:nicknames #:gmop)
  (:use #:common-lisp)
  ;; The surface vocabulary is gdl's: THE and its kin are what message
  ;; bodies are written in and are macroexpanded under the classic
  ;; kernel's spellings (bridge.lisp makes those reach MOP objects);
  ;; SELF and CHILD are the variables those expansions name;
  ;; CALL-NEXT-MESSAGE is what a body calls for the inherited
  ;; definition; the switch, the stream and format variables and the
  ;; non-settables switch are shared with the classic kernel.
  (:shadowing-import-from #:gdl #:the)
  (:import-from #:gdl
                #:self #:child #:call-next-message
                #:*kernel* #:register-kernel
                #:the-object #:the-child #:write-the #:write-the-object #:write-env
                #:define-object #:define-object-amendment #:define-format #:define-lens
                #:*stream* #:*%format%* #:*override-non-settables?*
                #:%note-non-settable-set% #:non-settable-slot
                #:non-settable-object #:non-settable-slot-name)
  ;; The MOP symbols, by implementation.  Every one of these packages
  ;; exports the AMOP names; only the package differs.  STANDARD-CLASS is
  ;; CL's own symbol, which DOTCL-MOP does not export again; the :use of
  ;; COMMON-LISP above brings it in there.
  (:import-from #+ccl #:ccl #+sbcl #:sb-mop #+allegro #:aclmop #+(or ecl clasp) #:clos #+egcl #:egcl-mop #+dotcl #:dotcl-mop
                #-dotcl #:standard-class
                #:standard-direct-slot-definition
                #:standard-effective-slot-definition
                #:direct-slot-definition-class
                #:effective-slot-definition-class
                #:compute-effective-slot-definition
                #:compute-class-precedence-list
                #:slot-definition-name
                #:slot-value-using-class
                #:slot-boundp-using-class
                #:slot-makunbound-using-class
                #:validate-superclass
                #:finalize-inheritance
                #:class-finalized-p
                #:class-slots
                #:class-direct-slots
                #:slot-definition-initargs
                #:slot-definition-initform
                #:slot-definition-initfunction
                #:slot-definition-readers
                #:slot-definition-writers
                #:slot-definition-allocation
                #:class-direct-superclasses
                #:class-direct-subclasses
                #:class-precedence-list
                #:ensure-class)
  (:export
   ;; run-time definition: the first-class side
   #:ensure-object #:amend-object #:define-message #:remove-message
   #:override-message #:mix-objects #:ensure-format #:ensure-lens
   ;; introspection
   #:message-list #:message-source #:message-spec #:message-documentation #:describe-messages
   #:message-category #:message-body #:message-name #:message-slot-name #:message-origin
   #:message-lambda-list #:message-settable-p #:message-cached-p #:output-chain
   ;; message passing as plain functions (SEND also reaches classic objects)
   #:send #:send-output #:set-slot! #:set-slots! #:restore-slot-default! #:update!
   #:slot-status #:follow-root-path
   ;; metaobjects
   #:gmop-class #:gmop-object #:sequence-aggregate #:variable-sequence-aggregate
   ;; knobs
   #:*linearization* #:*message-compiler*
   ;; conditions
   #:no-such-message #:required-input #:circular-message #:not-settable #:cross-kernel-child))
