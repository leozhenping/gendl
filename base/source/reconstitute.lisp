;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :gendl)

;;
;; Reconstitution of define-object source from the in-memory
;; definition.  The define-object expansion records, on the gdl-class
;; metaclass, the per-category message name lists, the retained source
;; expressions (message-source), the message documentation strings
;; (message-documentation) and the object-level documentation plist
;; (gdl-documentation).  The functions here reassemble those into a
;; complete define-object form -- the capability the attic'ed yadd had
;; buried in its html-format lenses, restored as a standalone
;; data-level API available to any application with the source-code
;; database loaded (*load-source-code-database?*).
;;
;; Faithfulness: message order is preserved within each category, but
;; the interleaving across categories inside one section (e.g. a
;; plain input between two settable ones, or a quantified object
;; between two singletons) is not recorded and so not recovered --
;; specs come out grouped by category.  The specific cached variant
;; of a function or method (:cached-eql, :cached-equal ...) is
;; recorded only as "cached" and re-emitted as :cached.  Comments and
;; reader-level formatting are gone.  Modulo those, the reassembled
;; form compiles back to an equivalent definition.
;;

(defun %retained-source (class key)
  (let ((ht (gdl::message-source class)))
    (and ht (gethash key ht))))

(defun %retained-doc (class key)
  (let ((ht (gdl::message-documentation class)))
    (and ht (gethash key ht))))

(defun %spec-parts (class pkg sym)
  "Values (name doc source) for message SYM of CLASS, with NAME
interned in PKG for display in the reconstituted form."
  (let ((key (intern (symbol-name sym) :keyword)))
    (values (intern (symbol-name sym) pkg)
            (%retained-doc class key)
            (%retained-source class key))))

(defun %expression-specs (class pkg syms &rest modifiers)
  "Slot specs ([doc] name expression . modifiers) for SYMS."
  (mapcar (lambda (sym)
            (multiple-value-bind (name doc src) (%spec-parts class pkg sym)
              `(,@(when doc (list doc)) ,name ,src ,@modifiers)))
          syms))

(defun %object-specs (class pkg syms)
  "Object specs ([doc] name . input-plist) for SYMS.  The retained
source for an object message is its complete input plist, :type and
:sequence included."
  (mapcar (lambda (sym)
            (multiple-value-bind (name doc plist) (%spec-parts class pkg sym)
              `(,@(when doc (list doc)) ,name ,@plist)))
          syms))

(defun %function-specs (class pkg syms &key cached?)
  "Function or method specs ([doc] name [:cached] lambda-list . body)
for SYMS.  The retained source is (lambda-list . body)."
  (mapcar (lambda (sym)
            (multiple-value-bind (name doc src) (%spec-parts class pkg sym)
              `(,@(when doc (list doc)) ,name
                ,@(when cached? (list :cached))
                ,(first src) ,@(rest src))))
          syms))

(defun %required-input-specs (class pkg syms)
  "Required-input specs: the bare name, or ([doc] name) when the slot
carries a documentation string."
  (mapcar (lambda (sym)
            (multiple-value-bind (name doc src) (%spec-parts class pkg sym)
              (declare (ignore src))
              (if doc (list doc name) name)))
          syms))

(defun definition-source (symbol)
  "List. The define-object form for SYMBOL, reconstituted from the
in-memory definition data on its gdl-class metaclass.  Local messages
only -- inherited messages belong to the mixins' own definitions.
Requires the source-code database (*load-source-code-database?* was
true when the definition was compiled, as in the standard images).

:arguments (symbol \"Symbol. Names a GDL object definition.\")"
  (let ((class (find-class symbol nil)))
    (unless (typep class 'gdl::gdl-class)
      (error "~s does not name a GDL object definition." symbol))
    (let* ((pkg (symbol-package symbol))
           (doc (gdl::gdl-documentation class))
           (mixins (remove 'gdl:vanilla-mixin
                           (glisp:direct-superclass-names class)))
           (settable-computed (gdl::settable-computed-slots class))
           (uncached-computed (gdl::uncached-computed-slots class))
           (both (intersection settable-computed uncached-computed))
           (object-syms (append (gdl::objects class)
                                (gdl::quantified-objects class)))
           (hidden-syms (append (gdl::hidden-objects class)
                                (gdl::quantified-hidden-objects class)))
           (input-slots
             (append
              (%required-input-specs class pkg (gdl::required-input-slots class))
              (%expression-specs class pkg (gdl::optional-input-slots class))
              (%expression-specs class pkg (gdl::settable-optional-input-slots class)
                                 :settable)
              (%expression-specs class pkg (gdl::defaulted-input-slots class)
                                 :defaulting)
              (%expression-specs class pkg (gdl::settable-defaulted-input-slots class)
                                 :settable :defaulting)))
           (computed-slots
             (append
              (%expression-specs class pkg (gdl::computed-slots class))
              (%expression-specs class pkg
                                 (remove-if (lambda (s) (member s both))
                                            settable-computed)
                                 :settable)
              (%expression-specs class pkg
                                 (remove-if (lambda (s) (member s both))
                                            uncached-computed)
                                 :uncached)
              (%expression-specs class pkg both :settable :uncached)))
           (query-slots (%expression-specs class pkg (gdl::query-slots class)))
           (objects (%object-specs class pkg object-syms))
           (hidden-objects (%object-specs class pkg hidden-syms))
           (functions
             (append
              (%function-specs class pkg (gdl::functions class))
              (%function-specs class pkg (gdl::cached-functions class) :cached? t)))
           (methods
             (append
              (%function-specs class pkg (gdl::methods class))
              (%function-specs class pkg (gdl::cached-methods class) :cached? t)))
           ;; Objects trickle down automatically and land in the
           ;; class's trickle-down list; only explicitly declared
           ;; names get a :trickle-down-slots section back.
           (trickle-downs
             (mapcar (lambda (sym) (intern (symbol-name sym) pkg))
                     (remove-if (lambda (s)
                                  (member s (append object-syms hidden-syms)))
                                (gdl::trickle-down-slots class)))))
      `(gdl:define-object ,symbol ,mixins
         ,@(when doc `(:documentation ,doc))
         ,@(when input-slots `(:input-slots ,input-slots))
         ,@(when computed-slots `(:computed-slots ,computed-slots))
         ,@(when query-slots `(:query-slots ,query-slots))
         ,@(when objects `(:objects ,objects))
         ,@(when hidden-objects `(:hidden-objects ,hidden-objects))
         ,@(when functions `(:functions ,functions))
         ,@(when methods `(:methods ,methods))
         ,@(when trickle-downs `(:trickle-down-slots ,trickle-downs))))))

(defun definition-source-string (symbol &key (right-margin 80) in-package?)
  "String. The define-object form for SYMBOL pretty-printed, printed
in SYMBOL's home package so local references come out unqualified.

:arguments (symbol \"Symbol. Names a GDL object definition.\")

:&key ((right-margin 80) \"Integer. Pretty-printer right margin.\"
       (in-package? nil) \"Boolean. Precede the form with an in-package form.\")"
  (let ((form (definition-source symbol))
        (*package* (symbol-package symbol))
        (*print-case* :downcase)
        (*print-right-margin* right-margin)
        (*print-level* nil) (*print-length* nil)
        (*print-circle* nil) (*print-readably* nil)
        (*print-pretty* t))
    (if in-package?
        (format nil "(in-package :~(~a~))~%~%~w~%"
                (package-name *package*) form)
        (format nil "~w~%" form))))
