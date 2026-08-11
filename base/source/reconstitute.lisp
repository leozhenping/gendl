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

;;
;; Emitting the reconstituted form.  Blind pretty-printing loses the
;; define-object shape (the scaffolding wants a fixed newline pattern,
;; and body indentation should read like the form does in an editor),
;; so the skeleton -- header line, section keywords on their own
;; lines, one spec per line -- is formatted by hand here, and the
;; pretty printer is applied only WITHIN specs, indented relative to
;; where each spec sits via a per-line prefix.  The prefix applies
;; only at printer-generated breaks, so multi-line documentation
;; strings keep their content untouched.
;;

(defun %indentation (column)
  (make-string column :initial-element #\Space))

(defun %pprint-at (expr column)
  "EXPR pretty-printed as if starting at COLUMN: continuation lines
carry COLUMN spaces of indentation, the first line none.  Strings
print outside the prefix machinery -- the pretty stream would indent
their interior lines, silently changing the string's content."
  (if (stringp expr)
      (let ((*print-pretty* nil))
        (write-to-string expr))
      (let ((text (with-output-to-string (stream)
                    (pprint-logical-block
                        (stream nil :per-line-prefix (%indentation column))
                      (write expr :stream stream)))))
        (subseq text column))))

(defun %one-line? (text)
  (not (find #\Newline text)))

(defun %render-plist-pairs (plist column stream)
  "Print PLIST as keyword/value pairs, one pair per line, aligned at
COLUMN; the caller has already positioned the stream at COLUMN."
  (loop for (key value) on plist by #'cddr
        for first = t then nil
        do (unless first
             (format stream "~%~a" (%indentation column)))
           (let ((key-text (format nil "~w " key)))
             (write-string key-text stream)
             (write-string (%pprint-at value (+ column (length key-text)))
                           stream))))

(defun %render-spec (spec column style)
  "Render one section spec starting at COLUMN as a string: whole spec
on one line when it fits, otherwise shaped by STYLE -- :slot aligns
the expression after the name, :object stacks the input plist pairwise
after the name, :function puts the lambda-list and body on their own
lines under the name.  A leading documentation string always gets its
own line(s)."
  (when (atom spec)                     ; bare required-input name
    (return-from %render-spec (%pprint-at spec column)))
  (let ((one-line (%pprint-at spec column)))
    (when (%one-line? one-line)
      (return-from %render-spec one-line)))
  (with-output-to-string (stream)
    (multiple-value-bind (doc name rest)
        (if (stringp (first spec))
            (values (first spec) (second spec) (cddr spec))
            (values nil (first spec) (rest spec)))
      (write-char #\( stream)
      (when doc
        (write-string (%pprint-at doc (1+ column)) stream)
        (format stream "~%~a" (%indentation (1+ column))))
      (let* ((name-text (%pprint-at name (1+ column)))
             (align-column (+ column 1 (length name-text) 1)))
        (write-string name-text stream)
        (ecase style
          (:object
           (write-char #\Space stream)
           (%render-plist-pairs rest align-column stream))
          (:slot
           ;; expression (and any modifier keywords) aligned after the
           ;; name when there is room to breathe, hanging below it
           ;; otherwise
           (let ((element-column (if (<= align-column
                                         (- (or *print-right-margin* 80) 30))
                                     align-column
                                     (1+ column))))
             (loop for element in rest
                   for first = t then nil
                   do (if (and first (eql element-column align-column))
                          (write-char #\Space stream)
                          (format stream "~%~a" (%indentation element-column)))
                      (write-string (%pprint-at element element-column)
                                    stream))))
          (:function
           ;; ([:cached] lambda-list . body), each on its own line
           (dolist (element rest)
             (format stream "~%~a" (%indentation (1+ column)))
             (write-string (%pprint-at element (1+ column)) stream)))))
      (write-char #\) stream))))

(defun %write-section (keyword specs style stream)
  "Write a define-object section: KEYWORD on its own line, then the
spec list with one spec per line, multi-line specs set off by blank
lines."
  (format stream "~2%  ~w~%  (" keyword)
  (let ((previous-multi-line? nil))
    (loop for spec in specs
          for first = t then nil
          for text = (%render-spec spec 3 style)
          for multi-line? = (not (%one-line? text))
          do (unless first
               (format stream (if (or multi-line? previous-multi-line?)
                                  "~2%   "
                                  "~%   ")))
             (write-string text stream)
             (setq previous-multi-line? multi-line?)))
  (write-string ")" stream))

(defun %write-define-object (form stream)
  (destructuring-bind (definer name mixins &rest sections) form
    (let ((header (format nil "(~w ~w " definer name)))
      (write-string header stream)
      (write-string (%pprint-at mixins (length header)) stream))
    (loop for (keyword value) on sections by #'cddr
          do (case keyword
               (:documentation
                (format stream "~2%  ~w~%  (" keyword)
                (%render-plist-pairs value 3 stream)
                (write-string ")" stream))
               ((:input-slots :computed-slots :query-slots)
                (%write-section keyword value :slot stream))
               ((:objects :hidden-objects)
                (%write-section keyword value :object stream))
               ((:functions :methods)
                (%write-section keyword value :function stream))
               (otherwise                ; :trickle-down-slots and friends
                (format stream "~2%  ~w~%  " keyword)
                (write-string (%pprint-at value 2) stream))))
    (write-string ")" stream)
    (terpri stream)))

(defun definition-source-string (symbol &key (right-margin 80) in-package?)
  "String. The define-object form for SYMBOL, formatted the way the
form reads in an editor: header on one line, section keywords on their
own lines, one spec per line with bodies pretty-printed relative to
their own indentation.  Printed in SYMBOL's home package so local
references come out unqualified.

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
    (with-output-to-string (stream)
      (when in-package?
        (format stream "(in-package :~(~a~))~2%" (package-name *package*)))
      (%write-define-object form stream))))
