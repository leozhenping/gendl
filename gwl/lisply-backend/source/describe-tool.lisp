;;;; Copyright 2026 Genworks International
;;;;
;;;; This source file is part of the General-purpose Declarative
;;;; Language project (Gendl).
;;;;
;;;; This source file contains free software: you can redistribute it
;;;; and/or modify it under the terms of the GNU Affero General Public
;;;; License as published by the Free Software Foundation, either
;;;; version 3 of the License, or (at your option) any later version.
;;;;
;;;; This source file is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;;; Affero General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU Affero General Public
;;;; License along with this source file.  If not, see
;;;; <http://www.gnu.org/licenses/>.

(in-package :gendl-lisply)

;;;; describe_object: an extra Lisply tool.  What a Gendl object type
;;;; takes and answers, for an agent about to write it into a model:
;;;; the type's description and mixins (but for vanilla-mixin, which
;;;; every object has and nobody writes), its input slots (required and
;;;; optional) each with the documentation string its defining class
;;;; gave it, and its documented computed slots, children and
;;;; functions.  Read from a prototype's message list by category
;;;; (message-list, message-documentation): the walk the SLIME
;;;; completion in emacs/glime.lisp does, without swank.  Nothing is
;;;; evaluated beyond making the prototype.
;;;;
;;;; The walk stops at the first of *describe-base-types* the type
;;;; inherits from and one sentence stands for everything above it: a
;;;; brep carries a dozen tessellation and layer inputs every solid
;;;; shares and no model sets; base-object's inputs are the same for
;;;; every geometric object.  Grew up in the prompt lab (demos, 2026-09-28)
;;;; and moved here so every Lisply client has it.

(defparameter *describe-base-types*
  '((:surf :brep
     "As a brep solid it also takes brep-tolerance and tessellation-parameters, answers volume, and takes and answers everything a geometric object does: center, orientation, width, length, height, display-controls (e.g. (list :color :steelblue)), bounding-box, leaves.")
    (:gendl :base-object
     "Like every geometric object it also takes center, orientation, width, length, height and display-controls (e.g. (list :color :steelblue)), and answers bounding-box and leaves."))
  "List of (package name sentence): the types at which the walk stops,
the first one the type inherits from winning, and the sentence that
stands for everything above it.  Keywords, so the names read in the
image's own case.")

(defparameter *describe-quiet-messages* '("POLYGONS-FOR-IFS")
  "List of strings. Messages left out although a category lists them:
internals a type computes for itself but declares as inputs on a mixin.")

(defparameter *describe-per-category* 40
  "Integer. Messages listed per category at most.")

(defparameter *describe-doc-length* 160
  "Integer. Characters of a message's documentation quoted at most.")

(defun %describe-collapse-whitespace (text)
  (or (gdl:clean-docstring-text text :collapse-whitespace? t) ""))

(defun %describe-find-type (name package)
  "The class NAME (a string, qualified or not) names when read in
PACKAGE, else a class of that name in the geometry packages; nil for none."
  (let ((symbol (ignore-errors
                 (let ((*package* package) (*read-eval* nil))
                   (read-from-string name)))))
    (when (and symbol (symbolp symbol))
      (or (find-class symbol nil)
          (loop for p in '(:gdl-user :surf :geom-base :gwl :gendl)
                for found = (and (find-package p) (find-symbol (symbol-name symbol) p))
                when (and found (find-class found nil)) return (find-class found nil))))))

(defun %describe-base (type)
  "Values: the base type below which TYPE's own messages are listed
(nil when it inherits from none of *describe-base-types*), and the
sentence standing for the rest."
  (loop for (package name sentence) in *describe-base-types*
        for base = (loop for p in (list package :gdl-user :geom-base :gendl :surf)
                         for symbol = (and (find-package p) (find-symbol (symbol-name name) p))
                         when (and symbol (find-class symbol nil)) return symbol)
        when (and base (not (eq base type)) (subtypep type base))
          return (values base sentence)))

(defun %describe-quiet-message-p (message)
  (let ((name (symbol-name message)))
    (or (and (plusp (length name)) (char= (char name 0) #\%))
        (member name *describe-quiet-messages* :test #'string-equal))))

(defun %metaclass-type-p (class)
  "Whether CLASS keeps its messages in the gdl-class metaclass tables, so
that gdl:collect-class-messages can answer for it.  A type of the MOP
kernel (its class is a gendl-mop:gmop-class) does not; such a type is
asked through a prototype object instead."
  (typep class 'gdl:gdl-class))

(defun %prototype-messages (type &key base-type (sort t))
  "The messages of TYPE (a symbol), asked of a prototype object, as plists
of :name :category :inherited-from :doc -- the shape
gdl:collect-class-messages answers in, with plural categories.  With
BASE-TYPE, only the messages defined below it.  For the types the
metaclass tables cannot answer for."
  (let* ((object (make-object type))
         (categories (ignore-errors
                      (the-object object (message-list :return-category? t :category :all))))
         (below-base (and base-type
                          (ignore-errors
                           (the-object object (message-list :category :all :message-type :global
                                                            :base-part-type base-type)))))
         (owners (make-hash-table :test #'eq)))
    (dolist (class (cons type (ignore-errors (the-object object all-mixins))))
      (let ((proto (and (symbolp class) (not (member class '(t standard-object)))
                        (ignore-errors (make-object class)))))
        (when proto
          (loop for (m nil) on (ignore-errors
                                (the-object proto (message-list :message-type :local :return-category? t)))
                  by #'cddr
                do (unless (gethash m owners) (setf (gethash m owners) class))))))
    (let ((rows (loop for (m category) on categories by #'cddr
                      when (and (symbolp m) (or (null base-type) (member m below-base)))
                        collect (let ((doc (ignore-errors (the-object object (message-documentation m))))
                                      (owner (gethash m owners)))
                                  (list :name m :category category
                                        :inherited-from (and owner (not (eq owner type)) owner)
                                        :doc (and (consp doc) (stringp (second doc)) (second doc)))))))
      (if sort
          (sort rows #'string< :key #'(lambda (row) (symbol-name (getf row :name))))
          rows))))

(defun %type-messages (type &key base-type include-internal? (sort t))
  "The messages of TYPE (a symbol or a class) as plists of :name :category
:inherited-from :doc, categories plural: from the metaclass tables where
the class keeps them, without making an object, else from a prototype."
  (let ((class (if (symbolp type) (find-class type nil) type)))
    (cond ((null class) nil)
          ((%metaclass-type-p class)
           (gdl:collect-class-messages class :base-type base-type :include-internal? include-internal?
                                             :category-style :plural :sort (and sort :name)))
          (t (let ((rows (%prototype-messages (class-name class) :base-type base-type :sort sort)))
               (if include-internal?
                   rows
                   (remove-if #'(lambda (row)
                                  (let ((name (symbol-name (getf row :name))))
                                    (and (plusp (length name)) (char= (char name 0) #\%))))
                              rows)))))))

(defun %describe-category (out messages title categories &key documented-only)
  "Write TITLE and the messages of CATEGORIES from MESSAGES: the
documented ones each with their documentation, the rest named on one
line (or left out when DOCUMENTED-ONLY)."
  (let ((documented nil) (bare nil))
    (dolist (m messages)
      (when (member (getf m :category) categories)
        (let ((message (getf m :name)))
          (unless (%describe-quiet-message-p message)
            (let* ((raw-doc (getf m :doc))
                   (doc (and (stringp raw-doc)
                             (plusp (length (string-trim '(#\space #\tab #\newline #\return) raw-doc)))
                             (%describe-collapse-whitespace raw-doc))))
              (cond (doc (pushnew (list message doc) documented :key #'first))
                    ((not documented-only) (pushnew message bare))))))))
    (setq documented (nreverse documented) bare (nreverse bare))
    (when (or documented bare)
      (format out "~%~a:~%" title)
      (loop for (message doc) in documented
            for n from 1
            while (<= n *describe-per-category*)
            do (format out "- ~(~a~) -- ~a~%" message
                       (if (> (length doc) *describe-doc-length*)
                           (format nil "~a..." (subseq doc 0 *describe-doc-length*))
                           doc)))
      (when (> (length documented) *describe-per-category*)
        (format out "- ... and ~a more~%" (- (length documented) *describe-per-category*)))
      (when bare
        (format out "- undocumented: ~{~(~a~)~^, ~}~%" bare)))))

(defun describe-object-type (name &key (package "GDL-USER"))
  "A text describing the Gendl object type NAME (a string, read in
PACKAGE -- a package name, or a package): its description and mixins,
its required and optional inputs with their documentation, its
documented computed slots, children and functions, and one sentence for
what it inherits below the first of *describe-base-types* it descends
from.  Reads the metaclass tables without making an object where the
class keeps them, and asks a prototype for a type of the MOP kernel.
Signals an error naming NAME when no such type is defined."
  (let* ((package (if (packagep package) package (lisply-find-package package)))
         (name (string-trim '(#\space #\tab #\newline #\return) (string name)))
         (class (%describe-find-type name package)))
    (unless class
      (error "No object type named ~a is defined." name))
    (let* ((type (class-name class))
           (metaclass? (%metaclass-type-p class))
           (object (and (not metaclass?) (make-object type)))
           (info (and metaclass? (gdl:introspect-object-class class :category-style :plural)))
           (doc-plist (if metaclass?
                          (or (getf info :documentation)
                              (ignore-errors (gdl::gdl-documentation class)))
                          (ignore-errors (the-object object documentation))))
           (description (if (consp doc-plist) (getf doc-plist :description) doc-plist))
           ;; vanilla-mixin is left out: define-object gives it to every
           ;; object by itself, and a reader who sees it listed for a
           ;; plain type writes it into the next one
           (mixins (remove 'gendl:vanilla-mixin
                           (if metaclass?
                               (or (getf info :direct-superclasses)
                                   (glisp:direct-superclass-names class))
                               (let ((all (ignore-errors (the-object object mixins))))
                                 (and (listp all) all))))))
      (multiple-value-bind (base sentence) (%describe-base type)
        (let ((messages (%type-messages class :base-type base)))
          (with-output-to-string (out)
            (format out "~(~s~)~@[ (mixins: ~{~(~a~)~^, ~})~]~%~@[~a~%~]"
                    type (and (listp mixins) mixins)
                    (and (stringp description) (%describe-collapse-whitespace description)))
            (%describe-category out messages "Required inputs" '(:required-input-slots))
            (%describe-category out messages "Optional inputs"
                                '(:optional-input-slots :settable-optional-input-slots
                                  :defaulted-input-slots :settable-defaulted-input-slots))
            (%describe-category out messages "Computed slots (documented ones)"
                                '(:computed-slots :settable-computed-slots) :documented-only t)
            (%describe-category out messages "Children" '(:objects :quantified-objects))
            (%describe-category out messages "Functions (documented ones)"
                                '(:functions :methods) :documented-only t)
            (when sentence (format out "~%~a~%" sentence))))))))

(defun describe-object-handler (arguments)
  (let ((type (rest (assoc :TYPE arguments)))
        (package-name (or (rest (assoc :PACKAGE arguments)) "GDL-USER")))
    (unless (and (stringp type) (plusp (length type)))
      (error "describe_object requires a 'type' argument."))
    (list `(("type" . "text")
            ("text" . ,(describe-object-type type :package package-name))))))

(register-lisply-tool
 "describe_object"
 (make-tool-def
  :name "describe_object"
  :description "Describe a Gendl/GDL object type: its description and mixins, its input slots (required and optional) with their documentation, and its documented computed slots, children and functions. Use it to learn what a type takes -- box, cylinder, global-polygon-projection, box-solid, subtracted-solid, extruded-solid, mesh-solid, united-mesh, b-spline-surface, gdl-app -- before writing it into a define-object. For functions, macros, variables, and formats (e.g. write-usd, usd, read-usd), use get_docs(id=\"ref:<pkg>:<sym>\"). Uses metaclass introspection without instantiating a prototype."
  :properties
  '(("type"
     . (("type" . "string")
        ("description" . "The type's name as written in a define-object, e.g. cylinder-solid, surf:subtracted-solid, mesh-solid, united-mesh, b-spline-surface, or gdl-app.")))
    ("package"
     . (("type" . "string")
        ("description" . "Package in which to read the name (default GDL-USER)."))))
  :required '("type"))
 #'describe-object-handler)
