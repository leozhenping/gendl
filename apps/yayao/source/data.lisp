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

(in-package :yayao)

;;
;; The yayao data layer.
;;
;; A thin, read-only view over the documentation and retained-source
;; data which define-object already records on the gdl-class metaclass
;; (message-documentation and message-source hash tables, plus the
;; per-category message name lists and the gdl-documentation plist).
;; No storage change; no instantiation -- everything here works at the
;; class level, walking the class precedence list for inheritance
;; attribution, so objects with required inputs need no prototype
;; instance.
;;
;; HARD CONSTRAINT (load-bearing): every plist returned by the exported
;; functions must print and re-read cleanly -- symbols, strings,
;; numbers, lists and simple vectors of the foregoing (3d-point literals
;; appear in retained source); no class objects, no functions, no
;; circular structure.  Note vectors re-read as fresh objects, so
;; structural comparison of a round-tripped plist needs an equality that
;; descends vectors (CL:EQUAL does not; see the regression harness).
;; The same applies to implementation-specific readable structures in
;; retained source, e.g. SBCL's backquote comma objects: they print
;; readably and re-read into equivalent fresh objects.
;; Generic consumers, including MCP clients over lisp_eval,
;; then need no serialization layer.  DOCS-PLIST-STRING is the sanctioned
;; printer: transport handlers are entitled to bind *print-level* and
;; friends (the lisply backends do), which silently truncates deep
;; source expressions into unreadable output if you print with ambient
;; settings.
;;

(defparameter *message-categories*
  '((:required-input-slot . gdl::required-input-slots)
    (:optional-input-slot . gdl::optional-input-slots)
    (:defaulted-input-slot . gdl::defaulted-input-slots)
    (:settable-optional-input-slot . gdl::settable-optional-input-slots)
    (:settable-defaulted-input-slot . gdl::settable-defaulted-input-slots)
    (:computed-slot . gdl::computed-slots)
    (:settable-computed-slot . gdl::settable-computed-slots)
    (:uncached-computed-slot . gdl::uncached-computed-slots)
    (:query-slot . gdl::query-slots)
    (:function . gdl::functions)
    (:cached-function . gdl::cached-functions)
    (:method . gdl::methods)
    (:cached-method . gdl::cached-methods)
    (:object . gdl::objects)
    (:quantified-object . gdl::quantified-objects)
    (:hidden-object . gdl::hidden-objects)
    (:quantified-hidden-object . gdl::quantified-hidden-objects)
    (:trickle-down-slot . gdl::trickle-down-slots))
  "Alist of (category-keyword . gdl-class accessor). Order determines
category precedence when the same name appears in more than one list on
a single class (should not normally occur).")


(defun %gdl-classes-in-precedence (class)
  "List of gdl-class metaobjects from CLASS's precedence list, most
specific first."
  (remove-if-not (lambda (c) (typep c 'gdl::gdl-class))
                 (glisp:class-precedence-list class)))


(defun %message-doc-across (classes key)
  "First non-nil documentation string for message KEY walking CLASSES
most-specific-first. Returns (values doc defining-class-name). Covers
the case where a subclass overrides a slot without re-documenting it."
  (dolist (c classes (values nil nil))
    (let ((ht (gdl::message-documentation c)))
      (let ((doc (and ht (gethash key ht))))
        (when doc (return (values doc (glisp:gl-class-name c))))))))


(defun %internal-message? (key)
  "Boolean. True for internal bookkeeping messages, named with a leading
percent character by convention."
  (let ((name (symbol-name key)))
    (and (> (length name) 1)
         (char= (char name 0) #\%))))


(defun %collect-messages (class &key include-internal?)
  "List of message plists for CLASS, sorted by name. Most-specific
definition wins per message name; :inherited-from names the defining
class when it is not CLASS itself; :doc-from names the documenting class
when documentation was found further up the precedence list than the
definition."
  (let ((seen (make-hash-table))
        (cpl (%gdl-classes-in-precedence class))
        (results nil))
    (dolist (c cpl)
      (let ((src-ht (gdl::message-source c))
            (local? (eq c class)))
        (loop for (category . accessor) in *message-categories* do
          (dolist (name (funcall accessor c))
            (let ((key (intern (symbol-name name) :keyword)))
              (unless (or (gethash key seen)
                          (and (not include-internal?) (%internal-message? key)))
                (setf (gethash key seen) t)
                (multiple-value-bind (doc doc-class)
                    (%message-doc-across (member c cpl) key)
                  (push (list :name key
                              :category category
                              :inherited-from (unless local? (glisp:gl-class-name c))
                              :doc doc
                              :doc-from (unless (eq doc-class (glisp:gl-class-name c))
                                          doc-class)
                              :source (and src-ht (gethash key src-ht)))
                        results))))))))
    (sort (nreverse results) #'string< :key (lambda (m) (getf m :name)))))


(defun describe-symbol (symbol &key include-internal?)
  "Plist. Describes SYMBOL. For a GDL object definition, includes the
object-level documentation plist and all messages with category,
inheritance attribution, documentation source (markdown; legacy HTML
passes through 3bmd untouched) and retained source expression.

:arguments (symbol \"Symbol. Names a GDL object definition, function or variable.\")

:&key ((include-internal? nil) \"Boolean. Include internal (percent-named) messages.\")"
  (let ((class (find-class symbol nil)))
    (cond ((and class (typep class 'gdl::gdl-class))
           (list :kind :object
                 :symbol symbol
                 :package (intern (package-name (symbol-package symbol)) :keyword)
                 :mixins (glisp:direct-superclass-names class)
                 :doc-format :markdown
                 :doc (gdl::gdl-documentation class)
                 :messages (%collect-messages class :include-internal? include-internal?)))
          (t (list :kind (cond ((fboundp symbol) :function)
                               ((boundp symbol) :variable)
                               (class :class)
                               (t nil))
                   :symbol symbol
                   :package (intern (package-name (symbol-package symbol)) :keyword)
                   :doc-format :markdown
                   :doc (or (documentation symbol 'function)
                            (documentation symbol 'variable)))))))


(defun list-symbols (package &key (external-only? t))
  "List of plists (:symbol ... :kind :object), one per GDL object
definition home to PACKAGE, sorted by name.

:arguments (package \"Package designator.\")

:&key ((external-only? t) \"Boolean. Restrict to external symbols.\")"
  (let ((pkg (find-package package)) (results nil))
    (when pkg
      (flet ((consider (sym)
               (when (eq (symbol-package sym) pkg)
                 (let ((class (find-class sym nil)))
                   (when (typep class 'gdl::gdl-class)
                     (push (list :symbol sym :kind :object) results))))))
        (if external-only?
            (do-external-symbols (sym pkg) (consider sym))
            (do-symbols (sym pkg) (consider sym)))))
    (sort results #'string< :key (lambda (p) (getf p :symbol)))))


(defun search-docs (string &key (packages '(:gdl :gwl :geom-base)) (external-only? t))
  "List of plists (:symbol ... :package ... :match-in <keyword>).
Case-insensitive substring search of STRING over object-level docs
 (:match-in :doc) and message docs (:match-in <message name>).

:arguments (string \"String. The text to search for.\")

:&key ((packages (list :gdl :gwl :geom-base)) \"List of package designators to search.\")"
  (let ((results nil))
    (dolist (package packages)
      (dolist (entry (list-symbols package :external-only? external-only?))
        (let* ((sym (getf entry :symbol))
               (class (find-class sym))
               (doc (gdl::gdl-documentation class))
               (hit nil))
          (when (and doc (loop for (nil v) on doc by #'cddr
                               thereis (and (stringp v)
                                            (search string v :test #'char-equal))))
            (setq hit :doc))
          (unless hit
            (let ((ht (gdl::message-documentation class)))
              (when ht
                (maphash (lambda (k v)
                           (when (and (stringp v)
                                      (search string v :test #'char-equal))
                             (setq hit k)))
                         ht))))
          (when hit
            (push (list :symbol sym
                        :package (intern (package-name (symbol-package sym)) :keyword)
                        :match-in hit)
                  results)))))
    (nreverse results)))


(defun docs-plist-string (plist)
  "String. Prints PLIST readably with printer control variables bound so
the output re-reads to an EQUAL structure regardless of ambient printer
settings. Transport handlers (including the lisply backends) bind
*print-level*, which silently truncates deep source expressions into
unreadable output; always print API results through this function when
sending them over a wire. Printing happens in the KEYWORD package so
every symbol carries its package qualifier and the result re-reads
identically from any package.

:arguments (plist \"Plist. As returned by describe-symbol, list-symbols or search-docs.\")"
  (let ((*print-level* nil) (*print-length* nil)
        (*print-circle* nil) (*print-pretty* nil)
        (*print-readably* nil)
        (*package* (find-package :keyword)))
    (prin1-to-string plist)))


(defun install-standard-documentation (&key (packages nil packages-supplied?))
  "Sweep every gdl object class and copy its metaclass documentation
into the standard CL documentation locations via
gdl::%install-standard-documentation (which the define-object
expansion also calls for newly-compiled classes).  With :packages,
sweep only classes named by symbols of those packages; the default
sweeps all packages.  Returns the number of classes swept.  This is
the retroactive path for images whose classes were compiled before the
expansion-time hook existed."
  (let ((count 0)
        (seen (make-hash-table)))
    (dolist (pkg (if packages-supplied?
                     (mapcar #'find-package packages)
                     (list-all-packages)))
      (when pkg
        (do-symbols (sym pkg)
          (let ((class (find-class sym nil)))
            (when (and class
                       (typep class 'gdl:gdl-class)
                       (not (gethash class seen)))
              (setf (gethash class seen) t)
              (gdl::%install-standard-documentation (class-name class))
              (incf count))))))
    count))
