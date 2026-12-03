;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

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

(defparameter *doc-package-specs*
  '((:gdl :label "gdl" :summary "Core GDL object system, rules, dependencies, and application builder.")
    (:geom-base :label "geom-base" :summary "3D points, vectors, geometric primitives, STL, OpenSCAD, mesh booleans, and OpenUSD.")
    (:surf :label "surf" :summary "NURBS curves, surfaces, exact B-rep solids, and OpenUSD B-rep import/export.")
    (:gwl :label "gwl" :summary "Generative Web Language: HTML/AJAX/Datastar UI, HTTP publishing, and Lisply endpoints.")
    (:batten :label "batten" :summary "Pure Common Lisp NURBS geometry kernel (curves, surfaces, evaluation, and fitting).")
    (:manifold-mesh :label "manifold-mesh" :summary "Manifold C binding mesh boolean engine for closed triangle meshes."))
  "List of Plists. Package documentation specs of the form `(pkg-keyword &key label summary exclude-symbols)`.")

(defvar *default-doc-packages* (mapcar #'first *doc-package-specs*)
  "List of Keywords. Default ordered list of packages indexed and rendered by `yayao`.")

(defun %package-keyword (package)
  (etypecase package
    (keyword package)
    (symbol (intern (symbol-name package) :keyword))
    (string (intern (if (eq (readtable-case *readtable*) :preserve)
                        (string-downcase package)
                        (string-upcase package))
                    :keyword))
    (package (intern (package-name package) :keyword))))

(defun %find-package-flex (package)
  (typecase package
    (package package)
    (otherwise
     (let ((name (string package)))
       (or (find-package package)
           (find-package (if (eq (readtable-case *readtable*) :preserve)
                             (string-downcase name)
                             (string-upcase name)))
           (find-package (string-upcase name))
           (find-package (string-downcase name)))))))

(defun register-doc-package (package &key label summary exclude-symbols)
  "List. Register or update PACKAGE in `*doc-package-specs*` and `*default-doc-packages*`, returning the registered spec."
  (let* ((pkg-kw (%package-keyword package))
         (spec (list pkg-kw
                     :label (or label (string-downcase (symbol-name pkg-kw)))
                     :summary summary
                     :exclude-symbols exclude-symbols))
         (existing (assoc pkg-kw *doc-package-specs*)))
    (if existing
        (setf (cdr existing) (cdr spec))
        (setq *doc-package-specs* (append *doc-package-specs* (list spec))))
    (setq *default-doc-packages* (mapcar #'first *doc-package-specs*))
    spec))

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


(defun %split-lines (text)
  (let ((lines nil) (start 0) (len (length text)))
    (loop for pos = (position #\Newline text :start start)
          while pos
          do (push (string-right-trim '(#\Return) (subseq text start pos)) lines)
             (setq start (1+ pos))
          finally (push (string-right-trim '(#\Return) (subseq text start len)) lines))
    (nreverse lines)))

(defun %all-caps-long? (word)
  (and (> (length word) 3)
       (some #'alpha-char-p word)
       (every (lambda (c) (or (not (alpha-char-p c)) (upper-case-p c))) word)))

(defun %extract-type-sentence (text)
  "Values: (values type-sentence body-text) per DOCSTRING-SPEC.md."
  (let* ((nl (position #\Newline text))
         (first-line (string-right-trim '(#\Return) (if nl (subseq text 0 nl) text)))
         (dot (position #\. first-line)))
    (if (null dot)
        (values nil text)
        (let* ((trimmed (string-trim '(#\Space #\Tab) first-line))
               (sep (position-if (lambda (c) (member c '(#\Space #\Tab #\.))) trimmed))
               (first-word (if sep (subseq trimmed 0 sep) trimmed)))
          (if (or (%all-caps-long? first-word)
                  (zerop (length trimmed))
                  (not (or (upper-case-p (char trimmed 0))
                           (digit-char-p (char trimmed 0)))))
              (values nil text)
              (let ((type-sent (string-trim '(#\Space #\Tab) (subseq first-line 0 (1+ dot))))
                    (rest-first (string-trim '(#\Space #\Tab) (subseq first-line (1+ dot))))
                    (tail (if nl (subseq text (1+ nl)) "")))
                (values type-sent
                        (string-trim '(#\Space #\Tab #\Newline #\Return)
                                     (cond ((and (plusp (length rest-first)) (plusp (length tail)))
                                            (format nil "~a~%~a" rest-first tail))
                                           ((plusp (length rest-first)) rest-first)
                                           (t tail))))))))))

(defun %section-header-key (line)
  "Return section keyword when LINE (outside code fences) opens a docstring section."
  (let ((trimmed (string-right-trim '(#\Space #\Tab) line)))
    (cond ((string-equal trimmed "## Arguments") :arguments)
          ((string-equal trimmed "## Optional Arguments") :optional-arguments)
          ((string-equal trimmed "## Keyword Arguments") :key-arguments)
          ((string-equal trimmed "## Rest Arguments") :rest-arguments)
          ((string-equal trimmed "## Examples") :examples)
          ((and (>= (length line) 10) (string-equal line ":arguments" :end1 10)
                (or (= (length line) 10) (member (char line 10) '(#\Space #\Tab))))
           :arguments)
          ((and (>= (length line) 10) (string-equal line ":&optional" :end1 10)
                (or (= (length line) 10) (member (char line 10) '(#\Space #\Tab))))
           :optional-arguments)
          ((and (>= (length line) 5) (string-equal line ":&key" :end1 5)
                (or (= (length line) 5) (member (char line 5) '(#\Space #\Tab))))
           :key-arguments)
          ((and (>= (length line) 6) (string-equal line ":&rest" :end1 6)
                (or (= (length line) 6) (member (char line 6) '(#\Space #\Tab))))
           :rest-arguments)
          ((and (>= (length line) 9) (string-equal line ":examples" :end1 9)
                (or (= (length line) 9) (member (char line 9) '(#\Space #\Tab))))
           :examples)
          (t nil))))

(defun parse-docstring (text)
  "Plist or NIL. Parse TEXT according to `DOCSTRING-SPEC.md`, extracting `:type-sentence`, `:description`, and any section blocks (`:arguments`, `:optional-arguments`, `:key-arguments`, `:rest-arguments`, `:examples`) from both legacy keyword sections and canonical `##` markdown headers."
  (when (stringp text)
    (multiple-value-bind (type-sentence body) (%extract-type-sentence text)
      (let ((sections (make-hash-table))
            (current :description)
            (buf nil)
            (in-fence? nil)
            (in-pre? nil))
        (flet ((flush ()
                 (let ((val (string-trim '(#\Space #\Tab #\Newline #\Return)
                                         (format nil "~{~a~^~%~}" (nreverse buf)))))
                   (when (plusp (length val))
                     (setf (gethash current sections)
                           (if (gethash current sections)
                               (format nil "~a~%~%~a" (gethash current sections) val)
                               val))))
                 (setq buf nil)))
          (dolist (line (%split-lines body))
            (let ((trimmed (string-trim '(#\Space #\Tab) line)))
              (cond ((and (>= (length trimmed) 3) (string= trimmed "```" :end1 3))
                     (setq in-fence? (not in-fence?))
                     (push line buf))
                    ((and (not in-fence?) (search "<pre" trimmed :test #'char-equal)
                          (not (search "</pre>" trimmed :test #'char-equal)))
                     (setq in-pre? t)
                     (push line buf))
                    ((and in-pre? (search "</pre>" trimmed :test #'char-equal))
                     (setq in-pre? nil)
                     (push line buf))
                    ((and (not in-fence?) (not in-pre?) (%section-header-key line))
                     (let ((key (%section-header-key line)))
                       (flush)
                       (setq current key)
                       (unless (char= (char trimmed 0) #\#)
                         (let* ((sp (position-if (lambda (c) (member c '(#\Space #\Tab))) line))
                                (rest-line (and sp (string-trim '(#\Space #\Tab) (subseq line sp)))))
                           (when (and rest-line (plusp (length rest-line)))
                             (push rest-line buf))))))
                    (t (push line buf)))))
          (flush))
        (let ((result (list :type-sentence type-sentence
                            :description (or (gethash :description sections) ""))))
          (dolist (k '(:arguments :optional-arguments :key-arguments :rest-arguments :examples))
            (when (gethash k sections)
              (setq result (append result (list k (gethash k sections))))))
          result)))))

(defun %sanitize-readable (form)
  (cond ((or (null form) (eq form t) (numberp form) (stringp form) (characterp form) (keywordp form))
         form)
        ((symbolp form)
         (if (symbol-package form) form (symbol-name form)))
        ((consp form)
         (cons (%sanitize-readable (car form)) (%sanitize-readable (cdr form))))
        ((vectorp form)
         (map 'vector #'%sanitize-readable form))
        (t (prin1-to-string form))))

(defun %symbol-lambda-list (symbol)
  (handler-case
      (let ((raw (cond ((macro-function symbol)
                        #+sbcl (sb-introspect:function-lambda-list (macro-function symbol))
                        #+ccl (ccl:arglist symbol)
                        #+allegro (excl:arglist symbol)
                        #-(or sbcl ccl allegro) nil)
                       ((fboundp symbol)
                        #+sbcl (sb-introspect:function-lambda-list symbol)
                        #+ccl (ccl:arglist symbol)
                        #+allegro (excl:arglist symbol)
                        #-(or sbcl ccl allegro) nil)
                       (t (return-from %symbol-lambda-list (values nil nil))))))
        (values (%sanitize-readable raw) t))
    (error () (values nil nil))))

(defun %format-class? (class)
  (let ((fmt-metaclass (find-symbol (symbol-name '#:gdl-format-class) :gdl))
        (base-fmt (or (and (find-package :geom-base)
                           (let ((s (find-symbol (symbol-name '#:base-format) :geom-base)))
                             (and s (find-class s nil))))
                      (let ((s (find-symbol (symbol-name '#:base-format) :gdl)))
                        (and s (find-class s nil))))))
    (or (and fmt-metaclass (typep class fmt-metaclass))
        (and base-fmt (subtypep class base-fmt)))))

(defun %symbol-kind (symbol)
  (let ((class (find-class symbol nil)))
    (cond ((and class (typep class 'gdl::gdl-class)) :object)
          ((and class (%format-class? class)) :format)
          ((macro-function symbol) :macro)
          ((fboundp symbol) :function)
          ((boundp symbol) :variable)
          (class :class)
          (t nil))))

(defun %collect-format-slots (class &key include-internal?)
  (unless (closer-mop:class-finalized-p class)
    (ignore-errors (closer-mop:finalize-inheritance class)))
  (let ((results nil)
        (slots (if (closer-mop:class-finalized-p class)
                   (closer-mop:class-slots class)
                   (closer-mop:class-direct-slots class))))
    (dolist (sd slots)
      (let* ((sname (glisp:slot-definition-name sd))
             (key (intern (symbol-name sname) :keyword)))
        (when (or include-internal? (not (%internal-message? key)))
          (let ((initarg (first (closer-mop:slot-definition-initargs sd)))
                (doc (documentation sd t)))
            (push (list :name key
                        :initarg initarg
                        :doc (and (stringp doc) (plusp (length doc)) doc))
                  results)))))
    (nreverse results)))

(defun %non-empty-string? (s)
  (and (stringp s)
       (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) s)))))

(defun describe-symbol (symbol &key include-internal?)
  "Plist. Describes SYMBOL. For a GDL object definition, includes the
object-level documentation plist and all messages with category,
inheritance attribution, documentation source (markdown; legacy HTML
passes through 3bmd untouched) and retained source expression. Also
describes formats, macros, functions, variables, and standard classes.

:arguments (symbol \"Symbol. Names a GDL object, format, macro, function, variable, or class.\")

:&key ((include-internal? nil) \"Boolean. Include internal (percent-named) messages or slots.\")"
  (let* ((class (find-class symbol nil))
         (kind (%symbol-kind symbol))
         (pkg-kw (intern (package-name (symbol-package symbol)) :keyword)))
    (case kind
      (:object
       (let* ((doc (gdl::gdl-documentation class))
              (desc (and (consp doc) (getf doc :description))))
         (list :kind :object
               :symbol symbol
               :package pkg-kw
               :mixins (glisp:direct-superclass-names class)
               :doc-format :markdown
               :documented? (%non-empty-string? desc)
               :doc doc
               :doc-parsed (parse-docstring desc)
               :messages (%collect-messages class :include-internal? include-internal?))))
      (:format
       (let* ((gdl-doc (ignore-errors (gdl::gdl-documentation class)))
              (raw-doc (or (and (consp gdl-doc) (getf gdl-doc :description))
                           (and (stringp gdl-doc) gdl-doc)
                           (documentation class t)))
              (slots (%collect-format-slots class :include-internal? include-internal?)))
         (list :kind :format
               :symbol symbol
               :package pkg-kw
               :mixins (glisp:direct-superclass-names class)
               :doc-format :markdown
               :documented? (%non-empty-string? raw-doc)
               :doc (or gdl-doc raw-doc)
               :doc-parsed (parse-docstring raw-doc)
               :slots slots)))
      ((:macro :function)
       (multiple-value-bind (ll ll-ok?) (%symbol-lambda-list symbol)
         (let ((doc (or (documentation symbol 'function)
                        (and class (documentation class t)))))
           (list :kind kind
                 :symbol symbol
                 :package pkg-kw
                 :lambda-list (when ll-ok? ll)
                 :lambda-list-known? ll-ok?
                 :doc-format :markdown
                 :documented? (%non-empty-string? doc)
                 :doc doc
                 :doc-parsed (parse-docstring doc)))))
      (:variable
       (let ((doc (documentation symbol 'variable)))
         (list :kind :variable
               :symbol symbol
               :package pkg-kw
               :doc-format :markdown
               :documented? (%non-empty-string? doc)
               :doc doc
               :doc-parsed (parse-docstring doc))))
      (:class
       (let ((doc (or (documentation class t)
                      (documentation symbol 'type))))
         (list :kind :class
               :symbol symbol
               :package pkg-kw
               :mixins (glisp:direct-superclass-names class)
               :doc-format :markdown
               :documented? (%non-empty-string? doc)
               :doc doc
               :doc-parsed (parse-docstring doc))))
      (otherwise
       (list :kind nil
             :symbol symbol
             :package pkg-kw
             :doc-format :markdown
             :documented? nil
             :doc nil
             :doc-parsed nil)))))


(defun list-symbols (package &key (external-only? t) (kinds '(:object :format :function :macro :variable :class)))
  "List of Plists. Returns `(:symbol ... :kind ...)`, one per exported (or internal when EXTERNAL-ONLY? is nil) definition home to PACKAGE matching KINDS, sorted by name.

:arguments (package \"Package designator.\")

:&key ((external-only? t) \"Boolean. Restrict to external symbols.\")
      ((kinds '(:object :format :function :macro :variable :class)) \"List of Keywords. Symbol kinds to include.\")"
  (let* ((pkg (%find-package-flex package))
         (spec (and pkg (assoc (%package-keyword pkg) *doc-package-specs*)))
         (excludes (and spec (getf (cdr spec) :exclude-symbols)))
         (results nil))
    (when pkg
      (labels ((excluded? (sym)
               (and excludes
                    (or (member sym excludes)
                        (member (symbol-name sym) excludes :test #'string-equal))))
             (consider (sym)
               (when (and (eq (symbol-package sym) pkg)
                          (not (excluded? sym)))
                 (let ((kind (%symbol-kind sym)))
                   (when (and kind (member kind kinds))
                     (push (list :symbol sym :kind kind) results))))))
        (if external-only?
            (do-external-symbols (sym pkg) (consider sym))
            (do-symbols (sym pkg) (consider sym)))))
    (sort results #'string< :key (lambda (p) (symbol-name (getf p :symbol))))))


(defun search-docs (string &key (packages *default-doc-packages*) (external-only? t))
  "List of Plists. Case-insensitive substring search of STRING across symbol names, object/format/function/macro/variable/class docstrings (`:match-in :doc` or `:name`), format slots, and object messages (`:match-in <message name>`).

:arguments (string \"String. The text to search for.\")

:&key ((packages *default-doc-packages*) \"List of package designators to search.\")"
  (let ((results nil))
    (dolist (package packages)
      (dolist (entry (list-symbols package :external-only? external-only?))
        (let* ((sym (getf entry :symbol))
               (kind (getf entry :kind))
               (hit nil))
          (case kind
            (:object
             (let* ((class (find-class sym))
                    (doc (gdl::gdl-documentation class)))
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
                              ht))))))
            (:format
             (let* ((plist (describe-symbol sym))
                    (doc (getf plist :doc))
                    (desc (if (consp doc) (getf doc :description) doc)))
               (cond ((and (stringp desc) (search string desc :test #'char-equal))
                      (setq hit :doc))
                     (t (let ((slot (find-if (lambda (sl)
                                               (and (stringp (getf sl :doc))
                                                    (search string (getf sl :doc) :test #'char-equal)))
                                             (getf plist :slots))))
                          (when slot (setq hit (getf slot :name))))))))
            (otherwise
             (let ((doc (or (documentation sym 'function)
                            (documentation sym 'variable)
                            (let ((c (find-class sym nil))) (and c (documentation c t))))))
               (when (and (stringp doc) (search string doc :test #'char-equal))
                 (setq hit :doc)))))
          (when (and (null hit) (search string (symbol-name sym) :test #'char-equal))
            (setq hit :name))
          (when hit
            (push (list :symbol sym
                        :package (intern (package-name (symbol-package sym)) :keyword)
                        :kind kind
                        :match-in hit)
                  results)))))
    (nreverse results)))

(defun %contains-legacy-html? (text)
  (and (stringp text)
       (or (search "<tt" text :test #'char-equal)
           (search "</tt>" text :test #'char-equal)
           (search "<pre" text :test #'char-equal)
           (search "</pre>" text :test #'char-equal)
           (search "<ul" text :test #'char-equal)
           (search "<dl" text :test #'char-equal))))

(defun %canonical-type-sentence? (text)
  (let ((ts (getf (parse-docstring text) :type-sentence)))
    (and (stringp ts)
         (<= (length ts) 72)
         t)))

(defun audit-docstrings (&key (packages *default-doc-packages*) include-undocumented?)
  "Plist. Audit exported symbol docstrings across PACKAGES for `DOCSTRING-SPEC.md` compliance, returning per-package and total counts (`:total`, `:documented`, `:canonical-type-sentence`, `:legacy-html`, `:missing`)."
  (let ((pkg-reports nil)
        (sum-total 0) (sum-doc 0) (sum-canon 0) (sum-html 0) (sum-missing 0))
    (dolist (package packages)
      (let ((total 0) (doc-count 0) (canon 0) (html 0) (missing 0)
            (missing-syms nil) (html-syms nil) (non-canon-syms nil))
        (dolist (entry (list-symbols package :external-only? t))
          (let* ((sym (getf entry :symbol))
                 (plist (describe-symbol sym))
                 (raw (getf plist :doc))
                 (text (if (consp raw) (getf raw :description) raw)))
            (incf total)
            (if (%non-empty-string? text)
                (progn
                  (incf doc-count)
                  (if (%canonical-type-sentence? text)
                      (incf canon)
                      (when include-undocumented? (push sym non-canon-syms)))
                  (when (%contains-legacy-html? text)
                    (incf html)
                    (when include-undocumented? (push sym html-syms))))
                (progn
                  (incf missing)
                  (when include-undocumented? (push sym missing-syms))))))
        (incf sum-total total)
        (incf sum-doc doc-count)
        (incf sum-canon canon)
        (incf sum-html html)
        (incf sum-missing missing)
        (let ((rep (list :package (%package-keyword package)
                         :total total
                         :documented doc-count
                         :canonical-type-sentence canon
                         :legacy-html html
                         :missing missing)))
          (when include-undocumented?
            (setq rep (append rep (list :missing-symbols (nreverse missing-syms)
                                        :legacy-html-symbols (nreverse html-syms)
                                        :non-canonical-symbols (nreverse non-canon-syms)))))
          (push rep pkg-reports))))
    (list :packages (nreverse pkg-reports)
          :totals (list :total sum-total
                        :documented sum-doc
                        :canonical-type-sentence sum-canon
                        :legacy-html sum-html
                        :missing sum-missing))))


(defun %format-lambda-list-string (symbol ll)
  (let ((*package* (or (symbol-package symbol) *package*))
        (*print-case* :downcase)
        (*print-pretty* nil)
        (*print-level* nil)
        (*print-length* nil))
    (if ll
        (format nil "(~(~a~) ~{~s~^ ~})" symbol ll)
        (format nil "(~(~a~))" symbol))))

(defun describe-symbol-markdown (symbol &key include-internal?)
  "String. Render SYMBOL (`describe-symbol` plist) as complete, untruncated AI-ready markdown covering kind, signature/mixins, leading type sentence, description, parameters/slots/messages, and examples."
  (let* ((plist (describe-symbol symbol :include-internal? include-internal?))
         (kind (getf plist :kind))
         (pkg (getf plist :package))
         (doc (getf plist :doc))
         (desc (if (consp doc) (getf doc :description) doc))
         (examples (and (consp doc) (getf doc :examples))))
    (with-output-to-string (out)
      (format out "# ~(~a:~a~) (~(~a~))~%~%" pkg symbol (or kind :unknown))
      (when (member kind '(:function :macro))
        (when (getf plist :lambda-list-known?)
          (format out "```lisp~%~a~%```~%~%"
                  (%format-lambda-list-string symbol (getf plist :lambda-list)))))
      (when (getf plist :mixins)
        (let ((mixins (remove 'gendl:vanilla-mixin (getf plist :mixins))))
          (when mixins
            (format out "**Mixins:** ~{`~(~s~)`~^, ~}~%~%" mixins))))
      (if (%non-empty-string? desc)
          (format out "~a~%~%" (string-trim '(#\Space #\Tab #\Newline #\Return) desc))
          (format out "*No object/function documentation recorded.*~%~%"))
      (when (and (eq kind :format) (getf plist :slots))
        (format out "## Format Slots~%~%")
        (dolist (sl (getf plist :slots))
          (format out "- `:~(~a~)`~@[ -- ~a~]~%"
                  (getf sl :name) (getf sl :doc)))
        (format out "~%"))
      (when (stringp examples)
        (format out "## Examples~%~%~a~%~%"
                (string-trim '(#\Space #\Tab #\Newline #\Return) examples)))
      (when (getf plist :messages)
        (let* ((msgs (getf plist :messages))
               (req-inputs (remove-if-not (lambda (m) (eq (getf m :category) :required-input-slot)) msgs))
               (opt-inputs (remove-if-not (lambda (m)
                                            (member (getf m :category)
                                                    '(:optional-input-slot :settable-optional-input-slot
                                                      :defaulted-input-slot :settable-defaulted-input-slot)))
                                          msgs))
               (other-doc (remove-if-not (lambda (m)
                                           (and (not (member (getf m :category)
                                                             '(:required-input-slot :optional-input-slot
                                                               :settable-optional-input-slot
                                                               :defaulted-input-slot :settable-defaulted-input-slot)))
                                                (stringp (getf m :doc))))
                                         msgs)))
          (flet ((emit-msgs (heading items &key include-undoc?)
                   (when items
                     (let ((shown (if include-undoc?
                                      items
                                      (remove-if-not (lambda (m) (stringp (getf m :doc))) items))))
                       (when shown
                         (format out "## ~a~%~%" heading)
                         (dolist (m shown)
                           (format out "- `~(~a~)` (~(~a~)~@[ from `~(~a~)`~])~@[ -- ~a~]~%"
                                   (getf m :name)
                                   (getf m :category)
                                   (getf m :inherited-from)
                                   (getf m :doc)))
                         (format out "~%"))))))
            (emit-msgs "Required Inputs" req-inputs :include-undoc? t)
            (emit-msgs "Optional Inputs" opt-inputs :include-undoc? t)
            (emit-msgs "Documented Messages" other-doc :include-undoc? nil)))))))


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
