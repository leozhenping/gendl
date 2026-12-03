;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gendl)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*gdl-message-categories*
            class-child-specs
            class-computed-slot-specs
            class-format-specs
            class-input-specs
            class-method-specs
            class-source-location
            clean-docstring-text
            collect-class-messages
            extract-docstring-type-sentence
            gdl-classes-in-precedence
            introspect-object-class
            parse-docstring-sections)))

;;; Pure-Lisp metaclass-only introspection for GDL object classes and
;;; structured docstrings.  Everything here reads `gdl-class' metadata
;;; directly without instantiating prototypes via `make-object'.

(defparameter *gdl-message-categories*
  '((:required-input-slot :required-input-slots required-input-slots)
    (:optional-input-slot :optional-input-slots optional-input-slots)
    (:defaulted-input-slot :defaulted-input-slots defaulted-input-slots)
    (:settable-optional-input-slot :settable-optional-input-slots settable-optional-input-slots)
    (:settable-defaulted-input-slot :settable-defaulted-input-slots settable-defaulted-input-slots)
    (:computed-slot :computed-slots computed-slots)
    (:settable-computed-slot :settable-computed-slots settable-computed-slots)
    (:uncached-computed-slot :uncached-computed-slots uncached-computed-slots)
    (:query-slot :query-slots query-slots)
    (:function :functions functions)
    (:cached-function :functions cached-functions)
    (:method :methods methods)
    (:cached-method :methods cached-methods)
    (:object :objects objects)
    (:quantified-object :quantified-objects quantified-objects)
    (:hidden-object :hidden-objects hidden-objects)
    (:quantified-hidden-object :quantified-hidden-objects quantified-hidden-objects)
    (:trickle-down-slot :trickle-down-slots trickle-down-slots))
  "List of triples `(singular-category plural-category gdl-class-accessor)'.
Order determines category precedence when a single class records the same
message name in more than one slot list.")

(defun %resolve-gdl-class (class-designator)
  (cond ((typep class-designator 'gdl-class) class-designator)
        ((symbolp class-designator)
         (let ((c (find-class class-designator nil)))
           (when (typep c 'gdl-class) c)))
        ((typep class-designator 'class)
         (when (typep class-designator 'gdl-class) class-designator))
        (t nil)))

(defun %internal-message-name? (key)
  (let ((name (symbol-name key)))
    (and (> (length name) 1)
         (char= (char name 0) #\%))))

(defun gdl-classes-in-precedence (class-designator &key base-type)
  "List of `gdl-class' metaobjects from CLASS-DESIGNATOR's precedence list,
most specific first.  When BASE-TYPE is supplied and names a class, stops
before BASE-TYPE and its superclasses."
  (let ((class (%resolve-gdl-class class-designator)))
    (when class
      (let* ((cpl (remove-if-not (lambda (c) (typep c 'gdl-class))
                                 (glisp:class-precedence-list class)))
             (base-class (cond ((typep base-type 'class) base-type)
                               ((symbolp base-type) (find-class base-type nil))
                               (t nil)))
             (skip (when base-class (glisp:class-precedence-list base-class))))
        (if skip
            (remove-if (lambda (c) (member c skip)) cpl)
            cpl)))))

(defun %message-doc-across (classes key)
  "First non-nil documentation string for message KEY walking CLASSES
most-specific-first.  Returns `(values doc defining-class-name)'."
  (dolist (c classes (values nil nil))
    (let ((ht (message-documentation c)))
      (let ((doc (and ht (gethash key ht))))
        (when doc (return (values doc (glisp:gl-class-name c))))))))

(defun collect-class-messages (class-designator &key include-internal? base-type
                                                     (category-style :singular)
                                                     local-only?
                                                     (sort :name))
  "List of Plists.  Collect message descriptors for CLASS-DESIGNATOR purely
from `gdl-class' metaclass tables without `make-object'.  Each plist carries
`:name', `:category', `:inherited-from', `:doc', `:doc-from', and `:source'.

:arguments (class-designator \"Symbol or gdl-class. Target object class.\")

:&key ((include-internal? nil) \"Boolean. Include leading-percent internal messages.\")
      ((base-type nil) \"Symbol or class. Exclude messages defined at or above BASE-TYPE.\")
      ((category-style :singular) \"Keyword. `:singular' or `:plural' category names.\")
      ((local-only? nil) \"Boolean. Only collect messages declared directly on CLASS-DESIGNATOR.\")
      ((sort :name) \"Keyword or NIL. `:name' sorts alphabetically; NIL keeps precedence order.\")"
  (let ((class (%resolve-gdl-class class-designator)))
    (when class
      (let* ((full-cpl (gdl-classes-in-precedence class))
             (base-class (cond ((typep base-type 'class) base-type)
                               ((symbolp base-type) (find-class base-type nil))
                               (t nil)))
             (skip (when base-class (glisp:class-precedence-list base-class)))
             (walk-classes (cond (local-only? (list class))
                                 (skip (remove-if (lambda (c) (member c skip)) full-cpl))
                                 (t full-cpl)))
             (seen (make-hash-table :test #'eq))
             (results nil))
        (dolist (c walk-classes)
          (let ((src-ht (message-source c))
                (c-name (glisp:gl-class-name c))
                (local? (eq c class))
                (doc-chain (or (member c full-cpl) (list c))))
            (loop for (singular plural accessor) in *gdl-message-categories*
                  for category = (ecase category-style
                                   (:singular singular)
                                   (:plural plural))
                  do (dolist (name (funcall accessor c))
                       (let ((key (intern (symbol-name name) :keyword)))
                         (unless (or (gethash key seen)
                                     (and (not include-internal?) (%internal-message-name? key)))
                           (setf (gethash key seen) t)
                           (multiple-value-bind (doc doc-class)
                               (%message-doc-across doc-chain key)
                             (push (list :name key
                                         :category category
                                         :inherited-from (unless local? c-name)
                                         :doc doc
                                         :doc-from (unless (eq doc-class c-name)
                                                     doc-class)
                                         :source (and src-ht (gethash key src-ht)))
                                   results))))))))
        (setq results (nreverse results))
        (if (eq sort :name)
            (sort results #'string< :key (lambda (m) (symbol-name (getf m :name))))
            results)))))

(defparameter *input-message-categories*
  '(:required-input-slot :optional-input-slot :defaulted-input-slot
    :settable-optional-input-slot :settable-defaulted-input-slot
    :required-input-slots :optional-input-slots :defaulted-input-slots
    :settable-optional-input-slots :settable-defaulted-input-slots))

(defparameter *computed-slot-message-categories*
  '(:computed-slot :settable-computed-slot :uncached-computed-slot :query-slot
    :computed-slots :settable-computed-slots :uncached-computed-slots :query-slots))

(defparameter *visible-child-message-categories*
  '(:object :quantified-object :objects :quantified-objects))

(defparameter *hidden-child-message-categories*
  '(:hidden-object :quantified-hidden-object :hidden-objects :quantified-hidden-objects))

(defparameter *method-message-categories*
  '(:function :cached-function :method :cached-method :functions :methods))

(defun class-input-specs (class-designator &key include-internal? base-type
                                                (category-style :singular) messages)
  "List of Plists.  Return input-slot message plists for CLASS-DESIGNATOR."
  (let ((msgs (or messages
                  (collect-class-messages class-designator
                                          :include-internal? include-internal?
                                          :base-type base-type
                                          :category-style category-style))))
    (remove-if-not (lambda (m) (member (getf m :category) *input-message-categories*))
                   msgs)))

(defun class-computed-slot-specs (class-designator &key include-internal? base-type
                                                        (category-style :singular) messages)
  "List of Plists.  Return computed-slot and query-slot message plists for CLASS-DESIGNATOR."
  (let ((msgs (or messages
                  (collect-class-messages class-designator
                                          :include-internal? include-internal?
                                          :base-type base-type
                                          :category-style category-style))))
    (remove-if-not (lambda (m) (member (getf m :category) *computed-slot-message-categories*))
                   msgs)))

(defun class-child-specs (class-designator &key include-internal? base-type
                                                (category-style :singular)
                                                (hidden? :all) messages)
  "List of Plists.  Return child-object message plists for CLASS-DESIGNATOR.
HIDDEN? may be NIL (visible `:objects'), T (`:hidden-objects'), or `:all'."
  (let ((msgs (or messages
                  (collect-class-messages class-designator
                                          :include-internal? include-internal?
                                          :base-type base-type
                                          :category-style category-style)))
        (cats (cond ((eq hidden? :all)
                     (append *visible-child-message-categories* *hidden-child-message-categories*))
                    (hidden? *hidden-child-message-categories*)
                    (t *visible-child-message-categories*))))
    (remove-if-not (lambda (m) (member (getf m :category) cats))
                   msgs)))

(defun class-method-specs (class-designator &key include-internal? base-type
                                                 (category-style :singular) messages)
  "List of Plists.  Return function and method message plists for CLASS-DESIGNATOR."
  (let ((msgs (or messages
                  (collect-class-messages class-designator
                                          :include-internal? include-internal?
                                          :base-type base-type
                                          :category-style category-style))))
    (remove-if-not (lambda (m) (member (getf m :category) *method-message-categories*))
                   msgs)))

(defun class-format-specs (class-designator)
  "List of Symbols.  Return format output functions declared across CLASS-DESIGNATOR's precedence list."
  (let ((class (%resolve-gdl-class class-designator)))
    (when class
      (let ((seen nil))
        (dolist (c (gdl-classes-in-precedence class) (nreverse seen))
          (dolist (fn (format-functions c))
            (pushnew fn seen)))))))

(defun class-source-location (class-designator)
  "String or NIL.  Return the defining source pathname for CLASS-DESIGNATOR when available."
  (let ((class (cond ((typep class-designator 'class) class-designator)
                     ((symbolp class-designator) (find-class class-designator nil))
                     (t nil))))
    (when class
      ;; sb-introspect is a contrib that a plain SBCL has not loaded, so
      ;; it is looked up when called, never named where the reader would
      ;; need its package.
      #+sbcl
      (ignore-errors
        (let ((package (find-package :sb-introspect)))
          (when package
            (let* ((ds (funcall (find-symbol "FIND-DEFINITION-SOURCE" package) class))
                   (p (and ds (funcall (find-symbol "DEFINITION-SOURCE-PATHNAME" package) ds))))
              (when p (namestring p))))))
      #-sbcl
      nil)))

(defun introspect-object-class (class-designator &key include-internal? base-type
                                                      (category-style :singular))
  "Plist or NIL.  Inspect CLASS-DESIGNATOR purely from `gdl-class' metaclass
metadata with zero prototype `make-object' instantiation.  Returns a plist
with `:name', `:package', `:documentation', `:direct-superclasses',
`:class-precedence-list', `:inputs', `:computed-slots', `:hidden-objects',
`:objects', `:methods', `:formats', and `:source-location'."
  (let ((class (%resolve-gdl-class class-designator)))
    (when class
      (let* ((name (glisp:gl-class-name class))
             (pkg (when (and (symbolp name) (symbol-package name))
                    (intern (package-name (symbol-package name)) :keyword)))
             (msgs (collect-class-messages class
                                           :include-internal? include-internal?
                                           :base-type base-type
                                           :category-style category-style)))
        (list :name name
              :package pkg
              :documentation (gdl-documentation class)
              :direct-superclasses (glisp:direct-superclass-names class)
              :class-precedence-list (mapcar #'glisp:gl-class-name
                                             (glisp:class-precedence-list class))
              :inputs (class-input-specs class :messages msgs)
              :computed-slots (class-computed-slot-specs class :messages msgs)
              :hidden-objects (class-child-specs class :hidden? t :messages msgs)
              :objects (class-child-specs class :hidden? nil :messages msgs)
              :methods (class-method-specs class :messages msgs)
              :formats (class-format-specs class)
              :source-location (class-source-location class))))))


;;; ---- Docstring parsing & markdown normalization ----

(defun %split-docstring-lines (text)
  (let ((lines nil) (start 0) (len (length text)))
    (loop for pos = (position #\Newline text :start start)
          while pos
          do (push (string-right-trim '(#\Return) (subseq text start pos)) lines)
             (setq start (1+ pos))
          finally (push (string-right-trim '(#\Return) (subseq text start len)) lines))
    (nreverse lines)))

(defun %all-caps-long-word? (word)
  (and (> (length word) 3)
       (some #'alpha-char-p word)
       (every (lambda (c) (or (not (alpha-char-p c)) (upper-case-p c))) word)))

(defun extract-docstring-type-sentence (text)
  "Values.  Return `(values type-sentence body-text)' from TEXT per `DOCSTRING-SPEC.md'."
  (when (stringp text)
    (let* ((nl (position #\Newline text))
           (first-line (string-right-trim '(#\Return) (if nl (subseq text 0 nl) text)))
           (dot (position #\. first-line)))
      (if (null dot)
          (values nil text)
          (let* ((trimmed (string-trim '(#\Space #\Tab) first-line))
                 (sep (position-if (lambda (c) (member c '(#\Space #\Tab #\.))) trimmed))
                 (first-word (if sep (subseq trimmed 0 sep) trimmed)))
            (if (or (%all-caps-long-word? first-word)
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
                                             (t tail)))))))))))

(defun %docstring-section-header-key (line)
  "Keyword or NIL.  Return section keyword when LINE opens a docstring section."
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

(defun parse-docstring-sections (text)
  "Plist or NIL.  Parse TEXT according to `DOCSTRING-SPEC.md', extracting
`:type-sentence', `:description', and section blocks (`:arguments',
`:optional-arguments', `:key-arguments', `:rest-arguments', `:examples')."
  (when (stringp text)
    (multiple-value-bind (type-sentence body) (extract-docstring-type-sentence text)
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
          (dolist (line (%split-docstring-lines body))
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
                    ((and (not in-fence?) (not in-pre?) (%docstring-section-header-key line))
                     (let ((key (%docstring-section-header-key line)))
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

(defun %replace-inline-html-tags (text)
  (let ((out text))
    (dolist (pair '(("<tt>" . "`") ("</tt>" . "`")
                    ("<code>" . "`") ("</code>" . "`")
                    ("<br>" . " ") ("<br/>" . " ") ("<br />" . " ")))
      (setq out (replace-substring out (car pair) (cdr pair))))
    out))

(defun %structured-markdown-line? (trimmed)
  (or (zerop (length trimmed))
      (char= (char trimmed 0) #\#)
      (and (>= (length trimmed) 2) (member (subseq trimmed 0 2) '("- " "* " ": ") :test #'string=))
      (and (digit-char-p (char trimmed 0))
           (let ((dot (position #\. trimmed)))
             (and dot (< dot 4) (every #'digit-char-p (subseq trimmed 0 dot))
                  (< (1+ dot) (length trimmed)) (char= (char trimmed (1+ dot)) #\Space))))
      (some (lambda (prefix)
              (and (>= (length trimmed) (length prefix))
                   (string-equal trimmed prefix :end1 (length prefix))))
            '("Inputs:" "Slots:" "Example:" "Examples:"
              ":arguments" ":&optional" ":&key" ":&rest" ":examples"))))

(defun clean-docstring-text (text &key (indentation " ") collapse-whitespace?)
  "String or NIL.  Normalize TEXT for terminal/IDE display, preserving markdown
fenced code blocks, `<pre>' blocks, headings, structured `Inputs:' / `Slots:' /
`Example:' sections, and list items while unwrapping ordinary prose lines."
  (when (and (stringp text) (plusp (length text)))
    (let* ((cleaned (%replace-inline-html-tags text)))
      (if collapse-whitespace?
          (string-trim
           " "
           (with-output-to-string (out)
             (let ((space? nil))
               (loop for c across cleaned
                     do (if (member c '(#\Space #\Tab #\Newline #\Return))
                            (setq space? t)
                            (progn (when space? (write-char #\Space out) (setq space? nil))
                                   (write-char c out)))))))
          (let ((lines (%split-docstring-lines cleaned))
                (in-fence? nil)
                (in-pre? nil)
                (para nil)
                (out-lines nil))
            (flet ((flush-para ()
                     (when para
                       (let ((joined (string-trim '(#\Space #\Tab)
                                                  (format nil "~{~a~^ ~}" (nreverse para)))))
                         (when (plusp (length joined))
                           (push (concatenate 'string indentation joined) out-lines)))
                       (setq para nil))))
              (dolist (raw-line lines)
                (let ((trimmed (string-trim '(#\Space #\Tab) raw-line)))
                  (cond ((and (>= (length trimmed) 3) (string= trimmed "```" :end1 3))
                         (flush-para)
                         (push (concatenate 'string indentation trimmed) out-lines)
                         (setq in-fence? (not in-fence?)))
                        ((and (not in-fence?) (search "<pre>" trimmed :test #'char-equal)
                              (search "</pre>" trimmed :test #'char-equal))
                         (flush-para)
                         (let ((inner (replace-substring (replace-substring trimmed "<pre>" "") "</pre>" "")))
                           (push (concatenate 'string indentation inner) out-lines)))
                        ((and (not in-fence?) (search "<pre>" trimmed :test #'char-equal))
                         (flush-para)
                         (setq in-pre? t))
                        ((and in-pre? (search "</pre>" trimmed :test #'char-equal))
                         (setq in-pre? nil))
                        ((or in-fence? in-pre?)
                         (push (concatenate 'string indentation raw-line) out-lines))
                        ((zerop (length trimmed))
                         (flush-para)
                         (when (and out-lines (plusp (length (first out-lines))))
                           (push "" out-lines)))
                        ((%structured-markdown-line? trimmed)
                         (flush-para)
                         (push (concatenate 'string indentation trimmed) out-lines))
                        (t
                         (push trimmed para)))))
              (flush-para))
            (let ((trimmed-lines (loop for l on (nreverse out-lines)
                                       unless (and (null (cdr l)) (string= (car l) ""))
                                         collect (car l))))
              (format nil "~{~a~^~%~}" trimmed-lines)))))))
