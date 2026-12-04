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

;;;; Glime for Lisply: what Glime (emacs/glime.el and glime.lisp, the
;;;; Gendl extension of SLIME) tells a person editing in Emacs, offered
;;;; to a program that has only a Lisp evaluator -- an agent through
;;;; lisp_eval, or the two extra Lisply tools registered at the end.
;;;;
;;;; - GENDL-MESSAGES: every message an object of a type answers, each
;;;;   with its category, the class that defines it and its
;;;;   documentation; given the text of a define-object form and a
;;;;   reference chain, the messages answered at the end of that chain.
;;;;
;;;; - GENDL-CHECK: Glime's checker over source text.  It marks the
;;;;   first message of a (the ...) or (the-child ...) that the object,
;;;;   as written in the text, and its mixins and its children's types,
;;;;   as this image knows them, do not answer.  A slot that reaches an
;;;;   object by trickling down from its parent cannot be seen from a
;;;;   definition, so such a reference is marked too; that is why the
;;;;   level is :info unless the caller says otherwise.  The rule is the
;;;;   one glime.el's flycheck checker applies.
;;;;
;;;; No swank: the image's own message-list, message-documentation and
;;;; slot-source, the calls Glime rests on.  Both kernels answer them
;;;; (classic and gendl-mop; slot-source differs in shape, read by
;;;; %SOURCE-TYPE).  Source text is read by a small reader of its own
;;;; that keeps every form's position and interns nothing.

(defparameter *glime-sections*
  '(":input-slots" ":computed-slots" ":objects" ":hidden-objects"
    ":functions" ":methods" ":trickle-down-slots")
  "The sections of a defining form whose items are messages.")

(defparameter *glime-check-level* :info
  "Keyword. The level GENDL-CHECK gives a finding: :info, :warning or :error.")

(defparameter *glime-doc-length* 160
  "Integer. Characters of a message's documentation GENDL-MESSAGES-TEXT quotes.")

(defparameter *glime-internal-packages* '(:gendl :geom-base :surf :gwl :gendl-mop)
  "Packages whose classes GENDL-MESSAGES-TEXT lists by name only, unless verbose.")


;;; ---- Reading source text, keeping positions ----

(defstruct (span (:constructor make-span (kind start end &optional kids prefix)))
  "A form in source text: KIND is :list, :atom, :string or :prefixed (a
form behind ' ` , ,@ #' or a #+/#- feature); START and END are offsets."
  kind start end kids prefix)

(defun %whitespacep (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun %terminatorp (c)
  (or (%whitespacep c) (member c '(#\( #\) #\" #\' #\` #\, #\;))))

(defun %skip (text i end)
  "Index of the first character at or after I that is neither whitespace
nor inside a comment."
  (loop
    (cond ((>= i end) (return end))
          ((%whitespacep (char text i)) (incf i))
          ((char= (char text i) #\;)
           (setq i (or (position #\Newline text :start i :end end) end)))
          ((and (char= (char text i) #\#) (< (1+ i) end) (char= (char text (1+ i)) #\|))
           (let ((depth 1))
             (setq i (+ i 2))
             (loop while (and (< i end) (> depth 0))
                   do (cond ((and (char= (char text i) #\|) (< (1+ i) end)
                                  (char= (char text (1+ i)) #\#))
                             (decf depth) (incf i 2))
                            ((and (char= (char text i) #\#) (< (1+ i) end)
                                  (char= (char text (1+ i)) #\|))
                             (incf depth) (incf i 2))
                            (t (incf i))))))
          (t (return i)))))

(defun %token-end (text i end)
  "End of the token starting at I: escapes and |bars| honored."
  (loop
    (when (>= i end) (return end))
    (let ((c (char text i)))
      (cond ((char= c #\\) (setq i (min end (+ i 2))))
            ((char= c #\|) (setq i (1+ (or (position #\| text :start (1+ i) :end end) (1- end)))))
            ((%terminatorp c) (return i))
            (t (incf i))))))

(defun %read-span (text i end)
  "The form starting at I as a SPAN, and the index after it.  NIL at a
closing parenthesis or the end."
  (setq i (%skip text i end))
  (when (>= i end) (return-from %read-span (values nil end)))
  (let ((c (char text i)))
    (cond ((char= c #\)) (values nil i))
          ((char= c #\() (%read-list text i (1+ i) end))
          ((char= c #\")
           (let ((j (1+ i)))
             (loop while (and (< j end) (char/= (char text j) #\"))
                   do (incf j (if (char= (char text j) #\\) 2 1)))
             (values (make-span :string i (min end (1+ j))) (min end (1+ j)))))
          ((member c '(#\' #\` #\,))
           (let ((p (if (and (char= c #\,) (< (1+ i) end) (member (char text (1+ i)) '(#\@ #\.)))
                        (+ i 2) (1+ i))))
             (%read-prefixed text i p end (subseq text i p))))
          ((and (char= c #\#) (< (1+ i) end))
           (let ((d (char text (1+ i))))
             (cond ((char= d #\() (%read-list text i (+ i 2) end))
                   ((char= d #\') (%read-prefixed text i (+ i 2) end "#'"))
                   ((member d '(#\+ #\-)) (%read-prefixed text i (+ i 2) end (subseq text i (+ i 2))))
                   ((char= d #\\)
                    (let ((e (%token-end text (min end (+ i 3)) end)))
                      (values (make-span :atom i e) e)))
                   (t (let ((e (%token-end text (1+ i) end)))
                        (values (make-span :atom i (max e (+ i 2))) (max e (+ i 2))))))))
          (t (let ((e (%token-end text i end)))
               (when (= e i) (setq e (1+ i)))
               (values (make-span :atom i e) e))))))

(defun %read-prefixed (text start i end prefix)
  (multiple-value-bind (kid next) (%read-span text i end)
    (values (make-span :prefixed start (if kid (span-end kid) next) (and kid (list kid)) prefix)
            (if kid (span-end kid) next))))

(defun %read-list (text start i end)
  (let ((kids nil))
    (loop
      (setq i (%skip text i end))
      (cond ((>= i end) (return (values (make-span :list start end (nreverse kids)) end)))
            ((char= (char text i) #\))
             (return (values (make-span :list start (1+ i) (nreverse kids)) (1+ i))))
            (t (multiple-value-bind (kid next) (%read-span text i end)
                 (if kid (push kid kids) (setq next (1+ i)))
                 (setq i next)))))))

(defun read-spans (text)
  "The top-level forms of TEXT, each as a SPAN."
  (let ((end (length text)) (i 0) (spans nil))
    (loop
      (multiple-value-bind (span next) (%read-span text i end)
        (cond (span (push span spans) (setq i next))
              ((>= next end) (return (nreverse spans)))
              (t (setq i (1+ next))))))))

(defun %span-text (text span) (subseq text (span-start span) (span-end span)))

(defun %message-name (token)
  "TOKEN, a symbol as written, without package prefix, bars or colon, in
lower case; NIL for a number or an empty name."
  (let* ((colon (position #\: token :from-end t))
         (name (remove #\| (if colon (subseq token (1+ colon)) token))))
    (unless (or (zerop (length name))
                (every #'(lambda (c) (or (digit-char-p c) (member c '(#\- #\+ #\.)))) name))
      (string-downcase name))))

(defun %atom-name (text span)
  (and span (eq (span-kind span) :atom) (%message-name (%span-text text span))))


;;; ---- Reading defining forms ----

(defstruct (defn (:constructor make-defn))
  "A define-object or define-object-amendment as written: NAME and MIXINS
as written, OWN the names of the messages its sections define, CHILDREN
plists (:name :type :pseudo :span), PACKAGE the package it is read in."
  name mixins own sections children span amendment package)

(defun %plist-value (text kids key)
  "The span after the keyword KEY among KIDS, read as a plist."
  (loop for (k v) on kids by #'cddr
        when (and (eq (span-kind k) :atom) (string-equal (%span-text text k) key))
          return v))

(defun %quoted-name-text (text span)
  "The symbol as written in 'NAME, or NIL when SPAN is anything else."
  (and span (eq (span-kind span) :prefixed) (equal (span-prefix span) "'")
       (eq (span-kind (first (span-kids span))) :atom)
       (%span-text text (first (span-kids span)))))

(defun %read-child (text name item kids)
  "A child spec: its name, its :type (as written; :computed when it is
not a quoted symbol) and its :pseudo-inputs."
  (let* ((type-span (%plist-value text kids ":type"))
         (pseudo-span (%plist-value text kids ":pseudo-inputs")))
    (list :name name
          :type (cond ((null type-span) name)
                      ((%quoted-name-text text type-span))
                      (t :computed))
          :pseudo (and pseudo-span (eq (span-kind pseudo-span) :list)
                       (remove nil (mapcar #'(lambda (s) (%atom-name text s))
                                           (span-kids pseudo-span))))
          :span item)))

(defun %read-defn (text span package)
  (destructuring-bind (op &optional name-span mixins-span &rest keys) (span-kids span)
    (let ((defn (make-defn :name (and name-span (%span-text text name-span))
                           :span span :package package
                           :amendment (string-equal (%atom-name text op) "define-object-amendment"))))
      (when (and mixins-span (eq (span-kind mixins-span) :list))
        (setf (defn-mixins defn)
              (loop for m in (span-kids mixins-span)
                    when (eq (span-kind m) :atom) collect (%span-text text m))))
      (when (and mixins-span (not (eq (span-kind mixins-span) :list)))
        (push mixins-span keys))
      (loop for (key value) on keys by #'cddr
            when (and key value (eq (span-kind key) :atom) (eq (span-kind value) :list)
                      (member (string-downcase (%span-text text key)) *glime-sections* :test #'string=))
              do (let* ((section (subseq (string-downcase (%span-text text key)) 1))
                        (child-section? (member section '("objects" "hidden-objects") :test #'string=)))
                   (dolist (item (span-kids value))
                     (case (span-kind item)
                       (:atom (let ((n (%atom-name text item)))
                                (when n
                                  (push n (defn-own defn))
                                  (push (cons n section) (defn-sections defn)))))
                       (:list
                        (let* ((kids (member-if-not #'(lambda (k) (eq (span-kind k) :string))
                                                    (span-kids item)))
                               (n (%atom-name text (first kids))))
                          (when n
                            (push n (defn-own defn))
                            (push (cons n section) (defn-sections defn))
                            (when child-section?
                              (push (%read-child text n item (rest kids))
                                    (defn-children defn))))))))))
      defn)))

(defun %definer-p (text span)
  (and (eq (span-kind span) :list)
       (member (%atom-name text (first (span-kids span)))
               '("define-object" "define-object-amendment") :test #'equal)
       (second (span-kids span))))

(defun %in-package-name (text span)
  (when (and (eq (span-kind span) :list)
             (equal (%atom-name text (first (span-kids span))) "in-package"))
    (let ((arg (second (span-kids span))))
      (when arg
        (let ((raw (%span-text text arg)))
          (string-trim ":#\"|" raw))))))

(defun read-defns (text &optional (package *package*))
  "Every define-object and define-object-amendment in TEXT, as DEFNs, each
with the package an in-package above it names (else PACKAGE)."
  (let ((defns nil))
    (labels ((walk (span)
               (cond ((%definer-p text span) (push (%read-defn text span package) defns))
                     ((eq (span-kind span) :list) (mapc #'walk (span-kids span))))))
      (dolist (span (read-spans text))
        (let ((pkg (%in-package-name text span)))
          (if pkg
              (setq package (or (ignore-errors (lisply-find-package pkg)) package))
              (walk span)))))
    (nreverse defns)))

(defun %references (text defn)
  "The reference chains in DEFN's form, each (OPERATOR MESSAGE SPAN):
the first message of every (the ...) and (the-child ...) not quoted."
  (let ((refs nil))
    (labels ((walk (span quoted?)
               (case (span-kind span)
                 (:prefixed (dolist (k (span-kids span))
                              (walk k (member (span-prefix span) '("'" "`" "#'") :test #'equal))))
                 (:list
                  (let* ((kids (span-kids span))
                         (op (%atom-name text (first kids))))
                    (when (and (not quoted?) (member op '("the" "the-child") :test #'equal))
                      (let* ((arg (second kids))
                             (msg-span (if (and arg (eq (span-kind arg) :list))
                                           (first (span-kids arg))
                                           arg))
                             (msg (%atom-name text msg-span)))
                        (when (and msg (not (equal msg "evaluate")))
                          (push (list op msg msg-span) refs))))
                    (dolist (k kids) (walk k nil)))))))
      (walk (defn-span defn) nil))
    (nreverse refs)))


;;; ---- What the image knows ----

(defun %find-name (name package)
  "The symbol NAME (a string as written, qualified or not) names when read
in PACKAGE, without interning anything; NIL when there is none."
  (let* ((name (remove #\| name))
         (colon (position #\: name))
         (pkg (cond ((null colon) package)
                    ((zerop colon) (find-package :keyword))
                    (t (ignore-errors (lisply-find-package (subseq name 0 colon))))))
         (sname (subseq name (if colon (1+ (or (position #\: name :from-end t) colon)) 0))))
    (when (and pkg (plusp (length sname)))
      (or (find-symbol (lisply-image-case sname) pkg)
          (find-symbol sname pkg)))))

(defun %gendl-type-p (symbol)
  (let ((cls (and symbol (symbolp symbol) (find-class symbol nil))))
    ;; a type of the MOP kernel is no gdl-class: it is known by a
    ;; prototype that answers message-list
    (and cls
         (or (%metaclass-type-p cls)
             (ignore-errors (the-object (make-object symbol) (message-list)) t))
         t)))

(defun %message-names (symbol cache)
  "The messages an object of type SYMBOL answers, as lower-case strings;
:UNKNOWN when SYMBOL names no Gendl type here."
  (or (gethash symbol cache)
      (setf (gethash symbol cache)
            (if (%gendl-type-p symbol)
                (mapcar #'(lambda (m) (string-downcase (symbol-name (getf m :name))))
                        (%type-messages symbol :include-internal? t :sort nil))
                :unknown))))

(defun %source-type (source)
  "The type a child's slot-source gives as 'NAME, else NIL.  Classic
answers (CLASS PLIST), gendl-mop ((CLASS FILE) :OBJECT PLIST) per definer."
  (labels ((search-plist (x)
             (when (consp x)
               (or (loop for tail on x
                         when (and (consp tail) (eq (first tail) :type) (consp (rest tail)))
                           return (let ((v (second tail)))
                                    (and (consp v) (eq (first v) 'quote) (symbolp (second v))
                                         (second v))))
                   (some #'search-plist (remove-if-not #'consp x))))))
    (search-plist source)))

(defun %child-type (symbol message)
  "The type of the child MESSAGE (a lower-case string) of type SYMBOL,
when its definition gives it as a quoted symbol."
  (let ((key (find-symbol (lisply-image-case message) :keyword)))
    (if (%metaclass-type-p (find-class symbol))
        (let ((spec (and key
                         (find key (gdl:class-child-specs symbol :include-internal? t :category-style :plural)
                               :key (lambda (s) (getf s :name))))))
          (when spec
            (%source-type (getf spec :source))))
        ;; a type of the MOP kernel: its prototype has the category and the source
        (let* ((object (make-object symbol))
               (category (and key (getf (the-object object (message-list :return-category? t :category :all)) key))))
          (when (member category '(:objects :hidden-objects :quantified-objects :quantified-hidden-objects))
            (%source-type (ignore-errors (the-object object (slot-source key)))))))))


;;; ---- The check ----

(defun %line-starts (text)
  (let ((starts (list 0)))
    (loop for i from 0 below (length text)
          when (char= (char text i) #\Newline) do (push (1+ i) starts))
    (coerce (nreverse starts) 'vector)))

(defun %line-column (starts position)
  "1-based line and column of POSITION."
  (let ((line (or (position-if #'(lambda (s) (<= s position)) starts :from-end t) 0)))
    (values (1+ line) (1+ (- position (aref starts line))))))

(defun gendl-check (text &key (package "GDL-USER") (level *glime-check-level*))
  "Glime's check over TEXT, Gendl source.  Answers a list of findings, each
a plist (:line :column :start :end :operator :message :object :level :note):
the first message of a (the ...) that the object as written in TEXT and
its mixins do not answer, and of a (the-child ...) that the child's type
and pseudo-inputs do not.  Mixins and child types are looked up in this
image; a form some of whose mixins the image does not know is skipped and
named in the second value, a list of (object . unknown-mixins).  Third
value: how many references were checked.  PACKAGE (a name or a package)
reads names until an in-package in TEXT says otherwise."
  (let* ((package (if (packagep package) package (lisply-find-package package)))
         (defns (read-defns text package))
         (starts (%line-starts text))
         (cache (make-hash-table :test #'eq))
         (vanilla (%message-names 'gendl::vanilla-mixin* cache))
         (findings nil) (skipped nil) (checked 0))
    (dolist (defn defns)
      (let* ((name (%message-name (defn-name defn)))
             (pkg (defn-package defn))
             (parents (mapcar #'(lambda (m) (cons m (%message-names (%find-name m pkg) cache)))
                              (append (defn-mixins defn)
                                      (and (defn-amendment defn) (list (defn-name defn))))))
             (unknown (mapcar #'car (remove-if-not #'(lambda (p) (eq (cdr p) :unknown)) parents)))
             (own (loop for other in defns
                        when (equal (%message-name (defn-name other)) name)
                          append (defn-own other))))
        (when unknown (push (cons (defn-name defn) unknown) skipped))
        (flet ((finding (op msg span object note)
                 (multiple-value-bind (line column) (%line-column starts (span-start span))
                   (push (list :line line :column column :start (span-start span) :end (span-end span)
                               :operator op :message msg :object object :level level :note note)
                         findings))))
          (loop for (op msg span) in (%references text defn)
                do (if (equal op "the")
                       (unless unknown
                         (incf checked)
                         (unless (or (member msg own :test #'string=)
                                     (member msg vanilla :test #'string=)
                                     (some #'(lambda (p) (member msg (cdr p) :test #'string=)) parents))
                           (finding op msg span (defn-name defn)
                                    (format nil "~a is not a message of ~a or its mixins (a slot trickling down from a parent object is not seen here)"
                                            msg (defn-name defn)))))
                       (let ((child (find-if #'(lambda (c)
                                                 (< (span-start (getf c :span)) (span-start span)
                                                    (span-end (getf c :span))))
                                             (defn-children defn))))
                         (when (and child (stringp (getf child :type)))
                           (let ((of-type (%message-names (%find-name (getf child :type) pkg) cache)))
                             (when (consp of-type)
                               (incf checked)
                               (unless (or (member msg of-type :test #'string=)
                                           (member msg (getf child :pseudo) :test #'string=))
                                 (finding op msg span (defn-name defn)
                                          (format nil "~a is not a message of ~a, the type of ~a, nor one of its pseudo-inputs"
                                                  msg (getf child :type) (getf child :name)))))))))))))
    (values (nreverse findings) (nreverse skipped) checked)))

(defun gendl-check-text (text &rest args &key package level)
  "GENDL-CHECK's answer as lines of text, as the gendl_check tool gives it."
  (declare (ignore package level))
  (multiple-value-bind (findings skipped checked) (apply #'gendl-check text args)
    (with-output-to-string (out)
      (if findings
          (dolist (f findings)
            (format out "line ~a, column ~a: ~(~a~): ~a~%"
                    (getf f :line) (getf f :column) (getf f :level) (getf f :note)))
          (format out "No findings.~%"))
      (format out "~a reference~:p checked.~%" checked)
      (dolist (s skipped)
        (format out "Not checked: (the ...) in ~a, whose mixin~p ~{~a~^, ~} this image does not know.~%"
                (car s) (length (cdr s)) (cdr s))))))


;;; ---- Messages ----

(defun %class-rows (symbol)
  "Every message of type SYMBOL as (name category defined-in doc), defined-in
the first of SYMBOL and its mixins that defines it locally."
  (loop for m in (%type-messages symbol :sort nil)
        for name = (getf m :name)
        unless (%describe-quiet-message-p name)
          collect (list name
                        (getf m :category)
                        (or (getf m :inherited-from) symbol)
                        (let ((doc (getf m :doc)))
                          (and (stringp doc) (%describe-collapse-whitespace doc))))))

(defun %resolve-chain (start chain)
  "Follow CHAIN (message names) from START, a type symbol or a DEFN.
Answers the type symbol or DEFN at its end."
  (let ((node start))
    (dolist (message chain node)
      (let* ((message (%message-name message))
             (child (and (defn-p node)
                         (find message (defn-children node) :key #'(lambda (c) (getf c :name))
                                                             :test #'equal)))
             (next (cond ((and child (stringp (getf child :type)))
                          (%find-name (getf child :type) (defn-package node)))
                         (child nil)
                         ((defn-p node)
                          (loop for m in (defn-mixins node)
                                for s = (%find-name m (defn-package node))
                                thereis (and (%gendl-type-p s) (%child-type s message))))
                         (t (%child-type node message)))))
        (unless (%gendl-type-p next)
          (error "Cannot follow ~a from ~a: it is not a child whose type is a quoted, known type."
                 message (if (defn-p node) (defn-name node) (string-downcase (symbol-name node)))))
        (setq node next)))))

(defun gendl-messages (&key type form chain (package "GDL-USER"))
  "The messages an object answers, each a plist (:name :category :defined-in :documentation).
TYPE names a type (a string, read in PACKAGE).  FORM is instead the text
of a define-object form: its own messages are read from the text (category
from the section, defined-in the form's name) and its mixins' from the
image.  CHAIN, a list of message names or one string of them, is a
reference chain followed from there, as in (the wheel hub): the answer is
the messages of the object at its end."
  (let* ((package (if (packagep package) package (lisply-find-package package)))
         (chain (if (stringp chain)
                    (let ((names nil) (i 0) (text (string-trim "() " chain)))
                      (loop (let ((s (position-if-not #'%whitespacep text :start i)))
                              (unless s (return))
                              (let ((e (or (position-if #'%whitespacep text :start s) (length text))))
                                (push (subseq text s e) names) (setq i e))))
                      (let ((names (nreverse names)))
                        (if (member (first names) '("the" "the-child") :test #'string-equal)
                            (rest names) names)))
                    chain))
         (start (cond (form (or (first (read-defns form package))
                                (error "No define-object form in FORM.")))
                      (type (let ((class (%describe-find-type (string type) package)))
                              (unless class (error "No object type named ~a is defined." type))
                              (class-name class)))
                      (t (error "Give a TYPE or a FORM."))))
         (node (%resolve-chain start chain))
         (seen (make-hash-table :test #'equal))
         (rows nil))
    (flet ((add (name category defined-in doc)
             (unless (gethash name seen)
               (setf (gethash name seen) t)
               (push (list :name name :category category :defined-in defined-in :documentation doc) rows))))
      (if (defn-p node)
          (progn
            (loop for (m . section) in (reverse (defn-sections node))
                  do (add m section (defn-name node) nil))
            (dolist (mixin (or (defn-mixins node) (list "gendl::vanilla-mixin")))
              (let ((s (%find-name mixin (defn-package node))))
                (when (%gendl-type-p s)
                  (loop for (m category owner doc) in (%class-rows s)
                        do (add (string-downcase (symbol-name m)) (string-downcase (symbol-name category))
                                (string-downcase (symbol-name owner))
                                doc))))))
          (loop for (m category owner doc) in (%class-rows node)
                do (add (string-downcase (symbol-name m)) (string-downcase (symbol-name category))
                        (string-downcase (symbol-name owner))
                        doc))))
    (nreverse rows)))

(defun %internal-class-name-p (name)
  (let ((symbol (loop for p in *glime-internal-packages*
                      for found = (and (find-package p) (find-symbol (lisply-image-case name) p))
                      when found return found)))
    (and symbol (member (package-name (symbol-package symbol))
                        (mapcar #'(lambda (p) (and (find-package p) (package-name (find-package p))))
                                *glime-internal-packages*)
                        :test #'equal))))

(defun gendl-messages-text (&rest args &key type form chain package verbose)
  "GENDL-MESSAGES as text, grouped by the class that defines each message,
as the gendl_messages tool gives it.  Messages Gendl's own classes define
are named without documentation unless VERBOSE."
  (declare (ignore type form chain package))
  (let ((rows (apply #'gendl-messages (loop for (k v) on args by #'cddr
                                            unless (eq k :verbose) append (list k v))))
        (groups nil))
    (dolist (row rows)
      (let ((group (assoc (getf row :defined-in) groups :test #'equal)))
        (if group (push row (cdr group)) (push (list (getf row :defined-in) row) groups))))
    (with-output-to-string (out)
      (format out "~a message~:p.~%" (length rows))
      (dolist (group (nreverse groups))
        (let ((rows (reverse (cdr group))))
          (if (and (not verbose) (%internal-class-name-p (car group)))
              (format out "~%From ~a (Gendl): ~{~a~^, ~}~%" (car group)
                      (mapcar #'(lambda (r) (format nil "~a (~a)" (getf r :name)
                                                    (string-right-trim "s" (getf r :category))))
                              rows))
              (progn
                (format out "~%From ~a:~%" (car group))
                (dolist (r rows)
                  (let ((doc (getf r :documentation)))
                    (format out "- ~a (~a)~@[ -- ~a~]~%" (getf r :name) (getf r :category)
                            (and doc (if (> (length doc) *glime-doc-length*)
                                         (format nil "~a..." (subseq doc 0 *glime-doc-length*))
                                         doc))))))))))))


;;; ---- The Lisply tools ----

(defun %tool-argument (arguments key)
  (let ((value (rest (assoc key arguments))))
    (and value (not (and (stringp value) (zerop (length value)))) value)))

(defun %read-text-file (file)
  (with-open-file (in file :external-format :utf-8)
    (let* ((text (make-string (file-length in)))
           (n (read-sequence text in)))
      (subseq text 0 n))))

(register-lisply-tool
 "gendl_messages"
 (make-tool-def
  :name "gendl_messages"
  :description "List every message an object of a Gendl/GDL type answers -- inputs, computed slots, children, functions, inherited ones included -- each with its category, the class that defines it and its documentation (Gendl's own classes by name only unless verbose). Give `type`, or `form` (the text of a define-object, so its own slots are read from the text) and optionally `chain`, a reference chain such as \"wheel hub\", to list what is answered at its end. Use it before writing (the ...) references."
  :properties
  '(("type" . (("type" . "string") ("description" . "A type name as written in a define-object, e.g. box or surf:extruded-solid.")))
    ("form" . (("type" . "string") ("description" . "Instead of type: the text of a define-object form.")))
    ("chain" . (("type" . "string") ("description" . "Messages to follow from there, separated by spaces, e.g. \"wheel hub\" for (the wheel hub ...).")))
    ("package" . (("type" . "string") ("description" . "Package in which to read names (default GDL-USER).")))
    ("verbose" . (("type" . "boolean") ("description" . "Document the messages Gendl's own classes define too."))))
  :required nil)
 #'(lambda (arguments)
     (list `(("type" . "text")
             ("text" . ,(gendl-messages-text :type (%tool-argument arguments :type)
                                             :form (%tool-argument arguments :form)
                                             :chain (%tool-argument arguments :chain)
                                             :package (or (%tool-argument arguments :package) "GDL-USER")
                                             :verbose (%tool-argument arguments :verbose)))))))

(register-lisply-tool
 "gendl_check"
 (make-tool-def
  :name "gendl_check"
  :description "Check Gendl/GDL source for references to messages its objects do not answer: the first message of every (the ...) and (the-child ...) is looked up in the object as written plus its mixins (or the child's type), as this image knows them. Answers each finding with line and column. A slot reaching an object by trickling down from a parent cannot be seen from a definition, so findings are hints (level info) unless a level is given. Give `text` (source) or `file` (a path this server can read)."
  :properties
  '(("text" . (("type" . "string") ("description" . "Gendl source text: one or more define-object forms.")))
    ("file" . (("type" . "string") ("description" . "Instead of text: a source file path on this server.")))
    ("package" . (("type" . "string") ("description" . "Package in which to read names until an in-package says otherwise (default GDL-USER).")))
    ("level" . (("type" . "string") ("description" . "info (default), warning or error."))))
  :required nil)
 #'(lambda (arguments)
     (let ((text (or (%tool-argument arguments :text)
                     (let ((file (%tool-argument arguments :file)))
                       (and file (%read-text-file file)))
                     (error "gendl_check requires 'text' or 'file'.")))
           (level (let ((l (%tool-argument arguments :level)))
                    (if l (intern (string-upcase l) :keyword) *glime-check-level*))))
       (list `(("type" . "text")
               ("text" . ,(gendl-check-text text
                                            :package (or (%tool-argument arguments :package) "GDL-USER")
                                            :level level)))))))
