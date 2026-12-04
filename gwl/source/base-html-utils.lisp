;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

;; FLAG -- remove this and see what breaks.
;;
(defparameter *try* nil)


(defvar *developing?* nil "Boolean. Used in some parts like application-mixin
and node-mixin, to decide whether to display developer links. Can also be used
by user application code.  True, it also opens doors that run code a request
names, so while it is true every request is held to the development-mode
guard (developing-guard.lisp): one from another site, or whose Host is a
dotted name other than *.localhost and not on *developing-allowed-hosts*,
is refused with 403.  Do not
set it in an engine other machines can reach.")

;; set out with the request reader, further down
(defvar *request-unknown-names*)
(defvar *request-unknown-symbols*)

(defun query-arg-to-root-path (query arg &optional value)
  (let ((value (or value (rest (assoc arg query :test #'string-equal)))))
    (when value
      (setq value (glisp:replace-regexp  value "\\+" " "))
      (let (skip? 
            ;; read-request-data: the text is a request's.  What it
            ;; cannot read is signalled as a plain error: a reader's own
            ;; conditions are stream errors, which the web server takes
            ;; for trouble with its socket.
            ;; A step's name is looked up among the keywords the image
            ;; has; one it has not stays a symbol of no package, which
            ;; follow-request-path then does not find.
            (components (handler-case (let ((*package* (find-package :keyword))
                                            (*request-unknown-names* :uninterned))
                                        (read-request-data
                                         (string-append "(" value ")")))
                          (error ()
                            (error "The root path ~s of a request could not be read." value))))
            (result-list nil))
        (dotimes (position (length components) (nreverse result-list))
          (cond (skip? (setq skip? nil))
                ((consp (nth (1+ position) components))
                 (progn
                   (push (list (let ((step (nth position components)))
                                 (or (request-keyword step) step))
                               (first (nth (1+ position) components))) result-list)
                   (setq skip? t)))
                (t (push (let ((step (nth position components)))
                           (or (request-keyword step) step))
                         result-list))))))))

(define-condition request-path-refused (serious-condition)
  ((path :initarg :path :reader request-path-refused-path)
   (step :initarg :step :reader request-path-refused-step))
  (:report (lambda (condition stream)
             (format stream "A request's root path ~s has the step ~s, which names no child object"
                     (request-path-refused-path condition)
                     (request-path-refused-step condition))))
  (:documentation "Signalled by follow-request-path.  Not an error, so that
no ignore-errors on the way swallows it: the door that read the path
answers it (with 403)."))

(defun developer-step? (step)
  "True when STEP, a step of a root path, names one of a sheet's
developer's children: the update and break pages and the like, whose
names begin with two dollar signs."
  (let ((name (if (consp step) (first step) step)))
    (and (or (symbolp name) (stringp name))
         (let ((text (string name)))
           (and (> (length text) 2)
                (char= (char text 0) #\$)
                (char= (char text 1) #\$))))))

(defun follow-request-path (root path)
  "The object PATH, a root path that came with a request, names in the
tree of ROOT.  Each step must name a child of the object reached so far:
one of its :objects or :hidden-objects, or a member of such a child that
is a sequence, with its index.  Any other step signals
request-path-refused, and no message of it is sent.  Paths the kernel
makes for its own use go through follow-root-path, which takes any
message."
  (let ((object root))
    (dolist (step (reverse path) object)
      (let* ((name (if (consp step) (first step) step))
             (indices (when (consp step) (rest step)))
             ;; looked up, not made: a name the image has no keyword for
             ;; names no child
             (key (when (or (symbolp name) (stringp name)) (request-keyword name))))
        ;; a sheet's developer's children are reached by a request only
        ;; in a developer's image (*developing?*)
        (unless (and key
                     (or *developing?* (not (developer-step? key)))
                     (or (member key (the-object object %object-keywords%))
                         (member key (the-object object %hidden-object-keywords%)))
                     (every #'atom indices)
                     (or (null indices)
                         (typep (the-object object (evaluate key)) 'gdl::quantification)))
          (error 'request-path-refused :path path :step step))
        (setq object (if indices
                         (the-object object ((evaluate key) (:apply indices)))
                         (the-object object (evaluate key))))))))

(defun answer-request-path-refused (req ent condition)
  "Answers REQ with 403 for a root path follow-request-path refused."
  (format *error-output* "~&~a: ~a; answering 403.~%"
          (net.aserve::uri-path (net.aserve::request-uri req)) condition)
  (with-http-response (req ent :response *response-forbidden*)
    (with-http-body (req ent))))

(define-condition request-data-refused (error)
  ((reason :initarg :reason :initform nil :reader request-data-refused-reason))
  (:report (lambda (condition stream)
             (format stream "Text sent with a request was not read~@[: ~a~]"
                     (request-data-refused-reason condition))))
  (:documentation "Signalled by read-request-data for text it does not take.
An error, so that a form control's ignore-errors turns it into the
field's own error; gdlAjax answers it with 400."))

(defparameter *request-data-max-depth* 100
  "Integer. How deep the lists in text sent with a request may nest
(read-request-data).  What gwl's own pages send nests a handful deep.")

(defvar *request-data-depth* 0)

(defun request-data-number-out-of-range? (text)
  "True when TEXT holds, outside its strings, a token written as a float
with an exponent of four digits or more.  No float has one, and a reader
may take very long over it."
  (let ((length (length text)) (i 0))
    (flet ((delimiter? (c)
             (member c '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\' #\" #\; #\` #\, #\|)))
           (skip-to (closer)
             (incf i)
             (loop while (and (< i length) (char/= (char text i) closer))
                   do (incf i (if (char= (char text i) #\\) 2 1)))
             (incf i)))
      (loop while (< i length)
            do (let ((c (char text i)))
                 (cond ((char= c #\") (skip-to #\"))
                       ((char= c #\|) (skip-to #\|))
                       ((char= c #\;) (skip-to #\Newline))
                       ((delimiter? c) (incf i))
                       (t (let ((start i) (escaped? nil))
                            (loop while (and (< i length) (not (delimiter? (char text i))))
                                  do (if (char= (char text i) #\\)
                                         (setq escaped? t i (+ i 2))
                                         (incf i)))
                            (when (and (not escaped?)
                                       (find (char text start) "+-.0123456789")
                                       (cl-ppcre:scan "^[+-]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)[eEdDsSfFlL][+-]?[0-9]{4,}$"
                                                      (subseq text start (min i length))))
                              (return-from request-data-number-out-of-range? t)))))))
      nil)))

;;
;; Names in text sent with a request are LOOKED UP, never made: the text
;; is read by parse-request-data below, not by the Lisp reader.  It reads
;; what gwl's pages send and people type -- lists, strings, numbers,
;; names, quoted forms, #( vectors -- and gives each name the symbol the
;; image already has for it.  A name the image has never seen is refused
;; where it stands for a value (request-data-refused), unless
;; *request-new-symbols-limit* still leaves room for one; where it stands
;; for a key or a step of a path (*request-unknown-names* :uninterned) it
;; is a symbol of no package, which finds nothing.
;;

(defparameter *request-new-symbols-limit* 0
  "Integer. How many names in all this image may make from text sent with
requests, where such a name is in the place of a value.  0, the default:
none; a name the image has not seen is refused, with the field's own
error where a person typed it.  A deployment that needs visitors to type
names of their own gives a number; each one made is counted in
*request-new-symbols* and reported on *error-output*, and past the limit
they are refused again.")

(defvar *request-new-symbols* 0
  "Integer. How many names this image has made from request text under
*request-new-symbols-limit*.")

(defvar *request-new-symbols-lock* (bt2:make-lock :name "request-new-symbols"))

(defun request-symbol (name &optional (package *package*))
  "Symbol and status, as find-symbol answers them: the symbol the image
has for NAME, a string spelled exactly as the symbol's name, in PACKAGE.
NIL and NIL when it has none.  Never makes a symbol."
  (find-symbol name package))

(defun request-key (name)
  "A symbol for NAME, a string a request sent in the place of a KEY (a
query or form field's name): the keyword of exactly those characters when
the image has one; otherwise a symbol of that name that belongs to no
package, so that nothing is kept once the request is over.  Such a symbol
is eq to nothing a program wrote, and still prints and compares by name."
  (multiple-value-bind (keyword status) (find-symbol name :keyword)
    (if status keyword (make-symbol name))))

(defun request-instance-key (id)
  "Keyword or NIL.  The key the session or instance ID is kept under, for
an ID that came with a request: looked up, where instance-key makes it.
NIL when the image has no such keyword, and then no such session."
  (cond ((keywordp id) id)
        ((null id) nil)
        (t (values (find-symbol (if (stringp id) id (princ-to-string id)) :keyword)))))

(defvar *request-unknown-names* :refuse
  "Keyword. What read-request-data does with a name the image does not
have.  :refuse, the default, signals request-data-refused (or makes the
name, while *request-new-symbols-limit* leaves room): right for a value.
:uninterned gives it a symbol of that name that belongs to no package,
the same one for the same name within one text: right where names stand
for keys or for steps of a path, which are then simply not found.")

(defvar *request-unknown-symbols* nil
  "While one text is read with *request-unknown-names* :uninterned: an
alist from name to the symbol given it.")

(defun request-keyword (name)
  "Keyword or NIL.  The keyword make-keyword would answer for NAME, a
symbol or string that came with a request, when the image has it: NAME
itself when a keyword, a symbol's own name, a string's with any leading
colon dropped and folded to the image's case.  NIL when the image has no
such keyword; none is made."
  (cond ((keywordp name) name)
        ((null name) nil)
        ((symbolp name) (values (find-symbol (symbol-name name) :keyword)))
        ((stringp name) (values (find-symbol (glisp:upcase (string-left-trim ":" name)) :keyword)))
        (t nil)))

(defun request-value-keyword (text)
  "Keyword.  The keyword TEXT names, where a person typed TEXT as a value
that is to be a keyword: spelled as request-keyword spells it.  A name
the image does not have is refused (request-data-refused), or made while
*request-new-symbols-limit* leaves room."
  (cond ((keywordp text) text)
        ((symbolp text) (request-value-keyword (symbol-name text)))
        (t (let ((name (glisp:upcase (string-left-trim ":" (if (stringp text) text (format nil "~a" text))))))
             (multiple-value-bind (keyword status) (find-symbol name :keyword)
               (if status keyword (%request-new-symbol name (find-package :keyword))))))))

(defun %request-new-symbol (name package)
  "The symbol to give a name the image does not have.  Under
*request-unknown-names* :uninterned, one that belongs to no package.
Otherwise a new one while the limit leaves room, in the keyword package
or the current one only; else request-data-refused."
  (when (eq *request-unknown-names* :uninterned)
    (return-from %request-new-symbol
      (or (cdr (assoc name *request-unknown-symbols* :test #'string=))
          (let ((symbol (make-symbol name)))
            (push (cons name symbol) *request-unknown-symbols*)
            symbol))))
  (or (and (or (eq package (find-package :keyword)) (eq package *package*))
           (bt2:with-lock-held (*request-new-symbols-lock*)
             (when (< *request-new-symbols* *request-new-symbols-limit*)
               (incf *request-new-symbols*)
               (format *error-output* "~&A request's text made the name ~a (~a of ~a allowed).~%"
                       name *request-new-symbols* *request-new-symbols-limit*)
               (intern name package))))
      (error 'request-data-refused :reason (format nil "no such name: ~a" name))))

(defvar *request-number-readtable* (copy-readtable nil))

(defun %request-token-number (token)
  "The number TOKEN is the spelling of, or NIL when it is not a number's."
  (when (cl-ppcre:scan "^[+-]?(?:[0-9]+\\.?|[0-9]+/[0-9]+|[0-9]*\\.[0-9]+(?:[eEsSfFdDlL][+-]?[0-9]+)?|[0-9]+(?:\\.[0-9]*)?[eEsSfFdDlL][+-]?[0-9]+)$"
                       token)
    (let ((value (let ((*readtable* *request-number-readtable*)
                       (*read-eval* nil)
                       (*read-base* 10)
                       (*read-default-float-format* 'double-float))
                   (read-from-string token))))
      (if (numberp value)
          value
          (error 'request-data-refused :reason "a number that did not read")))))

(defun %request-token-symbol (characters literal-flags)
  "The symbol a token names: CHARACTERS as they came, LITERAL-FLAGS true
for each one that was escaped.  A package's name and a symbol's are
folded to the image's case where not escaped."
  (let* ((length (length characters))
         (colons (let (found)
                   (dotimes (i length (nreverse found))
                     (when (and (char= (aref characters i) #\:) (not (aref literal-flags i)))
                       (push i found))))))
    (flet ((name (start end)
             (let ((name (make-string (- end start))))
               (dotimes (i (- end start) name)
                 (let ((character (aref characters (+ start i))))
                   (setf (char name i)
                         (if (aref literal-flags (+ start i))
                             character
                             (char (glisp:upcase (string character)) 0)))))))
           (resolve (name package external-only?)
             (when (zerop (length name))
               (error 'request-data-refused :reason "a name with nothing in it"))
             (multiple-value-bind (symbol status) (find-symbol name package)
               (cond ((null status) (%request-new-symbol name package))
                     ((and external-only? (not (eq status :external)))
                      (error 'request-data-refused :reason (format nil "no such name: ~a" name)))
                     (t symbol)))))
      (cond ((null colons) (resolve (name 0 length) *package* nil))
            ((equal colons '(0)) (resolve (name 1 length) (find-package :keyword) nil))
            ((or (and (= (length colons) 1) (plusp (first colons)))
                 (and (= (length colons) 2) (plusp (first colons))
                      (= (second colons) (1+ (first colons)))))
             (let ((package (find-package (name 0 (first colons)))))
               (unless package
                 (error 'request-data-refused :reason "a name in a package there is not"))
               (resolve (name (1+ (first (last colons))) length) package
                        (and (= (length colons) 1)
                             (not (eq package (find-package :keyword)))))))
            (t (error 'request-data-refused :reason "a name with too many colons"))))))

(defun parse-request-data (text)
  "Lisp object. The first form written in TEXT, read without the Lisp
reader: lists (proper or dotted, to *request-data-max-depth*), strings,
numbers, names, 'quoted forms and #( vectors of those.  Each name is
given the symbol the image already has for it (%request-token-symbol).
Anything else in TEXT, and text with no form in it, signals
request-data-refused."
  (let ((length (length text))
        (i 0)
        (dot (list :dot)))
    (labels ((refuse (reason) (error 'request-data-refused :reason reason))
             (whitespace? (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))
             (delimiter? (c) (or (whitespace? c) (member c '(#\( #\) #\' #\" #\; #\` #\,))))
             (skip ()
               ;; past whitespace and ; comments
               (do () ((>= i length))
                 (let ((c (char text i)))
                   (cond ((whitespace? c) (incf i))
                         ((char= c #\;)
                          (do () ((or (>= i length) (char= (char text i) #\Newline)))
                            (incf i)))
                         (t (return))))))
             (read-string ()
               ;; I is just past the opening quote
               (let ((out (make-string-output-stream)))
                 (do () (nil)
                   (when (>= i length) (refuse "a string with no end"))
                   (let ((c (char text i)))
                     (incf i)
                     (cond ((char= c #\") (return (get-output-stream-string out)))
                           ((char= c #\\)
                            (when (>= i length) (refuse "a string with no end"))
                            (write-char (char text i) out)
                            (incf i))
                           (t (write-char c out)))))))
             (read-list (depth)
               ;; I is just past the opening parenthesis
               (when (>= depth *request-data-max-depth*) (refuse "lists nested too deep"))
               (let ((items nil))
                 (do () (nil)
                   (skip)
                   (when (>= i length) (refuse "a list with no end"))
                   (if (char= (char text i) #\))
                       (progn (incf i) (return (nreverse items)))
                       (let ((item (read-object (1+ depth))))
                         (if (eq item dot)
                             (let ((tail (progn (unless items (refuse "a dot with nothing before it"))
                                                (read-object (1+ depth)))))
                               (when (eq tail dot) (refuse "two dots"))
                               (skip)
                               (unless (and (< i length) (char= (char text i) #\)))
                                 (refuse "more than one thing after a dot"))
                               (incf i)
                               (return (nconc (nreverse items) tail)))
                             (push item items)))))))
             (read-token ()
               (let ((characters (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))
                     (literal-flags (make-array 16 :adjustable t :fill-pointer 0))
                     (escaped? nil))
                 (flet ((take (c literal?)
                          (vector-push-extend c characters)
                          (vector-push-extend literal? literal-flags)))
                   (do () ((or (>= i length) (delimiter? (char text i))))
                     (let ((c (char text i)))
                       (incf i)
                       (cond ((char= c #\\)
                              (when (>= i length) (refuse "an escape with nothing after it"))
                              (setq escaped? t)
                              (take (char text i) t)
                              (incf i))
                             ((char= c #\|)
                              (setq escaped? t)
                              (do () (nil)
                                (when (>= i length) (refuse "a |name| with no end"))
                                (let ((inner (char text i)))
                                  (incf i)
                                  (cond ((char= inner #\|) (return))
                                        ((char= inner #\\)
                                         (when (>= i length) (refuse "a |name| with no end"))
                                         (take (char text i) t)
                                         (incf i))
                                        (t (take inner t))))))
                             (t (take c nil))))))
                 (let ((token (coerce characters 'simple-string)))
                   (cond ((and (not escaped?) (string= token ".")) dot)
                         ((and (not escaped?) (zerop (length token))) (refuse "nothing where a form was wanted"))
                         ((and (not escaped?) (%request-token-number token)))
                         (t (%request-token-symbol token literal-flags))))))
             (read-object (depth)
               (skip)
               (when (>= i length) (refuse "no form"))
               (let ((c (char text i)))
                 (case c
                   (#\( (incf i) (read-list depth))
                   (#\) (refuse "a closing parenthesis with nothing open"))
                   (#\" (incf i) (read-string))
                   (#\' (incf i)
                    (let ((quoted (read-object depth)))
                      (when (eq quoted dot) (refuse "a quoted dot"))
                      (list 'quote quoted)))
                   (#\# (if (and (< (1+ i) length) (char= (char text (1+ i)) #\())
                            (progn (incf i 2)
                                   (let ((items (read-list depth)))
                                     (unless (listp (cdr (last items)))
                                       (refuse "a dotted vector"))
                                     (coerce items 'simple-vector)))
                            (refuse (format nil "# syntax other than a vector (#~a)"
                                            (if (< (1+ i) length) (char text (1+ i)) "")))))
                   ((#\` #\,) (refuse "backquote syntax"))
                   (t (read-token))))))
      (let ((object (read-object 0)))
        (when (eq object dot) (refuse "a dot alone"))
        object))))

(defun read-request-data (text)
  "Lisp object. What TEXT, a string that came with a request, reads as:
lists, strings, numbers, symbols and vectors of those, as gwl's pages
send them and a person types them into a field.  Lists may nest
*request-data-max-depth* deep.  The Lisp reader is not used
(parse-request-data): no # syntax is taken but a vector's, nothing is
evaluated, and a name is given the symbol the image already has, a name
it has never seen being refused (*request-new-symbols-limit*).  Text that
does not read this way signals request-data-refused, an error.  A TEXT
that is no string is returned as it is, and an empty one reads as nil, as
read-safe-string does; read-safe-string remains for text the program
itself wrote."
  (cond ((not (stringp text)) text)
        ((zerop (length text)) nil)
        ((request-data-number-out-of-range? text)
         (error 'request-data-refused :reason "a number out of range"))
        (t (handler-case (let ((*request-unknown-symbols* nil))
                           (parse-request-data text))
             (request-data-refused (condition) (error condition))
             (error (condition)
               (error 'request-data-refused :reason (princ-to-string condition)))))))

(defun read-request-plist (text)
  "List. As read-request-data, for text that must read as a plist: a list
of even length.  Anything else signals request-data-refused."
  (let ((plist (read-request-data text)))
    (unless (and (listp plist)
                 (handler-case (evenp (list-length plist)) (error () nil)))
      (error 'request-data-refused :reason "not a plist"))
    plist))

(defun base64-decode-request-list (string)
  "List. As base64-decode-list, for a string that came with a request: what
it decodes to is read with read-request-data."
  (read-request-data (base64-decode-safe string)))

(defun root-path-to-query-arg (root-path)
  (format nil "~{~(~a~)~^+~}"
          (mapcar #'(lambda(component)
                      (if (atom component) 
                          component 
                        (format nil "~a(~a)" (first component) (second component))))
                  root-path)))

(defun root-path-reference (object)
  "String. OBJECT's place in its tree written as the reference that reaches it
from the root, (the (wheels 2) hub) for (:hub (:wheels 2)), or (the) for the
root itself.  A leading root-object-object (an object a sluice or other
browser opened) is left out.  The same object gives the same string wherever
it is asked for, so a drawing and a tree can name it to each other."
  (let ((path (reverse (the-object object root-path))))
    (when (eql (first path) :root-object-object) (pop path))
    (let ((*print-case* :downcase))
      (format nil "(the~{ ~a~})"
              (mapcar #'(lambda (component)
                          (if (atom component)
                              (string-downcase (string component))
                              (format nil "(~a~{ ~s~})"
                                      (string-downcase (string (first component)))
                                      (rest component))))
                      path)))))


;;
;; Session and instance ids (2026-11-19).
;;
;; An id used to be (random 999) written in hex followed by the second it
;; was made in.  Two sessions minted within one second were given the
;; same id about once in 999 pairs, and the later one was stored over the
;; earlier, whose visitor then reached the later one's tree (800 minted
;; at once: 531 kept their own); and anyone who knew about when a session
;; was made could find its id in under a thousand tries.  An id is now
;; 128 bits from the operating system's random source, written as 32 hex
;; digits, and a new one is taken together with its place in the table,
;; under the registries' lock, so that no mint can store over a session
;; that is there.
;;
;; Every store and every lookup of a session goes through INSTANCE-KEY.
;; Until this date some places made the table's key with make-keyword,
;; which upcases, and others with make-keyword-sensitive, which does not;
;; that was right only as long as an id held no lower-case letter, and a
;; session given an id of its own in lower case could be stored and
;; found but never cleared.  New ids are written in upper case, so code
;; outside gwl that still makes the key either way finds them.
;;

(defun instance-key (id)
  "Keyword.  The key a session or instance ID is kept under in
*instance-hash-table* and *url-hash-table*: ID itself when it is a
keyword, otherwise the keyword of exactly ID's characters, in the case
they are in.  Every store and lookup in gwl goes through this.

:arguments (id \"String, keyword or number. A session or instance id.\")"
  (if (keywordp id)
      id
      (glisp:intern (if (stringp id) id (princ-to-string id)) :keyword)))

(defun %random-id-octets% (count)
  "A vector of COUNT octets from the operating system's random source,
/dev/urandom, or NIL where there is none or it cannot be read."
  (ignore-errors
   (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
     (let ((octets (make-array count :element-type '(unsigned-byte 8))))
       (when (= (read-sequence octets in) count)
         octets)))))

(defun %fallback-id-octets% (count)
  "COUNT octets for an id where the operating system offers no random
source: drawn from *iid-random-state* under the registries' lock and
mixed with the clock and the process id.  Good enough not to repeat; not
good enough to keep a secret."
  (with-session-registries
    (let ((octets (make-array count :element-type '(unsigned-byte 8)))
          (mix (logxor (get-universal-time)
                       (get-internal-real-time)
                       (or (ignore-errors (glisp:get-pid)) 0))))
      (dotimes (n count octets)
        (setf (aref octets n)
              (logand #xff
                      (logxor (random 256 *iid-random-state*)
                              (ash mix (- (* 8 (mod n 8)))))))))))

(defun make-new-instance-id (&key max-value)
  "String.  A new session or instance id: 128 bits from the operating
system's random source, written as 32 hex digits in upper case.  It says
nothing about whether a session of that id exists: gwl mints with
reserve-new-instance-id, which takes the id's place in the table in the
same step.  MAX-VALUE is accepted and ignored; it bounded the random part
of the old ids."
  (declare (ignore max-value))
  (let ((octets (or (%random-id-octets% 16) (%fallback-id-octets% 16))))
    (glisp:upcase (format nil "~{~2,'0x~}" (coerce octets 'list)))))

(defvar *reserved-instance-keys* (make-hash-table :test #'eq)
  "The keys of ids taken with reserve-new-instance-id and not yet stored
under.  Read and written only inside with-session-registries.")

(defun reserve-new-instance-id ()
  "String.  A new id (make-new-instance-id) that is no session's and that
no other caller will be given: looked for and set aside in one step,
under the registries' lock.  The caller stores its session with
register-instance!, or gives the id back with release-instance-id."
  (with-session-registries
    (loop
      (let* ((id (make-new-instance-id))
             (key (instance-key id)))
        (unless (or (nth-value 1 (gethash key *instance-hash-table*))
                    (gethash key *reserved-instance-keys*))
          (setf (gethash key *reserved-instance-keys*) t)
          (return id))))))

(defun release-instance-id (id)
  "Void.  Gives back an id taken with reserve-new-instance-id under which
no session was stored after all."
  (with-session-registries
    (remhash (instance-key id) *reserved-instance-keys*))
  nil)

(defun register-instance! (id entry)
  "ENTRY.  Stores ENTRY, a list of a root object, a version and perhaps a
skin, as the session or instance of ID, under the registries' lock.  An
id taken with reserve-new-instance-id is no longer set aside."
  (with-session-registries
    (let ((key (instance-key id)))
      (remhash key *reserved-instance-keys*)
      (setf (gethash key *instance-hash-table*) entry))))

(defun %make-minted-object% (instance-id part &rest make-object-args)
  "The object made for a new session: PART, a string naming its type, with
MAKE-OBJECT-ARGS.  When making it signals, INSTANCE-ID, taken with
reserve-new-instance-id, is given back."
  (let ((made? nil))
    (unwind-protect
         (multiple-value-prog1
             (apply #'make-object (read-request-data part) make-object-args)
           (setq made? t))
      (unless made? (release-instance-id instance-id)))))
         


(defun assoc-list-to-plist (assoc-list &key case-sensitive?)
  "Plist.  ASSOC-LIST, a request's query (names and values, strings), with
each name as a key: the keyword of exactly its characters where the image
has one, otherwise a symbol of that name that belongs to no package, the
same one for the same name throughout (request-key's rule).  No name a
request sends is made into a keyword."
  (declare (ignore case-sensitive?))
  (let ((made nil))
    (flet ((key (name)
             (multiple-value-bind (keyword status) (find-symbol name :keyword)
               (if status
                   keyword
                   (or (cdr (assoc name made :test #'string=))
                       (let ((symbol (make-symbol name)))
                         (push (cons name symbol) made)
                         symbol))))))
      (mapcan #'(lambda (cons) (list (key (first cons)) (rest cons)))
              assoc-list))))

(defun assoc-list-to-plist* (assoc-list &key case-sensitive?)
  (declare (ignore case-sensitive?))
  (if (and (consp assoc-list) (consp (first assoc-list)))
      (mapcan #'(lambda (cons)
                  (list (request-key (first cons))
                        (assoc-list-to-plist* (rest cons))))
              assoc-list)
      assoc-list))


(defun merge-plist-duplicates (plist)
  (let ((keys (remove-duplicates (plist-keys plist))))
    (if (= (length keys) (half (length plist))) plist
      (mapcan #'(lambda(key)
                  (list key (let ((matches (find-plist-matches plist key)))
                              (if (consp (rest matches)) matches (first matches))))) keys))))

(defun find-plist-matches (plist key)
  (when plist 
    (if (eql key (first plist))
        (cons (second plist) (find-plist-matches (rest (rest plist)) key))
      (find-plist-matches (rest (rest plist)) key))))
                  




            
            

(defun html-escape (string)
  (glisp:replace-regexp
   (glisp:replace-regexp
    (glisp:replace-regexp
     (glisp:replace-regexp
      (glisp:replace-regexp (with-output-to-string (ss)
                              (cl-who:with-html-output (ss)
                                (cl-who:esc string))) " " "-") "\\(" "_") "\\)" "_") "\\^" "hat") "\\*" "-star-"))




(defparameter *developer-portals* nil
  "List of strings. The built-in developer's addresses this deployment
offers although its image is not a developer's: \"/sluice\", \"/yayao\"
and the like, each as it is published.  In a developer's own image
(gwl:*developing?* true) all of them are offered and this list is not
looked at.  In any other image an address published with
publish-developer-app or developer-portal-function answers as one that
does not exist unless it is listed here.")

(defun developer-portal-open? (path)
  "True when the developer's address PATH is offered by this image: it is
a developer's image, or the deployment lists PATH on *developer-portals*.
Asked at each request, so either can be changed while the server runs."
  (or *developing?*
      (and (member path *developer-portals* :test #'string=) t)))

(defun developer-portal-function (path function)
  "Function of a request and its entity, for publish: FUNCTION when the
developer's address PATH is offered (developer-portal-open?), else the
answer of an address that does not exist."
  #'(lambda (req ent)
      (if (developer-portal-open? path)
          (funcall function req ent)
          (net.aserve::failed-request req))))

(defun publish-developer-app (path string-or-symbol &key host publish-args make-object-args (server *http-server*))
  "Void. As publish-gwl-app, for an address meant for developers (an
object browser, a documentation or test page): it is offered only in a
developer's image or where the deployment lists PATH on
*developer-portals* (developer-portal-open?), and answers as an address
that does not exist anywhere else.  An application's own address is made
with publish-gwl-app."
  (apply #'publish
         :path path
         :server server
         :function (developer-portal-function
                    path
                    #'(lambda (req ent)
                        (gwl-make-object req ent
                                         (if (stringp string-or-symbol)
                                             string-or-symbol
                                             ;; with its package, whatever
                                             ;; package is current here
                                             (let ((*package* (find-package :keyword)))
                                               (format nil "~s" string-or-symbol)))
                                         :make-object-args make-object-args)))
         (append (when host (list :host host)) publish-args)))

(defun publish-gwl-app (path string-or-symbol &key host publish-args make-object-args (server *http-server*))
  "Void. Publishes an application, optionally with some initial arguments to be passed in as input-slots.

:arguments (path \"String. The URL pathname component to be published.\"
            string-or-symbol \"String or symbol. The object type to insantiate.\")

:&key (host \"String, list of strings, or nil. Optional virtual host(s) to scope the publish to, as with the :host argument to publish. Defaults to nil, meaning respond on any host.\")
       (make-object-args \"Plist. Extra arguments to pass to make-object.\")
"

  (apply #'publish
	 :path path
	 :server server
	 :function #'(lambda(req ent)
		       (gwl-make-object req ent 
					(format nil (if (stringp string-or-symbol) "~a" "~s")
						string-or-symbol)
					:make-object-args make-object-args))
	 (append (when host (list :host host)) publish-args)))


(defun publish-string-content (url string &rest publish-args &key (server *http-server*) &allow-other-keys)
  "String (representing a url path). Publishes given url to respond with text content as 
specified by given string.


:arguments (url \"String. The url to be published.\"
            string \"String. The content to be emitted when the url is requested.\")

:&rest (publish-args \"plist.  Arguments to be passed on to publish function, e.g. :content-type.\")
  

"
  
  (apply #'publish  
         :path url
	 :server server
         :function #'(lambda (req ent)
                       (with-http-response (req ent)
                         (setf (reply-header-slot-value req :cache-control) "no-cache")
                         (with-http-body (req ent)
                           (let ((stream (request-reply-stream req)))
                             (write-string string stream)))))
         publish-args)
  url)
