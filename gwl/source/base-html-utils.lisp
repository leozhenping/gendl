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
by user application code.")

(defun query-arg-to-root-path (query arg &optional value)
  (let ((value (or value (rest (assoc arg query :test #'string-equal)))))
    (when value
      (setq value (glisp:replace-regexp  value "\\+" " "))
      (let (skip? 
            ;; read-request-data: the text is a request's.  What it
            ;; cannot read is signalled as a plain error: a reader's own
            ;; conditions are stream errors, which the web server takes
            ;; for trouble with its socket.
            (components (handler-case (read-request-data
                                       (string-append "(" value ")"))
                          (error ()
                            (error "The root path ~s of a request could not be read." value))))
            (result-list nil))
        (dotimes (position (length components) (nreverse result-list))
          (cond (skip? (setq skip? nil))
                ((consp (nth (1+ position) components))
                 (progn
                   (push (list (make-keyword (nth position components))
                               (first (nth (1+ position) components))) result-list)
                   (setq skip? t)))
                (t (push (make-keyword (nth position components)) result-list))))))))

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
             (key (when (or (symbolp name) (stringp name)) (make-keyword name))))
        (unless (and key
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

(defvar *standard-list-reader* (get-macro-character #\( (copy-readtable nil)))

(defun request-data-list-reader (stream char)
  (when (>= *request-data-depth* *request-data-max-depth*)
    (error 'request-data-refused :reason "lists nested too deep"))
  (let ((*request-data-depth* (1+ *request-data-depth*)))
    (funcall *standard-list-reader* stream char)))

(defun request-data-sharp-refuser (stream sub-char argument)
  (declare (ignore stream argument))
  (error 'request-data-refused
         :reason (format nil "# syntax other than a vector (#~a)" sub-char)))

(defun request-data-vector-reader (stream sub-char argument)
  (declare (ignore sub-char))
  ;; a vector of data, as a 3D point prints: the one piece of the reader's
  ;; # syntax that is taken
  (when argument
    (error 'request-data-refused :reason "a vector with a length before it"))
  (coerce (request-data-list-reader stream #\() 'simple-vector))

(defvar *request-data-readtable* nil)

(defun request-data-readtable ()
  (or *request-data-readtable*
      (setq *request-data-readtable*
            (let ((table (copy-readtable nil)))
              (set-macro-character #\( 'request-data-list-reader nil table)
              ;; # keeps a dispatch table of its own, in which every
              ;; character refuses but the one that opens a vector.  (A
              ;; plain macro function on # is not portable: Clozure CL
              ;; keeps # a dispatching character whatever is set on it.)
              (make-dispatch-macro-character #\# t table)
              (dotimes (code 128)
                (let ((sub-char (code-char code)))
                  (unless (digit-char-p sub-char)
                    (set-dispatch-macro-character #\# sub-char 'request-data-sharp-refuser table))))
              (set-dispatch-macro-character #\# #\( 'request-data-vector-reader table)
              table))))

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

(defun read-request-data (text)
  "Lisp object. What TEXT, a string that came with a request, reads as:
lists, strings, numbers, symbols and vectors of those, as gwl's pages
send them and a person types them into a field.  Lists may nest
*request-data-max-depth* deep.  The reader's # syntax is not taken, but
for a vector; nothing is evaluated.  Text that does not read this way
signals request-data-refused, an error.  A TEXT that is no string is
returned as it is, and an empty one reads as nil, as read-safe-string
does; read-safe-string remains for text the program itself wrote."
  (cond ((not (stringp text)) text)
        ((zerop (length text)) nil)
        ((request-data-number-out-of-range? text)
         (error 'request-data-refused :reason "a number out of range"))
        (t (handler-case
               (let ((*readtable* (request-data-readtable))
                     (*read-eval* nil)
                     (*read-default-float-format* 'double-float)
                     (*request-data-depth* 0))
                 (values (read-from-string text)))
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
  (mapcan #'(lambda(cons)
              (list (if case-sensitive? (make-keyword-sensitive (first cons))
			(make-keyword-sensitive (first cons)))
                    (rest cons)))
          assoc-list))

(defun assoc-list-to-plist* (assoc-list &key case-sensitive?)
  (if (and (consp assoc-list) (consp (first assoc-list)))
      (mapcan #'(lambda(cons)
		  (list (if case-sensitive? (make-keyword-sensitive (first cons))
			    (make-keyword-sensitive (first cons)))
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
