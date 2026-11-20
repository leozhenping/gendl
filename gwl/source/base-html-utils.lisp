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
            ;; read-safe-string: the text is a request's, and the reader
            ;; must not evaluate #. in it.  What it cannot read is
            ;; signalled as a plain error: a reader's own conditions are
            ;; stream errors, which the web server takes for trouble
            ;; with its socket.
            (components (handler-case (read-safe-string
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
             (apply #'make-object (read-safe-string part) make-object-args)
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
