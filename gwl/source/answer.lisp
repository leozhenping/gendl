;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defparameter *f-e-p* nil)


(define-object session-control-mixin ()
  
  :documentation (:description "Mixin to the root object of the part which you wish to have session control over"
                  :author "Brian Sorg, Liberating Insight LLC (revised Dave Cooper, Genworks)")
  
  :input-slots
  (("Universal time after which the session should expire" 
    expires-at nil :settable)
   
   ("Length of time a session should last without activity in minutes"
    session-duration 20)

   ("Boolean. Determines whether expired sessions are replaced by recovery object. Default is nil."
    use-recovery-object? nil)
   
   ("Expiration time of the recovery object. After the recovery object has replaced the orginal 
instance at what time should the recovery instance expire?"
    recovery-expires-at (+ (get-universal-time) (* 60 (the session-duration))))
   
   ("Url to which a user will be redirected if requesting a session that has been cleared"
    recovery-url *recovery-url-default*)
   
   ("Type of original object, useful when viewing session report log"
    org-type (type-of self))
      
   (;; For future use
    %state-plist% '(0)))
  
  :functions
  (("This is the function called to check for and handle session control
:&key ((debug? nil) \"Boolean. Prints debug statement if needed\")" 
    clear-expired-session
    (&key debug?)
    (when debug?
     (format t "Validating instance ~a~% of class ~a~% Current Universal Time: ~a.~% Expiration Time: ~a.~% Clear now? ~a.~%"
                (the instance-id)
                (class-of self)
                (get-universal-time)
                (the expires-at)
                (the (clear-now?))))
    (when (the clear-now?)
      (the (session-clean-up))
      (with-session-registries (clear-instance (the instance-id))
        (when (and (the use-recovery-object?) (the recovery-expires-at))
          (let ((recovery (make-object 'session-recovery 
                                       :instance-id (the instance-id)
                                       :expires-at (the recovery-expires-at)
                                       :recovery-url (the recovery-url)
                                       :state-plist (the %state-plist%)
                                       :org-type (the org-type))))
            (setf (gethash (instance-key (the instance-id)) *instance-hash-table*) 
                  ;;
                  ;; FLAG -- that last entry is actually supposed to be the skin class.
                  ;;
                  (list recovery (list 0) t)))))))
   ("Gets called right before the instance is going to get cleared. Is intended to be used to stop any instance states that may not be elequently handled by the garbage collector. ie database connections, multiprocessing locks, open streams etc."
    session-clean-up
    ())
      
   ("Boolean. Test to run to see if this session has expired and needs to be cleared now."
    clear-now?
    () (when (the expires-at) (> (get-universal-time) (the expires-at))))
   
   ("Method which will set the expires-at slot to the current time + the session-duration"
    set-expires-at
    (&optional (duration (the session-duration)))
    (the (set-slot! :expires-at (+ (get-universal-time) (* 60 duration)))))))



(define-object session-recovery (session-control-mixin)
  
  :input-slots
  (instance-id ))


(defparameter *response-payload-too-large* (net.aserve::make-resp 413 "Payload Too Large"))
(defparameter *response-length-required* (net.aserve::make-resp 411 "Length Required"))

(defun multipart-body-admissible? (req ent)
  "True when REQ's body may be read as multipart here.  AllegroServe holds
a body to net.aserve::*max-request-body-bytes* (32 MiB in Gendl and GDL
rooms; unbound, or nil, is no limit), but its multipart reader does not
ask, so /answer asks for it: on any method, since this path runs whenever
the request carries no query.  Otherwise REQ is answered here -- 413 for a
declared length over the limit, 411 for a body of undeclared length, which
no browser sends with a form -- nothing of the body is read or written to
disk, the connection is closed after the answer, and the answer is nil."
  (let* ((limit (and (boundp 'net.aserve::*max-request-body-bytes*)
                     (symbol-value 'net.aserve::*max-request-body-bytes*)))
         (declared (header-slot-value req :content-length))
         (length (and declared (ignore-errors (parse-integer declared))))
         (why (cond ((null limit) nil)
                    ((and length (minusp length)) "a negative length")
                    ((and length (> length limit)) (format nil "a body of ~a bytes" length))
                    (length nil)
                    ((or declared (header-slot-value req :transfer-encoding))
                     "a body of undeclared length"))))
    (if (null why)
        t
        (let ((response (if (and length (> length limit))
                            *response-payload-too-large*
                            *response-length-required*)))
          (format *error-output* "~&/answer: ~a refused (limit ~a bytes); answering ~a.~%"
                  why limit (net.aserve::response-number response))
          ;; marked refused, so zaserve closes after the answer and drops
          ;; what it can of the body first; an older zaserve just closes
          (when (fboundp 'net.aserve::refuse-request-body)
            (funcall 'net.aserve::refuse-request-body req))
          (with-http-response (req ent :response response)
            (setf (net.aserve::request-reply-strategy req)
                  (remove :keep-alive (net.aserve::request-reply-strategy req)))
            (with-http-body (req ent)))
          nil))))

(defun answer (req ent)
  (let ((query (request-query req))
        (uploads nil)
        (session-found? nil))
    
    (when *debug?* (format t "before multi-part processing, query is: ~s~%" query))
    
    (when (null query)
      (unless (multipart-body-admissible? req ent) (return-from answer nil))
      (multiple-value-setq (query uploads) (process-multipart-submission req)))
    
    (when gwl::*debug?* (print-variables query))
    
    (unwind-protect
         (let* ((requestor (query-arg-to-root-path query "requestor"))
                ;; the session's key is looked up, not made: an id that
                ;; names no session leaves nothing behind
                (iid-text (rest (assoc "iid" query :test #'string-equal)))
                (iid (request-instance-key iid-text))
                (hash-entry (and iid (gethash iid *instance-hash-table*)))
                (root-object (or (first hash-entry)
                                 (and iid-text (restore-from-snap iid-text))))
                (iid (or iid (and root-object (request-instance-key iid-text)))))
      
           (handler-case
               (cond ((null root-object)
                      ;; No session answers to this id, or the form carried none.
                      ;; Until 2026-11-20 this went on into finish-answer, which
                      ;; asked NIL for its possible-nils: an error in the worker,
                      ;; and the connection closed with nothing sent.  The files
                      ;; the form sent are removed before it is answered.
                      (remove-upload-directories uploads)
                      (setq uploads nil)
                      (net.aserve::failed-request req))
                     ;; a tree that takes no forms (its root's
                     ;; respond-to-forms?): answered the same way
                     ((and (typep root-object 'base-html-sheet)
                           (not (theo root-object respond-to-forms?)))
                      (remove-upload-directories uploads)
                      (setq uploads nil)
                      (net.aserve::failed-request req))
                     ;; the root is brought up to date, if it is marked for it
                     ;; (*refresh-pages-on-redefinition?*), before finish-answer finds
                     ;; the requestor in its tree, and under the lock that is then held
                     ;; for the whole answer
                     ((and (typep root-object 'base-html-sheet) (theo root-object lock-responses?))
                      (setq session-found? t)
                      (bt2:with-lock-held ((theo root-object response-lock))
                        (ensure-page-fresh root-object :lock-held? t)
                        (finish-answer req ent :query query :requestor requestor :iid iid :hash-entry hash-entry :root-object root-object)))
                     (t
                      (setq session-found? t)
                      (ensure-page-fresh root-object)
                      (finish-answer req ent :query query :requestor requestor :iid iid :hash-entry hash-entry :root-object root-object)))
             ;; a requestor, or a field naming a tree to toggle, whose path
             ;; names anything but children (follow-request-path)
             (request-path-refused (condition)
               (answer-request-path-refused req ent condition))))
      ;; Files sent with a form that no session answered are not kept:
      ;; each went into a directory of its own, made for this request.
      (unless session-found?
        (remove-upload-directories uploads)))))

(defun remove-upload-directories (directories)
  "Deletes each of DIRECTORIES, made by process-multipart-submission for
one request, with what is in them."
  (dolist (directory directories)
    (ignore-errors
     (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                 :validate t))))


(defun form-settable-key (object name)
  "Keyword or NIL.  The slot of OBJECT that a form field named NAME sets:
a message OBJECT's type declares :settable, or requires as an input,
going by the most specific type that defines it.  A plain input slot is
not one, though set-slot! itself has taken any input since 2026-10-29: a
form sets what a page offers to forms by declaring it settable, and the
inputs a page is configured with are not a form's to set.  A page that
gives a list as its form-settable-slots narrows this to the slots in it.
NAME is looked up as it is spelled and never made into a symbol; NIL for
an object the classic kernel did not make."
  (let ((key (and object (find-symbol (string name) :keyword))))
    (when key
      (flet ((names? (symbols)
               (find (symbol-name key) symbols :key #'symbol-name :test #'string=)))
        (dolist (class (glisp:class-precedence-list (class-of object)) nil)
          (when (and (typep class 'gdl::gdl-class) (names? (gdl::messages class)))
            (return (and (names? (gdl::settable-slots class))
                         ;; and, where the page names the slots its forms
                         ;; may set, one of those (form-settable-slots)
                         (let ((allowed (handler-case (the-object object form-settable-slots)
                                          (error () :settable))))
                           (or (not (listp allowed)) (member key allowed)))
                         key))))))))

(defun finish-answer (req ent &key query requestor iid hash-entry root-object)
  (let* ((skin (third hash-entry))
         (recovery-object? (typep root-object 'session-recovery))
         (requestor (when (and root-object (not recovery-object?)) 
                      (follow-request-path root-object requestor)))
         (bashee (when requestor (the-object requestor bashee)))
         (rest-plist (when (not recovery-object?)
                       (merge-plist-duplicates
			(assoc-list-to-plist 
                         (remove-if 
                          #'(lambda(item) 
                              (member (first item) 
                                      (list "requestor" "iid") 
                                      :test #'string-equal)) query) 
                         :case-sensitive? t))))
         (possible-nils (when (not recovery-object?) 
                          (the-object requestor possible-nils)))
         (rest-plist (when requestor 
                       (append rest-plist 
                               (mapcan #'(lambda(key) (list key nil)) 
                                       (set-difference possible-nils
                                                       (plist-keys rest-plist))))))
         (settables (when bashee (the-object bashee %settable-slots%)))
         (rest-keys (plist-keys rest-plist))
         (query-plist (mapcan #'(lambda(key) (list key (getf rest-plist key)))
                              (remove-if #'(lambda(key) (form-settable-key bashee key)) rest-keys))))
      
    (let ((respondent (the-object requestor respondent)))
        
      (the-object respondent root (set-remote-host! req))
      
      (unless (the-object respondent root do-security-check)
        (with-http-response (req ent)
          (setf (reply-header-slot-value req :cache-control) "no-cache")
          (setf (reply-header-slot-value req :pragma) "no-cache")
                     
          (with-http-body (req ent)
            (let ((*req* req) (*ent* ent))
              (the-object respondent root security-check-failed write-html-sheet))))
        (return-from finish-answer nil)))
        
      
    (when gwl::*debug?* (print-variables query 
                                         requestor 
                                         iid 
                                         hash-entry 
                                         root-object 
                                         recovery-object?
                                         requestor 
                                         bashee 
                                         rest-plist 
                                         possible-nils
                                         settables 
                                         rest-keys 
                                         query-plist))
      
    (let ((fe-processor (make-object 'form-element-processor 
                                     :bashee bashee 
                                     :query-plist query-plist)))
        
      (cond (recovery-object? (with-http-response (req ent :response *response-moved-permanently*)
                                (setf (reply-header-slot-value req :location)
                                      (defaulting (the-object root-object recovery-url) *failed-request-url*))
                                (setf (reply-header-slot-value req :cache-control) "no-cache")
                                (setf (reply-header-slot-value req :pragma) "no-cache")
                                (with-http-body (req ent))))
            ((null requestor) (net.aserve::failed-request req))
            (t (let ((*query-plist* query-plist) (*field-plist* rest-plist)) 
                 (the-object requestor (before-set!)))
              
               ;;(when *debug?* (print-variables *query-plist* rest-plist rest-keys))

               (when *debug?* (setq *f-e-p* fe-processor))
                 
               ;; a field sets a slot the page declares :settable
               ;; (form-settable-key), and no other
               (dolist (key rest-keys)
                 (let ((slot (form-settable-key bashee key)))
                   (when slot
                     (the-object bashee (set-slot-if-needed! slot (getf rest-plist key))))))
                 
               (the-object fe-processor validate-and-set!)
                 
               (when 
                   (and (fboundp 'process-graphics-fields)
                        (typep (the-object requestor) (read-from-string "gwl:base-html-graphics-sheet"))
                        (the-object requestor (evaluate :view-object)))
                 (setq query-plist (funcall (read-from-string "gwl::process-graphics-fields")
                                            query query-plist root-object requestor)))


               (when (not (equalp (the-object bashee query-plist) query-plist))
                 (the-object bashee 
                             (set-slot! :query-plist query-plist 
                                        :remember? (not (member :query-plist 
                                                                (the-object bashee transitory-slots))))))
      
               (let ((result (let ((*req* req) (*ent* ent) (*skin* skin) 
                                   (*query* query)) (the-object requestor (after-set!)))))
                   
                 (let ((respondent (if (and (consp result) (eql (first result) :go-to)) (second result)
                                       (the-object requestor respondent))))
                   ;;
                   ;; Dashboard stuff
                   ;;
                   ;;
                   ;; FLAG - use actual application-root rather than simple root.
                   ;;
                   (when (typep root-object 'session-control-mixin) (the-object root-object (set-expires-at)))
                   (the-object respondent root (set-time-last-touched!))
                     
                   (the-object respondent root (set-slot! :last-visited-root-path 
                                                          (the-object respondent root-path)))
                   ;;
                   ;;
                   ;;
                   
                   (with-http-response (req ent :response *response-found*)
                     (setf (reply-header-slot-value req :cache-control) "no-cache")
                     (setf (reply-header-slot-value req :pragma) "no-cache")
                     
                     (setf (reply-header-slot-value req :location) (the-object respondent url))
                     
                     (let ((keys (plist-keys (the-object respondent header-plist)))
                           (values (plist-values (the-object respondent header-plist))))
                       (mapc #'(lambda(key val)
                                 (setf (reply-header-slot-value req key) val)) keys values))

                     (with-http-body (req ent)
                       (let ((*req* req) (*ent* ent) (*skin* skin))
                         (multiple-value-bind (check error)
                             (when (the-object respondent check-sanity?)
                               (ignore-errors (the-object respondent check-sanity)))
                           (declare (ignore check))
                           (if error (the-object respondent (sanity-error error))))))))))))))


(defun upload-file-name (filename)
  "String.  The name a file sent with a form is saved under, from FILENAME,
the name its sender gave it.  That name is text from outside: parsed as
sent, a Lisp reads a logical host, a version or a wildcard in it, and the
file is opened somewhere other than the directory made for it.  So only
what follows the last slash or backslash is kept; each character of it
that is not an ASCII letter, a digit, a dot, a hyphen or an underscore
becomes an underscore; dots at the front go; and of a long name the last
120 characters stay, which hold its type.  A name with nothing left, or
none, is \"upload\"."
  (let* ((cut (and filename
                   (position-if #'(lambda (char) (member char '(#\/ #\\)))
                                filename :from-end t)))
         (base (cond ((null filename) "")
                     (cut (subseq filename (1+ cut)))
                     (t filename)))
         (clean (map 'string
                     #'(lambda (char)
                         (if (and (< (char-code char) 128)
                                  (or (alphanumericp char)
                                      (member char '(#\. #\- #\_))))
                             char
                             #\_))
                     base))
         (clean (string-left-trim "." clean))
         (clean (if (> (length clean) 120)
                    (subseq clean (- (length clean) 120))
                    clean))
         (clean (string-left-trim "." clean)))
    (if (zerop (length clean)) "upload" clean)))

(defun process-multipart-submission (req)
  "Reads a multipart form: answers the query, an alist from each field's
name to its value.  The value of a file field is the full path of the
file as it was saved.  Each file goes into a directory of its own, made
under the temporary folder when the file arrives (upload-<unique name>/),
under the name upload-file-name makes of the name its sender gave it; so two
file fields of one form that carry the same file name are both kept.
Until 2026-11-19 every upload went straight into the temporary folder
under the sender's name, superseding: two visitors sending files of one
name overwrote each other, and each could be handed the other's file.
Nothing here removes the directory of a form read to its end; the
application that asked for the upload knows when it is done with it
(answer removes them when no session answers to the form).  The second
value is the list of the directories made.  A form that cannot be read to
its end (the connection is lost, a file cannot be written) leaves this
function by a signal, with nobody told of its directories: those are
removed on the way out."
  (let (query directories finished?)
    (unwind-protect
         (do ()(nil)
           (multiple-value-bind (kind name filename content-type)
               (parse-multipart-header (get-multipart-header req))
             (declare (ignorable content-type))

             (case kind
               (:eof (setq finished? t)
                     (return (values query (reverse directories))))
               (:data (push (cons name (get-all-multipart-data req)) query))
               (:file (let* ((directory
                               (ensure-directories-exist
                                (merge-pathnames
                                 (make-pathname
                                  :directory (list :relative (glisp:unique-name "upload")))
                                 (glisp:temporary-folder))))
                             ;; The sender's name does not choose where the
                             ;; file goes: upload-file-name leaves nothing
                             ;; in it for a namestring parser to read, and
                             ;; the path is checked all the same.
                             (filename (upload-file-name filename))
                             (output-path (merge-pathnames filename directory)))
                        (push directory directories)
                        (unless (and (equal (pathname-directory output-path)
                                            (pathname-directory directory))
                                     (equal (pathname-host output-path)
                                            (pathname-host directory))
                                     (equal (pathname-device output-path)
                                            (pathname-device directory)))
                          (error "An uploaded file's name, ~s, leads out of the directory made for it."
                                 filename))
                        (push (cons name (format nil "~a" output-path)) query)
                        (with-open-file (out output-path :direction :output
                                             :if-exists :supersede :element-type '(unsigned-byte 8))

                          (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8))))
                            (do ()(nil)
                              (let ((count (get-multipart-sequence req buffer)))
                                (when (null count) (return))
                                (write-sequence buffer out :end count))))))))))
      (unless finished?
        (remove-upload-directories directories)))))





(defparameter *make-door-types* nil
  "List of symbols. The types the /make address makes a page of for anyone
who asks.  In a developer's own image (gwl:*developing?* true) /make makes
a page of any type its address names, as it always has; in any other
image only of the types listed here, and it answers the rest as an
address that does not exist.  An application's own address, made with
publish-gwl-app, names its type itself and needs nothing here.")

(defun make-object-internal (req ent)
  (let* ((query (request-query req))
         (part (rest (or (assoc "object" query :test #'string-equal)
                         (assoc "part" query :test #'string-equal))))
         (type (and part (ignore-errors (read-request-data part)))))
    (if (and type (symbolp type)
             (or *developing?* (member type *make-door-types*)))
        (gwl-make-part req ent part)
        (net.aserve::failed-request req))))


(defun gwl-make-part (&rest args) (apply #'gwl-make-object args))

(defparameter *weak-objects* (glisp:make-weak-hash-table :weakness :key)
  "Hash table, weak on its keys: every session root, so that clearing
can drop it; the value is always t.  Weak on keys only: a table weak on
its values too must not hold t on ECL, where the first garbage
collection after such an entry stops the Lisp (ECL 26.5.5, 2026-11-20).")


(defmethod restore-ui-object ((ui-server gwl-gdl-ui) object)
  
  (when (typep object 'base-html-sheet)
    (format t "~&Restoring GWL UI status for ~s...~%" object)
    ;;
    ;; FLAG -- handle skins
    ;;
    (let* ((instance-id (the-object object instance-id))
           (current (gethash (instance-key instance-id) *instance-hash-table*))
           (root-part-and-version (list object *dummy-version*)))
      (with-session-registries (setf (gethash (first root-part-and-version) *weak-objects*) t))
      (when current
        (warn "Instance ID of restored object, ~a, is already in use. Generating new instance id..." instance-id)
        (setq instance-id (reserve-new-instance-id))
        (format t "~&New Instance ID is: ~a~%" 
                (progn (the-object object (set-slot! :instance-id instance-id))
                       (the-object object instance-id))))
      (the-object (first root-part-and-version) url)
      (register-instance! instance-id root-part-and-version))))


(defun %gwl-make-object% (part &key make-object-args share? skin)
  (let* ((instance-id (if share? "share" (reserve-new-instance-id)))
         (current (gethash (instance-key instance-id) *instance-hash-table*))
         (skin (if skin (make-instance skin) t))
         (root-part-and-version 
          (if (or (not share?) (not current))
              (list (apply #'%make-minted-object% instance-id part
                           :instance-id instance-id
                           make-object-args) *dummy-version*) current)))
    (with-session-registries (setf (gethash (first root-part-and-version) *weak-objects*) t))
    (setq root-part-and-version (append root-part-and-version (list skin)))
    (when (or (not share?) (not current))
      (register-instance! instance-id root-part-and-version))
    (first root-part-and-version)))

(defun %request-header-keyword-candidates (header-name)
  (remove-duplicates
   (list (intern (string header-name) :keyword)
         (intern (string-downcase (string header-name)) :keyword)
         (intern (string-upcase (string header-name)) :keyword))
   :test #'eq))

(defun %request-header-value-ci (req header-name)
  "Return a request header value while tolerating modern-mode keyword
case differences for non-standard headers."
  (when req
    (some (lambda (header-key)
            (ignore-errors (header-slot-value req header-key)))
          (%request-header-keyword-candidates header-name))))

(defun cyclops-backend-chain (&optional (req *req*))
  "The Cyclops backend chain riding REQ, from the backend= query
parameter or the X-Cyclops-Backend header, or NIL.  Cyclops annotates
requests it routes to affinity-bearing rules with this chain; echoing it
back into the URLs a page emits is how a client's follow-up requests
find the same backend.  Sessions do it through the mint redirect below;
shared instances do it through their gdlAjax url, since they have no
redirect to carry it."
  (when req
    (let ((qry (ignore-errors
                (rest (assoc "backend" (request-query req) :test #'string-equal))))
          (hdr (%request-header-value-ci req "X-Cyclops-Backend")))
      (or (and qry (plusp (length qry)) qry)
          (and hdr (plusp (length hdr)) hdr)))))

(defun safe-cyclops-backend-chain (&optional (req *req*))
  "CYCLOPS-BACKEND-CHAIN restricted to the characters a backend chain can
legitimately contain -- alias names, host:port pairs, comma separators --
or NIL.  The chain arrives from a request header or query parameter and
gets written into a <script> block, so anything outside that set is
dropped whole rather than escaped."
  (let ((chain (cyclops-backend-chain req)))
    (when (and chain
               (<= (length chain) 256)
               (every (lambda (char)
                        (or (alphanumericp char) (find char ".-_:,")))
                      chain))
      chain)))

(defun gwl-make-object (req ent part &key make-object-args share? skin (instance-id (when share? "share")))
  "Void. Used within the context of the body of a :function argument to Allegroserve's 
publish function, makes an instance of the specified part and responds to the request 
with a redirect to a URI representing the instance.

:arguments (req \"Allegroserve request object, as used in the function of a publish\"
            ent \"Allegroserve entity object, as used in the function of a publish\"
            package-and-part \"String. Should name the colon- (or double-colon)-separated 
package-qualified object name\")

:&key ((make-object-args nil) \"Plist of keys and values. These are passed to the object upon instantiation.\"
       (share? nil) \"Boolean. If non-nil, the instance ID will be the constant string \"share\" rather than a real instance id.\")

:example 

```lisp
  (publish :path \"/calendar\"
           :function #'(lambda(req ent) (gwl-make-object req ent \"calendar:assembly\")))
  
```

"

  (unless instance-id (setq instance-id (reserve-new-instance-id)))


  (let ((query (request-query req)))
    (let ((part (or part (rest (assoc "part" query :test #'string-equal)))))
      (let* ((current (gethash (instance-key instance-id) *instance-hash-table*))
             (skin (if skin (make-instance skin) t))
             (root-part-and-version 
              (if (or (not share?) (not current))
                  (list (apply #'%make-minted-object% instance-id part 
                               :instance-id instance-id :query-toplevel query 
			       make-object-args)
                        *dummy-version*)
                current)))
        (with-session-registries (setf (gethash (first root-part-and-version) *weak-objects*) t))
        (setq root-part-and-version (append root-part-and-version (list skin)))
        (when (or (not share?) (not current)) 
          (register-instance! instance-id root-part-and-version))
        
        (let ((object (first root-part-and-version)))
          (when (typep object 'session-control-mixin)
            (the-object object set-expires-at))
          (the-object object set-instantiation-time!)
          (the-object object set-time-last-touched!)
          (the-object object (set-remote-host! req :original? t)))
        
        (with-http-response (req ent :response *response-found*)
          (setf (reply-header-slot-value req :location)
            ;; The redirect carries the mint request's own query
            ;; parameters forward, minus the ones this hop consumes:
            ;; part picks the object, backend is re-appended fresh
            ;; from the live chain, iid would collide with the
            ;; session machinery.  This hop used to eat deep-link
            ;; and client-side-flag parameters whole.
            (let* ((url (format nil "~a" (the-object (first root-part-and-version) url)))
                   (cyclops-backend (cyclops-backend-chain req))
                   (params
                    (append
                     (loop for (key . val) in query
                           unless (member key (list "part" "backend" "iid")
                                          :test #'string-equal)
                             collect (format nil "~a=~a"
                                             (net.aserve:uriencode-string key)
                                             (net.aserve:uriencode-string (or val ""))))
                     (when cyclops-backend
                       (list (format nil "backend=~a"
                                     (net.aserve:uriencode-string cyclops-backend)))))))
              (if params
                  (format nil "~a~a~{~a~^&~}"
                          url (if (find #\? url) "&" "?") params)
                  url)))
          (setf (reply-header-slot-value req :cache-control) "no-cache")
          (setf (reply-header-slot-value req :pragma) "no-cache")
          (with-http-body (req ent)))))))


(defun %warm-descendant-urls! (root &key (depth 7) hidden? (on-error :warn)
                                          render-bodies? (render-on-error on-error)
                                          label)
  "Crawl ROOT's descendant tree to DEPTH levels, demanding the urls
slot of every base-html-sheet encountered so its lazy aserve publish
fires now rather than on first organic render of its parent. This
makes deep links live from birth on a fresh server. Note urls are
path-only (compute-urls plus any session/fixed-url prefix); no
scheme/host/port -- those attach per-request via the full-url
function.

RENDER-BODIES? non-nil additionally demands the body slot of every
base-html-page descendant, pre-computing (and caching) full page
renders and surfacing rendering errors -- not just publish errors --
at warm time. Legacy base-ajax-sheet pages (main-sheet-body) are NOT
rendered; migrate them to base-html-page for render coverage.

Errors on descendants are deliberately unmasked -- surfacing them at
publish time is half the point. ON-ERROR governs the urls/traversal
phase and RENDER-ON-ERROR (defaulting to ON-ERROR) independently
governs body rendering: :warn reports each failing descendant loudly
and continues; :error resignals. HIDDEN? non-nil crawls
hidden-children as well as children. Returns (values warmed-count
url-failure-count rendered-count render-failure-count)."
  (let ((warmed 0) (failures 0) (rendered 0) (render-failures 0))
    (labels ((report (obj condition policy phase)
               (warn "warm-descendants~@[ [~a]~]: ~a ~s at root-path ~s signaled:~%  ~a"
                     label phase
                     (class-name (class-of obj))
                     (ignore-errors (the-object obj root-path))
                     condition)
               (when (eql policy :error) (error condition)))
             (touch (obj level)
               (when (typep obj 'base-html-sheet)
                 (handler-case (progn (the-object obj urls) (incf warmed))
                   (error (e) (incf failures) (report obj e on-error :urls)))
                 (when (and render-bodies? (typep obj 'base-html-page))
                   (handler-case (progn (the-object obj body) (incf rendered))
                     (error (e) (incf render-failures)
                       (report obj e render-on-error :body)))))
               (when (< level depth)
                 (dolist (child (handler-case
                                    (append (the-object obj children)
                                            (when hidden?
                                              (the-object obj hidden-children)))
                                  (error (e) (incf failures)
                                    (report obj e on-error :children)
                                    nil)))
                   (touch child (1+ level))))))
      (touch root 0))
    (values warmed failures rendered render-failures)))



(defun publish-shared  (object-type
			&key
			  (path "/")
			  (paths (ensure-list path))  
			  (server *http-server*)
			  host	 ;; by default this comes from object.
			  hosts
			  overwrite?
			  (key (make-keyword-sensitive
				(format nil "~a~a" (if host (format nil "~a/" host) "") (first paths))))
			  object ;; if you want to provide an already-instantiated one. Will override object-type. 
			  content-type ;; by default this comes from object.
			  aserve-args ;; to provide extra aserve args.
			  object-args ;; to provide extra args to the object instance. 
			  (warm-descendants? t) ;; crawl descendants, demanding urls so lazy publishes fire now.
			  (warm-depth 7)
			  (warm-on-error :warn)
			  warm-render-bodies? ;; also demand body of base-html-page descendants.
			  (warm-render-on-error warm-on-error)
			  )

  "Void. Used to publish a site which is to have a shared toplevel instance tree,  
and no URI rewriting (i.e. no \"/sessions/XXX/\" at the beginning of the path). So,
this site will appear to be a normal non-dynamic site even though the pages are
being generated dynamically. 

:arguments (object-type \"Symbol. The type of the toplevel object to be instantiated.\")
:&key ((path \"/\") \"String. Must start with a leading slash character. The URI path to be published. Defaults to a single slash.\"
       (paths (ensure-list path)) \"If you want to give multiple paths. Overrides path.\"
       (server *http-server*) \"Allegroserve server object. If you have additional servers other than the default
                            `*http-server*` (e.g. an SSL server) then you may want to call this function for each server.\"
       (host nil) \"Hostname for URI. Must be a valid hostname. By default comes from the object instance.\"
       (hosts nil) \"Hostnames for URI. Must be valid hostnames. Overrides host.\"
       (key nil) \"Key for the *instance-hash-table*. Defaults to someting reasonable. \"
       (object nil) \"if you want to provide an already-instantiated one. Can be a list. Will override object-type.\"
       (content-type nil) \"by default comes from the object instance.\"
       (aserve-args nil) \"Any other AllegroServe arguments you'd like to provide, defaults to nil.\"
       (object-args nil) \"Any other object arguments you'd like to provide on instantiation, defaults to nil.\"
       (warm-descendants? t) \"Boolean. When non-nil (the default), crawl the instance's descendant
                              tree after publishing, demanding urls on every base-html-sheet so lazy
                              publishes fire now. Deep links work from birth on a fresh server, and
                              latent descendant rendering errors surface loudly at publish time
                              instead of hiding until first organic traffic.\"
       (warm-depth 7) \"Integer. Depth limit for the descendant warm crawl.\"
       (warm-on-error :warn) \"Keyword, :warn or :error. Error policy for the urls/traversal
                              phase of the warm: :warn reports each failing descendant loudly and
                              continues; :error resignals.\"
       (warm-render-bodies? nil) \"Boolean. When non-nil, additionally demand the body slot of
                              every base-html-page descendant during the warm, pre-computing (and
                              caching) full page renders so rendering errors -- not just publish
                              errors -- surface at publish time. Legacy base-ajax-sheet pages are
                              not covered; migrate them to base-html-page.\"
       (warm-render-on-error warm-on-error) \"Keyword, :warn or :error. Separately controllable
                              error policy for the body-rendering phase.\")


:example 

```lisp
  (publish-shared 'site:assembly 
                  :host (list \"www.genworks.com\" \"ww2.genworks.com\" \"mccarthy.genworks.com\"))
  
```

"

  (assert (consp paths))
  (assert (every  #'(lambda(path) (and (stringp path)
				       (plusp (length path))
				       (eql (aref path 0) #\/))) paths))
  
  (let* ((requested-type (if (stringp object-type)
			     (read-safe-string object-type)
			     object-type))
	 (existing nil)
	 (self (or object
		   (unless overwrite?
		     (setq existing (first (gethash (instance-key key) *instance-hash-table*)))
		     (when (and existing (typep existing requested-type)) existing))
		  (apply #'make-object requested-type
			 :compute-urls paths
			 :instance-id key
			 :plain-url? t
			 :pre-published? t
			 :host host object-args))))
    (if existing
	(format t ":overwrite not specified to publish-shared, 
Not replacing existing ~a in `gwl:*instance-hash-table*`~%"
		requested-type)
	;; set self into there. 
	(register-instance! key (list self)))

    
    (let ((hosts (or (ensure-list (or hosts host (the host))) (list nil)))
	  (function
	    #'(lambda(req ent)
		(respond-with-part self req ent))))
      
      (dolist (path paths)
	(with-session-registries
	  (pushnew path (gethash (instance-key (the instance-id)) *url-hash-table*)
		   :test #'string-equal))

	(when *debug?* (print-variables path server host
					(or content-type (the content-type))
					function aserve-args))
	
	(dolist (host hosts)
	  (apply #'publish :path path
			   :server server
			   :host host
			   :content-type (or content-type (the content-type))
			   :function function aserve-args)))

      (when warm-descendants?
	(multiple-value-bind (warmed failures rendered render-failures)
	    (%warm-descendant-urls! self :depth warm-depth :label key
				    :on-error warm-on-error
				    :render-bodies? warm-render-bodies?
				    :render-on-error warm-render-on-error)
	  (when *debug?*
	    (format t "~&publish-shared [~a]: warmed ~a descendant sheet~:p~@[ (~a url failure~:p)~]~@[, rendered ~a body~:p~]~@[ (~a render failure~:p)~]~%"
		    key warmed (when (plusp failures) failures)
		    (when warm-render-bodies? rendered)
		    (when (plusp render-failures) render-failures))))))))

(defun %normalize-host-header (host-header)
  "Extract the effective host from a Host header value: last
comma-separated entry, trimmed, lowercased, port stripped."
  (when host-header
    (let* ((comma (position #\, host-header :from-end t))
           (candidate (string-trim " " (if comma
                                          (subseq host-header (1+ comma))
                                          host-header)))
           (lowered (string-downcase candidate))
           (colon (position #\: lowered)))
      (if colon (subseq lowered 0 colon) lowered))))

(defun %map-to-plist (map)
  "Accept an alist or plist MAP and return a plist."
  (if (and (consp map) (consp (car map)))
      (loop for (key . value) in map append (list key value))
      map))

(defvar *virtual-host-registry* nil
  "Plist of hostname string -> assembly type symbol, merged across all
publish-virtual-hosts calls. The request-time dispatch closure reads
this registry rather than any one call's host-map, so several site
systems may each publish only their own hosts at init and load order
does not matter.")

(defvar *virtual-path-registry* nil
  "Plist of URI prefix string -> assembly type symbol, merged across
all publish-virtual-hosts calls; the vhost-free development access
companion to *virtual-host-registry*.")

(defun %merge-registry-plist (registry additions &key label)
  "Return REGISTRY (a plist with string keys) with ADDITIONS merged
in, matching keys with string-equal. A key already present with a
different value is remapped to the new value with a warning; an
identical mapping is a no-op, so reloading a system is idempotent."
  (loop for (key value) on additions by #'cddr
        do (let ((tail (loop for tail on registry by #'cddr
                             when (string-equal (first tail) key)
                               return tail)))
             (cond ((null tail)
                    (setq registry (append registry (list key value))))
                   ((eq (second tail) value))
                   (t (warn "publish-virtual-hosts: ~@[~a ~]~s remapped from ~s to ~s"
                            label key (second tail) value)
                      (setf (second tail) value)))))
  registry)

(defun virtual-host-instance (object-type host-map &key (compute-urls (list "/")))
  "Return the shared toplevel instance for OBJECT-TYPE, creating and
registering it in gwl:*instance-hash-table* if needed. The instance's
host is scoped to all hosts mapping to OBJECT-TYPE in HOST-MAP."
  (let* ((host-map (%map-to-plist host-map))
         (key (make-keyword (symbol-name object-type)))
         (existing (first (gethash (instance-key key) *instance-hash-table*))))
    ;; Same-named types from different packages hash to the same key
    ;; (e.g. two site systems each defining a GORNSKEW-ASSEMBLY during
    ;; a migration): an existing instance only satisfies the request
    ;; if it actually is one of the requested type, matching
    ;; publish-shared's check.  Otherwise replace it, loudly.
    (when (and existing (not (typep existing object-type)))
      (warn "virtual-host-instance: replacing ~s instance of type ~s with a new ~s"
            key (type-of existing) object-type)
      (setq existing nil))
    (or existing
        (let ((self (make-object object-type
                                 :compute-urls compute-urls
                                 :instance-id key
                                 :plain-url? t
                                 :pre-published? t
                                 :host (loop for (host type) on host-map by #'cddr
                                             when (eq type object-type)
                                               collect host))))
          (register-instance! key (list self))
          self))))

(defun publish-virtual-hosts (&key (server *http-server*)
                                   paths
                                   (content-type "text/html")
                                   host-map
                                   path-map
                                   aserve-args)
  "Void. Publish PATHS (default: \"/\" plus any path-map prefixes) with
per-request virtual-host dispatch to shared toplevel instances, one per
assembly type appearing in HOST-MAP.

:&key ((server *http-server*) \"Aserve server object.\"
       (paths nil) \"List of URI paths. Defaults to \\\"/\\\" plus path-map prefixes.\"
       (content-type \"text/html\") \"Content type for the published paths.\"
       (host-map nil) \"Plist or alist mapping hostname string to assembly type symbol.\"
       (path-map nil) \"Plist or alist mapping URI prefix to assembly type, for
                       vhost-free development access.\"
       (aserve-args nil) \"Extra aserve publish arguments.\")

HOST-MAP and PATH-MAP are merged into *virtual-host-registry* and
*virtual-path-registry*, and the request-time dispatch reads those
registries rather than this call's arguments — so several site
systems may each call this with only their own hosts at init, in any
load order, and every published path dispatches across the union.
Republishing a path already published by an earlier call is harmless
for the same reason.

Elevated from krishna-iast (2026-07-31); registry merge added
2026-09-02. See also warm-shared-instances!."
  (let ((host-map (%map-to-plist host-map))
        (path-map (%map-to-plist path-map)))
    (setq *virtual-host-registry*
          (%merge-registry-plist *virtual-host-registry* host-map
                                 :label "host"))
    (setq *virtual-path-registry*
          (%merge-registry-plist *virtual-path-registry* path-map
                                 :label "path prefix"))
    (unless paths
      (setq paths (cons "/" (loop for (prefix) on path-map by #'cddr
                                  collect prefix))))
    (dolist (path (ensure-list paths))
      (apply #'publish
             :path path
             :server server
             :host nil
             :content-type content-type
             :function
             (lambda (req ent)
               (let* ((effective-host
                        (%normalize-host-header (header-slot-value req :host)))
                      (path-based-type
                        (loop for (prefix type) on *virtual-path-registry* by #'cddr
                              when (and (> (length path) 1)
                                        (search prefix path :test #'char-equal))
                                return type))
                      (object-type
                        (or path-based-type
                            (loop for (host type) on *virtual-host-registry* by #'cddr
                                  when (string-equal host effective-host)
                                    return type))))
                 (when *debug?*
                   (format t "~&[VHOST] path=~a effective-host=~a -> ~a~%"
                           path effective-host object-type))
                 (if (null object-type)
                     (with-http-response (req ent :response *response-not-found*)
                       (with-http-body (req ent)
                         (html (:html (:body "No matching virtual host." :br
                                             "Host: "
                                             (:princ-safe (or effective-host "(none)")))))))
                     (let ((self (virtual-host-instance
                                  object-type *virtual-host-registry*
                                  :compute-urls (list path))))
                       (respond-with-part self req ent)))))
             aserve-args))))

(defun warm-shared-instances! (&key host-map types (depth 4) hidden? (on-error :warn)
                                    render-bodies? (render-on-error on-error))
  "Eagerly create the shared instances for TYPES (default: all types
appearing in HOST-MAP) and demand descendant urls so their publishes
fire now, from the current instances. Fixes (1) cold-start 404s on
child URLs before anyone has hit \"/\"; (2) split-brain after a dev
remhash, where stale URL-publish closures keep serving old instances
while handlers mutate a new one. Call after publish-virtual-hosts, and
after any remhash during development. Shares %warm-descendant-urls!
with publish-shared (which warms its own tree by default); descendant
errors are warned loudly rather than swallowed, RENDER-BODIES?
pre-renders base-html-page bodies with its own RENDER-ON-ERROR
policy. HOST-MAP defaults to *virtual-host-registry*, so a caller
that has already gone through publish-virtual-hosts may omit it.
Elevated from krishna-iast (2026-07-31)."
  (let* ((host-map (or (%map-to-plist host-map) *virtual-host-registry*))
         (types (or types
                    (remove-duplicates
                     (loop for (nil type) on host-map by #'cddr
                           collect type)))))
    (dolist (type types)
      (%warm-descendant-urls! (virtual-host-instance type host-map)
                              :depth depth :hidden? hidden?
                              :on-error on-error
                              :render-bodies? render-bodies?
                              :render-on-error render-on-error
                              :label type))
    :warmed))




(define-object form-element-processor ()
  :input-slots
  (bashee query-plist)

  
  :computed-slots
  (
   ;;(form-element-objects (the bashee form-controls))
   
   (force-validation-for (when (the bashee) (the bashee force-validation-for)))

   #+nil
   (form-element-keys (mapcar #'(lambda(object) (the-object object field-name))
                              (the form-element-objects)))
   
   (radios (mapcan 
            #'(lambda(key)
                (when (and (glisp:match-regexp "^radio-" (string-downcase (format nil "~a" key)))
                           (string-equal (second (getf (the query-plist) key)) "true"))
                  (list (request-key (glisp:replace-regexp
                                      (glisp:replace-regexp 
                                       (glisp:replace-regexp
                                        (format nil "~a" key) "^RADIO-" "")
                                       "^radio-" "")
                                      "-.*" ""))
                        (first (getf (the query-plist) key)))))
                   (plist-keys (the query-plist))))
   
   (query-plist-all 
    (append (the radios) 
	    (mapcan #'(lambda(key val)
			(unless (or (glisp:match-regexp "^radio-"
							(string-downcase (format nil "~a" key)))
				    (glisp:match-regexp "-checkedp$"
							(string-downcase (format nil "~a" key))))
			  (list key val)))
		    (plist-keys (the query-plist))
		    (plist-values (the query-plist)))))
   
   (checked-booleans 
    (mapcan #'(lambda(key)
                (when (glisp:match-regexp "-checkedp$" (string-downcase (format nil "~a" key )))
                  (list 
                   (request-key (glisp:replace-regexp
                                 (glisp:replace-regexp (format nil "~a" key ) "-checkedp$" "")
                                 "-CHECKEDP$" ""))
                   (let ((checked (getf (the query-plist) key)))
                     (not (string-equal checked "false"))))))
            (plist-keys (the query-plist))))


   (form-elements-to-bash%
     (let ((submitted-elements 
            (let* ((query-plist-keys (plist-keys (the query-plist-all)))

                   ;;
                   ;; Comment out this #+nil and uncomment the one below to switch to
                   ;; 1579p007 behavior (i.e. ability to have form-element from
                   ;; anywhere in the tree). This really should be the correct
                   ;; behavior. 
                   ;;
                   (keys (remove-if-not #'(lambda(key) 
                                            ;; FLAG -- check for value
                                            ;; form-control object for
                                            ;; each key
                                            ;;
                                            ;; a key whose path names
                                            ;; anything but children is
                                            ;; passed over, its message
                                            ;; never sent: a form also
                                            ;; carries fields that are
                                            ;; not paths at all
                                            (typep 
                                             (handler-case
                                                 (ignore-errors 
                                                  (follow-request-path (the bashee root)
                                                                       (base64-decode-request-list (string key))))
                                               (request-path-refused () nil))
                                             'base-form-control))
                                        query-plist-keys))

                   ;;
                   ;;
                   #+nil
                   (keys (remove-if-not #'(lambda(key) 
                                            (find key query-plist-keys))
                                        (the form-element-keys))))
	      
              (mapcan #'(lambda(key) (list key 
                                           (if (member key (the checked-booleans))
                                               (getf (the checked-booleans) key)
                                             (getf (the query-plist-all) key))))
                      keys))))
       
       (let ((result
	      (append submitted-elements
		      (mapcan #'(lambda(object) (list (the-object object field-name)
						      (the-object object value)))
			      (remove-if #'(lambda(objct)
					     (member (the-object objct field-name)
						     (plist-keys submitted-elements)))
					 (ensure-list (the force-validation-for)))))))
	 result)))
   

   (form-elements-to-bash (the form-elements-to-bash%))

   #+nil
   (form-elements-to-bash (mapcan #'(lambda(key val)
                                      ;;
                                      ;; The comparison of old and new should work, to avoid unneeded
                                      ;; bashing when the old and new values are the same. 
                                      ;;
                                      (let (#+nil
                                            (new (getf
                                                  (the bashee root (follow-root-path
                                                                    (base64-decode-request-list (string key))) 
                                                       (validate-type val)) :typed-value))
                                            #+nil
                                            (old (the bashee root (follow-root-path
                                                                      (base64-decode-request-list (string key))) value)))
                                        
                                        ;;(unless (equalp new old) (list key val))
                                        
                                        (list key val)
                                        
                                        ))
                                  (plist-keys (the form-elements-to-bash%))
                                  (plist-values (the form-elements-to-bash%)))))
  
  :functions
  ((validate-and-set!
    ()

    (dotimes (n 2)
      (dolist (key (plist-keys (the form-elements-to-bash)))
        
        (let ((*out-of-bounds-sequence-reference-action* :silent))
          (let ((element (follow-request-path (the bashee root) (base64-decode-request-list (string key)))))
            (when element
              (unless (eql (first (the-object element root-path)) :%delete-button%)
                (when (or (= n 1) (the bashee preset-all?) (the-object element preset?))
                  (the-object element (validate-and-set! (getf (the form-elements-to-bash) key))))))))))
    
    (dolist (key (plist-keys (the form-elements-to-bash)))
      (let ((*out-of-bounds-sequence-reference-action* :silent))
        (let ((element (follow-request-path (the bashee root) (base64-decode-request-list (string key)))))
          (when element
            (when *debug?* (print-variables (the-object element root-path)))
            (when (eql (first (the-object element root-path)) :%delete-button%)
              (the-object element parent aggregate (delete! (the-object element parent index)))))))))))










