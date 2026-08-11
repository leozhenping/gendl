;;
;; Copyright 2002-2011 Genworks International 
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

(in-package :gwl)

(defvar *session-local-published-directories* (make-hash-table :test #'equal))
(defvar *session-local-published-files* (make-hash-table :test #'equal))

(eval-when (compile load eval) (export 'clear-old-timers))

(define-object old-timers ()

  :input-slots
  ((idle-time-required 600))
  
  :computed-slots
  ((root-instances (let (result)
                     (maphash #'(lambda(key val)
                                  (declare (ignore key))
                                  (push (first val) result)) *instance-hash-table*)
                     result))
   
   (old-timers-ids (mapsend (remove-if-not #'(lambda(instance) 
                                               (> (- (get-universal-time) (the-object instance time-last-touched))))
                                           (the root-instances)) :instance-id)))
  
  :functions
  ((clear () (mapc #'(lambda(id) (clear-instance id)) (the old-timers-ids)))))


(defun clear-old-timers (&key (idle-time-required 600))
  "Void. This is a lighter-weight alternative to the session-object-mixin for timing out instances
in a web application. 

:&key ((idle-time-required 600) \"Time in seconds. The maximum age of a session for timeout.\")

"
  (the-object (make-object 'old-timers :idle-time-required idle-time-required) clear))



(defun clear-session-local-published-assets (id)
  (let ((needle (format nil "/sessions/~(~a~)/" id)))
    (maphash (lambda (key value)
               (declare (ignore value))
               (when (and (second key)
                          (search needle (second key) :test #'char-equal))
                 (remhash key *session-local-published-directories*)))
             *session-local-published-directories*)
    (maphash (lambda (key value)
               (declare (ignore value))
               (when (and (second key)
                          (search needle (second key) :test #'char-equal))
                 (remhash key *session-local-published-files*)))
             *session-local-published-files*)))

(defun clear-all-instances ()
  "Void. Clears all instances from GWL's master table of root-level instances.
The instance IDs are the numbers you see in published GWL URIs, and are available
as the \"instance-id\" message within each GWL object which inherit from base-html-sheet.

Clearing all the instances makes available for garbage collection all memory used by
the object hierarchies rooted at the instances, as well as all associated published URIs.

:example 

```lisp
  (clear-all-instance)
  
```

"
  (maphash #'(lambda(key val)
               (declare (ignore val))
               (unless (member key *keys-to-preserve*)
                 (clear-instance key))) *instance-hash-table*))


(defparameter *instance-finalizers* (list 'clear-session-local-published-assets)
  "CL Function of one argument. The argument is a keyword representing
a GWL Instance ID. This is an application-specific function (either a
symbol naming a function, or a lambda expression) which will be run
after an instance is cleared with the standard clear-instance
function. The default is nil which indicates that no finalizer
function will be run.")


(defun clear-instance (id)
  "Void. Clears the specified instance from GWL's master table of root-level instances.
The instance ID is the same number you see in published GWL URIs, and is available
as the \"instance-id\" message within all GWL objects which inherit from base-html-sheet.

Clearing the specified instance makes available for garbage collection all memory used by
the object hierarchy rooted at the instance, as well as all associated published URIs.


:arguments (id \"Integer or Keyword Symbol. The key whose entry you wish to clear from the *instance-hash-table*.\")

:example 

```lisp
  (clear-instance 639)
  
```

"
  
  (when (not (keywordp id)) (setq id (make-keyword id)))
  ;;
  ;; Remove the object from the *weak-objects* registry explicitly
  ;; rather than trusting its key-weakness: on Allegro 11 SMP a
  ;; long-lived weak table has been observed to stop collecting dead
  ;; keys in production use (fresh identical tables behave), which
  ;; pins the entire session tree.
  ;;
  (let ((object (first (gethash id *instance-hash-table*))))
    (when object (remhash object *weak-objects*)))
  (clear-instance-from-hash id)
  (unpublish-instance-urls id)
  (incf *instances-cleared-since-flush*)

  (dolist (finalizer *instance-finalizers*)
    (funcall finalizer id)))


(defun unpublish-instance-urls (id &optional base-url)
  (when (not (keywordp id)) (setq id (make-keyword id)))
  
  (setq base-url (cond
		   ((and base-url (search "index.html" base-url))
		    (subseq base-url 0 (- (length base-url)
					  (length "index.html"))))
		   (t base-url)))
  
  (when *debug?* (print-variables  id base-url))

  (let ((urls (gethash id *url-hash-table*)) remaining-urls)
    (mapc #'(lambda(url) 
              
              (if (or (null base-url) (and (search base-url url)
                                           (not (search  "$$tatu" url))))
                  (progn
                    (when *debug?* (format t "found one~%"))
                    ;;
                    ;; The urls computed-slot in base-html-sheet
                    ;; publishes through with-all-servers, so the
                    ;; entity (whose response function closes over the
                    ;; session object tree) lands in every server's
                    ;; locator -- including a dormant *https-server*
                    ;; created on the fly as a publish target.
                    ;; Unpublish from all of them, or the session
                    ;; heap is pinned forever.
                    ;;
                    ;; FLAG figure out what to do for proxy locators
                    ;;
                    (dolist (server (list *http-server* *https-server*))
                      (when server
                        (unless (typep (first (wserver-locators server)) 'net.aserve::locator-proxy)

                          (when *debug?* (let ((url-to-unpub url)) (print-variables url-to-unpub)))

                          (net.aserve::unpublish-entity (first (wserver-locators server))
                                                        url nil nil))))
                    (remhash url *descriptive-url-hash*))
                (push url remaining-urls))) urls)
    (if remaining-urls (setf (gethash id *url-hash-table*) (nreverse remaining-urls))
      (remhash id *url-hash-table*))))


(defun clear-instance-from-hash (id)
  (when (not (keywordp id))
    (setq id (make-keyword id)))
  (remhash id *instance-hash-table*))


(defvar *instances-cleared-since-flush* 0)

(defun flush-session-registries ()
  "Void. Swaps each session registry table for a compacted copy so
storage retained by remhash tombstones (Allegro CL 11 SMP lock-free
hash tables keep removed keys and values reachable in the backing
vectors until a rehash) is released; a no-op swap on implementations
where remhash releases immediately.  An entry added by another thread
between copy and swap would be lost, so this belongs at session-reaper
cadence, not in hot paths.  Does nothing unless clear-instance has run
since the last flush."
  (when (plusp *instances-cleared-since-flush*)
    (setq *instances-cleared-since-flush* 0)
    (setq *instance-hash-table* (glisp:compact-hash-table *instance-hash-table*))
    (setq *url-hash-table* (glisp:compact-hash-table *url-hash-table*))
    (setq *descriptive-url-hash* (glisp:compact-hash-table *descriptive-url-hash*))
    (setq *session-local-published-directories*
          (glisp:compact-hash-table *session-local-published-directories*))
    (setq *session-local-published-files*
          (glisp:compact-hash-table *session-local-published-files*))
    (dolist (server (list *http-server* *https-server*))
      (when server
        (dolist (locator (wserver-locators server))
          (let ((info (net.aserve::locator-info locator)))
            (when (hash-table-p info)
              (setf (net.aserve::locator-info locator)
                    (glisp:compact-hash-table info)))))))
    ;;
    ;; *weak-objects* accumulates remhash tombstones like any other
    ;; table, and its key-weakness cannot be relied on here (see
    ;; clear-instance), so give it the same treatment with a
    ;; weakness-preserving copy.  The swapped-out table can itself
    ;; linger in a gc-internal weak-structure registry, but once its
    ;; session entries have been remhash'd it retains only table
    ;; shells, not session trees.
    ;;
    #+allegro
    (setq *weak-objects*
          (let ((new (glisp:make-weak-hash-table)))
            (maphash #'(lambda (key val) (setf (gethash key new) val)) *weak-objects*)
            new))))
