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
            (components (read-from-string 
                         (string-append "(" value ")")))
            (result-list nil))
        (dotimes (position (length components) (nreverse result-list))
          (cond (skip? (setq skip? nil))
                ((consp (nth (1+ position) components))
                 (progn
                   (push (list (make-keyword (nth position components))
                               (first (nth (1+ position) components))) result-list)
                   (setq skip? t)))
                (t (push (make-keyword (nth position components)) result-list))))))))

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
;; FLAG -- this is not thread-safe - you can get the same instance ID
;; if called simultaneously by two threads.
;;
;; FLAG -- we also have to protect against the (unlikely but possible)
;; case that the same number comes back twice within a second from the
;; random generator. Only way is to store the resutls and check
;; against previous results.
;;
;;
(defun make-new-instance-id (&key (max-value *max-id-value*))
  (let ((*print-base* 16) (universal-time (get-universal-time))
        (random (random max-value *iid-random-state*)))
    (let ((string (format nil "~a~a" random universal-time)))
      (if (and (glisp:featurep :allegro) 
	       (eql (symbol-value (read-from-string "excl:*current-case-mode*"))
		    :case-insensitive-upper))
	  (string-upcase string) string))))
         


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
