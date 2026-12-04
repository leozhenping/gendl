;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defparameter *bug* nil)

(defparameter *remote-evaluate-lock* (bt:make-lock "remote-evaluate-lock"))
(defparameter *remote-fetch-input-lock* (bt:make-lock "remote-fetch-input-lock"))

(defparameter *request-server-ipaddr* nil)

(defmethod decode-plist-from-url ((syntax (eql :lisp)) argstring)
  (base64-decode-list argstring))

(defmethod decode-plist-from-url ((syntax (eql :json)) string)
  (let* ((argstring (base64-decode-safe string))
         (yason-string (read-safe-string argstring))
         (plist (yason:parse yason-string :object-key-fn #'make-keyword :object-as :plist)))
    (unstringify-plist plist)))

(defparameter *remote-syntax* nil)


(defun remote-function-handler (handler &key (encode t)) ;;&optional lock
  #'(lambda (req ent)
      (progn ;; bt:with-lock-held (lock)
        (let* ((socket (request-socket req))
               (*request-server-ipaddr* (socket:ipaddr-to-dotted (socket:local-host socket)))
               (*ipaddr* (socket:ipaddr-to-dotted (socket:remote-host socket)))
               (query (request-query req))
               (args (rest (assoc "args" query :test #'string-equal)))
               (syntax-string (rest (assoc "syntax" query :test #'string-equal)))
               (*remote-syntax* (if syntax-string (read-safe-string syntax-string) :json))
               (args-list (decode-plist-from-url *remote-syntax* args)))
          (when *incoming-remote-to-case*
            (setq args-list (change-plist-case args-list *incoming-remote-case*)))
          (glisp:with-heuristic-case-mode ()
            ;; The value is worked out before the answer begins, so that a
            ;; root path naming anything but children (follow-request-path)
            ;; can be answered 403.
            (handler-case
                (let ((value (funcall handler args-list)))
                  (with-http-response (req ent)
                    (with-http-body (req ent)
                      (if encode
                          (let ((encoded-value (base64-encode-safe (format nil "~s" (encode-for-http value)))))
                            (html (format *html-stream* "~a" encoded-value)))
                          (html (format *html-stream* "~s" value))))))
              (request-path-refused (condition)
                (answer-request-path-refused req ent condition))))))))


(defun igetf (plist key)
    (or (getf plist key)
	(getf plist (make-keyword (string-upcase key)))))

(defun normalize-case (string)
  (print-variables string)
  #-allegro string
  #+allegro (if (eql excl:*current-case-mode* :case-sensitive-lower)
		(string-downcase string) string))

(defun publish-favicon (server)
  "Publish the default /favicon.ico on SERVER."
  (let ((favicon
          (or (and glisp:*gendl-source-home*
                   (probe-file (merge-pathnames "gwl/static/gwl/images/favicon.ico"
                                                glisp:*gendl-source-home*)))
              (and glisp:*gdl-home*
                   (merge-pathnames "static/gwl/images/favicon.ico"
                                    glisp:*gdl-home*)))))
    (when favicon
      (publish-file :path "/favicon.ico"
                    :server server
                    :file (format nil "~a" favicon)))))

(pushnew 'publish-favicon *publishers*)

(defun publish-dgdl-funcs (server)
  "Publish the dgdl remote-object doors on SERVER (/make-remote-object,
/send-remote-message, /send-remote-output, /fetch-remote-input,
/unbind-slots, /delete-remote-object), which multi-server GDL uses to
reach objects on another server.  Not published by default; see
ENABLE-DGDL!."
  (publish :path "/fetch-remote-input"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                ;;
                ;; FLAG -- consider a warning if package not found
                ;;
                (let ((*package* (or (find-package (igetf args-list :package)) *package*)))
                  (let* ((object (follow-request-path (remote-object-root (let ((id (igetf args-list :remote-id)))
							#+allegro (when (eql excl:*current-case-mode* :case-sensitive-lower)
								    (setq id (make-keyword (string-downcase id))))
							(print-variables id)
								   id))
                                             (igetf args-list :remote-root-path)))

                         (part-name (make-keyword (normalize-case (igetf args-list :part-name))))

                         (index (igetf args-list :index))

                         (child (if index
                                    (the-object object ((evaluate part-name) index))
                                    (the-object object (evaluate part-name))))

                         (message (igetf args-list :message))
                         (gdl::*notify-cons* (decode-from-http (igetf args-list :notify-cons)))

                         (args (igetf args-list :args)))
                    (if object (multiple-value-bind (value error)
                                   (ignore-errors
                                     (apply (symbol-function (glisp:intern (normalize-case message) :gdl-inputs))
                                            object (glisp:intern (normalize-case part-name) :gdl-acc) child args))
                                 (if (typep error 'error)
                                     (let ((error-string
                                            (glisp:replace-regexp
                                             (format nil "~a" error) "\\n" " ")))
                                       (cond ((or (search "could not handle"
                                                          error-string)
                                                  #+nil
                                                  (search "which is the root"
                                                          error-string)
                                                  (search "instances could handle"
                                                          error-string))
                                              'gdl-rule:%not-handled%)
                                             (t (when *debug?*
                                                  (format t "Throwing error on fetch-input server because gwl::*debug?* is set to non-nil~%")
                                                  (error error))
                                                (list :error (format nil "~a" error)))))
                                     value))
                        (list :error :no-such-object (igetf args-list :remote-id))))))))

  

  #+nil
  (publish :path "/fetch-remote-input"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                ;;
                ;; FLAG -- consider a warning if package not found
                ;;
                (let ((*package* (or (find-package (getf args-list :package)) *package*)))
                  (let* ((object (the-object (gethash (getf args-list :remote-id) *remote-objects-hash*)
                                             (follow-root-path (getf args-list :remote-root-path))))

                         (part-name (getf args-list :part-name))

                         (index (getf args-list :index))

                         (child (if index
                                    (the-object object ((evaluate part-name) index))
                                    (the-object object (evaluate part-name))))

                         (message (getf args-list :message))
                         (gdl::*notify-cons* (decode-from-http (getf args-list :notify-cons)))

                         (args (getf args-list :args)))
                    (if object (multiple-value-bind (value error)
                                   (ignore-errors
                                     (apply (symbol-function (glisp:intern message :gdl-inputs))
                                            object (glisp:intern part-name :gdl-acc) child args))
                                 (if (typep error 'error)
                                     (let ((error-string
                                            (glisp:replace-regexp
                                             (format nil "~a" error) "\\n" " ")))
                                       (cond ((or (search "could not handle"
                                                          error-string)
                                                  #+nil
                                                  (search "which is the root"
                                                          error-string)
                                                  (search "instances could handle"
                                                          error-string))
                                              'gdl-rule:%not-handled%)
                                             (t (when *debug?*
                                                  (format t "Throwing error on fetch-input server because gwl::*debug?* is set to non-nil~%")
                                                  (error error))
                                                (list :error (format nil "~a" error)))))
                                     value))
                        (list :error :no-such-object (getf args-list :remote-id))))))))


  (publish :path "/unbind-slots"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                (let ((object (let ((root (remote-object-root (getf args-list :remote-id))))
                                (when root (follow-request-path root (getf args-list :remote-root-path)))))
                      (slot (getf args-list :slot)))

                  (when object (gdl::unbind-dependent-slots object slot))

                  nil))))


  (publish :path "/send-remote-message"
	   :server server
	   :function (remote-function-handler 'send-remote-message))



  (publish :path "/send-remote-output"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                (let ((*package* (or (find-package (getf args-list :package)) *package*)))
                  (let ((object (follow-request-path (remote-object-root (getf args-list :remote-id))
                                                     (getf args-list :remote-root-path)))
                        (*%format%* (apply #'make-instance (getf (getf args-list :format) :type)
                                           (decode-from-http (rest (rest (getf args-list :format))))))
                        (message (getf args-list :message))
                        (args (getf args-list :args)))
                    (with-output-to-string (*stream*)
                      (apply (glisp:intern message :gdl-output)
                             *%format%* object  t ;; flag pick up skin
                             args)))))))

  ;;
  ;; FLAG -- return proper error when requested object type does not exist
  ;; or make-object fails for any other reason.
  ;;
  (publish :path "/make-remote-object"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                (when *debug?*
                  (format t "~%In make-remote-object response func:~%")
                  (print-variables args-list))

                (let ((*package* (or (find-package (getf args-list :package)) *package*))
                      (name (getf args-list :name))
                      (index (getf args-list :index))
                      (rest-args (remove-plist-keys args-list
                                                    (list :parent-form :current-id  :name :index
                                                          :type :package :host :port)))
                      (current-id (getf args-list :current-id))
                      (parent-form (getf args-list :parent-form)))

                  (setf parent-form
                        (multiple-value-bind (type plist) (destructure-object-from-http parent-form)
                          (setf (getf plist :host) *ipaddr*)
                          (construct-object-for-http type plist)))

                  (when current-id
                    (let ((removed? (drop-remote-root! current-id)))
                      (when removed?
                        (format t "~&~%Removed stale remote object with ID ~s.~%~%" current-id))))
                  (let ((object (make-object (read-safe-string (getf args-list :type))

                                             :type (read-safe-string (getf args-list :type))))
                        (new-id (make-keyword (make-new-instance-id))))

                    ;; %name% is deliberately not settable (its input methods); a remote
                    ;; object is the one place it is given after the make
                    (the-object object (set-slot! :%name% name :warn-on-non-toplevel? nil :override-non-settable? t))
                    (the-object object (set-slot! :remote-id new-id :remember? nil :warn-on-non-toplevel? nil))
                    (the-object object (set-slot! :%index% index :warn-on-non-toplevel? nil))
                    (setf (slot-value object 'gdl-acc::%parent%)
                          (list (decode-from-http parent-form) nil t))
                    (store-remote-root! new-id object)
                    (format t "~&~%Created new remote object with ID ~s and arglist:
~s~%~%"
                            new-id rest-args)
                    new-id)))
            :encode nil))

  (publish :path "/delete-remote-object"
	   :server server
	   :function
           (remote-function-handler
            #'(lambda (args-list)
                (let* ((current-id (getf args-list :current-id))
                       (object (drop-remote-root! current-id)))
                  (cond (object
                         (the-object object (set-slot! :remote-id nil :remember? nil :warn-on-non-toplevel? nil))
                         :ok)
                        (t :unknown-id))))
            :encode nil))
)

;;; dgdl is OPT-IN (2026-10-18).  The remote-object doors accept remote
;;; object calls from any client that can reach the server, so a server
;;; that does not use multi-server GDL should not publish them.  An image
;;; that does -- e.g. a build manager and its agents -- calls
;;; (gwl:enable-dgdl!) before (gendl:start-gendl!), or sets
;;; gwl:*publish-dgdl?* true before this file loads.

(defvar *publish-dgdl?* nil
  "True when this image publishes the dgdl remote-object doors on every
server (see ENABLE-DGDL!).  NIL by default.")

(defun enable-dgdl! (&key (publish-now t))
  "Opt this image in to the dgdl remote-object doors: they join
*PUBLISHERS*, so every later start publishes them, and with PUBLISH-NOW
(the default) they are published on the servers at once.  Returns T."
  (setq *publish-dgdl?* t)
  (pushnew 'publish-dgdl-funcs *publishers*)
  (when publish-now
    (with-all-servers (server) (publish-dgdl-funcs server)))
  t)

(when *publish-dgdl?* (pushnew 'publish-dgdl-funcs *publishers*))

(defun send-remote-message (args-list)
  (when *debug?*
    (format t "~%In send-remote-message-object response func:~%")
    (print-variables args-list *ipaddr* *request-server-ipaddr*))

  
  (let ((*package* (or (find-package (getf args-list :package)) *package*)))
    (let ((object (let ((root (remote-object-root (getf args-list :remote-id))))
                    (when root
                      (follow-request-path root (getf args-list :remote-root-path)))))
          (message (getf args-list :message))
          (gdl::*notify-cons* (decode-from-http (getf args-list :notify-cons)))
          (args (getf args-list :args)))

      (when *debug?* (print-variables args))
      
      (if object (multiple-value-bind (value error)
                     (progn ;; bt:with-lock-held (*remote-evaluate-lock*)
                       (ignore-errors (if args
                                          (the-object object ((evaluate message)
                                                              (:apply args)))
                                          (the-object object (evaluate message)))))

                   (if (typep error 'error)
                       (progn
                         (when *debug?* (error error))
                         (list :error (format nil "~a" error)))
                       value))
          (list :error :no-such-object (getf args-list :remote-id))))))



;;;
;;; FLAG -- Should  *remote-proxies-hash* be a weak-on-value hash table?
;;;
(defmethod evaluate-object ((category (eql :remote-gdl-instance)) args)
  (let ((hash-key (list (getf args :id) (getf args :root-path))))
    (or (with-remote-registries (gethash hash-key *remote-proxies-hash*))
        ;; Made outside the lock, and kept only if no other thread has
        ;; stored one for this key meanwhile.
        (let ((fresh
               ;; Note that this avoids the usual request to create a new target on the remote
               ;; by specifying the :remote-id arg explicitly.
               (gdl::make-object-internal 'remote-object
                                          :%parent% (list nil nil t)
                                          :%index% (list (getf args :index) nil t)
                                          :remote-id (list (getf args :id) nil t)
                                          :host (list (or *ipaddr* (getf args :host)) nil t)
                                          :port (list (getf args :port) nil t)
                                          :remote-root-path (list (getf args :root-path) nil t)
                                          :remote-type (list (multiple-value-bind (result error)
                                                                 (ignore-errors (read-safe-string (getf args :type)))
                                                               (if (typep error 'error) :unknown result)) nil t))))
          (format t "~%~%~s Not found in hash - creating fresh ~%~%" (getf args :id))
          (with-remote-registries
            (or (gethash hash-key *remote-proxies-hash*)
                (setf (gethash hash-key *remote-proxies-hash*) fresh)))))))



(defun clear-dgdl ()
  (with-remote-registries
    (clrhash *remote-proxies-hash*)
    (clrhash *remote-objects-hash*)))
