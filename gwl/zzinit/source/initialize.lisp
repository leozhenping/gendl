;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defvar *static-home* nil)

(defun ensure-static-relative-pathname (relative)
  "The existing directory RELATIVE names under *static-home*, or nil.
With no static home there is none, and nothing is published from it:
merged with nil, RELATIVE would name the process's working directory on
some Lisps and signal on others."
  (when *static-home*
    (let ((pathname (merge-pathnames relative *static-home*)))
      (or (probe-file pathname)
          (warn "Expected static subdirectory ~a does not appear to exist.~%" pathname)))))

(defun publish-images (server)
  (let ((destination (ensure-static-relative-pathname "gwl/images/")))
    (when destination (publish-directory
                       :headers *publish-directory-headers*
                       :prefix "/images/gwl/"
                       :server server
                       :destination (namestring destination)))))

(defun publish-statics (server)
  (let ((destination (ensure-static-relative-pathname "")))
    (when destination (publish-directory
                       :headers *publish-directory-headers*
                       :prefix "/static/"
                       :server server
                       :destination (namestring destination)))))

(defun publish-style (server)
  (let ((destination (ensure-static-relative-pathname "gwl/style/")))
    (when destination (publish-directory
                       :headers *publish-directory-headers*
                       :prefix "/style/"
                       :server server
                       :destination (namestring destination)))))


(dolist (func (list 'publish-images 'publish-statics 'publish-style))
  (pushnew func *publishers*))



;;
;; FLAG -- get platform-specific stuff below into :glisp package.
;;


#+nil
(defun client-test (port)

  #+allegro

  (multiple-value-bind (result error)
      (ignore-errors
        (glisp:with-timeout (2 (error "AllegroServe port probe timed out on port ~a.
Perhaps a zombie process is holding port ~a?~%" port port))


          (#+nil
           net.aserve.client:do-http-request
           drakma:http-request (format nil "http://localhost:~a" port))))


    (declare (ignore result))
    (when (typep error 'error)
      port))

  #-allegro
  (let* ((result
          (handler-case
              (let ((sock (usocket:socket-listen "localhost" port)))
                (usocket:socket-close sock))
            (usocket:address-in-use-error (e) :in-use)
            (t (e) :unknown))))
    (unless (member result '(:in-use :unknown)) port)))


(defun client-test (port &key bypass?)
  (when bypass? (return-from client-test port))
  #-(or ccl sbcl egcl dotcl)
  (multiple-value-bind (result error)
      (ignore-errors
       (glisp:with-timeout (3 (error "AllegroServe port probe timed out on port ~a.
Perhaps a zombie process is holding port ~a?~%" port port))
         (net.aserve.client:do-http-request (format nil "http://127.0.0.1:~a" port))))
    (declare (ignore result))
    (when (or (typep error #-allegro 'error #+allegro 'excl:socket-error)
              (typep error #-allegro 'error #+allegro 'simple-error)) port))
  ;; EGCL: usocket's EGCL backend listens and closes cleanly, and the
  ;; HTTP probe above relies on GLISP:WITH-TIMEOUT, which has no deadline there.
  #+(or ccl sbcl egcl dotcl)
  (let* ((result
          (handler-case
              (let ((sock (usocket:socket-listen "127.0.0.1" port)))
                (usocket:socket-close sock))
            (usocket:address-in-use-error (e) (declare (ignore e)) :in-use)
            (t (e) (declare (ignore e)) :unknown))))
    (unless (or (member result '(:in-use :unknown))
                #+windows-host
                (ignore-errors
                  (net.aserve.client:do-http-request
                      (format nil "http://127.0.0.1:~a" port)))) port)))


(defvar *fullchain-pem-path* nil)
(defvar *privkey-pem-path* nil)


;;
;; The server's threads all write their log lines to the same few
;; streams: the terminal, and whatever *standard-output* and
;; *error-output* stand for.  Allegro CL wants a stream that several
;; threads write to marked as a synchronized output stream, so that each
;; write to it is made under the stream's own lock; start-gwl marks them.
;; An application that sends its threads' output to a stream of its own
;; marks that one itself, the same way.  The other Lisps have no such
;; mark and need none made here.
;;
#+allegro
(defun output-stream-targets (stream)
  "List of the streams that output sent to STREAM ends up in: STREAM
itself, or what a synonym, two-way, echo or broadcast stream passes it on
to."
  (typecase stream
    (synonym-stream
     (output-stream-targets (symbol-value (synonym-stream-symbol stream))))
    (two-way-stream
     (output-stream-targets (two-way-stream-output-stream stream)))
    (echo-stream
     (output-stream-targets (echo-stream-output-stream stream)))
    (broadcast-stream
     (mapcan #'output-stream-targets
             (copy-list (broadcast-stream-streams stream))))
    (t (list stream))))

(defun shared-output-streams ()
  "List of the streams the server's threads share for their output, each
once: the terminal, and what *standard-output* and *error-output* stand
for in the calling thread.  NIL on a Lisp other than Allegro CL, where
start-gwl has nothing to mark."
  #+allegro
  (remove-duplicates
   (mapcan #'output-stream-targets
           (list excl:*initial-terminal-io* *terminal-io*
                 *standard-output* *error-output*)))
  #-allegro nil)

(defun synchronize-shared-output-streams ()
  "Marks each of (shared-output-streams) as a synchronized output stream
and answers the list.  Called by start-gwl; does nothing on a Lisp other
than Allegro CL."
  (let ((streams (shared-output-streams)))
    #+allegro
    (dolist (stream streams)
      (setf (excl:synchronized-output-stream-p stream) t))
    streams))



(defun listen-host (host)
  "The host start-gwl listens on when asked for HOST.  With no host asked
for, on Allegro CL this is the IPv6 wildcard \"::\" if the machine can
listen there: a listener on it takes IPv4 connections too, as zacl's
does on the other Lisps when given no host.  Otherwise HOST itself, and
NIL is aserve's IPv4 wildcard."
  #+allegro
  (or host
      (let ((probe (ignore-errors
                    (socket:make-socket :connect :passive
                                        :local-host "::" :local-port 0))))
        (when probe
          (close probe)
          "::")))
  #-allegro host)

(defun start-gwl (&key (https? *https?*)
                    (port (if https? *https-port* *http-port*))
                    (host (if https? *https-host* *http-host*))
                    (https-port *https-port*)
                    (listeners *aserve-listeners*)
                    (external-format *http-server-external-format*)
                    (aserve-start-args *aserve-start-args*)
                    ;;
                    ;; FLAG give proper continuations here to allow
                    ;; user to set the paths.
                    ;;
                    )

  (synchronize-shared-output-streams)

  (setq host (listen-host host))

  (dolist (server-type (list :non-ssl :ssl))
    (let ((doit? (or (and (eql server-type :non-ssl) *start-http?* (not https?))
                     (and (eql server-type :ssl) (or *start-https?* https?)))))

      (when doit?
        (let* ((https? (eql server-type :ssl))
               (fullchain-pem
                 (when https?
                   (let ((path *fullchain-pem-path*))
                     (if path (namestring path)
                         (warn "~%Your fullchain.pem is missing.
Please set gwl:*fullchain-pem-path* to a valid fullchain.pem as
can be obtained for example from letsencrypt certbot.~&~%")))))
               (privkey-pem
                 (when https?
                   (let ((path *privkey-pem-path*))
                     (if path (namestring path)
                         (warn "~%Your privkey.pem is missing.
Please set gwl:*privkey-pem-path* to a valid privkey.pem as
can be obtained for example from letsencrypt certbot.~&~%"))))))
               
          ;;
          ;; FLAG -- make this into one last continuation where they have a choice to start a normal server
          ;; or finally set valid paths into the parameters.
          ;;
          (when (and https? (not (and fullchain-pem privkey-pem)))
            (error "~%ERROR: Can't start SSL server due to missing cert files, and
we're not gonna guess what it is you're trying to do and risk stepping on
other servers. Bailing.~&"))

    
          (let ((wait-time 1)
                (bypass-client-test?
                  (or (and (not https?) *http-server* (server-port :server *http-server*)
                           (= (server-port :server *http-server*) port))
                      (and https? *https-server* (server-port :server *https-server*)
                           (= (server-port :server *https-server*) port)))))

            (block :outer
              (do () (nil)
                (let ((port port))
                  (block :inner
                    (do ((port-free? (client-test port :bypass? bypass-client-test?)
                                     (client-test port :bypass? bypass-client-test?)))
                        (port-free?
                         (format t (if (> wait-time 1) "~&Retrying AllegroServe on ~a...~%"
                                       "~&Trying to start AllegroServe on ~a...~%") port)

                         (if (with-error-handling () ;;ignore-errors
                               (if https?
                                   (progn
                                     (setq *https-port* https-port
                                           *https-server*
                                           (apply #'net.aserve:start
                                                  :host host
                                                  :port *https-port* :listeners listeners
                                                  :external-format external-format
                                                  :server (or *https-server* :new)
                                                  :ssl fullchain-pem
                                                  :ssl-key privkey-pem
                                                  :ssl-args (list :key privkey-pem
                                                                  :certificate fullchain-pem)

                                                  aserve-start-args)))

                                   (progn
                                     (setq *http-port* port
                                           *http-server*
                                           (apply #'net.aserve:start 
                                                  :host host
                                                  ;; :server defaults to *http-server*
                                                  ;;:server (or *http-server* *wserver* :new)
                                                  :server (or *http-server* :new)
                                                  :port *http-port* :listeners listeners
                                                  :external-format external-format

                                                  aserve-start-args)
                                           ;;*wserver* *http-server*
                                           ))))
                             (return-from :outer port)
                             (progn (sleep (random wait-time)) (return-from :inner))))
                      (incf port))))
                (incf wait-time 0.1))))))))
        (publish-uris))



(defun settings (&key (privkey-pem-path *privkey-pem-path*)
		   (fullchain-pem-path *fullchain-pem-path*)
		   (static-home *static-home*))
  (list
   (list '*privkey-pem-path* privkey-pem-path
         #'(lambda()
             (or (and glisp:*gendl-home*
                      (or
                       (probe-file (merge-pathnames "certs/privkey.pem" glisp:*gendl-home*))
                       (probe-file (merge-pathnames "test-certs/privkey.pem" glisp:*gendl-home*))))
                 (probe-file "/etc/certs/privkey.pem"))))

   (list '*fullchain-pem-path* fullchain-pem-path
         #'(lambda()
             (or (and glisp:*gendl-home*
                      (or
                       (probe-file (merge-pathnames "certs/fullchain.pem" glisp:*gendl-home*))
                       (probe-file (merge-pathnames "test-certs/fullchain.pem" glisp:*gendl-home*))))
                 (probe-file "/etc/certs/fullchain.pem"))))

   (list '*static-home* static-home
         #'(lambda()
             (or (and glisp:*gendl-source-home*
                      (probe-file (merge-pathnames "gwl/static/"
                                                   glisp:*gendl-source-home*)))
                 (and glisp:*gdl-home*
                      (probe-file (merge-pathnames "static/"
                                                   glisp:*gdl-home*)))

                 (and glisp:*gdl-program-home*
                      (probe-file (merge-pathnames "static/"
                                                   glisp:*gdl-program-home*)))

                 (warn "~%Static home not found in source directory or parent of program directory.~%"))))))


(defvar *settings* (settings))

(defun reset-settings () (setq *settings* (settings)))

;;
;; FLAG -- move publishes into global param with the basic publishing data and
;;         call general-purpose publish function on this data.
;;    also detect changes in the publishing to include in return value.
;;
(defun initialize ()
  ;;
  ;; FLAG -- investigate if this initialize-multiprocessing business
  ;; is still needed, currently LW-only.
  ;;

  (and (uiop:getenv "HTTP_PORT") (setq *http-port* (parse-integer (uiop:getenv "HTTP_PORT"))))
  (and (uiop:getenv "HTTPS_PORT") (setq *https-port* (parse-integer (uiop:getenv "HTTPS_PORT"))))
  (and (uiop:getenv "HTTP_HOST") (setq *http-host* (uiop:getenv "HTTP_HOST")))
  (and (uiop:getenv "HTTPS_HOST") (setq *https-host* (uiop:getenv "HTTPS_HOST")))
  ;; GENDL_DEVELOPING=true says this is a developer's own image: the
  ;; object browsers (sluice, geysr) then default to their :developer
  ;; audience and pages show their development links.  Unset, or anything
  ;; else, leaves *developing?* as the image has it (NIL unless set).
  (when (member (uiop:getenv "GENDL_DEVELOPING") '("true" "t" "1" "yes") :test #'equalp)
    (setq *developing?* t))


  (glisp:initialize-multiprocessing)

  (setq *iid-random-state* (make-random-state t))

  (let (anything-changed?)
    (setq anything-changed? (glisp:set-settings *settings*))
    (start-gwl)
    anything-changed?))

(defun renew-wserver (&key (global-var-syms '(*http-server* *https-server*)))
  (when (find-package :zacl)
    (setq excl:*initial-terminal-io* *terminal-io*)
    (let ((enable-compression? (and (member :zlib-deflate *features*) t)))
      (dolist (global-var-sym global-var-syms)
        (unless (and (symbol-value global-var-sym)
                     (server-port :server (symbol-value global-var-sym)))
          (let ((new-wserver
                  (make-instance 'net.aserve:wserver
                                 :enable-compression enable-compression?)))
            (when (and (boundp global-var-sym) (symbol-value global-var-sym))
              (setf (net.aserve:wserver-locators new-wserver)
                    (net.aserve:wserver-locators (symbol-value global-var-sym))))
            (setf (symbol-value global-var-sym) new-wserver)))))))

;;
;; FLAG -- get platform-specific stuff into glisp package.
;;

#+(and ccl windows-target)
(in-package :ccl)


;;
;; The %windows-sleep form below uses CCL's #_ and #$, which other
;; readers refuse even inside a false #+.  Read it with a COPY of the
;; readtable carrying dummy #_ and #$, and put the original back after
;; it (compile-file and load bind *readtable* around this file, so the
;; switch stays inside it).  Defining them in the session's own
;; readtable and setting them to NIL afterwards, as this did, left empty
;; #_ and #$ entries behind on SBCL, and named-readtables then refused
;; to merge that readtable (declt, loaded into a Gendl image).
;;
#-(and ccl windows-target)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *readtable-outside-windows-sleep* *readtable*)
  (setq *readtable* (copy-readtable))
  (unless (get-dispatch-macro-character #\# #\_)
    (set-dispatch-macro-character #\# #\_ #'(lambda(s subchar arg) (declare (ignore s subchar arg))nil)))
  (unless (get-dispatch-macro-character #\# #\$)
    (set-dispatch-macro-character #\# #\$ #'(lambda(s subchar arg) (declare (ignore s subchar arg)) nil))))

#+(and ccl windows-target)
(let (*warn-if-redefine-kernel*)
  (defun %windows-sleep (millis)

    #+nil
    (unless (typep millis 'unsigned-byte 32)
      (setq millis (coerce 1000000000 '(unsigned-byte 32))))

    (do ((new-value (round (/ millis 10)) (round (/ millis 10))))
        ((typep millis '(unsigned-byte 32)))
      (setq millis new-value))


    (do* ((start (floor (get-internal-real-time)
                        (floor internal-time-units-per-second 1000))
                 (floor (get-internal-real-time)
                        (floor internal-time-units-per-second 1000)))
          (millis millis (- stop start))
          (stop (+ start millis)))
         ((or (<= millis 0)
              (not (eql (#_SleepEx millis #$true) #$WAIT_IO_COMPLETION)))))))

#-(and ccl windows-target)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *readtable* *readtable-outside-windows-sleep*))



(in-package :net.aserve)
(unless (find "wasm" net.aserve::*file-type-to-mime-type*
	      :test #'string-equal :key #'second)
  (setq *file-type-to-mime-type*
	(append *file-type-to-mime-type* 
		`(("application/wasm" "wasm"))))
  (setq *mime-types* nil)
  (build-mime-types-table))
