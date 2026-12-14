;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

;;
;; A standalone server for an application image (2026-12-12).
;;
;; An application built with gdl:make-gdl-app runs one function when
;; the image starts; for a web application that function is
;; run-app-server, called with what the application publishes.  It
;; starts one HTTP server on the address it is given (127.0.0.1 unless
;; told otherwise), publishes gwl's standard addresses, the
;; application's pages and an address that answers whether the process
;; is ready, starts the session reaper, fetches the pages it is asked to
;; warm up and clears the sessions those fetches made, and then waits:
;; for SIGTERM, for stop-app-server, or for the process to have been
;; idle as long as it was told to allow.  Then it runs the application's
;; own stop functions, stops the server and ends the process.
;;
;; What it decides, so that every application built this way does the
;; same:
;;
;;  - The image is not a developer's: gwl:*developing?* is set to nil,
;;    so the object browsers and every developer's address stay closed,
;;    whatever the image held when it was built.
;;  - An address nothing is published at answers a plain 404, and so
;;    does a request aserve fails or refuses once it has read it (one
;;    that is not HTTP at all is answered 400 by aserve before that):
;;    aserve's own pages name the address asked for and the server.
;;    The 404 is the server's answer for a request no entity takes
;;    (its invalid-request entity), not a prefix at "/", so a prefix an
;;    application publishes at "/" answers there.
;;  - Static files are served from static/ beside the executable (or
;;    under GENDL_APP_DIR) and from nowhere else: with no such folder,
;;    nothing is published at /static/, /images/gwl/ or /style/.
;;  - The health address answers 503 until the warm-up is done and 200
;;    after, with a JSON body; it is not counted as activity.
;;  - The access log is off: a proxy in front keeps it.
;;
;; Activity is counted by an :around method on aserve's process-entity
;; that does nothing but pass the request on while no server of this
;; kind is running in the process.  Its second argument is specialized
;; on aserve's entity class, so it stands beside the development-mode
;; guard's method (developing-guard.lisp, specialized on the request
;; alone) and does not replace it.
;;

(defstruct (app-server-state (:conc-name app-server-))
  (name "app")
  (lock (glisp:make-recursive-lock "gwl app server"))
  (started-at (get-universal-time))
  (last-activity (get-universal-time))
  (in-flight 0)
  (ready? nil)
  (health-path "/_health")
  (warm-up-results nil)
  (stopped? nil))

(defvar *app-server* nil
  "The state of the server run-app-server is running in this process, or
nil.  While it is nil the activity method only passes each request on.")

(defvar *app-server-stop-requested?* nil
  "Set by stop-app-server and by SIGTERM; run-app-server's loop stops
when it sees it.")

(defvar *app-server-reaper* nil
  "The session reaper thread run-app-server started, if any.  One is
started for a process, however many times the server is started.")

(defun stop-app-server ()
  "Void. Asks the server that run-app-server is running in this process to
stop: its loop sees the request within a quarter of a second, runs the
application's stop functions and stops the server."
  (setq *app-server-stop-requested?* t))

(defun app-server-request-path (req)
  (ignore-errors (net.uri:uri-path (net.aserve:request-uri req))))

(defmethod net.aserve::process-entity :around ((req net.aserve:http-request)
                                               (ent net.aserve::entity))
  (let ((state *app-server*))
    (if (or (null state)
            (and (app-server-health-path state)
                 (equal (app-server-request-path req) (app-server-health-path state))))
        (call-next-method)
        (progn
          (glisp:with-recursive-lock-held ((app-server-lock state))
            (incf (app-server-in-flight state))
            (setf (app-server-last-activity state) (get-universal-time)))
          (unwind-protect (call-next-method)
            (glisp:with-recursive-lock-held ((app-server-lock state))
              (decf (app-server-in-flight state))
              (setf (app-server-last-activity state) (get-universal-time))))))))

(defun app-server-idle-seconds (state)
  "Seconds since the last request ended, or 0 while one is being answered
(an open event stream is a request being answered)."
  (glisp:with-recursive-lock-held ((app-server-lock state))
    (if (plusp (app-server-in-flight state))
        0
        (max 0 (- (get-universal-time) (app-server-last-activity state))))))

(defun app-server-environment-integer (name)
  (let ((text (uiop:getenv name)))
    (when text
      (ignore-errors (parse-integer (string-trim '(#\Space #\Tab #\Return #\Newline) text))))))

(defun app-server-environment-string (name)
  (let ((text (uiop:getenv name)))
    (when (and text (plusp (length (string-trim " " text))))
      (string-trim " " text))))

(defun app-server-not-found (req ent)
  (net.aserve:with-http-response (req ent :response net.aserve:*response-not-found*
                                          :content-type "text/plain; charset=utf-8")
    (net.aserve:with-http-body (req ent :external-format :utf-8)
      (write-string "Not found." net.aserve::*html-stream*))))

(defun app-server-install-plain-errors (server)
  "Makes SERVER answer a request it fails or refuses once read with the
plain 404 above: aserve's own pages for these name the address asked for.
A request that is not HTTP at all is answered 400 by aserve before this."
  (let ((entity (make-instance 'net.aserve::computed-entity
                               :path "--- not found ---"
                               :function 'app-server-not-found
                               :content-type "text/plain; charset=utf-8")))
    (setf (net.aserve::wserver-invalid-request server) entity
          (net.aserve::wserver-denied-request server) entity)
    server))

(defun app-server-health (req ent state)
  (let ((ready? (app-server-ready? state))
        (body (make-hash-table :test #'equal)))
    (setf (gethash "app" body) (app-server-name state)
          (gethash "ready" body) (if ready? t 'yason:false)
          (gethash "inFlight" body) (app-server-in-flight state)
          (gethash "uptimeSec" body) (max 0 (- (get-universal-time)
                                               (app-server-started-at state)))
          (gethash "idleSec" body) (app-server-idle-seconds state)
          (gethash "warmUp" body)
          ;; A vector, so that no path yet is [] and not null.
          (map 'vector
               #'(lambda (result)
                   (let ((entry (make-hash-table :test #'equal)))
                     (setf (gethash "path" entry) (getf result :path)
                           (gethash "status" entry) (or (getf result :status) 'yason:false)
                           (gethash "ms" entry) (getf result :ms))
                     entry))
               (app-server-warm-up-results state)))
    (net.aserve:with-http-response (req ent :response (if ready?
                                                          net.aserve:*response-ok*
                                                          net.aserve:*response-service-unavailable*)
                                            :content-type "application/json; charset=utf-8")
      (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store")
      (net.aserve:with-http-body (req ent :external-format :utf-8)
        (yason:encode body net.aserve::*html-stream*)))))

(defun app-server-session-of (uri)
  "The session id in a /sessions/<id>/ address, or nil."
  (let* ((path (cond ((stringp uri) uri)
                     (uri (ignore-errors (net.uri:uri-path uri)))))
         (start (and path (search "/sessions/" path))))
    (when start
      (let* ((from (+ start (length "/sessions/")))
             (end (or (position #\/ path :start from) (length path))))
        (when (> end from) (subseq path from end))))))

(defun app-server-warm-up (state address port paths)
  "Fetches each of PATHS from this server, following redirects, the way a
visitor's first request would, so that the first visitor does not pay
for what is computed once per process.  A page whose address makes a
session (publish-gwl-app's does) is answered at that session's address;
the session is cleared afterwards.  Each path's status and time are kept
for the health address and printed."
  (let ((authority (cond ((or (null address) (member address '("0.0.0.0" "::") :test #'equal))
                          "127.0.0.1")
                         ((find #\: address) (format nil "[~a]" address))
                         (t address))))
    (dolist (path paths)
      (let ((started (get-internal-real-time))
            status session)
        (handler-case
            (multiple-value-bind (body code headers uri)
                (net.aserve.client:do-http-request
                    (format nil "http://~a:~d~a" authority port path)
                  :timeout 120)
              (declare (ignore body headers))
              (setq status code
                    session (app-server-session-of uri)))
          (error (condition)
            (format *error-output* "~&[~a] warm-up of ~a failed: ~a~%"
                    (app-server-name state) path condition)))
        (when (and session (gethash (instance-key session) *instance-hash-table*))
          (clear-instance session))
        (let ((ms (round (* 1000 (- (get-internal-real-time) started))
                         internal-time-units-per-second)))
          (format t "~&[~a] warm-up ~a: ~:[no answer~;~:*~a~] in ~d ms~%"
                  (app-server-name state) path status ms)
          (glisp:with-recursive-lock-held ((app-server-lock state))
            (setf (app-server-warm-up-results state)
                  (append (app-server-warm-up-results state)
                          (list (list :path path :status status :ms ms))))))))))

(defun app-server-install-sigterm-handler (shutdown)
  "Makes SIGTERM stop the server.  On SBCL it asks the loop to stop.  Clozure
CL answers SIGTERM by quitting, and by the time quit unwinds the loop the
Lisp is being taken down, so there SHUTDOWN (the stop functions and the
server's own) runs from CCL's quit hook, before it quits; that process
exits with status 143, the SBCL one with 0.  Elsewhere SIGTERM keeps the
Lisp's own meaning."
  (declare (ignorable shutdown))
  #+sbcl
  (sb-sys:enable-interrupt sb-unix:sigterm
                           #'(lambda (signal info context)
                               (declare (ignore signal info context))
                               (stop-app-server)))
  #+ccl
  (setf ccl::*quit-interrupt-hook*
        #'(lambda ()
            (stop-app-server)
            (ignore-errors (funcall shutdown "SIGTERM"))))
  nil)

(defun app-server-exit (code)
  "Ends the process with CODE, the server's own shutdown having run.  On
SBCL the exit does not unwind: unwound, the toplevel of a saved image
reported \"compilation unit aborted ... 1 fatal ERROR condition\" at
every clean stop."
  (finish-output)
  (finish-output *error-output*)
  #+sbcl (sb-ext:exit :code code :abort t)
  #-sbcl (uiop:quit code))

(defun app-server-publish (server state &key apps publish (not-found? t))
  "SERVER. Publishes on SERVER, in this order: the plain 404 for any
request no entity takes (NOT-FOUND?; it is the server's invalid-request
entity, not a prefix at \"/\", so a prefix an application publishes at
\"/\" answers there), gwl's standard addresses, the APPS with
publish-gwl-app, the PUBLISH functions, and STATE's health address.
Only SERVER is published on."
  (when not-found?
    (app-server-install-plain-errors server))
  (dolist (publisher (reverse *publishers*))
    (funcall publisher server))
  (dolist (app apps)
    (apply #'publish-gwl-app (first app) (second app) :server server (cddr app)))
  (dolist (function (ensure-list publish))
    (funcall function server))
  (let ((health-path (app-server-health-path state)))
    (when health-path
      (net.aserve:publish :path health-path :server server
                          :function #'(lambda (req ent) (app-server-health req ent state)))))
  server)

(defun run-app-server (&key (name "app") port host
                         (listeners *aserve-listeners*)
                         apps publish warm-up
                         (health-path "/_health")
                         (session-reaper-minutes 10)
                         idle-seconds busy-function on-stop
                         (not-found? t)
                         (exit? t))
  "Void. Serves an application from this process until it is told to stop,
then ends the process.  Meant as the restart function of an image built
with gdl:make-gdl-app, for an application whose visitors do not run code
of their own in it.

:arguments (name \"String. The application's name, in the log and the health answer.\")

:&key ((port HTTP_PORT, else gwl:*http-port*) \"Integer. The port to listen on.\"
       (host HTTP_HOST, else \"127.0.0.1\") \"String. The address to listen on; \\\"0.0.0.0\\\" for every IPv4 address, which a container behind a proxy wants.\"
       (listeners gwl:*aserve-listeners*) \"Integer. aserve's worker threads.\"
       (apps nil) \"List of lists (PATH TYPE . KEYWORDS). Each is published with gwl:publish-gwl-app on this server, KEYWORDS passed on.\"
       (publish nil) \"Function or list of functions of one argument, the server, called after the apps to publish anything else.\"
       (warm-up nil) \"List of Strings. Paths fetched from this server, redirects followed, before it answers ready: the first visitor then does not pay for what a process computes once.  A session the fetch makes is cleared.\"
       (health-path \"/_health\") \"String or nil. Answers 503 until the warm-up is done and 200 after, JSON in both cases; nil publishes none.\"
       (session-reaper-minutes 10) \"Number or nil. The session reaper (gwl:start-session-reaper) wakes this often and clears the sessions whose root mixes in session-control-mixin and has expired; nil starts none.\"
       (idle-seconds GENDL_APP_IDLE_SECONDS, else 0) \"Integer. With no request being answered for this long, and busy-function saying nothing is going on, the server stops.  0 is never.\"
       (busy-function nil) \"Function of no arguments, or nil. True while the application has something going on that keeps the process alive though no request is being answered.\"
       (on-stop nil) \"Function or list of functions of no arguments, run once when the server stops, before the server is shut down.\"
       (not-found? t) \"Boolean. Answers an address nothing else is published at, and a request aserve fails or refuses, with a plain 404.  It is no prefix: one the application publishes at \\\"/\\\" answers there.\"
       (exit? t) \"Boolean. Ends the process when the server stops; nil returns instead.\")"
  (let* ((port (or port (app-server-environment-integer "HTTP_PORT") *http-port*))
         (host (or host (app-server-environment-string "HTTP_HOST") "127.0.0.1"))
         (idle-seconds (or idle-seconds (app-server-environment-integer "GENDL_APP_IDLE_SECONDS") 0))
         (app-directory (let ((given (app-server-environment-string "GENDL_APP_DIR")))
                          (or (and given (probe-file (uiop:ensure-directory-pathname given)))
                              glisp:*gdl-program-home*)))
         (state (make-app-server-state :name name :health-path health-path))
         (server nil)
         (reason nil)
         (shutdown
           #'(lambda (why)
               (unless (app-server-stopped? state)
                 (setf (app-server-stopped? state) t)
                 (format t "~&[~a] stopping: ~a~%" name why)
                 (finish-output)
                 (dolist (function (ensure-list on-stop))
                   (handler-case (funcall function)
                     (error (condition)
                       (format *error-output* "~&[~a] stop function failed: ~a~%" name condition))))
                 (when server (ignore-errors (net.aserve:shutdown :server server)))
                 (setq *app-server* nil)))))
    (setq *app-server-stop-requested?* nil
          *developing?* nil
          *start-http?* t
          *start-https?* nil
          *http-host* host
          *http-port* port
          *iid-random-state* (make-random-state t))
    (let ((logging (find-symbol (string '#:*enable-logging*) :net.aserve)))
      (when (and logging (boundp logging)) (setf (symbol-value logging) nil)))
    ;; The image's own static/ or none: never what *static-home* held when
    ;; the image was built, and never the working directory.
    (setq *static-home* (and app-directory (probe-file (merge-pathnames "static/" app-directory))))
    (unless *static-home*
      (format t "~&[~a] no static/ beside the executable: no static files are served~%" name))
    (app-server-install-sigterm-handler shutdown)
    (setq server (net.aserve:start :host host :port port :server :new
                                   :listeners listeners :external-format :utf-8))
    (setq *http-server* server
          *app-server* state)
    (app-server-publish server state :apps apps :publish publish :not-found? not-found?)
    (when (and session-reaper-minutes
               (not (and *app-server-reaper* (bt:thread-alive-p *app-server-reaper*))))
      (setq *app-server-reaper*
            (start-session-reaper :minutes session-reaper-minutes :debug? nil)))
    (format t "~&[~a] listening on http://~a:~d/~@[ (stops after ~d s idle)~]~%"
            name host port (and (plusp idle-seconds) idle-seconds))
    (finish-output)
    (app-server-warm-up state host port warm-up)
    (when warm-up (glisp:gc-full))
    (glisp:with-recursive-lock-held ((app-server-lock state))
      (setf (app-server-last-activity state) (get-universal-time)
            (app-server-ready? state) t))
    (format t "~&[~a] ready~%" name)
    (finish-output)
    (unwind-protect
         (handler-case
             (do () (*app-server-stop-requested?*
                     (setq reason "asked to stop"))
               (when (and (plusp idle-seconds)
                          (>= (app-server-idle-seconds state) idle-seconds)
                          (not (and busy-function (funcall busy-function))))
                 (setq reason (format nil "idle for ~d s" idle-seconds))
                 (return))
               (sleep 0.25))
           (#+sbcl sb-sys:interactive-interrupt
            #+ccl ccl:interrupt-signal-condition
            #-(or sbcl ccl) error (condition)
             (declare (ignore condition))
             (setq reason "interrupted")))
      (funcall shutdown (or reason "unwound"))
      (finish-output))
    (when exit? (app-server-exit 0))
    (values)))
