;;;;  -*- Coding: utf-8-unix -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; While gwl:*developing?* is true, gwl refuses a request a web page
;; sent from another site, or through DNS rebinding
;; (gwl/source/developing-guard.lisp): a Host that is a dotted name, other
;; than one under localhost (*.localhost), not on
;; gwl:*developing-allowed-hosts*, an Origin other than the request's
;; own or one on gwl:*developing-allowed-origins* (null included), and a
;; Sec-Fetch-Site of cross-site or same-site.  A request with none of
;; those (curl, an MCP wrapper) is let through, and with *developing?*
;; false nothing is refused.
;;
;; This test publishes a page that answers "ok", sends it raw requests
;; with the headers a browser would, and reads the status of each.  The
;; globals are set, not bound: the server's worker threads, which answer
;; the requests, do not see a binding made in this one.  All are put back.
;;

(defparameter *developing-guard-path* "/regression-developing-guard")

(defun developing-guard-page (req ent)
  (net.aserve:with-http-response (req ent :content-type "text/plain")
    (net.aserve:with-http-body (req ent)
      (write-string "ok" net.html.generator:*html-stream*))))

(with-all-servers (server)
  (net.aserve:publish :path *developing-guard-path*
                      :server server
                      :content-type "text/plain"
                      :function 'developing-guard-page))

(defun developing-guard-read-all (stream seconds)
  "All STREAM sends until it ends or SECONDS pass, as a string.  On
Allegro CL by a read under a deadline, as answer-body-limit-await-line
reads: there a sleep shorter than a tenth of a second returns at once
and lets no other thread run, so on the non-SMP build a polling loop
kept the server's worker from ever reading the request, and every case
came back :no-answer."
  (let ((out (make-string-output-stream)))
    #+allegro
    (handler-case (glisp:with-deadline (seconds)
                    (loop for c = (read-char stream nil :eof)
                          until (eq c :eof)
                          do (write-char c out)))
      (bt2:timeout () nil))
    #-allegro
    (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
      (loop
        (let ((c (read-char-no-hang stream nil :eof)))
          (cond ((eq c :eof) (return))
                (c (write-char c out))
                ((> (get-internal-real-time) deadline) (return))
                (t (sleep 0.02))))))
    (get-output-stream-string out)))

(defun developing-guard-probe (headers &key (method "GET"))
  "The status the test page answers a request carrying HEADERS (an
alist of name and value; Host among them, the port added to it when it
ends in a colon), or :signaled.  Second value, the reply's text."
  (handler-case
      (let* ((port (gwl::server-port :server *http-server*))
             #-allegro (socket (usocket:socket-connect "127.0.0.1" port))
             (stream #+allegro (socket:make-socket :remote-host "127.0.0.1" :remote-port port)
                     #-allegro (usocket:socket-stream socket))
             (crlf (format nil "~c~c" #\return #\linefeed)))
        (unwind-protect
             (progn
               (format stream "~a ~a HTTP/1.1~a" method *developing-guard-path* crlf)
               (dolist (header headers)
                 (let ((value (cdr header)))
                   (format stream "~a: ~a~@[~a~]~a" (car header) value
                           (when (and (plusp (length value))
                                      (char= (char value (1- (length value))) #\:))
                             port)
                           crlf)))
               (format stream "Content-Length: 0~aConnection: close~a~a" crlf crlf crlf)
               (finish-output stream)
               (let* ((text (developing-guard-read-all stream 10))
                      (space (position #\space text)))
                 (values (or (and space (parse-integer text :start (1+ space) :junk-allowed t))
                             :no-answer)
                         text)))
          #+allegro (ignore-errors (close stream :abort t))
          #-allegro (ignore-errors (usocket:socket-close socket))))
    (error () :signaled)))

(defun developing-guard-probes ()
  "A plist of the status each case gets, with the globals put back."
  (let ((developing gwl:*developing?*)
        (hosts gwl:*developing-allowed-hosts*)
        (origins gwl:*developing-allowed-origins*)
        (local "localhost:")
        (own-origin (format nil "http://localhost:~a" (gwl::server-port :server *http-server*)))
        (named "genworks.localhost:")
        (named-origin (format nil "http://genworks.localhost:~a" (gwl::server-port :server *http-server*)))
        (other-named-origin (format nil "http://evil.localhost:~a" (gwl::server-port :server *http-server*))))
    (unwind-protect
         (progn
           (setq gwl:*developing?* t
                 gwl:*developing-allowed-hosts* nil
                 gwl:*developing-allowed-origins* nil)
           (append
            (list :plain-localhost (developing-guard-probe `(("Host" . ,local)))
                  :ip-literal (developing-guard-probe '(("Host" . "127.0.0.1:")))
                  :ipv6-literal (developing-guard-probe '(("Host" . "[::1]:")))
                  :single-label (developing-guard-probe '(("Host" . "engine-ccl:")))
                  :foreign-host (developing-guard-probe '(("Host" . "attacker.example:")))
                  ;; names under localhost, any case, with or without a port
                  :under-localhost (developing-guard-probe `(("Host" . ,named)))
                  :under-localhost-case (developing-guard-probe '(("Host" . "Genworks.LOCALHOST:")))
                  :under-localhost-no-port (developing-guard-probe '(("Host" . "genworks.localhost")))
                  :localhost-prefix (developing-guard-probe '(("Host" . "localhost.attacker.example:")))
                  :under-localhost-own-origin (developing-guard-probe `(("Host" . ,named)
                                                                        ("Origin" . ,named-origin)
                                                                        ("Sec-Fetch-Site" . "same-origin")))
                  ;; a page on one name under localhost, at another's doors
                  :other-localhost-origin (developing-guard-probe `(("Host" . ,named)
                                                                    ("Origin" . ,other-named-origin)))
                  ;; behind a proxy that drops the port (Cyclops) or ends TLS:
                  ;; the browser's same-origin is taken, a bare Origin is not
                  :proxied-same-origin (developing-guard-probe
                                        '(("Host" . "genworks.localhost")
                                          ("Origin" . "http://genworks.localhost:19069")
                                          ("Sec-Fetch-Site" . "same-origin")))
                  :proxied-tls-same-origin (developing-guard-probe
                                            '(("Host" . "genworks.localhost")
                                              ("Origin" . "https://genworks.localhost:19443")
                                              ("Sec-Fetch-Site" . "same-origin")))
                  :proxied-bare-origin (developing-guard-probe
                                        '(("Host" . "genworks.localhost")
                                          ("Origin" . "http://genworks.localhost:19069")))
                  :null-origin-same-origin (developing-guard-probe
                                            `(("Host" . ,local) ("Origin" . "null")
                                              ("Sec-Fetch-Site" . "same-origin")))
                  ;; and its GET, which carries no Origin
                  :other-localhost-same-site (developing-guard-probe `(("Host" . ,named)
                                                                       ("Sec-Fetch-Site" . "same-site")))
                  :foreign-origin (developing-guard-probe `(("Host" . ,local)
                                                            ("Origin" . "http://attacker.example")))
                  :foreign-origin-post (developing-guard-probe `(("Host" . ,local)
                                                                 ("Origin" . "http://attacker.example"))
                                                               :method "POST")
                  :same-origin (developing-guard-probe `(("Host" . ,local)
                                                         ("Origin" . ,own-origin)
                                                         ("Sec-Fetch-Site" . "same-origin")))
                  :null-origin (developing-guard-probe `(("Host" . ,local) ("Origin" . "null")))
                  :cross-site (developing-guard-probe `(("Host" . ,local)
                                                        ("Sec-Fetch-Site" . "cross-site")))
                  :same-site (developing-guard-probe `(("Host" . ,local)
                                                       ("Sec-Fetch-Site" . "same-site")))
                  :refusal-text (nth-value 1 (developing-guard-probe
                                              '(("Host" . "attacker.example:")))))
            (progn
              (setq gwl:*developing-allowed-hosts* (list "dev.example.test" "*.apps.example.test")
                    gwl:*developing-allowed-origins* (list "http://localhost:3000"))
              (list :listed-host (developing-guard-probe '(("Host" . "dev.example.test:")))
                    :listed-wildcard (developing-guard-probe '(("Host" . "one.apps.example.test:")))
                    :wildcard-not-apex (developing-guard-probe '(("Host" . "apps.example.test:")))
                    :wildcard-not-suffix (developing-guard-probe '(("Host" . "evilapps.example.test:")))
                    :listed-origin (developing-guard-probe `(("Host" . ,local)
                                                             ("Origin" . "http://localhost:3000")
                                                             ("Sec-Fetch-Site" . "same-site")))))
            (progn
              (setq gwl:*developing?* nil
                    gwl:*developing-allowed-hosts* nil
                    gwl:*developing-allowed-origins* nil)
              (list :foreign-host-off (developing-guard-probe '(("Host" . "attacker.example:")))
                    :foreign-origin-off (developing-guard-probe
                                         `(("Host" . ,local)
                                           ("Origin" . "http://attacker.example")
                                           ("Sec-Fetch-Site" . "cross-site")))))))
      (setq gwl:*developing?* developing
            gwl:*developing-allowed-hosts* hosts
            gwl:*developing-allowed-origins* origins))))

(define-object developing-guard (base-object)

  :computed-slots
  ((probes (developing-guard-probes))

   ;;
   ;; Keywords rather than T/NIL, so a failure names the case that broke.
   ;;
   (regression-test-data
    (let ((p (the probes)))
      (flet ((expect (key status expected)
               ;; EXPECTED when KEY's case got STATUS, else what it got
               (let ((got (getf p key)))
                 (cond ((eql got status) expected)
                       ((eql got 200) (intern (format nil "~a-ALLOWED" key) :keyword))
                       ((eql got 403) (intern (format nil "~a-REFUSED" key) :keyword))
                       (t got)))))
        (list (expect :plain-localhost 200 :plain-localhost-allowed)
              (expect :ip-literal 200 :ip-literal-allowed)
              (expect :ipv6-literal 200 :ipv6-literal-allowed)
              (expect :single-label 200 :single-label-allowed)
              (expect :foreign-host 403 :foreign-host-refused)
              (expect :under-localhost 200 :under-localhost-allowed)
              (expect :under-localhost-case 200 :under-localhost-case-allowed)
              (expect :under-localhost-no-port 200 :under-localhost-no-port-allowed)
              (expect :localhost-prefix 403 :localhost-prefix-refused)
              (expect :under-localhost-own-origin 200 :under-localhost-own-origin-allowed)
              (expect :other-localhost-origin 403 :other-localhost-origin-refused)
              (expect :other-localhost-same-site 403 :other-localhost-same-site-refused)
              (expect :proxied-same-origin 200 :proxied-same-origin-allowed)
              (expect :proxied-tls-same-origin 200 :proxied-tls-same-origin-allowed)
              (expect :proxied-bare-origin 403 :proxied-bare-origin-refused)
              (expect :null-origin-same-origin 403 :null-origin-same-origin-refused)
              (expect :foreign-origin 403 :foreign-origin-refused)
              (expect :foreign-origin-post 403 :foreign-origin-post-refused)
              (expect :same-origin 200 :same-origin-allowed)
              (expect :null-origin 403 :null-origin-refused)
              (expect :cross-site 403 :cross-site-refused)
              (expect :same-site 403 :same-site-refused)
              (let ((text (getf p :refusal-text)))
                (if (and (stringp text) (search "*developing-allowed-hosts*" text))
                    :refusal-names-parameter
                    :refusal-text-wrong))
              (expect :listed-host 200 :listed-host-allowed)
              (expect :listed-wildcard 200 :listed-wildcard-allowed)
              (expect :wildcard-not-apex 403 :wildcard-not-apex-refused)
              (expect :wildcard-not-suffix 403 :wildcard-not-suffix-refused)
              (expect :listed-origin 200 :listed-origin-allowed)
              (expect :foreign-host-off 200 :foreign-host-off-unchanged)
              (expect :foreign-origin-off 200 :foreign-origin-off-unchanged)))))))

(register-test-definition 'developing-guard)
