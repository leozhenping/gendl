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
;; AllegroServe's client sends :basic-authorization credentials as
;;
;;   Authorization: Basic <base64 of "name:password">
;;
;; encoding them with NET.ASERVE:BASE64-ENCODE.  Every package made by
;; gwl:define-package uses :net.aserve, so a DEFUN of that name in any
;; such package replaces aserve's own function: gendl 05397a8e
;; (2026-11-04) defined an octet-taking BASE64-ENCODE in :sexp-agent,
;; and until b1209e24 renamed it every Basic-authorized request from a
;; Gendl image failed (a type error on CCL and SBCL, a segfault on
;; Allegro).  The other regression tests that fetch pages send no
;; credentials, so nothing noticed.
;;
;; This test publishes a page that answers what it received, fetches it
;; with credentials, and checks both ends: the header on the wire, and
;; the name and password aserve's server side decodes from it.  The
;; credentials are the example of RFC 7617 section 2, whose header is
;; known.  A request that signals is reported as such rather than
;; raising, so a failure names the step that broke.
;;
;; The companion test aserve-functions-intact checks aserve's encoding
;; functions directly.
;;

(defparameter *basic-authorization-credentials* (cons "Aladdin" "open sesame"))

(defparameter *basic-authorization-expected-header*
  "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ==")

(defparameter *basic-authorization-echo-path* "/regression-basic-authorization-echo")

(defun basic-authorization-echo (req ent)
  "Answer, as a readable list, the Authorization header REQ arrived with
and the name and password the server decodes from it."
  (multiple-value-bind (name password) (net.aserve:get-basic-authorization req)
    (net.aserve:with-http-response (req ent :content-type "text/plain")
      (net.aserve:with-http-body (req ent)
        (let ((*print-readably* nil))
          (format net.html.generator:*html-stream* "~s"
                  (list (net.aserve:header-slot-value req :authorization)
                        name password)))))))

(define-object basic-authorization (base-object)

  :computed-slots
  ((response (the (fetch-echo)))

   (request-answered? (eql (first (the response)) :answered))

   (status-ok? (and (the request-answered?) (eql (third (the response)) 200)))

   (echo (when (the status-ok?)
           (ignore-errors
            (let ((*read-eval* nil))
              (read-from-string (second (the response)))))))

   (header-ok? (and (consp (the echo))
                    (equal (first (the echo)) *basic-authorization-expected-header*)))

   (server-decoded-ok? (and (consp (the echo))
                            (equal (second (the echo)) (car *basic-authorization-credentials*))
                            (equal (third (the echo)) (cdr *basic-authorization-credentials*))))

   ;;
   ;; Keywords rather than T/NIL, so a failure names the aspect that broke.
   ;;
   (regression-test-data
    (list (if (the request-answered?)  :request-answered    :request-signaled)
          (if (the status-ok?)         :status-200          :status-not-200)
          (if (the header-ok?)         :header-basic-ok     :header-wrong)
          (if (the server-decoded-ok?) :server-decoded-ok   :server-decoded-wrong))))

  :functions
  ((fetch-echo
    ()
    (handler-case
        (multiple-value-bind (body status)
            (net.aserve.client:do-http-request
                (format nil "http://127.0.0.1:~a~a"
                        (gwl::server-port :server *http-server*)
                        *basic-authorization-echo-path*)
              :basic-authorization *basic-authorization-credentials*)
          (list :answered body status))
      (error (condition)
        (list :signaled (princ-to-string condition)))))))

(with-all-servers (server)
  (net.aserve:publish :path *basic-authorization-echo-path*
                      :server server
                      :content-type "text/plain"
                      :function 'basic-authorization-echo))

(register-test-definition 'basic-authorization)
