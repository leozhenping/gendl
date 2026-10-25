;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.lisp)

;;
;; One HTTP client call for every implementation.  On Allegro CL it is
;; Franz's own AllegroServe client; elsewhere Dexador when the program
;; has loaded it, and otherwise the AllegroServe client that zaserve
;; carries, which every Gendl image has.  Glisp depends on neither
;; library: their symbols are looked up when a request is made, by
;; names spelled through STRING so that they read the same in every
;; case mode.
;;

(defparameter *http-backend* nil
  "Keyword or NIL.  The client http-request uses: :aserve (Franz's
AllegroServe client on Allegro CL, zaserve's elsewhere) or :dexador.
NIL chooses for each request: :aserve on Allegro CL, otherwise
:dexador when Dexador is loaded and :aserve when it is not.")

(defun http-backend ()
  "Keyword.  The client the next http-request will use."
  (or *http-backend*
      #+allegro :aserve
      #-allegro (if (find-package :dexador) :dexador :aserve)))

(defun http-symbol (package name)
  (or (and (find-package package) (find-symbol (string name) package))
      (error "glisp:http-request needs ~a, which is not loaded." package)))

(defun http-header-alist (headers)
  "Response HEADERS as an alist of lower-case name strings and values,
from an AllegroServe alist (keyword or string names) or a Dexador hash
table."
  (etypecase headers
    (hash-table (let (alist)
                  (maphash #'(lambda (name value) (push (cons (string-downcase name) value) alist))
                           headers)
                  (nreverse alist)))
    (list (mapcar #'(lambda (header) (cons (string-downcase (string (car header))) (cdr header)))
                  headers))))

(defun http-request (url &key (method :get) headers content content-type basic-auth
                           (connect-timeout 10) (read-timeout 30) binary?)
  "Three values: the response body, the HTTP status code and the
response headers (an alist of lower-case name strings and values).
The body is a string decoded as UTF-8, or an octet vector when
BINARY? is non-NIL.  An error status (4xx, 5xx) is returned like any
other status, not signalled.  A failure to connect, a timeout or a
broken connection is signalled.

CONTENT is a string or octet vector sent as the request body with
CONTENT-TYPE, or an alist of name and value strings sent as a
form (application/x-www-form-urlencoded, UTF-8).  BASIC-AUTH is a
cons of user name and password.  The client is chosen by
*http-backend*.  On zaserve CONNECT-TIMEOUT and READ-TIMEOUT are one
limit, READ-TIMEOUT, as that client takes only one.

:arguments (url \"String\")
:&key ((method :get) \"Keyword\"
       (headers nil) \"Alist of name and value strings\"
       (content nil) \"String, octet vector or alist\"
       (content-type nil) \"String\"
       (basic-auth nil) \"Cons of strings\"
       (connect-timeout 10) \"Number, seconds\"
       (read-timeout 30) \"Number, seconds\"
       (binary? nil) \"Boolean\")"
  (ecase (http-backend)
    (:aserve (http-request-aserve url method headers content content-type basic-auth
                                  connect-timeout read-timeout binary?))
    (:dexador (http-request-dexador url method headers content content-type basic-auth
                                    connect-timeout read-timeout binary?))))

(defun http-request-aserve (url method headers content content-type basic-auth
                            connect-timeout read-timeout binary?)
  #-allegro (declare (ignore connect-timeout))
  #+allegro (unless (find-package :net.aserve.client) (require :aserve))
  (let ((form? (and content (listp content))))
    (multiple-value-bind (body status response-headers)
        (apply (http-symbol :net.aserve.client '#:do-http-request)
               url
               :method method
               :headers headers
               :content (if form?
                            (funcall (http-symbol :net.aserve '#:query-to-form-urlencoded)
                                     content :external-format :utf-8)
                            content)
               :content-type (if form? "application/x-www-form-urlencoded" content-type)
               :basic-authorization basic-auth
               ;; Bytes, decoded here: zaserve's client ignores
               ;; :external-format and reads text as Latin-1.
               :format :binary
               ;; :timeout bounds the wait for the response on both
               ;; clients; Franz's :read-timeout alone does not (Allegro
               ;; 11.0, 2026-10-25).  Only Franz's takes :connect-timeout.
               :timeout read-timeout
               #+allegro (list :connect-timeout connect-timeout)
               #-allegro nil)
      (values (if binary? body (http-utf-8-text body))
              status
              (http-header-alist response-headers)))))

(defun http-utf-8-text (octets)
  "OCTETS decoded as UTF-8; a malformed sequence becomes a replacement
character rather than an error."
  #+allegro (excl:octets-to-string octets :external-format :utf-8)
  #-allegro (babel:octets-to-string octets :encoding :utf-8 :errorp nil))

(defun http-request-dexador (url method headers content content-type basic-auth
                             connect-timeout read-timeout binary?)
  (handler-case
      (multiple-value-bind (body status response-headers)
          (funcall (http-symbol :dexador '#:request)
                   url
                   :method method
                   :headers (if content-type
                                (cons (cons "content-type" content-type) headers)
                                headers)
                   :content content
                   :basic-auth basic-auth
                   :connect-timeout connect-timeout
                   :read-timeout read-timeout
                   :force-binary binary?
                   :force-string (not binary?))
        (values body status (http-header-alist response-headers)))
    ;; Dexador signals an error status; here it is returned.
    (error (condition)
      (if (typep condition (http-symbol :dexador '#:http-request-failed))
          (values (funcall (http-symbol :dexador '#:response-body) condition)
                  (funcall (http-symbol :dexador '#:response-status) condition)
                  (http-header-alist (funcall (http-symbol :dexador '#:response-headers) condition)))
          (error condition)))))
