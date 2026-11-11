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
;; Sentinels for AllegroServe's own functions, after Gendl has loaded.
;;
;; Every package made by gwl:define-package uses :net.aserve,
;; :net.aserve.client, :net.uri and :net.html.generator, so a DEFUN in
;; such a package whose name happens to be one of their exports does
;; not define a new function: it silently replaces aserve's, for every
;; caller in the image.  That happened with BASE64-ENCODE (gendl
;; 05397a8e, 2026-11-04, fixed in b1209e24; see basic-authorization.lisp).
;;
;; Each sentinel calls one exported aserve function on a fixed input
;; and compares the answer with aserve's known one.  The functions
;; chosen are the general-purpose encoders and URI helpers, the names a
;; Gendl author is most likely to write for themselves.  The server and
;; request functions (publish, start, do-http-request ...) are
;; exercised end to end by hey-now and basic-authorization.  All inputs
;; are ASCII, so the answers do not depend on an image's default
;; external format.
;;
;; The data is one keyword per sentinel, <NAME>-OK, <NAME>-WRONG or
;; <NAME>-SIGNALED, so a failure names the function that changed.
;;

(defparameter *aserve-sentinels*
  (list
   (list :base64-encode
         (lambda () (net.aserve:base64-encode "foo:bar"))
         "Zm9vOmJhcg==")
   (list :base64-decode
         (lambda () (net.aserve:base64-decode "Zm9vOmJhcg=="))
         "foo:bar")
   (list :uriencode-string
         (lambda () (net.aserve:uriencode-string "a b&c=d/"))
         "a%20b%26c%3Dd%2F")
   (list :uridecode-string
         (lambda () (net.aserve:uridecode-string "a%20b%26c%3Dd"))
         "a b&c=d")
   (list :query-to-form-urlencoded
         (lambda () (net.aserve:query-to-form-urlencoded
                     (list (cons "a" "1") (cons "b" "x y&z"))))
         "a=1&b=x+y%26z")
   (list :form-urlencoded-to-query
         (lambda () (net.aserve:form-urlencoded-to-query "a=1&b=x+y%26z"))
         (list (cons "a" "1") (cons "b" "x y&z")))
   (list :parse-uri
         (lambda () (let ((uri (net.uri:parse-uri "http://example.com:8080/a/b?c=d")))
                      (list (net.uri:uri-scheme uri) (net.uri:uri-host uri)
                            (net.uri:uri-port uri) (net.uri:uri-path uri)
                            (net.uri:uri-query uri))))
         (list :http "example.com" 8080 "/a/b" "c=d"))
   (list :render-uri
         (lambda () (net.uri:render-uri
                     (net.uri:parse-uri "http://example.com:8080/a/b?c=d#e") nil))
         "http://example.com:8080/a/b?c=d#e")
   (list :merge-uris
         (lambda () (net.uri:render-uri
                     (net.uri:merge-uris "c/d" "http://example.com/a/b") nil))
         "http://example.com/a/c/d")))

(defun aserve-sentinel-result (name thunk expected)
  (let ((outcome (handler-case (if (equal (funcall thunk) expected) "OK" "WRONG")
                   (error () "SIGNALED"))))
    (intern (format nil "~a-~a" (symbol-name name) outcome) :keyword)))

(define-object aserve-functions-intact (base-object)

  :computed-slots
  ((regression-test-data
    (mapcar #'(lambda (sentinel) (apply #'aserve-sentinel-result sentinel))
            *aserve-sentinels*))))

(register-test-definition 'aserve-functions-intact)


;;
;; The general form of the same check.  gwl/source/package.lisp, the
;; first file of gwl, records every exported aserve function in
;; gwl::*aserve-functions-at-load* before any gwl code runs; this test
;; names each one whose definition is no longer that same function
;; object.  Adding a method to an aserve generic function leaves the
;; generic function itself in place, so only a replacement shows.
;;
;; A replacement Gendl makes on purpose goes on the list below, with the
;; reason.  The data is :NONE-REPLACED, or one <NAME>-REPLACED keyword
;; per function replaced, or :NO-SNAPSHOT for an image whose gwl
;; predates the snapshot.
;;

(defparameter *aserve-functions-replaced-on-purpose*
  (list
   ;; gwl/source/aserve-patches.lisp replaces the client's request
   ;; constructor on purpose (aserve's own, patched).
   'net.aserve.client:make-http-client-request))

(defun aserve-functions-replaced ()
  "The exported aserve functions whose definition is no longer the one
gwl recorded at its load, less those replaced on purpose."
  (let ((snapshot (symbol-value (find-symbol (string '#:*aserve-functions-at-load*) :gwl))))
    (remove-if #'(lambda (symbol) (member symbol *aserve-functions-replaced-on-purpose*))
               (mapcar #'car
                       (remove-if #'(lambda (entry)
                                      (and (fboundp (car entry))
                                           (eq (symbol-function (car entry)) (cdr entry))))
                                  snapshot)))))

(define-object aserve-functions-unreplaced (base-object)

  :computed-slots
  ((regression-test-data
    (let ((snapshot-symbol (find-symbol (string '#:*aserve-functions-at-load*) :gwl)))
      (cond ((not (and snapshot-symbol (boundp snapshot-symbol))) (list :no-snapshot))
            ((aserve-functions-replaced)
             (mapcar #'(lambda (symbol)
                         (intern (format nil "~a-REPLACED" (symbol-name symbol)) :keyword))
                     (aserve-functions-replaced)))
            (t (list :none-replaced)))))))

(register-test-definition 'aserve-functions-unreplaced)
