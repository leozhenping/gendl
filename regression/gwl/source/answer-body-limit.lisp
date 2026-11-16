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
;; /answer, published on every GWL server, reads a multipart body when a
;; request carries no query: a data part into memory, a file part onto
;; disk under the client's own file name, before it looks at any session.
;; AllegroServe holds a body to net.aserve::*max-request-body-bytes*, but
;; its multipart reader does not ask, so until gwl's
;; multipart-body-admissible? the limit did not reach /answer at all.
;;
;; This test sets the limit to *answer-body-limit-test-bytes* for its own
;; requests, puts back what was there, and checks that a data part and a
;; file part over it are answered 413 with nothing written, that the same
;; body on a GET is refused too, and that a file under it still lands.  A
;; request that signals is reported as such rather than raising.
;;

(defparameter *answer-body-limit-test-bytes* 4096)

(defparameter *answer-body-limit-boundary* "regressionanswerboundary")

(defun answer-body-limit-body (name filename size)
  "A multipart body of one part: field NAME, a file part when FILENAME is
given, SIZE bytes of content."
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    (concatenate 'string
                 "--" *answer-body-limit-boundary* crlf
                 (format nil "Content-Disposition: form-data; name=\"~a\"~@[; filename=\"~a\"~]"
                         name filename)
                 crlf
                 (if filename (concatenate 'string "Content-Type: application/octet-stream" crlf) "")
                 crlf
                 (make-string size :initial-element #\a)
                 crlf "--" *answer-body-limit-boundary* "--" crlf)))

(defun answer-body-limit-post (body &key (method :post))
  "The status /answer gives BODY, or :signaled."
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (format nil "http://127.0.0.1:~a/answer"
                               (gwl::server-port :server *http-server*))
                     :method method
                     :content body
                     :content-type (format nil "multipart/form-data; boundary=~a"
                                           *answer-body-limit-boundary*)))
    (error () :signaled)))

(defun answer-body-limit-file (filename)
  (merge-pathnames filename (glisp:temporary-folder)))

(defun answer-body-limit-probes ()
  "Run the four requests under the test's limit; answer a plist of what
each got and whether the over-limit file reached the disk."
  (let ((over (* 2 *answer-body-limit-test-bytes*))
        (under (floor *answer-body-limit-test-bytes* 4))
        (over-file (format nil "answer-body-limit-over-~36r.bin" (random (expt 36 8) (make-random-state t))))
        (under-file (format nil "answer-body-limit-under-~36r.bin" (random (expt 36 8) (make-random-state t))))
        (bound? (boundp 'net.aserve::*max-request-body-bytes*))
        (old nil))
    (when bound? (setq old (symbol-value 'net.aserve::*max-request-body-bytes*)))
    (unwind-protect
         (progn
           (setf (symbol-value 'net.aserve::*max-request-body-bytes*) *answer-body-limit-test-bytes*)
           (list :data-over (answer-body-limit-post (answer-body-limit-body "a" nil over))
                 :file-over (answer-body-limit-post (answer-body-limit-body "a" over-file over))
                 :over-written? (and (probe-file (answer-body-limit-file over-file)) t)
                 :get-over (answer-body-limit-post (answer-body-limit-body "a" nil over) :method :get)
                 :file-under (answer-body-limit-post (answer-body-limit-body "a" under-file under))
                 :under-written? (and (probe-file (answer-body-limit-file under-file)) t)))
      (if bound?
          (setf (symbol-value 'net.aserve::*max-request-body-bytes*) old)
          (makunbound 'net.aserve::*max-request-body-bytes*))
      (dolist (file (list over-file under-file))
        (let ((path (answer-body-limit-file file)))
          (when (probe-file path) (ignore-errors (delete-file path))))))))

(define-object answer-body-limit (base-object)

  :computed-slots
  ((probes (answer-body-limit-probes))

   ;;
   ;; Keywords rather than T/NIL, so a failure names the aspect that broke.
   ;;
   (regression-test-data
    (let ((p (the probes)))
      (list (if (eql (getf p :data-over) 413) :data-over-refused  :data-over-read)
            (if (eql (getf p :file-over) 413) :file-over-refused  :file-over-read)
            (if (getf p :over-written?)       :over-file-written  :nothing-written)
            (if (eql (getf p :get-over) 413)  :get-over-refused   :get-over-read)
            (if (getf p :under-written?)      :under-file-written :under-file-missing))))))

(register-test-definition 'answer-body-limit)
