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
;; gwl turns two things a request carries into a root path with the Lisp
;; reader: the "requestor" argument of /answer
;; (gwl::query-arg-to-root-path) and the components of a page address
;; (gwl::compute-root-path).  Both are read with read-safe-string, which
;; has the reader refuse #. instead of evaluating what follows it.
;;
;; The test hands each a text that would set a variable of its own if it
;; were evaluated, directly and through /answer over HTTP, and reports
;; what became of the variable; and it checks that an ordinary root path
;; still reads as it did.
;;

(defvar *wire-readers-probe* :untouched)

(defparameter *wire-readers-text*
  "#.(setq gwl-lift-tests::*wire-readers-probe* :evaluated)")

;; The two steps of the ordinary root path below, as a page whose tree
;; has those children has them: a step is looked up among the keywords the
;; image has, and one it has not names no child.
(defparameter *wire-readers-steps* (list :kids :hub))

(defun wire-readers-try (function)
  "What became of the probe variable when FUNCTION was called: :untouched
or :evaluated."
  (setq *wire-readers-probe* :untouched)
  (ignore-errors (funcall function))
  *wire-readers-probe*)

(defun wire-readers-cases ()
  "Plist: the probe variable after each of the three ways in; the status
of a request made after one whose requestor cannot be read; and the two
readers' answers for an ordinary root path."
  (list :requestor
        (wire-readers-try
         #'(lambda () (gwl::query-arg-to-root-path nil "requestor" *wire-readers-text*)))
        :address-component
        (wire-readers-try
         #'(lambda () (gwl::compute-root-path (list *wire-readers-text*))))
        :answer-over-http
        (wire-readers-try
         #'(lambda ()
             (net.aserve.client:do-http-request
                 (format nil "http://127.0.0.1:~a/answer?iid=NOSUCHSESSION&requestor=~a"
                         (gwl::server-port :server *http-server*)
                         (net.aserve:uriencode-string *wire-readers-text*)))
             ;; the worker may still be at it when the client is told
             (sleep 1)))
        ;; text the reader cannot read must not cost the server its
        ;; worker: the request after it is still answered
        :request-after-unreadable-requestor
        (progn
          (ignore-errors
           (net.aserve.client:do-http-request
               (format nil "http://127.0.0.1:~a/answer?iid=NOSUCHSESSION&requestor=~a"
                       (gwl::server-port :server *http-server*)
                       (net.aserve:uriencode-string "kids((3"))))
          (sleep 1)
          (handler-case
              (nth-value 1 (net.aserve.client:do-http-request
                               (format nil "http://127.0.0.1:~a/wire-readers-no-such-page"
                                       (gwl::server-port :server *http-server*))))
            (error () :signaled)))
        :requestor-root-path
        (gwl::query-arg-to-root-path nil "requestor" "kids(3)+hub")
        :address-root-path
        (gwl::compute-root-path (list "3" "kids" "hub"))))

(define-object wire-readers (base-object)
  :computed-slots
  ((regression-test-data (wire-readers-cases))))

(register-test-definition 'wire-readers)
