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
;; /answer finds the session a form belongs to by the id the form
;; carries.  A form that carries none, or one no session answers to, has
;; nothing to be answered for.  Until 2026-11-20 gwl went on regardless
;; and asked NIL for the page's fields: the worker signalled "no
;; applicable method ... POSSIBLE-NILS ... (NIL)" and the client's
;; connection was closed with nothing sent.  It is now answered as a
;; failed request, 404.
;;
;; The test posts a multipart form with no id, and asks /answer with an
;; id no session has, and reports the status of each.  A request that
;; signals is reported as :signaled (answer-body-limit-post).
;;

(defun answer-no-session-probes ()
  "Plist: the status /answer gives a multipart form that carries no
session id, and the status it gives a query naming a session that does
not exist."
  (list :form-without-id
        (answer-body-limit-post (answer-body-limit-body "a" nil 10))
        :unknown-id
        (handler-case
            (nth-value 1 (net.aserve.client:do-http-request
                             (format nil "http://127.0.0.1:~a/answer?iid=NOSUCHSESSION&requestor=nil"
                                     (gwl::server-port :server *http-server*))))
          (error () :signaled))))

(define-object answer-no-session (base-object)
  :computed-slots
  ((regression-test-data (answer-no-session-probes))))

(register-test-definition 'answer-no-session)
