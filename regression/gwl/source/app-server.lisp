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
;; What gwl:run-app-server publishes (gwl/source/app-server.lisp), on a
;; server of the test's own, without running the server's loop, which
;; takes the process's server and ends the process.
;;
;; - With no static home (an image built without :static in its
;;   :support-folders), the static publishers find nothing to publish.
;;   Until 2026-12-13 they merged their folder with nil: SBCL signaled
;;   at start, and CCL published the process's working directory at
;;   /static/.
;; - A prefix an application publishes at "/" answers there.  The plain
;;   404 is the server's answer for a request no entity takes, not a
;;   prefix of its own; until 2026-12-13 it was also published as a
;;   prefix at "/", last, and replaced the application's.
;; - The health address answers 503 before the warm-up, its warmUp an
;;   empty JSON array, not null.
;;

(defun app-server-no-static-home ()
  "T when the static publishers' folder, asked with no static home, is
nil, with no error."
  (let ((gwl::*static-home* nil))
    (handler-case
        (handler-bind ((warning #'muffle-warning))
          (null (gwl::ensure-static-relative-pathname "")))
      (error () :signaled))))

(defun app-server-root-text (req ent)
  (net.aserve:with-http-response (req ent :content-type "text/plain")
    (net.aserve:with-http-body (req ent)
      (write-string "ROOT-OK" net.aserve::*html-stream*))))

(defun app-server-publish-probe (root-prefix?)
  "Plist: what a server published by gwl::app-server-publish answers at
an address nothing names, (status body), with an application prefix at
\"/\" when ROOT-PREFIX? is true; and at its health address, (status
warmUp-is-an-empty-array)."
  (let ((server nil)
        ;; aserve's default server, kept as it was if start should set it
        ;; (unbound in an image that has started none).
        (default (when (boundp 'net.aserve:*wserver*) (list 'net.aserve:*wserver*))))
    (progv default (mapcar #'symbol-value default)
     (unwind-protect
         (handler-case
             (let ((gwl::*publishers* nil))
               (setq server (net.aserve:start :host "127.0.0.1" :port 0 :server :new
                                              :listeners 2))
               (gwl::app-server-publish
                server (gwl::make-app-server-state :name "probe" :health-path "/_probe_health")
                :not-found? t
                :publish (when root-prefix?
                           (list #'(lambda (server)
                                     (net.aserve:publish-prefix :prefix "/" :server server
                                                                :function 'app-server-root-text)))))
               (flet ((ask (path)
                        (multiple-value-list
                         (net.aserve.client:do-http-request
                             (format nil "http://127.0.0.1:~a~a"
                                     (gwl::server-port :server server) path)
                           :timeout 10))))
                 (let ((other (ask "/some/address"))
                       (health (ask "/_probe_health")))
                   (list :other (list (second other) (first other))
                         :health (list (second health)
                                       (and (search "\"warmUp\":[]" (first health)) t))))))
           (error (condition) (list :signaled (princ-to-string condition))))
       (when server (ignore-errors (net.aserve:shutdown :server server)))))))

(defun app-server-publishing-data ()
  (let ((with-prefix (app-server-publish-probe t))
        (without (app-server-publish-probe nil)))
    (list :no-static-home-publishes-nothing (app-server-no-static-home)
          :application-root-prefix-kept (equal (getf with-prefix :other) '(200 "ROOT-OK"))
          :unpublished-address-plain-404 (equal (getf without :other) '(404 "Not found."))
          :health-before-warm-up (getf without :health))))

(define-object app-server-publishing (base-object)
  :computed-slots
  ((regression-test-data (app-server-publishing-data))))

(register-test-definition 'app-server-publishing)
