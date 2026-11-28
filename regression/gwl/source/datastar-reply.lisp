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
;; An action can answer the request that sent it (gwl:sheet-reply!): what
;; it replies goes in the answer to that /gdlAction call and to no stream
;; of the page, while what it sends (gwl:sheet-send!) goes to every open
;; stream as before.  A page with one action of each kind, asked through
;; the real door on this suite's own server; an open stream is stood in
;; for by a subscriber on the page's channel, whose events the test reads.
;;

(define-object datastar-reply-page (datastar-mixin base-html-page)
  :input-slots ((datastar-actions (list :shout :whisper)))
  :functions ((shout (signals) (declare (ignore signals))
                     (sheet-send! self (datastar-script-event "window.heard='shout'")))
              (whisper (signals) (declare (ignore signals))
                       (sheet-reply! self (datastar-script-event "window.heard='whisper'")))))

(defun datastar-reply-ask (fn iid)
  "The body and status of a /gdlAction call of FN on the page IID."
  (multiple-value-bind (body status)
      (net.aserve.client:do-http-request
       (format nil "http://127.0.0.1:~a/regression-reply/gdlAction?iid=~a&fn=~a"
               (gwl::server-port :server *http-server*) iid fn)
       :method :post :content "{}" :content-type "application/json")
    (list (or body "") status)))

(defun datastar-reply-cases ()
  (let* ((iid "reply-1")
         (page (make-object 'datastar-reply-page :instance-id iid))
         (subscriber (list nil))
         (*error-output* (make-broadcast-stream)))
    (setf (gethash (make-keyword-sensitive iid) *instance-hash-table*) (list page))
    (net.aserve:publish :path "/regression-reply/gdlAction" :server *http-server* :function 'gwl::gdl-action)
    (unwind-protect
         (let ((channel (gwl::sheet-channel page)))
           ;; a stream open on the page
           (push subscriber (gwl::sheet-channel-subscribers channel))
           (let* ((whispered (datastar-reply-ask "whisper" iid))
                  (whisper-on-stream (and (search "whisper" (format nil "~{~a~}" (car subscriber))) t))
                  (shouted (datastar-reply-ask "shout" iid))
                  (shout-on-stream (and (search "shout" (format nil "~{~a~}" (car subscriber))) t)))
             ;; no stream open
             (setf (gwl::sheet-channel-subscribers channel) nil)
             (let ((alone (datastar-reply-ask "whisper" iid)))
               (list :stream-open-whisper-answered (second whispered)
                     :stream-open-whisper-in-answer (and (search "window.heard='whisper'" (first whispered)) t)
                     :stream-open-whisper-on-stream whisper-on-stream
                     :stream-open-shout-answered (second shouted)
                     :stream-open-shout-on-stream shout-on-stream
                     :no-stream-whisper-answered (second alone)
                     :no-stream-whisper-in-answer (and (search "window.heard='whisper'" (first alone)) t)
                     :outside-an-action (sheet-reply! page (datastar-script-event "nothing"))))))
      (net.aserve:publish :path "/regression-reply/gdlAction" :server *http-server* :remove t)
      (gwl::clear-instance (make-keyword-sensitive iid)))))

(define-object datastar-reply (base-object)
  :computed-slots
  ((regression-test-data (datastar-reply-cases))))

(register-test-definition 'datastar-reply)
