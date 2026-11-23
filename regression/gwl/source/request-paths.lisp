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
;; A request names objects of its session's tree by root path: /answer's
;; requestor, the fields of a posted form, gdlAjax's bashee, respondent
;; and arguments, the dgdl doors.  Until 2026-11-20 every step of such a
;; path was sent as a message, so a path could name any message of any
;; object, functions included, and have it run.  Since then a path from a
;; request may only step to children (gwl::follow-request-path): an
;; :objects or :hidden-objects child, or a sequence member with its
;; index.  Anything else is refused, and /answer and gdlAjax answer 403.
;;
;; The test sends a path whose step is a function that marks a variable
;; when it runs, through each entry, and reports whether it ran and what
;; was answered; and checks that paths to children still find them.
;;

(defvar *request-paths-hit* nil)

(define-object request-paths-leaf (base-html-sheet))

(define-object request-paths-kid (base-html-sheet)
  :input-slots ((note 0 :settable))
  :objects ((leaf :type 'request-paths-leaf))
  :functions ((probe-hit! () (setq *request-paths-hit* t) self)))

(define-object request-paths-page (base-html-page)
  :objects ((kid :type 'request-paths-kid)
            (kids :type 'request-paths-kid
                  :sequence (:size 3)))
  :hidden-objects ((hidden :type 'request-paths-kid))
  :functions ((probe-hit! () (setq *request-paths-hit* t) self)))

(defun request-paths-refusal-p (condition)
  ;; looked up when the test runs, so that the test also runs, and
  ;; fails, on a Gendl from before follow-request-path
  (let ((class (find-class (find-symbol (string '#:request-path-refused) :gwl) nil)))
    (and class (typep condition class))))

(defun request-paths-try (function)
  "Plist entry values: whether the probe ran, and what FUNCTION gave:
:refused when it signalled gwl::request-path-refused, :error for any
other error, else its value."
  (setq *request-paths-hit* nil)
  (let ((outcome (handler-case (funcall function)
                   (serious-condition (condition)
                     (if (request-paths-refusal-p condition) :refused :error)))))
    (list (if *request-paths-hit* :ran :not-run) outcome)))

(defun request-paths-finds (path object root)
  "T when follow-request-path finds OBJECT at PATH from ROOT, :error when
it signals."
  (handler-case (eq (gwl::follow-request-path root path) object)
    (serious-condition () :error)))

(defun request-paths-answer-status (id requestor)
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (format nil "http://127.0.0.1:~a/answer?iid=~a&requestor=~a"
                               (gwl::server-port :server *http-server*)
                               id (net.aserve:uriencode-string requestor))))
    (error () :signaled)))

(defun request-paths-cases ()
  (let* ((gdl::*notify-cons* nil)
         (id "REQUESTPATHSTEST")
         (page (make-object 'request-paths-page :instance-id id))
         (remote-id (gwl::make-keyword "REQUESTPATHSREMOTE")))
    (gwl::register-instance! (gwl:instance-key id) (list page nil))
    (gwl::store-remote-root! remote-id page)
    (unwind-protect
         (list
          ;; children are found
          :child (request-paths-finds '(:kid) (the-object page kid) page)
          :member (request-paths-finds '((:kids 2)) (the-object page (kids 2)) page)
          :hidden (request-paths-finds '(:hidden) (the-object page hidden) page)
          :below-member (request-paths-finds '(:leaf (:kids 1)) (the-object page (kids 1) leaf) page)
          :whole-path (request-paths-finds (the-object page (kids 1) leaf root-path)
                                           (the-object page (kids 1) leaf) page)
          ;; anything else is refused before it runs
          :function-step (request-paths-try (lambda () (gwl::follow-request-path page '(:probe-hit!))))
          :function-below-child (request-paths-try (lambda () (gwl::follow-request-path page '(:probe-hit! :kid))))
          :index-on-plain-child (request-paths-try (lambda () (gwl::follow-request-path page '((:kid 0)))))
          :ajax-bashee (request-paths-try
                        (lambda () (gwl::decode-from-ajax '(:|bashee| (:%rp% (:probe-hit!))) page)))
          :dgdl-send (request-paths-try
                      (lambda () (gwl::send-remote-message
                                  (list :remote-id remote-id :remote-root-path '(:probe-hit!)
                                        :message :note))))
          ;; through /answer: refused with 403, a child still answered
          :answer-function-status (progn (setq *request-paths-hit* nil)
                                         (request-paths-answer-status id "probe-hit!"))
          :answer-function-ran *request-paths-hit*
          :answer-child-refused (eql (request-paths-answer-status id "kid") 403))
      (gwl::drop-remote-root! remote-id)
      (ignore-errors (gwl::clear-instance id)))))

(define-object request-paths (base-object)
  :computed-slots
  ((regression-test-data (request-paths-cases))))

(register-test-definition 'request-paths)
