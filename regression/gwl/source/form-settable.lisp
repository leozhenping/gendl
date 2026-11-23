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
;; A form posted to /answer sets the slots of its page that the page
;; declares :settable, each named by a field, and no others
;; (gwl::form-settable-key).  A plain input slot is not one, though
;; set-slot! itself takes any input: what a page is configured with is
;; not a form's to set.  The test mints a page at an address of its own,
;; as a visitor would, and sends one form naming five slots:
;;
;;   plain      an input slot, not declared :settable        stays
;;   offered    an input slot declared :settable             is set
;;   declared   a computed slot declared :settable           is set
;;   fixed      a computed slot                              stays
;;   narrowed   :settable in the page's parent type, a plain
;;              input in the page's own                      stays
;;

(define-object form-settable-parent (base-html-page)
  :input-slots ((narrowed "before" :settable)))

(define-object form-settable-page (form-settable-parent)
  :input-slots ((plain "before")
                (offered "before" :settable)
                (narrowed "before"))
  :computed-slots ((declared "before" :settable)
                   (fixed "before")
                   (body (with-cl-who-string () (:p "form-settable")))))

(defparameter *form-settable-address* "/regression-form-settable")

(defun form-settable-url (path)
  (format nil "http://127.0.0.1:~a~a" (gwl::server-port :server *http-server*) path))

(defun form-settable-pages (type)
  "The session roots of TYPE there are now."
  (let (pages)
    (gwl:with-session-registries
      (maphash #'(lambda (key entry)
                   (declare (ignore key))
                   (when (typep (first entry) type) (push (first entry) pages)))
               gwl:*instance-hash-table*))
    pages))

(defun form-settable-mint (address type)
  "A page of TYPE minted by asking for ADDRESS, as a visitor's browser
does; NIL when the request made none."
  (let ((before (form-settable-pages type)))
    (ignore-errors
     (net.aserve.client:do-http-request (form-settable-url address) :redirect nil))
    (first (set-difference (form-settable-pages type) before))))

(defun form-settable-field-name (slot)
  "The name a form field for SLOT, a keyword, goes under in a query: the
slot's name as the image spells it, a question mark escaped."
  (glisp:replace-regexp (symbol-name slot) "\\?" "%3F"))

(defun form-settable-post (page fields)
  "Status of a form sent to /answer for PAGE: FIELDS is a list of slot
keyword and value, each sent under the slot's name as the image spells
it.  :signaled if the request signals."
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (form-settable-url
                        (format nil "/answer?iid=~a~{&~a=~a~}"
                                (the-object page instance-id)
                                (mapcar #'(lambda (item)
                                            (if (keywordp item)
                                                (form-settable-field-name item)
                                                item))
                                        fields)))
                     :redirect nil))
    (error () :signaled)))

(defun form-settable-cases ()
  (let ((gdl::*notify-cons* nil)
        (*error-output* (make-broadcast-stream)))
    (gwl:publish-gwl-app *form-settable-address* 'form-settable-page)
    (let ((page (form-settable-mint *form-settable-address* 'form-settable-page)))
      (if (null page)
          (list :minted nil)
          (unwind-protect
               (let ((status (form-settable-post page '(:plain "after" :offered "after"
                                                        :declared "after" :fixed "after"
                                                        :narrowed "after"))))
                 (list :minted t
                       :answered (and (member status '(200 302)) t)
                       :plain (the-object page plain)
                       :offered (the-object page offered)
                       :declared (the-object page declared)
                       :fixed (the-object page fixed)
                       :narrowed (the-object page narrowed)))
            (ignore-errors (gwl::clear-instance (the-object page instance-id))))))))

(define-object form-settable (base-object)
  :computed-slots
  ((regression-test-data (form-settable-cases))))

(register-test-definition 'form-settable)
