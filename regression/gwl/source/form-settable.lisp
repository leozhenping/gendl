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
;; as a visitor would, and sends one form naming six slots:
;;
;;   plain      an input slot, not declared :settable        stays
;;   offered    an input slot declared :settable             is set
;;   declared   a computed slot declared :settable           is set
;;   fixed      a computed slot                              stays
;;   narrowed   :settable in the page's parent type, a plain
;;              input in the page's own                      stays
;;   ajax-callable-functions
;;              a plain input every sheet has                stays
;;
;; A field's name is matched as the image spells its slots, so every
;; field goes twice, in upper and in lower case: the answers are then the
;; same on an image of either case.
;;
;; A page may name the slots its forms may set (form-settable-slots, a
;; list): a slot it declares :settable for its own code and leaves off the
;; list stays.
;;
;; A page may also take no forms at all (the root sheet's
;; respond-to-forms? nil): /answer then sets nothing and answers 404, and
;; a form the page writes with with-form-string does not send itself.
;;

(define-object form-settable-parent (base-html-page)
  :input-slots ((narrowed "before" :settable)))

(define-object form-settable-page (form-settable-parent)
  :input-slots ((plain "before")
                (offered "before" :settable)
                (narrowed "before"))
  :computed-slots ((declared "before" :settable)
                   (fixed "before")
                   ;; a form as with-form-string writes one for this page
                   (form-html (with-form-string () (:p "a form")))
                   (body (with-cl-who-string () (:p "form-settable")))))

(define-object form-settable-closed (form-settable-page)
  :input-slots ((respond-to-forms? nil)))

;; a page that names the one slot its forms may set
(define-object form-settable-listed (form-settable-page)
  :input-slots ((form-settable-slots (list :declared))))

(defparameter *form-settable-address* "/regression-form-settable")

(defparameter *form-settable-closed-address* "/regression-form-settable-closed")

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

(defun form-settable-field-names (slot)
  "The two names a form field for SLOT, a keyword, is sent under: the
slot's name in upper case and in lower, a question mark escaped."
  (let ((name (glisp:replace-regexp (symbol-name slot) "\\?" "%3F")))
    (list (string-upcase name) (string-downcase name))))

(defun form-settable-post (page fields)
  "Status of a form sent to /answer for PAGE: FIELDS is a list of slot
keyword and value, each sent under the slot's name in both cases.
:signaled if the request signals."
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (form-settable-url
                        (format nil "/answer?iid=~a~{&~a=~a~}"
                                (the-object page instance-id)
                                (mapcan #'(lambda (slot value)
                                            (mapcan #'(lambda (name) (list name value))
                                                    (form-settable-field-names slot)))
                                        (plist-keys fields) (plist-values fields))))
                     :redirect nil))
    (error () :signaled)))

(defun form-settable-closed-case ()
  "A page whose type takes no forms, sent a form naming a slot it
declares :settable: the status and the slot afterwards."
  (gwl:publish-gwl-app *form-settable-closed-address* 'form-settable-closed)
  (let ((page (form-settable-mint *form-settable-closed-address* 'form-settable-closed)))
    (if (null page)
        (list :not-minted)
        (unwind-protect
             (list (form-settable-post page '(:offered "after"))
                   (the-object page offered)
                   ;; and the form such a page writes does not send itself
                   (and (search "onsubmit" (the-object page form-html)) t))
          (ignore-errors (gwl::clear-instance (the-object page instance-id)))))))

(defparameter *form-settable-listed-address* "/regression-form-settable-listed")

(defun form-settable-listed-case ()
  "A page whose form-settable-slots names one of the two slots it
declares :settable, sent a form naming both: the two slots afterwards."
  (gwl:publish-gwl-app *form-settable-listed-address* 'form-settable-listed)
  (let ((page (form-settable-mint *form-settable-listed-address* 'form-settable-listed)))
    (if (null page)
        (list :not-minted)
        (unwind-protect
             (progn (form-settable-post page '(:offered "after" :declared "after"))
                    (list (the-object page offered) (the-object page declared)))
          (ignore-errors (gwl::clear-instance (the-object page instance-id)))))))

(defun form-settable-cases ()
  (let ((gdl::*notify-cons* nil)
        (*error-output* (make-broadcast-stream)))
    (gwl:publish-gwl-app *form-settable-address* 'form-settable-page)
    (let ((page (form-settable-mint *form-settable-address* 'form-settable-page)))
      (if (null page)
          (list :minted nil)
          (append
           (unwind-protect
                (let ((status (form-settable-post page '(:plain "after" :offered "after"
                                                         :declared "after" :fixed "after"
                                                         :narrowed "after"
                                                         :ajax-callable-functions "any"))))
                  (list :minted t
                        :answered (and (member status '(200 302)) t)
                        :plain (the-object page plain)
                        :offered (the-object page offered)
                        :declared (the-object page declared)
                        :fixed (the-object page fixed)
                        :narrowed (the-object page narrowed)
                        :ajax-callable-functions (the-object page ajax-callable-functions)
                        ;; a page that takes forms writes one that sends itself
                        :form-stops-itself (and (search "onsubmit" (the-object page form-html)) t)))
             (ignore-errors (gwl::clear-instance (the-object page instance-id))))
           (list :takes-no-forms (form-settable-closed-case)
                 ;; offered and declared, of which the page lists declared
                 :lists-its-slots (form-settable-listed-case)))))))

(define-object form-settable (base-object)
  :computed-slots
  ((regression-test-data (form-settable-cases))))

(register-test-definition 'form-settable)
