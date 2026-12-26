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
;; A root sheet says what gdlAjax may call on its tree
;; (ajax-callable-functions).  A page that works its list out can fail to:
;; the expression signals.  Such a page meant to name its calls, and what
;; it meant is not known, so no function is admitted on it.  A call that
;; names no function, which only sets form fields, passes as on any page.
;;
;; The test sends real gdlAjax requests to two pages of one definition,
;; one whose list reads and one whose list signals.  Four calls to each:
;; one the list names; one the page rendered with gdl-ajax-call and the
;; list does not name; a pane's call (set-slot! of viewport-dimensions),
;; which the list does not name either; and one naming no function.  Each
;; case reports the status, whether a function of the page ran and
;; whether the slot changed.
;;

(defvar *ajax-allowlist-unreadable-hit* nil)

(define-object ajax-allowlist-unreadable-page (base-ajax-sheet)
  :input-slots
  ((list-reads? t)
   (ajax-callable-functions (if (the list-reads?)
                                '(:listed-hit!)
                                (error "this page's list of calls cannot be worked out"))))
  :computed-slots
  ((viewport-dimensions :unset :settable)
   (main-sheet-body (with-cl-who-string ()
                      (:button :onclick (the (gdl-ajax-call :function-key :rendered-hit!))
                               "Rendered"))))
  :functions
  ((listed-hit! () (setq *ajax-allowlist-unreadable-hit* t) nil)
   (rendered-hit! () (setq *ajax-allowlist-unreadable-hit* t) nil)))

(defparameter *ajax-allowlist-unreadable-door* "/regression-ajax-allowlist-unreadable/gdlAjax")

(defun ajax-allowlist-unreadable-status (iid function arguments)
  "Status of a gdlAjax call of FUNCTION with ARGUMENTS on the root sheet
IID, as a page's own call sends it, or :signaled."
  (let ((query (format nil "args=~a&fields=~a"
                       (gwl::base64-encode-safe
                        (format nil "~s" (gwl::encode-for-ajax
                                          (list :|iid| iid
                                                :|bashee| (first (gethash (gwl:instance-key iid)
                                                                          gwl:*instance-hash-table*))
                                                :|function| function
                                                :|arguments| arguments))))
                       (gwl::base64-encode-safe "nil"))))
    (handler-case
        (nth-value 1 (net.aserve.client:do-http-request
                         (format nil "http://127.0.0.1:~a~a?~a"
                                 (gwl::server-port :server *http-server*)
                                 *ajax-allowlist-unreadable-door* query)))
      (error () :signaled))))

(defun ajax-allowlist-unreadable-try (page iid function arguments)
  "Plist entry value: the status, whether a function of the page ran, and
whether the page's viewport-dimensions changed."
  (setq *ajax-allowlist-unreadable-hit* nil)
  (let ((before (the-object page viewport-dimensions))
        (status (ajax-allowlist-unreadable-status iid function arguments)))
    (list status
          (if *ajax-allowlist-unreadable-hit* :ran :not-run)
          (if (eql before (the-object page viewport-dimensions)) :unchanged :changed))))

(defun ajax-allowlist-unreadable-page-cases (iid list-reads?)
  (let ((page (make-object 'ajax-allowlist-unreadable-page
                           :instance-id iid :list-reads? list-reads?)))
    (gwl::register-instance! (gwl:instance-key iid) (list page nil))
    (unwind-protect
         (progn
           ;; the page is written out once, as a visit would write it,
           ;; so that the call it renders is one it has rendered
           (the-object page main-sheet-body)
           (list :listed-call (ajax-allowlist-unreadable-try page iid :listed-hit! nil)
                 :rendered-call (ajax-allowlist-unreadable-try page iid :rendered-hit! nil)
                 :pane-call (ajax-allowlist-unreadable-try page iid :set-slot!
                                                           '(:viewport-dimensions 7))
                 :no-function (ajax-allowlist-unreadable-try page iid nil nil)))
      (ignore-errors (gwl::clear-instance iid)))))

(defun ajax-allowlist-unreadable-cases ()
  (let ((gdl::*notify-cons* nil))
    (net.aserve:publish :path *ajax-allowlist-unreadable-door* :server *http-server*
                        :function #'gwl::gdlAjax)
    (unwind-protect
         (list :list-reads (ajax-allowlist-unreadable-page-cases "AJAXALLOWLISTREADS" t)
               :list-signals (ajax-allowlist-unreadable-page-cases "AJAXALLOWLISTSIGNALS" nil))
      (net.aserve:publish :path *ajax-allowlist-unreadable-door* :server *http-server* :remove t))))

(define-object ajax-allowlist-unreadable (base-object)
  :computed-slots
  ((regression-test-data (ajax-allowlist-unreadable-cases))))

(register-test-definition 'ajax-allowlist-unreadable)
