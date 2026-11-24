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
;; A name in text sent with a request is looked up among the symbols the
;; image has; none is made (gwl::parse-request-data, gwl::request-key,
;; gwl::request-instance-key, gwl::request-keyword).  The test has two
;; halves.
;;
;; What reads: the forms pages send and people type give the values they
;; always gave, the names in them being ones the image has; a name it has
;; never seen is refused where it stands for a value, is a symbol of no
;; package where it stands for a key or a step of a path, and is made only
;; under gwl:*request-new-symbols-limit*.
;;
;; What is kept: each door is sent a few hundred requests whose names no
;; image has seen -- session ids, query and field names, names in args,
;; steps of a path, a type's name -- and the symbols of the image are
;; counted before and after.  The count does not move.
;;

(defvar *request-names-serial* 0)

(defun request-names-fresh (tag n)
  "A name no image has seen: TAG, this run's stamp and N."
  (format nil "ZQ~a~36r~36r~36r" tag (get-universal-time) *request-names-serial* (+ n 1)))

(defun request-names-symbol-count ()
  (let ((count 0))
    (do-all-symbols (symbol) (declare (ignorable symbol)) (incf count))
    count))

(defun request-names-read (text &key (unknown :refuse) (package *package*))
  "What gwl::read-request-data makes of TEXT, or :refused."
  (handler-case (let ((gwl::*request-unknown-names* unknown)
                      (*package* package))
                  (gwl::read-request-data text))
    (error () :refused)))

(defun request-names-get (path-and-query &key (method :get) content)
  "Status of a request, or :signaled."
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (format nil "http://127.0.0.1:~a~a"
                               (gwl::server-port :server *http-server*) path-and-query)
                     :method method :redirect nil
                     :content content
                     :content-type (when content "application/json")))
    (error () :signaled)))

(defun request-names-ajax (args fields &optional (more ""))
  (request-names-get (format nil "/gdlAjax?args=~a&fields=~a~a"
                             (gwl::base64-encode-safe args)
                             (gwl::base64-encode-safe fields)
                             more)))

(defun request-names-growth (count function)
  "How many symbols the image gained while FUNCTION, of a number, was
called for each number below COUNT; and the status its last call
answered."
  ;; once beforehand, so that what a first request of its kind makes for
  ;; good (the names of its reply's headers, say) is not counted
  (funcall function -1)
  (let ((before (request-names-symbol-count))
        (status nil))
    (dotimes (n count)
      (setq status (funcall function n)))
    (list (- (request-names-symbol-count) before) status)))

(defun request-names-reading ()
  (let ((fresh (request-names-fresh "READ" 0)))
    (list
     ;; names the image has: read as ever
     :known (equal (request-names-read "(list :plist nil t (quote list) \"a b\" 1.5 -3/4)")
                   '(list :plist nil t 'list "a b" 1.5d0 -3/4))
     :numbers (equalp (request-names-read "(1. +.5 1/2 -3e2 1e5 7)")
                      '(1 0.5d0 1/2 -300d0 1d5 7))
     :dotted (equal (request-names-read "((:plist . 1) (t . nil))") '((:plist . 1) (t)))
     :vector (equalp (request-names-read "#(1 (2 3) \"x\")") #(1 (2 3) "x"))
     :escapes (equal (request-names-read "(\"a \\\"b\\\"\" :|iid|)")
                     (list "a \"b\"" :|iid|))
     :qualified (list (eq (request-names-read "gwl:*developing?*") 'gwl:*developing?*)
                      (eq (request-names-read "gwl::read-request-data") 'gwl::read-request-data)
                      ;; one colon reaches exported names only
                      (request-names-read "gwl:read-request-data")
                      (request-names-read "no-such-package-zq:x"))
     ;; a name the image has never seen
     :unknown-as-value (request-names-read (format nil "(:plist ~a)" fresh))
     :unknown-keyword-as-value (request-names-read (format nil ":~a" fresh))
     :unknown-as-key (let ((read (request-names-read (format nil "(:~a 1 :~a 2)" fresh fresh)
                                                     :unknown :uninterned)))
                       (and (consp read)
                            (list (symbolp (first read))
                                  (null (symbol-package (first read)))
                                  (eq (first read) (third read))
                                  (and (find-symbol fresh :keyword) t))))
     ;; under a limit of one: the first is made, the second refused
     :under-a-limit (let ((gwl::*request-new-symbols-limit* 1)
                          (gwl::*request-new-symbols* 0)
                          (*error-output* (make-broadcast-stream))
                          (one (request-names-fresh "LIMIT" 1))
                          (two (request-names-fresh "LIMIT" 2)))
                      (let ((first (request-names-read (format nil ":~a" one)))
                            (second (request-names-read (format nil ":~a" two))))
                        (prog1 (list (keywordp first) second)
                          (when (keywordp first) (unintern first :keyword)))))
     ;; what the Lisp reader would have run or built is still not taken
     :sharp-dot (request-names-read "#.(list 1)")
     :backquote (request-names-read "`(a ,b)")
     ;; a typed keyword in a form control: the image's own, or the field's error
     :control (let ((control (make-object 'text-form-control :domain :keyword :default :plist)))
                (list (getf (the-object control (validate-type ":plist")) :typed-value)
                      (let ((result (the-object control (validate-type fresh))))
                        (list (getf result :typed-value)
                              (and (getf result :error) t))))))))

(defun request-names-keeping ()
  (let ((count 200))
    (incf *request-names-serial*)
    (flet ((fresh (tag n) (request-names-fresh tag n)))
      (list
       :ajax-session-id
       (request-names-growth
        count #'(lambda (n) (request-names-ajax (format nil "(:|iid| ~s)" (fresh "IID" n)) "nil")))
       :ajax-args-name
       (request-names-growth
        count #'(lambda (n) (request-names-ajax
                             (format nil "(:|iid| \"NOSUCHSESSION\" :|arguments| (:~a 1 ~a))"
                                     (fresh "ARG" n) (fresh "ARGB" n))
                             "nil")))
       :ajax-field-name
       (request-names-growth
        count #'(lambda (n) (request-names-ajax "(:|iid| \"NOSUCHSESSION\")"
                                                (format nil "(:|~a| \"eA\")" (fresh "FLD" n)))))
       :ajax-query-name
       (request-names-growth
        count #'(lambda (n) (request-names-ajax "(:|iid| \"NOSUCHSESSION\")" "nil"
                                                (format nil "&~a=1" (fresh "QRY" n)))))
       :answer
       (request-names-growth
        count #'(lambda (n) (request-names-get
                             (format nil "/answer?iid=~a&requestor=~a&~a=1"
                                     (fresh "AIID" n) (fresh "STEP" n) (fresh "ANAME" n)))))
       :make
       (request-names-growth
        count #'(lambda (n) (request-names-get (format nil "/make?object=~a" (fresh "TYPE" n)))))
       :stream-and-action
       (request-names-growth
        count #'(lambda (n)
                  (request-names-get (format nil "/gdlAction?iid=~a&fn=~a" (fresh "SIID" n) (fresh "FN" n))
                                     :method :post :content "{}")))))))

(defun request-names-cases ()
  (let ((*error-output* (make-broadcast-stream))
        (*standard-output* (make-broadcast-stream)))
    (append (request-names-reading) (request-names-keeping))))

(define-object request-names (base-object)
  :computed-slots
  ((regression-test-data (request-names-cases))))

(register-test-definition 'request-names)
