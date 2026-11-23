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
;; Text that comes with a request is read with gwl::read-request-data:
;; lists, strings, numbers, symbols and vectors of those, nested no deeper
;; than gwl::*request-data-max-depth*, and none of the reader's # syntax
;; but a vector.  What it does not take is signalled as an error, and
;; gdlAjax answers that with 400.
;;
;; The test reads a row of texts and reports, for each, whether it read
;; as expected or was refused; then sends gdlAjax calls through the door
;; and reports each one's status, :no-answer for one not answered within
;; ten seconds, and whether the server answers a plain call afterwards.
;;

(defparameter *request-text-door* "/regression-request-text/gdlAjax")

(defun request-text-read (text)
  "What gwl::read-request-data makes of TEXT, :refused when it signals
an error, :no-reader on a Gendl from before it."
  (let ((reader (find-symbol (string '#:read-request-data) :gwl)))
    (if (and reader (fboundp reader))
        (handler-case (funcall reader text)
          (error () :refused))
        :no-reader)))

(defun request-text-nested (depth)
  (concatenate 'string
               (make-string depth :initial-element #\()
               (make-string depth :initial-element #\))))

(defun request-text-call (args &optional (fields "nil"))
  "Status of a gdlAjax call whose args and fields are these texts,
:no-answer when none came within ten seconds, :signaled when the
connection gave nothing."
  (let ((result :no-answer)
        (url (format nil "http://127.0.0.1:~a~a"
                     (gwl::server-port :server *http-server*) *request-text-door*))
        (body (format nil "args=~a&fields=~a"
                      (gwl::base64-encode-safe args) (gwl::base64-encode-safe fields))))
    (bt2:make-thread
     (lambda ()
       (setq result
             (handler-case
                 (nth-value 1 (net.aserve.client:do-http-request
                                  url :method :post :content body
                                  :content-type "application/x-www-form-urlencoded"))
               (serious-condition () :signaled))))
     :name "request-text client")
    (loop repeat 100
          while (eq result :no-answer)
          do (sleep 0.1))
    result))

(defun request-text-cases ()
  (let ((*error-output* (make-broadcast-stream)))
    (net.aserve:publish :path *request-text-door* :server *http-server*
                        :function #'gwl::gdlAjax)
    (unwind-protect
         (list
          ;; what pages send and people type
          :plist (equal (request-text-read "(:|iid| \"abc\" :|arguments| (:root-path ((:parts 0))))")
                        '(:|iid| "abc" :|arguments| (:root-path ((:parts 0)))))
          :pair (equal (request-text-read "((:a . 1))") '((:a . 1)))
          :point (equalp (request-text-read "#(1.0 2 3)") #(1.0d0 2 3))
          :sharp-in-string (equal (request-text-read "(\"#1=a #.b\")") '("#1=a #.b"))
          :number (eql (request-text-read "1e5") 1d5)
          :digits-in-string (equal (request-text-read "(\"1e999999999\")") '("1e999999999"))
          :nested-50 (consp (request-text-read (request-text-nested 50)))
          ;; what is not taken
          :labels (request-text-read "#1=(:zz 1 . #1#)")
          :structure (request-text-read "#S(a :b 1)")
          :pathname (request-text-read "#p\"x\"")
          :read-time (request-text-read "#.(list 1)")
          :feature (request-text-read "#+(or) a b")
          :character (request-text-read "#\\a")
          :counted-vector (request-text-read "#3(1)")
          :nested-past-bound (request-text-read (request-text-nested 500))
          :exponent (request-text-read "(1e999999999)")
          ;; through the door
          :door-plist (request-text-call "(:|iid| \"NOSUCHSESSION\")")
          :door-labels (request-text-call "#1=(:zz 1 . #1#)")
          :door-pathname (request-text-call "(:|iid| \"NOSUCHSESSION\" :|arguments| (#p\"x\"))")
          :door-nested (request-text-call (request-text-nested 200000))
          :door-fields (request-text-call "(:|iid| \"NOSUCHSESSION\")" "#1=(:zz 1 . #1#)")
          :door-afterwards (request-text-call "(:|iid| \"NOSUCHSESSION\")"))
      (net.aserve:publish :path *request-text-door* :server *http-server* :remove t))))

(define-object request-text (base-object)
  :computed-slots
  ((regression-test-data (request-text-cases))))

(register-test-definition 'request-text)
