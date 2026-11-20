;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;; gwl keeps its sessions and their published addresses in three tables
;;; that every request thread stores into: gwl:*instance-hash-table*,
;;; gwl::*url-hash-table* and gwl::*descriptive-url-hash*.  Until
;;; 2026-11-19 nothing guarded them.  An address added to an instance's
;;; entry with pushnew by two threads at once kept only one of the two;
;;; the reaper walked a table other threads were storing into; and on a
;;; Lisp whose plain tables may not be stored into by two threads at once
;;; (SBCL) the tables themselves were at risk.  Every change is now made
;;; holding gwl:*session-registries-lock* (gwl:with-session-registries),
;;; and reads take nothing.
;;;
;;; The test does from several threads at once what request threads and
;;; the reaper do: adds addresses to one page's entry; then, on pages
;;; registered beforehand each under an id of its own, adds addresses to
;;; a page and clears the page, many pages to a thread.  Every address
;;; added to the one page must be kept, and of the cleared pages nothing
;;; may be left in either table.
;;;
;;; Sessions are registered here by the test under ids it makes up,
;;; because the ids gwl mints (make-new-instance-id) repeat within one
;;; second far too often to mint eight hundred of them at once: that is
;;; a fault of its own, and a test of minting belongs with its cure.

(define-object session-registries-page (base-html-page))

(defun session-registries-in-threads (count function)
  "Calls FUNCTION on 0 to COUNT-1, each in a thread of its own, and waits
for them all.  Answers how many of the threads signalled."
  (let* ((signalled (list 0))
         (lock (bt2:make-lock :name "session-registries-test"))
         (threads (mapcar #'(lambda (n)
                              (bt2:make-thread
                               #'(lambda ()
                                   (handler-case (funcall function n)
                                     (serious-condition ()
                                       (bt2:with-lock-held (lock)
                                         (incf (car signalled))))))
                               :name "session-registries-test"))
                          (list-of-numbers 0 (1- count)))))
    (mapc #'bt2:join-thread threads)
    (car signalled)))

(defun session-registries-cases (&key (threads 8) (urls 300) (pages 100))
  "Plist: threads that signalled; addresses kept of THREADS times URLS
added to one page's entry; pages cleared of THREADS times PAGES; and, of
those pages, how many are still in the instance table and how many still
have an entry in the address table."
  (let* ((page (make-object 'session-registries-page
                            :instance-id "session-registries-test"))
         (key (gwl:instance-key (the-object page instance-id)))
         (signalled 0))
    ;; Addresses added to one page's entry by every thread at once.
    (incf signalled
          (session-registries-in-threads
           threads
           #'(lambda (thread)
               (dotimes (n urls)
                 (the-object page (register-session-local-published-url!
                                   (format nil "/session-registries-test/~a/~a" thread n)))))))
    (let ((kept (length (gethash key gwl::*url-hash-table*)))
          (ids (mapcar #'(lambda (thread)
                           (mapcar #'(lambda (n)
                                       (format nil "session-registries-test-~a-~a" thread n))
                                   (list-of-numbers 0 (1- pages))))
                       (list-of-numbers 0 (1- threads)))))
      (gwl::with-session-registries (remhash key gwl::*url-hash-table*))
      ;; Pages registered beforehand, each under its own id, as a store
      ;; into the registry is to be made.
      (dolist (id (apply #'append ids))
        (let ((object (make-object 'session-registries-page :instance-id id)))
          (gwl::with-session-registries
            (setf (gethash (gwl:instance-key id) gwl:*instance-hash-table*)
                  (list object)))))
      ;; Each thread takes its own pages in turn: three addresses added
      ;; to the page, then the page cleared.
      (let ((cleared (list 0))
            (lock (bt2:make-lock :name "session-registries-count")))
        (incf signalled
              (session-registries-in-threads
               threads
               #'(lambda (thread)
                   (dolist (id (nth thread ids))
                     (let ((object (first (gethash (gwl:instance-key id) gwl:*instance-hash-table*))))
                       (dotimes (n 3)
                         (the-object object (register-session-local-published-url!
                                             (format nil "/~a/~a" id n))))
                       (gwl::clear-instance id)
                       (bt2:with-lock-held (lock) (incf (car cleared))))))))
        (let ((left 0) (address-entries 0))
          (dolist (id (apply #'append ids))
            (when (gethash (gwl:instance-key id) gwl:*instance-hash-table*) (incf left))
            (when (gethash (gwl:instance-key id) gwl::*url-hash-table*) (incf address-entries)))
          (list :threads-that-signalled signalled
                :addresses-kept kept
                :pages-cleared (car cleared)
                :left-after-clearing left
                :address-entries-left address-entries))))))


(define-object session-registries ()
  :computed-slots
  ((regression-test-data (session-registries-cases))))

(register-test-definition 'session-registries)
