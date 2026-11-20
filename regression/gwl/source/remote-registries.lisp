;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;; Multi-server GDL (dgdl) keeps two tables that every request thread
;;; uses: gwl::*remote-objects-hash*, a server's root objects by the id a
;;; client knows each by, and gwl::*remote-proxies-hash*, the local
;;; stand-in for each remote object this image has been sent.  Until
;;; 2026-11-20 nothing guarded them.  Two threads decoding the same
;;; remote object at once each made a stand-in and each went on with its
;;; own; and the tables took stores and removals from several threads.
;;; Every use is now made holding gwl::*remote-registries-lock*.
;;;
;;; The test does from several threads at once what request threads do.
;;; All of them decode the same remote objects in the same order, and
;;; every thread must be handed the one stand-in for each.  Then each
;;; thread encodes roots of its own, which registers them, and must find
;;; each root under the id it was given, drop it, and find it gone.  It
;;; makes no request and needs no server; what it registers it removes.

(defun remote-registries-in-threads (count function)
  "Calls FUNCTION on 0 to COUNT-1, each in a thread of its own, all
released together, and waits for them.  Answers how many signalled."
  (let* ((signalled (list 0))
         (error-output *error-output*)
         (go? (list nil))
         (lock (bt2:make-lock :name "remote-registries-test"))
         (threads (mapcar #'(lambda (n)
                              (bt2:make-thread
                               #'(lambda ()
                                   (let ((*standard-output* (make-broadcast-stream)))
                                     (handler-case
                                         (progn
                                           (loop until (car go?) do (bt2:thread-yield))
                                           (funcall function n))
                                       (serious-condition (condition)
                                         (bt2:with-lock-held (lock)
                                           (incf (car signalled))
                                           ;; the result keeps only the count
                                           (ignore-errors
                                            (format error-output "~&remote-registries: a thread signalled ~a: ~a~%"
                                                    (type-of condition) condition)))))))
                               :name "remote-registries-test"))
                          (list-of-numbers 0 (1- count)))))
    (setf (car go?) t)
    (mapc #'bt2:join-thread threads)
    (car signalled)))

(defun remote-registries-cases (&key (threads 8) (keys 300) (roots 100))
  "Plist: threads that signalled; of KEYS remote objects decoded by every
thread, how many had one stand-in for all the threads; and, of THREADS
times ROOTS roots encoded, how many were found under their id, how many
were dropped, and how many could still be found afterwards."
  (let* ((tag (glisp:unique-name "remote-registries-test"))
         (ids (mapcar #'(lambda (n) (gwl::make-keyword (format nil "~a-~a" tag n)))
                      (list-of-numbers 0 (1- keys))))
         (seen (make-array threads :initial-element nil))
         (lock (bt2:make-lock :name "remote-registries-test-counts"))
         (found (list 0))
         (dropped (list 0))
         (left (list 0))
         (signalled 0))
    ;; One stand-in is made and one root encoded on this thread before
    ;; the threads start, so that the classes and generic functions they
    ;; use have been used once.  Eight threads meeting a class for the
    ;; first time at the same moment is a matter of its own on some
    ;; Lisps, and not what this test is for.
    (let ((*standard-output* (make-broadcast-stream))
          (warm-id (gwl::make-keyword (format nil "~a-warm" tag))))
      (gwl::evaluate-object :remote-gdl-instance
                            (list :id warm-id :index nil :root-path nil
                                  :host "127.0.0.1" :port 9000
                                  :type "gwl::remote-object"))
      (gwl::with-remote-registries
        (remhash (list warm-id nil) gwl::*remote-proxies-hash*))
      (gwl::drop-remote-root! (getf (gwl::encode-for-http (make-object 'base-object)) :id)))
    (unwind-protect
         (progn
           (incf signalled
                 (remote-registries-in-threads
                  threads
                  #'(lambda (thread)
                      (setf (aref seen thread)
                            (mapcar #'(lambda (id)
                                        (gwl::evaluate-object
                                         :remote-gdl-instance
                                         (list :id id :index nil :root-path nil
                                               :host "127.0.0.1" :port 9000
                                               :type "gwl::remote-object")))
                                    ids)))))
           (incf signalled
                 (remote-registries-in-threads
                  threads
                  #'(lambda (thread)
                      (declare (ignore thread))
                      (dotimes (n roots)
                        (let* ((root (make-object 'base-object))
                               (id (getf (gwl::encode-for-http root) :id)))
                          (when (eq (gwl::remote-object-root id) root)
                            (bt2:with-lock-held (lock) (incf (car found))))
                          (when (eq (gwl::drop-remote-root! id) root)
                            (bt2:with-lock-held (lock) (incf (car dropped))))
                          (when (gwl::remote-object-root id)
                            (bt2:with-lock-held (lock) (incf (car left))))))))))
      (gwl::with-remote-registries
        (dolist (id ids)
          (remhash (list id nil) gwl::*remote-proxies-hash*))))
    (list :threads-that-signalled signalled
          :remote-objects keys
          :with-one-stand-in
          (if (some #'null seen)
              0
              (let ((first-thread (aref seen 0)))
                (count-if #'(lambda (n)
                              (let ((stand-in (nth n first-thread)))
                                (and stand-in
                                     (every #'(lambda (list) (eq (nth n list) stand-in))
                                            seen))))
                          (list-of-numbers 0 (1- keys)))))
          :roots (* threads roots)
          :roots-found (car found)
          :roots-dropped (car dropped)
          :roots-left (car left))))


(define-object remote-registries ()
  :computed-slots
  ((regression-test-data (remote-registries-cases))))

(register-test-definition 'remote-registries)
