;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; One cached function of one object, called from several threads at
;;; once, with and without another thread setting what it reads.  The
;;; interleaving varies from run to run; the verdicts do not: no thread
;;; may signal, and once all are joined every cached answer must be the
;;; one the current inputs give.
;;;
;;; Until 2026-10-01 a cached function kept its table outside the
;;; structural thread-safety of the slots, in a table that SBCL does not
;;; guard: under SBCL the threads corrupted it ("Corrupt NEXT-chain"),
;;; and a reader meeting an invalidation in flight took the walker's
;;; claim marker, or the unbound marker, for the table (type errors on
;;; SBCL; a CCL process died outright).

(define-object cached-function-threads-probe ()
  :input-slots ((x 1 :settable))
  :computed-slots ((x2 (* 2 (the x))))
  :functions ((plus :cached (a) (+ a (the x2)))))


(defvar *cached-function-threads-conditions* nil
  "The conditions the threads of the last run signalled, for a look by
hand; the test data only count them.")


(defun cached-function-threads-run (&key (readers 4) (setters 0) (calls 4000) (sets 300) (keys 500))
  "Plist: :errors, the number of conditions the threads signalled, and
:consistent, whether every cached answer agrees with the inputs after
all threads are joined."
  (setq *cached-function-threads-conditions* nil)
  (let* ((object (make-object 'cached-function-threads-probe))
         (errors 0)
         (lock (bt2:make-lock :name "cached-function-threads"))
         (run (lambda (thunk)
                (lambda ()
                  (handler-case (funcall thunk)
                    (serious-condition (condition)
                      (bt2:with-lock-held (lock)
                        (incf errors)
                        (push condition *cached-function-threads-conditions*)))))))
         (threads
           (append
            (loop for reader below readers
                  collect (let ((offset (* reader 7)))
                            (bt2:make-thread
                             (funcall run (lambda ()
                                            (dotimes (call calls)
                                              (the-object object (plus (mod (+ offset call) keys)))))))))
            (loop repeat setters
                  collect (bt2:make-thread
                           (funcall run (lambda ()
                                          (dotimes (set sets)
                                            (the-object object (set-slot! :x set))))))))))
    (mapc #'bt2:join-thread threads)
    (list :errors errors
          :consistent (handler-case
                          (let ((x2 (the-object object x2)))
                            (loop for a below keys
                                  always (= (the-object object (plus a)) (+ a x2))))
                        (serious-condition () :signalled)))))


(define-object cached-function-threads ()
  :computed-slots
  ((regression-test-data
    ;; Three rounds of each: one round met the old faults about one
    ;; time in two.
    (list :readers-only (loop repeat 3 collect (cached-function-threads-run :calls 10000 :keys 3000))
          :readers-and-setter (loop repeat 3 collect (cached-function-threads-run :readers 3 :setters 1))))))

(register-test-definition 'cached-function-threads)
