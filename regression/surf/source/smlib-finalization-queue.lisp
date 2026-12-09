;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; The finalization queue of the smlib system works on Allegro CL.
;;
;; On Allegro the smlib system frees a native object by a finalization
;; scheduled with :queue smlib::*smlib-free-queue*: the collector puts the
;; finalization on that queue, and the finalizer thread (or
;; smlib::free-smlib-queue) runs it under the kernel lock.  Allegro CL 11.0
;; runs both halves through helpers it looks up by name in the package
;; "multiprocessing", in lowercase, which an ANSI (case-insensitive upper)
;; image did not have until smlib/source/acl-compat.lisp gave the package
;; that nickname: the first solid then stopped with "NIL is not a package",
;; and so did every garbage collection after a finalization was scheduled.
;; Nothing in the suite exercised that path on Allegro, since
;; smlib-natives-freed-test judges the CFFI Lisps only.
;;
;;   :queue-scheduled   a finalization of a throwaway object is scheduled on
;;                      the smlib queue without error.
;;   :gc-after-queued   two full collections after it run without error.
;;   :queue-worked      smlib::free-smlib-queue runs what the collector put
;;                      on the queue without error.
;;
;; Whether the throwaway object was collected is not judged: that is the
;; collector's timing.  On the other Lisps, and where the smlib system is
;; not loaded, each case answers :ok unasked.
;;

(defparameter *fq-cases* '(:queue-scheduled :gc-after-queued :queue-worked))

(defun fq-smlib-value (name)
  "The value of the smlib symbol NAME, or nil where there is none."
  (let* ((package (find-package :smlib))
         (symbol (and package (find-symbol (string name) package))))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defun fq-answer (thunk)
  ":ok when THUNK runs without error, else the error's report."
  (handler-case (progn (funcall thunk) :ok)
    (error (condition) (list :error (princ-to-string condition)))))

(defun fq-checks ()
  (let ((queue (fq-smlib-value '#:*smlib-free-queue*)))
    (if (and #+allegro t #-allegro nil queue)
        #+allegro
        (let ((scheduled (fq-answer #'(lambda ()
                                        (excl:schedule-finalization
                                         (make-array 8) #'(lambda (object) (declare (ignore object)) nil)
                                         :queue queue)))))
          (list :queue-scheduled scheduled
                :gc-after-queued (if (eq scheduled :ok)
                                     (fq-answer #'(lambda () (excl:gc t) (excl:gc t)))
                                     :not-scheduled)
                :queue-worked (fq-answer (symbol-function (find-symbol (string '#:free-smlib-queue) :smlib)))))
        #-allegro nil
        (loop for key in *fq-cases* append (list key :ok)))))

(define-object smlib-finalization-queue-test (base-object)

  :computed-slots
  ((regression-test-data (fq-checks))))

(register-test-definition 'smlib-finalization-queue-test)
