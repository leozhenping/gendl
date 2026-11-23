;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A thread that has claimed a slot and computes it may lose its claim
;;; while it computes: a set of something the slot read invalidates it,
;;; and another thread computes and publishes the slot again.  When the
;;; first thread finishes, its publish fails and it goes round again.
;;; Until 2026-11-20 it wrote the slot's notify log BEFORE the
;;; compare-and-swap that told it the claim was gone, so it replaced the
;;; log of the value the other thread had published, and the dependants
;;; recorded there were never invalidated again.  Under contention this
;;; was common: a sum and a report read from it by twelve threads during
;;; 300 sets ended with the report stale in every run on SBCL.
;;;
;;; The test is deterministic, two threads and two semaphores.  Thread R
;;; computes X and stops inside the computation.  The test sets STATE
;;; (R's claim is stolen), demands D (which recomputes X and records D on
;;; X's log), then lets R finish.  D's entry must still be on X's log,
;;; and after another set of STATE, D must be recomputed.  The control
;;; lets R finish before anyone recomputes X.  Every wait is bounded, so
;;; a kernel that hangs here answers :timed-out instead, and no thread is
;;; left behind.

(defvar *publish-claim-gate* nil
  "In thread R only: the gate whose semaphores stop R inside X once.")

(defstruct (publish-claim-gate (:constructor make-publish-claim-gate ()))
  (entered (bt2:make-semaphore))
  (release (bt2:make-semaphore))
  (blocked? nil))

(defparameter *publish-claim-timeout* 10
  "Seconds.  The bound on every wait in the test.")

(define-object publish-claim-probe ()
  :input-slots ((state 1))
  :computed-slots
  ((x (let ((s (the state))
            (gate *publish-claim-gate*))
        ;; Only R's first computation stops: in the control R's stolen
        ;; claim sends it round again and it recomputes X itself.
        (when (and gate (not (publish-claim-gate-blocked? gate)))
          (setf (publish-claim-gate-blocked? gate) t)
          (bt2:signal-semaphore (publish-claim-gate-entered gate))
          (bt2:wait-on-semaphore (publish-claim-gate-release gate)
                                 :timeout *publish-claim-timeout*))
        (* 10 s)))
   (d (+ 1 (the x)))))

(defun publish-claim-log-has-d? (probe)
  "Whether X's notify log holds an entry for PROBE's D."
  (let ((log (second (slot-value probe 'gdl-acc::x))))
    (and (listp log)
         (some #'(lambda (entry)
                   (and (consp entry) (eq (car entry) probe)
                        (consp (cdr entry))
                        (string-equal (symbol-name (cadr entry)) "D")))
               log)
         t)))

(defun publish-claim-wait-for (thread seconds)
  "True when THREAD has ended within SECONDS."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop while (and (bt2:thread-alive-p thread)
                     (< (get-internal-real-time) deadline))
          do (sleep 0.01))
    (not (bt2:thread-alive-p thread))))

(defun publish-claim-run (control?)
  "Plist (:d D :log-kept KEPT), or :timed-out.  The probe (CONTROL? nil)
lets R finish after D has recomputed X; the control before."
  (let* ((probe (make-object 'publish-claim-probe))
         (gate (make-publish-claim-gate))
         (r (bt2:make-thread
             #'(lambda ()
                 (let ((*publish-claim-gate* gate))
                   (ignore-errors (the-object probe x))))
             :name "publish-claim-r"))
         (result :timed-out)
         (driver
           (bt2:make-thread
            #'(lambda ()
                (when (bt2:wait-on-semaphore (publish-claim-gate-entered gate)
                                             :timeout *publish-claim-timeout*)
                  ;; R is inside X, having read state 1.
                  (the-object probe (set-slot! :state 2))
                  (let ((kept nil))
                    (flet ((recompute () (the-object probe d))
                           (finish-r ()
                             (bt2:signal-semaphore (publish-claim-gate-release gate))
                             (publish-claim-wait-for r *publish-claim-timeout*)
                             (setq kept (publish-claim-log-has-d? probe))))
                      (if control?
                          (progn (finish-r) (recompute) (setq kept (publish-claim-log-has-d? probe)))
                          (progn (recompute) (finish-r))))
                    (the-object probe (set-slot! :state 3))
                    (setq result (list :d (the-object probe d) :log-kept kept)))))
            :name "publish-claim-driver")))
    (unless (publish-claim-wait-for driver (* 3 *publish-claim-timeout*))
      (setq result :timed-out))
    ;; Leave no thread behind: R's and the driver's waits are bounded, so
    ;; both end; one that has not ended by now is destroyed.
    (bt2:signal-semaphore (publish-claim-gate-release gate))
    (dolist (thread (list r driver))
      (unless (publish-claim-wait-for thread *publish-claim-timeout*)
        (ignore-errors (bt2:destroy-thread thread))))
    result))

(defun publish-claim-cases ()
  "Plist: the probe's D after the last set (31 is right), whether D's entry
survived R's finish on X's log, and the control's D."
  (let ((probe (publish-claim-run nil))
        (control (publish-claim-run t)))
    (list :probe (if (listp probe) (getf probe :d) probe)
          :log-kept (if (listp probe) (getf probe :log-kept) probe)
          :control (if (listp control) (getf control :d) control))))

(define-object publish-claim ()
  :computed-slots
  ((regression-test-data (publish-claim-cases))))

(register-test-definition 'publish-claim)
