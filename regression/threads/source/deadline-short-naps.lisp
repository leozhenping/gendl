;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A time limit (glisp:with-deadline) must hold whatever its body does
;;; with its time.  On Allegro CL 11.0 without SMP it did not hold for a
;;; body that naps a hundredth of a second in a loop: there a sleep of
;;; 75 ms or less returns at once and lets no other thread run, the
;;; limit's timer was a second thread, and that thread never ran.  The
;;; half-second limit of this test never fired there, and the body ran
;;; its five seconds out (2026-12-05).  A loop of short naps is what a
;;; poll for a result looks like, so this is a body a time limit is often
;;; put around.
;;;
;;; The test puts a limit of half a second on a body that naps a
;;; hundredth of a second until five seconds have passed.  The limit must
;;; end it, no sooner than half the limit and no later than three seconds
;;; after it; the body's cleanup form must have run; and no thread named
;;; for a deadline may be left.  The body gives up by itself after the
;;; five seconds, so a limit that never fires fails the test and does not
;;; hang it.
;;;
;;; Three seconds is a wide margin for a reason.  On that same Lisp a
;;; timer, the one a time limit now uses and a plain sleep alike, comes
;;; due about two seconds late once in about 34 seconds of wall-clock
;;; time: of 300 limits of 0.3 seconds run one after another, three fired
;;; 1.8 to 2.1 seconds late and the rest on time (2026-12-05).

(defun deadline-short-naps-timers ()
  "How many threads there are that a time limit started as its timer."
  (count "glisp deadline" (bt2:all-threads) :key #'bt2:thread-name :test #'equal))

(defun deadline-short-naps-cases (&key (limit 0.5) (margin 3) (patience 5))
  "Plist: how a body of short naps under a time limit of LIMIT seconds
ended (:timeout, or :never-cut when it ran its PATIENCE seconds out);
whether that took between half of LIMIT and LIMIT plus MARGIN seconds;
whether its cleanup form ran; and how many more timer threads there are
than before."
  (let* ((units internal-time-units-per-second)
         (timers-before (deadline-short-naps-timers))
         (cleanup-ran nil)
         (start (get-internal-real-time))
         (outcome (handler-case
                      (glisp:with-deadline (limit)
                        (unwind-protect
                             (let ((give-up (+ start (* patience units))))
                               (loop until (> (get-internal-real-time) give-up)
                                     do (sleep 0.01))
                               :never-cut)
                          (setq cleanup-ran t)))
                    (bt2:timeout () :timeout)))
         (seconds (/ (- (get-internal-real-time) start) units)))
    ;; A timer thread that has been stopped may take a moment to be gone.
    ;; Naps of a tenth of a second, which are real waits on every Lisp.
    (let ((give-up (+ (get-internal-real-time) (* 2 units))))
      (loop until (or (<= (deadline-short-naps-timers) timers-before)
                      (> (get-internal-real-time) give-up))
            do (sleep 0.1)))
    (list :outcome outcome
          :seconds-in-range (and (<= (/ limit 2) seconds (+ limit margin)) t)
          :cleanup-ran cleanup-ran
          :timers-left (max 0 (- (deadline-short-naps-timers) timers-before)))))


(define-object deadline-short-naps ()
  :computed-slots
  ((regression-test-data (deadline-short-naps-cases))))

(register-test-definition 'deadline-short-naps)
