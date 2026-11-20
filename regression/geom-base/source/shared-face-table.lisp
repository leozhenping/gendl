;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; geom-base keeps one table of face vectors for each orientation any
;;; object has been asked a face in (*standard-face-hts*), shared by every
;;; object and every thread, and one of view transforms
;;; (*view-transform-inverses-hash*).  Both are stored into by whichever
;;; thread first meets an orientation or a view.  They were plain hash
;;; tables: on a Lisp whose plain tables may not be stored into by two
;;; threads at once, SBCL above all, two threads meeting new orientations
;;; together ended with "Unsafe concurrent operations on #<HASH-TABLE ...>"
;;; or a damaged table.  Since 2026-11-19 they are made by
;;; geom-base::make-shared-geometry-table, synchronized where that is
;;; needed.
;;;
;;; The test has several threads at once make boxes, every one in an
;;; orientation of its own, and ask each for a face normal.  No thread
;;; may signal, every normal must be the one the box was given, and the
;;; table must have kept every orientation.  It works on a table of its
;;; own, made as the kernel makes the shared one, and puts the kernel's
;;; back.

(defun shared-face-table-cases (&key (threads 8) (boxes 100))
  "Plist: threads that signalled; boxes made; boxes whose :top face normal
was the direction given; orientations the shared table kept."
  (let ((kernel-table geom-base::*standard-face-hts*)
        (signalled (list 0))
        (right (list 0))
        (lock (bt2:make-lock :name "shared-face-table-test")))
    (setq geom-base::*standard-face-hts* (geom-base::make-shared-geometry-table))
    (unwind-protect
         (let ((workers
                 (mapcar
                  #'(lambda (thread)
                      (bt2:make-thread
                       #'(lambda ()
                           (handler-case
                               (dotimes (n boxes)
                                 (let* ((angle (* 0.001d0 (+ 1 n (* thread boxes))))
                                        (top (make-vector 0 (sin angle) (cos angle)))
                                        (box (make-object 'box
                                                          :width 1 :length 1 :height 1
                                                          :orientation (alignment :top top)))
                                        (normal (the-object box (face-normal-vector :top))))
                                   (when (< (3d-distance normal top) 1d-9)
                                     (bt2:with-lock-held (lock) (incf (car right))))))
                             (serious-condition ()
                               (bt2:with-lock-held (lock) (incf (car signalled))))))
                       :name "shared-face-table-test"))
                  (list-of-numbers 0 (1- threads)))))
           (mapc #'bt2:join-thread workers)
           (list :threads-that-signalled (car signalled)
                 :boxes (* threads boxes)
                 :faces-right (car right)
                 :orientations-kept (hash-table-count geom-base::*standard-face-hts*)))
      (setq geom-base::*standard-face-hts* kernel-table))))


(define-object shared-face-table ()
  :computed-slots
  ((regression-test-data (shared-face-table-cases))))

(register-test-definition 'shared-face-table)
