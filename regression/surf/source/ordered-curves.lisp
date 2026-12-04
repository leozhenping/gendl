;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; ordered-curves puts a list of curves in order, head to tail from a
;; start point, reversing each curve that is met at its end.
;;
;; Until 2026-12-04 a curve that had to be reversed could only be the
;; last of the chain: with another curve after it, ordered-curves asked
;; the end of a list (the reversed curve and its original) and stopped
;; with "no applicable method".  The cases here are line segments along
;; x from 0 to 3 or 5, given in order or shuffled, with one or more of
;; them running backwards; each holds how many curves come out and that
;; each ends where the next starts and the whole runs from the start
;; point to the far end.  The gap cases leave 0.005 between two
;; segments, which ordered-curves bridges with a line of its own.
;;
;; Line segments are curves of the Batten kernel, so these cases are
;; computed in every process.
;;

(defun oc-segment (from to)
  (make-object 'linear-curve :geometry-kernel *batten-geometry-kernel*
               :start (make-point from 0 0) :end (make-point to 0 0)))

(defun oc-chain (count far-end spans &rest inputs)
  ":ok when the curves of SPANS, each a list of a start x and an end x,
come out of ordered-curves as COUNT curves running head to tail from x = 0
to x = FAR-END; else what came out, or the error."
  (handler-case
      (let* ((ordered (the-object (apply #'make-object 'surf::ordered-curves
                                         :curves (mapcar #'(lambda (span) (apply #'oc-segment span)) spans)
                                         inputs)
                                  ordered-list))
             (ends (mapcar #'(lambda (curve)
                               (list (get-x (the-object curve start)) (get-x (the-object curve end))))
                           ordered)))
        (if (and (= (length ordered) count)
                 (< (abs (first (first ends))) 1d-9)
                 (< (abs (- far-end (second (first (last ends))))) 1d-9)
                 (every #'(lambda (this next) (< (abs (- (second this) (first next))) 1d-9))
                        (butlast ends) (rest ends)))
            :ok
            (list :got ends)))
    (error (condition) (format nil "~a" condition))))

(define-object ordered-curves-test (base-object)

  :computed-slots
  ((regression-test-data
    (let ((origin (make-point 0 0 0)))
      (list
       :in-order (oc-chain 3 3 '((0 1) (1 2) (2 3)))
       :last-reversed (oc-chain 3 3 '((0 1) (1 2) (3 2)))
       :second-reversed (oc-chain 3 3 '((0 1) (2 1) (2 3)))
       :second-and-fourth-reversed (oc-chain 5 5 '((0 1) (2 1) (2 3) (4 3) (4 5)))
       :first-reversed (oc-chain 3 3 '((1 0) (1 2) (2 3)) :start origin)
       :all-reversed (oc-chain 3 3 '((1 0) (2 1) (3 2)) :start origin)
       :shuffled-second-reversed (oc-chain 3 3 '((2 3) (2 1) (0 1)) :start origin)
       :gap-bridged (oc-chain 4 3 '((0 1) (1 2) (2.005 3)))
       :gap-after-reversed-bridged (oc-chain 4 3 '((0 1) (2 1) (2.005 3)))
       ;; The function of the same name answers the same list.
       :function-form
       (handler-case
           (let ((ordered (surf::ordered-curves (mapcar #'(lambda (span) (apply #'oc-segment span))
                                                        '((0 1) (2 1) (2 3))))))
             (if (and (= (length ordered) 3)
                      (< (abs (- 3 (get-x (the-object (third ordered) end)))) 1d-9))
                 :ok
                 (list :got (length ordered))))
         (error (condition) (format nil "~a" condition))))))))

(register-test-definition 'ordered-curves-test)
