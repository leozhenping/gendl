;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Input the kernel with solids must refuse, and says why.
;;
;; Until 2026-12-03 the smlib system passed these on unchecked:
;;
;;   - a box with a zero edge came back as a solid of no faces and no
;;     volume, and one with a negative edge as a solid of the wrong size,
;;     neither with an error;
;;   - a B-spline surface whose knot vectors did not fit its control net
;;     sent the NURBS library reading past its arrays: "Unhandled memory
;;     fault" on SBCL, and on CCL the end of the process.
;;
;; Each case here asks for one such thing and wants an error whose report
;; holds the words given; the last two ask for a good surface and a good
;; box, which must still be made.
;;
;; The cases with bad knots would take down a process whose smlib system
;; has no check, so the test stands aside (:ok unasked) wherever
;; smlib::check-b-spline-counts is not defined: a program built on an
;; earlier smlib system.  As in smlib-solids-test, a process with no kernel
;; answers :ok unasked, and one that is meant to have it and lacks it
;; answers :kernel-missing.
;;

(defparameter *ic-cases*
  '(:zero-box :negative-box
    :surface-knots :surface-ragged-net :surface-weights :curve-knots
    :good-surface :good-box))

(defun ic-checked-here? ()
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (string '#:check-b-spline-counts) :smlib))))
    (and symbol (fboundp symbol))))

(defun ic-net (rows columns)
  "A flat net of ROWS rows of COLUMNS points, one unit apart."
  (mapcar #'(lambda (row)
              (mapcar #'(lambda (column) (make-point column row 0))
                      (list-of-numbers 0 (1- columns))))
          (list-of-numbers 0 (1- rows))))

(define-object smlib-input-checks-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((and (wk-kernel) (ic-checked-here?))
           (if (equal (plist-keys (the checks)) *ic-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *ic-cases* append (list key answer))))))

   (checks
    (let ((kernel (the kernel)))
      (flet ((box-volume (width)
               (the-object (make-object 'box-solid :geometry-kernel kernel
                                        :width width :length 10 :height 20)
                           volume))
             (surface-area (&rest inputs)
               (the-object (apply #'make-object 'b-spline-surface :geometry-kernel kernel inputs)
                           area)))
        (list
         :zero-box (wk-error-saying "positive" #'(lambda () (box-volume 0)))
         :negative-box (wk-error-saying "positive" #'(lambda () (box-volume -1)))

         ;; three points along u of degree 2 want six knots, and get four
         :surface-knots
         (wk-error-saying "knot"
                          #'(lambda ()
                              (surface-area :u-degree 2 :v-degree 1
                                            :u-knot-vector '(0 0 1 1) :v-knot-vector '(0 0 1 1)
                                            :control-points (ic-net 2 3))))
         :surface-ragged-net
         (wk-error-saying "rows"
                          #'(lambda ()
                              (surface-area :u-degree 1 :v-degree 1
                                            :control-points (list (list (make-point 0 0 0) (make-point 1 0 0))
                                                                  (list (make-point 0 1 0))))))
         :surface-weights
         (wk-error-saying "weights"
                          #'(lambda ()
                              (surface-area :u-degree 1 :v-degree 1
                                            :weights '((1 1) (1))
                                            :control-points (ic-net 2 2))))
         :curve-knots
         (wk-error-saying "knot"
                          #'(lambda ()
                              (the-object (make-object 'b-spline-curve :geometry-kernel kernel
                                                       :degree 2 :knot-vector '(0 0 1 1)
                                                       :control-points (first (ic-net 1 3)))
                                          total-length)))

         :good-surface
         (let ((area (surface-area :u-degree 2 :v-degree 1
                                   :u-knot-vector '(0 0 0 1 1 1) :v-knot-vector '(0 0 1 1)
                                   :control-points (ic-net 2 3))))
           (if (ss-close? area 2 *ss-curved*) :ok (list :area area :want 2)))
         :good-box (ss-number (box-volume 5) 1000 *ss-planar*)))))))

(register-test-definition 'smlib-input-checks-test)
