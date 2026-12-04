;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; The area and volume of a brep that is an open sheet.
;;
;; A sheet's area is its area, each face counted once, and it encloses no
;; volume.  Until 2026-12-03 the kernel library asked for a brep's
;; properties with a face thickness of 0.1, and the kernel then measures a
;; face that bounds no solid as a thin solid: a flat sheet 1 by 1 answered
;; an area of 2.0 and a volume of 0.1, with no error.
;;
;; The sheets here are flat or a quarter of a cylinder, so each answer is
;; known in closed form; the closed breps beside them (a box, a cylinder, a
;; sphere given as a closed surface, a torus) must answer what they
;; always did.  Tolerances are
;; those of smlib-solids-test: *ss-planar* for plane faces, *ss-curved*
;; where a curved face is integrated.
;;
;; The answer comes from the kernel library, so the test stands aside
;; (:ok unasked) wherever smlib::*sheet-faces-measured-once?* is not
;; defined: a program built on an earlier smlib system, whose library
;; still measures a sheet as a thin solid.  As in smlib-solids-test, a
;; process with no kernel answers :ok unasked, and one that is meant to
;; have it and lacks it answers :kernel-missing.
;;

(defparameter *sp-cases*
  '(:sheet-area :sheet-volume :sheet-mass
    :larger-sheet-area :larger-sheet-volume
    :curved-sheet-area :curved-sheet-volume
    :sheet-area-moment
    :box-area :box-volume
    :cylinder-area :cylinder-volume
    :sphere-area :sphere-volume
    :torus-area :torus-volume))

(defun sp-measured-here? ()
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (string '#:*sheet-faces-measured-once?*) :smlib))))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defun sp-flat-sheet (kernel width length)
  "The brep of a flat sheet WIDTH by LENGTH in the plane z = 0, a corner at the origin."
  (the-object (make-object 'planar-surface :geometry-kernel kernel
                           :p00 (make-point 0 0 0) :p01 (make-point 0 length 0)
                           :p10 (make-point width 0 0) :p11 (make-point width length 0))
              brep))

(defun sp-quarter-cylinder (kernel radius height)
  "The brep of a quarter of a cylinder's wall about the z axis: an open sheet of area pi/2 * RADIUS * HEIGHT."
  (the-object (make-object 'revolved-surface :geometry-kernel kernel
                           :curve (make-object 'linear-curve :geometry-kernel kernel
                                               :start (make-point radius 0 0)
                                               :end (make-point radius 0 height))
                           :axis-point (make-point 0 0 0)
                           :axis-vector (make-vector 0 0 1)
                           :arc (/ *ss-pi* 2))
              brep))

(define-object smlib-sheet-properties-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((and (wk-kernel) (sp-measured-here?))
           (if (equal (plist-keys (the checks)) *sp-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *sp-cases* append (list key answer))))))

   (checks
    (let* ((kernel (the kernel))
           (sheet (sp-flat-sheet kernel 1 1))
           (larger (sp-flat-sheet kernel 3 7))
           (curved (sp-quarter-cylinder kernel 2 5))
           (box (make-object 'box-solid :geometry-kernel kernel :width 1 :length 2 :height 3))
           (cylinder (make-object 'cylinder-solid :geometry-kernel kernel :radius 2 :length 5))
           ;; a closed shell: one face that closes on itself
           (sphere (the-object (make-object 'spherical-surface :geometry-kernel kernel :radius 2) brep))
           (torus (make-object 'torus-solid :geometry-kernel kernel :major-radius 5 :minor-radius 1)))
      (list
       :sheet-area (ss-number (the-object sheet area) 1 *ss-planar*)
       :sheet-volume (ss-number (the-object sheet volume) 0 *ss-planar*)
       :sheet-mass (ss-number (the-object sheet mass) 0 *ss-planar*)
       :larger-sheet-area (ss-number (the-object larger area) 21 *ss-planar*)
       :larger-sheet-volume (ss-number (the-object larger volume) 0 *ss-planar*)
       :curved-sheet-area (ss-number (the-object curved area) (* 5 *ss-pi*) *ss-curved*)
       :curved-sheet-volume (ss-number (the-object curved volume) 0 *ss-planar*)
       ;; the integral of (x, y, z) over the 3 by 7 sheet: its area times its centroid
       :sheet-area-moment
       (let ((moment (the-object larger area-static-moments)))
         (if (and (ss-close? (get-x moment) 31.5 *ss-planar*)
                  (ss-close? (get-y moment) 73.5 *ss-planar*)
                  (ss-close? (get-z moment) 0 *ss-planar*))
             :ok
             (list :got moment :want '(31.5 73.5 0))))
       :box-area (ss-number (the-object box area) 22 *ss-planar*)
       :box-volume (ss-number (the-object box volume) 6 *ss-planar*)
       :cylinder-area (ss-number (the-object cylinder area) (* 28 *ss-pi*) *ss-curved*)
       :cylinder-volume (ss-number (the-object cylinder volume) (* 20 *ss-pi*) *ss-curved*)
       :sphere-area (ss-number (the-object sphere area) (* 16 *ss-pi*) *ss-curved*)
       :sphere-volume (ss-number (the-object sphere volume) (* 32/3 *ss-pi*) *ss-curved*)
       :torus-area (ss-number (the-object torus area) (* 20 *ss-pi* *ss-pi*) *ss-curved*)
       :torus-volume (ss-number (the-object torus volume) (* 10 *ss-pi* *ss-pi*) *ss-curved*))))))

(register-test-definition 'smlib-sheet-properties-test)
