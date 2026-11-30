;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; STL for 3D printing (geom-base/lenses/source/stl-mesh.lisp): each
;;; primitive written as binary STL, read back from its own bytes and
;;; checked as a slicer would see it -- one closed shell (a hollow sphere's
;;; two), nothing facing inward, and the volume within half a percent of
;;; the shape's own (the facets cut inside the true surface, so the mesh is
;;; a little smaller).  Then two boxes laid face to face (their coinciding
;;; faces go, one closed shell), the checks of size and wall, and the
;;; float32 encoder.  The test judges for itself and answers :ok or what it
;;; got, as off-axis-vectors.lisp does.

(defparameter *stl-test-pi* (float pi 1d0)
  "Pi as a double: ECL's own pi is a long float.")

(defun stl-test-case (object exact &key (shells 1))
  "Write OBJECT, read it back and check it: :ok, or what was found."
  (let* ((octets (geom-base::stl-octets (list object)))
         (report (geom-base::stl-check (geom-base::read-stl octets)))
         (volume (getf report :volume)))
    (if (and (= (getf report :shells) shells)
             (= (getf report :closed-shells) shells)
             (zerop (getf report :flipped))
             (zerop (getf report :open-edges))
             (< (abs (/ (- volume exact) exact)) 0.005))
        :ok
        (list :wrong (getf report :shells) (getf report :closed-shells) (getf report :flipped)
              (getf report :open-edges) volume exact))))

(define-object stl-mesh-test ()

  :computed-slots
  ((regression-test-data
    (let ()
      (list
       :box (stl-test-case (make-object 'box :width 10 :length 20 :height 30) 6000)
       :cylinder (stl-test-case (make-object 'cylinder :radius 5 :length 20) (* *stl-test-pi* 25 20))
       :hollow-cylinder (stl-test-case (make-object 'cylinder :radius 5 :inner-radius 3 :length 20)
                                       (* *stl-test-pi* 16 20))
       :half-hollow-cylinder (stl-test-case (make-object 'cylinder :radius 5 :inner-radius 3 :length 20 :arc *stl-test-pi*)
                                            (* 0.5 *stl-test-pi* 16 20))
       :cone (stl-test-case (make-object 'cone :radius-1 5 :radius-2 2 :length 12)
                            (* (/ *stl-test-pi* 3) 12 (+ 25 10 4)))
       :sphere (stl-test-case (make-object 'sphere :radius 10) (* 4/3 *stl-test-pi* 1000))
       :hollow-sphere (stl-test-case (make-object 'sphere :radius 10 :inner-radius 8)
                                     (* 4/3 *stl-test-pi* (- 1000 512)) :shells 2)
       :torus (stl-test-case (make-object 'torus :major-radius 20 :minor-radius 4) (* 2 *stl-test-pi* *stl-test-pi* 20 16))
       ;; a hollow torus: the tube's hollow concentric with it, two closed shells
       :hollow-torus (stl-test-case (make-object 'torus :major-radius 20 :minor-radius 4 :inner-minor-radius 2)
                                    (* 2 *stl-test-pi* *stl-test-pi* 20 (- 16 4)) :shells 2)
       :polygon-projection
       (stl-test-case (make-object 'global-polygon-projection
                                   :vertex-list (list (make-point 0 0 0) (make-point 10 0 0)
                                                      (make-point 10 5 0) (make-point 0 5 0))
                                   :projection-vector (make-vector 0 0 1) :projection-depth 3)
                      150)
       :face-to-face
       (let ((report (geom-base::stl-check
                      (geom-base::read-stl
                       (geom-base::stl-octets
                        (list (make-object 'box :width 10 :length 10 :height 10 :center (make-point 0 0 0))
                              (make-object 'box :width 10 :length 10 :height 10 :center (make-point 0 0 10))))))))
         (if (and (= (getf report :shells) 1) (= (getf report :closed-shells) 1)
                  (< (abs (- (getf report :volume) 2000)) 1d-3))
             :ok
             (list :wrong (getf report :shells) (getf report :volume))))
       :size-and-wall
       (multiple-value-bind (octets report)
           (geom-base::stl-octets (list (make-object 'box :width 0.5 :length 300 :height 10)))
         (declare (ignore octets))
         (if (and (not (getf report :fits))
                  (= (length (getf report :thin)) 1)
                  (< (abs (- (second (first (getf report :thin))) 0.5)) 1d-9))
             :ok
             (list :wrong (getf report :fits) (getf report :thin))))
       :units-scale
       (let ((report (geom-base::stl-check
                      (geom-base::read-stl
                       (geom-base::stl-octets (list (make-object 'box :width 1 :length 2 :height 3))
                                              :units-scale 25.4)))))
         (if (every #'(lambda (got want) (< (abs (- got want)) 1d-3)) (getf report :size) '(25.4 50.8 76.2))
             :ok
             (list :wrong (getf report :size))))
       :float32
       (if (and (= (geom-base::float32-bits 1.0) #x3f800000)
                (= (geom-base::float32-bits -2.5d0) #xc0200000)
                (= (geom-base::float32-bits 0) 0)
                (= (geom-base::bits-float32 (geom-base::float32-bits 0.1d0)) 0.1f0))
           :ok
           (list :wrong (geom-base::float32-bits 1.0) (geom-base::float32-bits -2.5d0))))))))


(register-test-definition 'stl-mesh-test)
