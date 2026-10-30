;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Surf's b-spline-surface on the Batten geometry kernel, against answers
;; known in closed form; the helpers and the conventions are those of
;; batten-curves.lisp.  b-spline-surface is the one surface type Batten
;; makes, so the shapes here are built from control nets.
;;

(defun bk-uv-grid (surface n)
  "(u v) pairs on an (N+1) x (N+1) grid over SURFACE's whole domain."
  (let ((u-min (the-object surface u-min)) (u-max (the-object surface u-max))
        (v-min (the-object surface v-min)) (v-max (the-object surface v-max)))
    (loop for i from 0 to n
          append (loop for j from 0 to n
                       collect (list (+ u-min (* (- u-max u-min) (/ i n)))
                                     (+ v-min (* (- v-max v-min) (/ j n))))))))

(defun bk-axis-distance (point)
  "Distance of POINT from the Z axis."
  (sqrt (+ (expt (get-x point) 2) (expt (get-y point) 2))))

(defun bk-native-curve-length (kernel native-curve)
  "Total length of a native curve of KERNEL."
  (the-object (make-object 'curve :geometry-kernel kernel :native-curve native-curve) total-length))


(define-object batten-surfaces (base-object)

  :input-slots
  ((kernel *batten-geometry-kernel*))

  :computed-slots
  ((regression-test-data
    (list
     ;; The bilinear patch on (0 0 0) (1 0 0) (0 1 0) (1 1 1) is z = u v
     ;; over the unit square, and its normal at the center is
     ;; (-1/2, -1/2, 1) normalized.
     (list :bilinear-points
           (every #'(lambda (uv)
                      (destructuring-bind (u v) uv
                        (bk-point-close? (make-point u v (* u v)) (the saddle (point u v)))))
                  (bk-uv-grid (the saddle) 4)))
     (list :bilinear-center-normal
           (let ((normal (the saddle (normal 0.5 0.5))))
             (bk-close? 0 (length-vector (cross-vectors normal (make-vector -0.5 -0.5 1))))))
     ;; A quarter cylinder of radius 2 and height 3: linear in u (up the
     ;; axis), the rational quadratic quarter circle in v.  Every point is
     ;; 2 from the axis, the height is 3 u, and every normal is a unit
     ;; vector perpendicular to the axis.
     (list :cylinder-rational (the cylinder rational?))
     (list :cylinder-on-cylinder
           (every #'(lambda (uv) (bk-close? 2 (bk-axis-distance (apply #'(lambda (u v) (the cylinder (point u v))) uv))))
                  (bk-uv-grid (the cylinder) 8)))
     (list :cylinder-height
           (every #'(lambda (u) (bk-close? (* 3 u) (get-z (the cylinder (point u 0.3)))))
                  (list 0 1/4 1/2 3/4 1)))
     (list :cylinder-normals
           (every #'(lambda (uv)
                      (destructuring-bind (u v) uv
                        (let ((point (the cylinder (point u v)))
                              (normal (the cylinder (normal u v))))
                          (and (bk-close? 1 (length-vector normal))
                               (bk-close? 0 (length-vector
                                             (cross-vectors normal (make-vector (get-x point) (get-y point) 0))))))))
                  (bk-uv-grid (the cylinder) 4)))
     ;; Its display mesh, which Batten tessellates itself: triangles whose
     ;; indices are all in the vertex array, every vertex on the cylinder,
     ;; and the mesh running from the bottom (z 0) to the top (z 3).
     (list :mesh-triangles
           (let ((count (length (the cylinder ifs-array))))
             (and (plusp count)
                  (every #'(lambda (polygon)
                             (and (eql (length polygon) 3)
                                  (every #'(lambda (index) (< -1 index count)) polygon)))
                         (the cylinder ifs-indices)))))
     (list :mesh-on-cylinder
           (every #'(lambda (vertex) (bk-close? 2 (bk-axis-distance vertex)))
                  (coerce (the cylinder ifs-array) 'list)))
     (list :mesh-full-height
           (let ((heights (map 'list #'get-z (the cylinder ifs-array))))
             (and (bk-close? 0 (reduce #'min heights)) (bk-close? 3 (reduce #'max heights)))))
     ;; The iso curves the display draws (native curves, wrapped here in
     ;; curve objects to measure them): along v, quarter circles of radius
     ;; 2; along u, vertical lines of length 3.
     (list :iso-circles
           (let ((isos (getf (the cylinder iso-curves) :v)))
             (and isos
                  (every #'(lambda (iso) (bk-close? pi (bk-native-curve-length (the kernel) iso))) isos))))
     (list :iso-lines
           (let ((isos (getf (the cylinder iso-curves) :u)))
             (and isos
                  (every #'(lambda (iso) (bk-close? 3 (bk-native-curve-length (the kernel) iso))) isos))))))

   (root-half (/ (sqrt 2d0) 2)))

  :hidden-objects
  ((saddle :type 'b-spline-surface :geometry-kernel (the kernel) :u-degree 1 :v-degree 1
           :control-points (list (list (make-point 0 0 0) (make-point 1 0 0))
                                 (list (make-point 0 1 0) (make-point 1 1 1))))
   (cylinder :type 'b-spline-surface :geometry-kernel (the kernel) :u-degree 1 :v-degree 2
             :u-knot-vector (list 0 0 1 1) :v-knot-vector (list 0 0 0 1 1 1)
             :control-points (list (list (make-point 2 0 0) (make-point 2 0 3))
                                   (list (make-point 2 2 0) (make-point 2 2 3))
                                   (list (make-point 0 2 0) (make-point 0 2 3)))
             :weights (list (list 1 1)
                            (list (the root-half) (the root-half))
                            (list 1 1)))))

(register-test-definition 'batten-surfaces)
