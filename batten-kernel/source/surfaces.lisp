;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;
;;; Surfaces on the Batten kernel, mirroring the SMLib kernel's NLib-backed
;;; surface methods (gdl frosting/smlib/source/methods.lisp) as curves.lisp
;;; mirrors its curve methods.  Gendl's control points are a list over v of
;;; lists over u; NLib's net is Pw[i][j], i along u and j along v.
;;;

(in-package :surf)

(defmethod make-b-spline-surface ((geometry-kernel batten-geometry-kernel) control-points
                                  weights u-degree u-knot-vector v-degree v-knot-vector)
  "N_SrfFromCPtsAndKnots (u_maksu2).  As the SMLib kernel: each control point
is multiplied by its weight unless the weight is 1, and the weights are kept
as given (unlike curves, a surface is not made non-rational when they are all
1)."
  (let* ((u-length (length (first control-points)))
         (v-length (length control-points))
         (pw (batten:make-cpoint-net u-length v-length))
         (j 0))
    (mapc #'(lambda (point-list weight-list)
              (let ((i 0))
                (mapc #'(lambda (point weight)
                          (let ((point (if (= weight 1) point (scalar*vector weight point))))
                            (setf (aref pw i j 0) (to-double-float (get-x point))
                                  (aref pw i j 1) (to-double-float (get-y point))
                                  (aref pw i j 2) (to-double-float (get-z point))
                                  (aref pw i j 3) (to-double-float weight)))
                          (incf i))
                      point-list weight-list))
              (incf j))
          control-points weights)
    (let ((u (map 'batten:real-vector #'to-double-float u-knot-vector))
          (v (map 'batten:real-vector #'to-double-float v-knot-vector)))
      (with-batten (make-b-spline-surface)
        (batten::srf-from-c-pts-and-knots
         (batten:%make-surface u-degree v-degree (batten:make-real-vector 0) (batten:make-real-vector 0)
                               (batten:make-cpoint-net 0 0))
         pw (1- u-length) (1- v-length) u-degree v-degree u v (1- (length u)) (1- (length v)))))))

;;; As for curves, there is no separate C++ surface.

(defmethod make-b-spline-surface* ((geometry-kernel batten-geometry-kernel) surface &key (schedule-finalization? t))
  (declare (ignore schedule-finalization?))
  surface)

(defmethod get-nurbs-from-surface ((geometry-kernel batten-geometry-kernel) surface)
  surface)

(defmethod is-surface-rational ((geometry-kernel batten-geometry-kernel) native-surface)
  "N_IsSrfRat (u_issurr)."
  (batten:surface-rational-p native-surface))

(defmethod get-surface-control-points ((geometry-kernel batten-geometry-kernel) native-surface)
  "(values points weights), each a list over v of lists over u, unweighted as
nlib-cpoint-to-gdl gives them."
  (let* ((pw (batten:surface-cpoints native-surface))
         (outer (let (rows)
                  (dotimes (j (array-dimension pw 1) (nreverse rows))
                    (let (row)
                      (dotimes (i (array-dimension pw 0))
                        (push (%bk-gdl-net-cpoint pw i j) row))
                      (push (nreverse row) rows))))))
    (values (mapcar #'(lambda (row) (mapcar #'(lambda (cpoint) (subseq cpoint 0 3)) row)) outer)
            (mapcar #'(lambda (row) (mapcar #'(lambda (cpoint) (aref cpoint 3)) row)) outer))))

(defmethod get-surface-b-spline-data ((geometry-kernel batten-geometry-kernel) surface)
  "(values control-points weights u-knots v-knots u-degree v-degree), as the
SMLib kernel."
  (multiple-value-bind (control-points weights) (get-surface-control-points geometry-kernel surface)
    (when (eql (first (first weights)) (- most-positive-double-float))
      (setq weights (make-list (length weights)
                               :initial-element (make-list (length (first weights)) :initial-element 1.0))))
    (values control-points weights
            (coerce (batten:surface-knots-u surface) 'list)
            (coerce (batten:surface-knots-v surface) 'list)
            (batten:surface-degree-u surface)
            (batten:surface-degree-v surface))))

(defmethod %get-point-on-surface ((geometry-kernel batten-geometry-kernel) surface u v)
  "N_SrfEvalPt (n_surevn), both flags +left+ (1)."
  (with-batten (%get-point-on-surface)
    (%bk-gdl-point (batten::srf-eval-pt surface (coerce u 'double-float) (coerce v 'double-float)
                                        batten:+left+ batten:+left+ (batten:make-point)))))

(defmethod get-surface-normal ((geometry-kernel batten-geometry-kernel) surface u v)
  "N_SrfEvalPtPtDerivNormal (n_surnor): (values normal point u-tangent
v-tangent)."
  (let ((p (batten:make-point)) (su (batten:make-point)) (sv (batten:make-point)) (n (batten:make-point)))
    (with-batten (get-surface-normal)
      (batten::srf-eval-pt-pt-deriv-normal surface (coerce u 'double-float) (coerce v 'double-float)
                                           batten:+left+ batten:+left+ p su sv n))
    (values (%bk-gdl-point n) (%bk-gdl-point p) (%bk-gdl-point su) (%bk-gdl-point sv))))

(defmethod surface-get-domain-components ((geometry-kernel batten-geometry-kernel) surface)
  "The parameter domain, from the knot vectors' ends (the SMLib kernel asks
its C++ surface, whose natural domain is the same)."
  (let* ((native (the-object surface native-surface))
         (ku (batten:surface-knots-u native))
         (kv (batten:surface-knots-v native)))
    (list :min (make-point (aref ku 0) (aref kv 0))
          :max (make-point (aref ku (1- (length ku))) (aref kv (1- (length kv)))))))

(defmethod get-iso-curves ((geometry-kernel batten-geometry-kernel) surface direction number)
  "NUMBER iso-curves of SURFACE in DIRECTION, evenly spaced across the
domain: N_SrfExtractIsoCrv (n_tooscx)."
  (unless number
    (warn ":isos and/or :isos in display-controls for ~s (~s) is missing for direction ~s" surface
          (the-object surface root-path) direction)
    (setq number (or (getf *isos-default* direction) 2)))
  (let* ((native (the-object surface native-surface))
         (knots (ecase direction
                  (:u (batten:surface-knots-v native))
                  (:v (batten:surface-knots-u native))))
         (lo (aref knots 0))
         (hi (aref knots (1- (length knots))))
         (dir (ecase direction (:u batten::+udir+) (:v batten::+vdir+))))
    (mapcar #'(lambda (fraction)
                (let ((parameter (+ lo (* (to-double-float fraction) (- hi lo)))))
                  (with-batten (get-iso-curves)
                    (batten::srf-extract-iso-crv native parameter dir))))
            (list-of-numbers 0 1 (/ (1- number))))))

;;; The display mesh: with no breps here, a surface is meshed by NLib's own
;;; tessellator (N_TessTrimmedSrf, through batten:tessellate-surface).

(defmethod kernel-meshes-surfaces-p ((geometry-kernel batten-geometry-kernel))
  t)

(defmethod surface-mesh ((geometry-kernel batten-geometry-kernel) surface &key tolerance)
  "(values vertices polygons) for SURFACE's whole domain: the tessellation's
vertices as Gendl points and its triangles as lists of their indexes,
counterclockwise in parameter space.  TOLERANCE (default a thousandth of the
surface's size) bounds how far a triangle strays from the surface."
  (multiple-value-bind (points triangles)
      (with-batten (surface-mesh)
        (batten:tessellate-surface (kernel-native-surface geometry-kernel surface) :tolerance tolerance))
    (let ((vertices (make-array (array-dimension points 0)))
          (polygons nil))
      (dotimes (i (length vertices))
        (setf (svref vertices i) (make-vector (aref points i 0) (aref points i 1) (aref points i 2))))
      (dotimes (j (array-dimension triangles 0))
        (push (list (aref triangles j 0) (aref triangles j 1) (aref triangles j 2)) polygons))
      (values vertices (nreverse polygons)))))
