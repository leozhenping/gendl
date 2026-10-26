;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;
;;; Curves on the Batten kernel.  Each method mirrors its SMLib-kernel
;;; counterpart (gdl frosting/smlib/source/methods.lisp) call for call: the
;;; same NLib routine (named in each docstring), the same arguments, the same
;;; conversions, so the two kernels give the same numbers.
;;;

(in-package :surf)

;;; ------------------------------------------------------------ construction

(defmethod make-b-spline-curve ((geometry-kernel batten-geometry-kernel) control-points
                                weights degree knot-vector)
  "N_CrvFromCPtsAndKnots (u_makcu2).  As the SMLib kernel: each control point
is multiplied by its weight unless the weight is 1, and when every weight is
near 1 the curve is made non-rational (w = +no-w+, MakeNRC)."
  (let* ((n+1 (length control-points))
         (pw (batten:make-cpoint-array n+1))
         (nonrational? (every #'(lambda (w) (near-to? w 1.0)) weights)))
    (let ((i 0))
      (mapc #'(lambda (point weight)
                (let ((point (if (= weight 1) point (scalar*vector weight point))))
                  (setf (aref pw i 0) (to-double-float (get-x point))
                        (aref pw i 1) (to-double-float (get-y point))
                        (aref pw i 2) (to-double-float (get-z point))
                        (aref pw i 3) (if nonrational? batten:+no-w+ (to-double-float weight))))
                (incf i))
            control-points weights))
    (let ((knots (map 'batten:real-vector #'to-double-float knot-vector)))
      (with-batten (make-b-spline-curve)
        (batten::crv-from-c-pts-and-knots
         (batten:%make-curve degree (batten:make-real-vector 0) (batten:make-cpoint-array 0))
         pw (1- n+1) degree knots (1- (length knots)))))))

(defmethod make-linear-curve ((geometry-kernel batten-geometry-kernel) start end)
  "N_CrvLineFromPtAndVector (lisp_n_curlin): from START along END - START."
  (with-batten (make-linear-curve)
    (batten::crv-line-from-pt-and-vector (%bk-point start) (%bk-point (subtract-vectors end start)))))

(defun %bk-arc-axes (orientation)
  "The x and y axes the SMLib kernel's arc constructors take from ORIENTATION:
a reference box's :right and :rear face normals."
  (let ((ref-box (make-object 'base-object :orientation orientation)))
    (values (%bk-point (the-object ref-box (face-normal-vector :right)))
            (%bk-point (the-object ref-box (face-normal-vector :rear))))))

(defmethod make-arc-curve ((geometry-kernel batten-geometry-kernel)
                           center orientation radius start-angle end-angle)
  "N_CreateCircArc (lisp_n_concir), quintic (flag 2), angles in degrees."
  (multiple-value-bind (x y) (%bk-arc-axes orientation)
    (with-batten (make-arc-curve)
      (batten::create-circ-arc (%bk-point center) x y (coerce radius 'double-float)
                               (coerce (radians-to-degrees start-angle) 'double-float)
                               (coerce (radians-to-degrees end-angle) 'double-float)
                               2))))

(defmethod make-elliptical-curve ((geometry-kernel batten-geometry-kernel)
                                  center orientation minor-axis-length major-axis-length start-angle end-angle)
  "N_CreateEllipticalArc (lisp_n_conell), quintic, half-axes major then minor."
  (multiple-value-bind (x y) (%bk-arc-axes orientation)
    (with-batten (make-elliptical-curve)
      (batten::create-elliptical-arc (%bk-point center) x y
                                     (coerce (half major-axis-length) 'double-float)
                                     (coerce (half minor-axis-length) 'double-float)
                                     (coerce (radians-to-degrees start-angle) 'double-float)
                                     (coerce (radians-to-degrees end-angle) 'double-float)
                                     2))))

(defmethod make-conic-curve ((geometry-kernel batten-geometry-kernel) p0 t0 p2 t2 p)
  "N_CreateConicArc (lisp_n_conarc)."
  (with-batten (make-conic-curve)
    (batten::create-conic-arc (%bk-point p0) (%bk-point t0) (%bk-point p2) (%bk-point t2) (%bk-point p))))

(defun %bk-point-array (points)
  "A Batten point-array of Gendl POINTS."
  (let ((array (batten:make-point-array (length points))) (i 0))
    (dolist (point points array)
      (setf (aref array i 0) (to-double-float (get-x point))
            (aref array i 1) (to-double-float (get-y point))
            (aref array i 2) (to-double-float (get-z point)))
      (incf i))))

(defmethod interpolate-curve ((geometry-kernel batten-geometry-kernel) points degree parameterization
                              &key vectors vector-type interpolant?
                                   (tolerance *3d-approximation-tolerance-default*)
                                   (knot-multiplicity :single)
                                   (closed? (coincident-point? (first points) (lastcar points))))
  "The SMLib kernel's fitting, routine for routine.  Not an interpolant: the
approximation N_FitCrvApprox (n_fitcae; closed when the ends meet), then
N_CrvRemoveAllKnots (n_toocrr) within TOLERANCE.  An interpolant: without
VECTORS, N_FitCrvApproxClosedConditions (n_fitgcc) closed or N_FitCrvInterp
(n_fitgci) open; with them, by VECTOR-TYPE, N_FitCrvFirstDeriv (n_fitcfd,
:tangents), N_FitCrvPtsNormals (n_fitptn, :normals) or N_FitCrvDerivs
(n_fitgcd, :first-last, the end vectors scaled to the data's chord length)."
  (let* ((n (1- (length points)))
         (pts (%bk-point-array points))
         (tolerance (to-double-float tolerance))
         (par (%bk-parameterization parameterization)))
    (let ((curve
            (with-batten (interpolate-curve)
              (cond ((null interpolant?)
                     (batten::fit-crv-approx pts n (if closed? 1 0) (if closed? 2 1) degree tolerance
                                             (ecase knot-multiplicity
                                               (:single batten::+single+) (:multiple batten::+multiple+))))
                    ((null vectors)
                     (if closed?
                         (progn
                           (unless (coincident-point? (first points) (lastcar points))
                             (error "First and last point must be coincident for a closed curve fit."))
                           (batten::fit-crv-approx-closed-conditions pts n degree nil 0 par))
                         (batten::fit-crv-interp pts n degree par)))
                    (t
                     (ecase vector-type
                       (:tangents (batten::fit-crv-first-deriv pts (%bk-point-array vectors) n degree
                                                               batten::+tangent+ par))
                       (:normals (batten::fit-crv-pts-normals pts (%bk-point-array vectors) n degree))
                       (:first-last
                        (let ((chord (let ((total 0))
                                       (mapc #'(lambda (p q) (setq total (+ total (3d-distance p q))))
                                             points (rest points))
                                       total)))
                          (batten::fit-crv-derivs pts n degree
                                                  (%bk-point (scalar*vector chord (unitize-vector (first vectors))))
                                                  (%bk-point (scalar*vector chord (unitize-vector (second vectors))))
                                                  par)))))))))
      (if (null interpolant?)
          (with-batten (remove-knots-from-curve) (batten::crv-remove-all-knots curve tolerance))
          curve))))

;;; ------------------------------------------------------------ the "iw" side

;;; The SMLib kernel keeps a C++ curve beside the NLib one; here there is one
;;; object, so the conversions are the identity and a copy is a copy.

(defmethod make-b-spline-curve* ((geometry-kernel batten-geometry-kernel) curve &key (schedule-finalization? t))
  (declare (ignore schedule-finalization?))
  curve)

(defmethod get-nurbs-from-curve ((geometry-kernel batten-geometry-kernel) curve)
  curve)

(defmethod iw-copy-curve ((geometry-kernel batten-geometry-kernel) curve &key finalize?)
  (declare (ignore finalize?))
  (with-batten (iw-copy-curve) (batten::crv-copy curve)))

;;; --------------------------------------------------------------- accessors

(defmethod get-curve-parameter-bounds ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvGetParamBounds (u_curpar)."
  (batten::crv-get-param-bounds curve))

(defmethod is-curve-rational ((geometry-kernel batten-geometry-kernel) curve)
  "N_IsCrvRat (u_iscurr)."
  (batten:curve-rational-p curve))

(defmethod get-curve-control-points ((geometry-kernel batten-geometry-kernel) curve)
  "The control points and weights, unweighted as nlib-cpoint-to-gdl gives them."
  (let ((pw (batten:curve-cpoints curve)) points weights)
    (dotimes (i (array-dimension pw 0))
      (let ((cpoint (%bk-gdl-cpoint pw i)))
        (push (subseq cpoint 0 3) points)
        (push (aref cpoint 3) weights)))
    (values (nreverse points) (nreverse weights))))

(defmethod get-curve-b-spline-data ((geometry-kernel batten-geometry-kernel) curve)
  "(values control-points weights knots degree), as the SMLib kernel."
  (multiple-value-bind (control-points weights) (get-curve-control-points geometry-kernel curve)
    (values control-points weights
            (coerce (batten:curve-knots curve) 'list)
            (batten:curve-degree curve))))

(defmethod curve-extent ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvGetBBoxMaxDiagDist (n_curext)."
  (with-batten (curve-extent) (batten::crv-get-b-box-max-diag-dist curve)))

(defmethod max-second-deriv ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvGetMax2ndDeriv (n_curbsd)."
  (with-batten (max-second-deriv) (batten::crv-get-max-2nd-deriv curve)))

;;; -------------------------------------------------------------- evaluation

(defmethod %get-point-on-curve ((geometry-kernel batten-geometry-kernel) curve parameter)
  "N_CrvEval (n_curevn), FLG +left+ (1) as the SMLib kernel passes."
  (with-batten (%get-point-on-curve)
    (%bk-gdl-point (batten::crv-eval curve (coerce parameter 'double-float) batten:+left+
                                     (batten:make-point)))))

(defmethod get-curve-tangent ((geometry-kernel batten-geometry-kernel) curve parameter)
  "N_CrvEvalTangent (n_curtan): (values unit-tangent point)."
  (let ((p (batten:make-point)) (tv (batten:make-point)))
    (with-batten (get-curve-tangent)
      (batten::crv-eval-tangent curve (coerce parameter 'double-float) batten:+left+ p tv))
    (values (%bk-gdl-point tv) (%bk-gdl-point p))))

(defmethod get-curve-curvature ((geometry-kernel batten-geometry-kernel) curve parameter)
  "N_CrvEvalCurvature (n_curcrv), called as the SMLib kernel calls it: once
without the osculating circle to see whether there is curvature, then again
with it if there is.  (values tangent point radius center normal
center-minus-point), the last four nil without curvature."
  (let ((u (coerce parameter 'double-float))
        (p (batten:make-point)) (tv (batten:make-point))
        (c (batten:make-point)) (nv (batten:make-point)))
    (with-batten (get-curve-curvature)
      (let* ((kappa (batten::crv-eval-curvature curve u batten:+left+ p tv 0 c nv))
             (has-curvature? (not (zerop kappa))))
        (setq kappa (batten::crv-eval-curvature curve u batten:+left+ p tv
                                                (if has-curvature? 1 0) c nv))
        (values (%bk-gdl-point tv) (%bk-gdl-point p)
                (when has-curvature? (/ kappa))
                (when has-curvature? (%bk-gdl-point c))
                (when has-curvature? (%bk-gdl-point nv))
                (when has-curvature? (subtract-vectors (%bk-gdl-point c) (%bk-gdl-point p))))))))

(defmethod get-curve-total-length ((geometry-kernel batten-geometry-kernel) curve u1 u2 tolerance tolerance-type)
  "N_CrvArcLength (n_gprcle).  CURVE is the Gendl curve object, as for the
SMLib kernel."
  (with-batten (get-curve-total-length)
    (batten::crv-arc-length (kernel-native-curve geometry-kernel curve)
                            (to-double-float u1) (to-double-float u2)
                            (to-double-float tolerance) (%bk-tolerance-flag tolerance-type))))

(defmethod get-point-at-arc-length ((geometry-kernel batten-geometry-kernel) curve percentage
                                    &key (tolerance *zero-epsilon*))
  "N_CrvPercentageAlongPt (n_gprpal), relative tolerance, PERCENTAGE pinned to
[0, 0.999] as the SMLib kernel pins it: (values point parameter)."
  (let ((percentage (to-double-float percentage))
        (tolerance (to-double-float tolerance))
        (p (batten:make-point)))
    (when (minusp percentage) (setq percentage 0.0d0))
    (when (>= percentage 1.0d0) (setq percentage 0.999d0))
    (multiple-value-bind (length parameter)
        (with-batten (get-point-at-arc-length)
          (batten::crv-percentage-along-pt curve percentage tolerance tolerance batten::+relative+ -1d0 p))
      (declare (ignore length))
      (values (%bk-gdl-point p) parameter))))

;;; ------------------------------------------------------- derived curves

(defmethod curve-reverse ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvReverse (n_currev): a fresh reversed curve."
  (with-batten (curve-reverse) (batten::crv-reverse curve)))

(defmethod get-curve-first-derivative ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvNonRatGetFirstDeriv (n_symcnd), D = 1."
  (with-batten (get-curve-first-derivative) (batten::crv-non-rat-get-first-deriv curve 1)))

(defmethod get-curve-second-derivative ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvGetRatSecondDeriv (n_symcr2)."
  (with-batten (get-curve-second-derivative) (batten::crv-get-rat-second-deriv curve)))

(defmethod decomposed-curves ((geometry-kernel batten-geometry-kernel) curve)
  "N_CrvDecomposeContinuity (n_tooccp): the pieces, as a list."
  (with-batten (decomposed-curves) (coerce (batten::crv-decompose-continuity curve) 'list)))

;;; --------------------------------------------------------------- display

(defmethod nurbs-to-beziers ((geometry-kernel batten-geometry-kernel) native-curve tolerance nonrational-degree
                             parameterization maintain-end-tangents? container rational? &key control-points-only?)
  "The SMLib kernel's display path: a non-rational curve of degree above 3 is
reduced to cubic one degree at a time (N_CrvReduceDegreeOnce, within the
container's measure); failing that, or for a rational or non-cubic curve, it
is approximated by a non-rational one (N_ApproxNurbsWithNonRatCrv); then it is
cut into Bezier pieces (N_CrvDecomposeBez).  With CONTROL-POINTS-ONLY? the
pieces' control points, else the pieces."
  (flet ((nonrational-beziers (curve)
           (let ((beziers (coerce (with-batten (nurbs-to-beziers) (batten::crv-decompose-bez curve)) 'list)))
             (if control-points-only?
                 (mapcar #'(lambda (bezier) (get-curve-control-points geometry-kernel bezier)) beziers)
                 beziers))))
    (let ((degree (the-object container degree)))
      (when (and (not rational?) (> degree 3))
        (let ((reduce-tolerance (the-object container measure))
              (reduced native-curve)
              fail)
          (do () ((not (and (not fail) (> degree 3))))
            (let ((next (%bk-reduce-curve-degree reduced reduce-tolerance)))
              (if next
                  (setq reduced next degree (1- degree))
                  (setq fail t))))
          (unless fail
            (return-from nurbs-to-beziers (nonrational-beziers reduced)))))
      (if (or rational? (/= degree 3))
          (let ((nonrational
                  (handler-case
                      (with-batten (nurbs-to-beziers)
                        (batten::approx-nurbs-with-non-rat-crv native-curve (to-double-float tolerance)
                                                               nonrational-degree
                                                               (%bk-parameterization parameterization)
                                                               (if maintain-end-tangents? 1 0)))
                    (error (e)
                      (warn "Failed to approximate curve with N_ApproxNurbsWithNonRatCrv: ~a" e)
                      nil))))
            (when nonrational (nonrational-beziers nonrational)))
          (nonrational-beziers native-curve)))))

(defun %bk-reduce-curve-degree (curve tolerance)
  "N_CrvReduceDegreeOnce (n_toocdr): CURVE one degree lower within TOLERANCE,
or nil when it cannot be (the SMLib kernel's reduce-curve-degree).  An NLib
error is an error there too, not a nil."
  (multiple-value-bind (reduced? reduced)
      (with-batten (reduce-curve-degree)
        (batten::crv-reduce-degree-once curve (to-double-float tolerance)))
    (when (and reduced? (not (eql reduced? 0))) reduced)))
