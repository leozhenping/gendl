;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

;;
;; OpenUSD lenses for NURBS curves, NURBS surfaces, exact omniSolid BrepArray
;; solids (via smlib/kernel/usd-brep-export.cpp), and UsdPhysics mass/inertia
;; properties (from SMLib precise-properties).
;;
;; Representation modes on the usd format:
;;   :both (default) -- emit exact omniSolid BrepArray paired with a companion
;;                      UsdGeomMesh linked via custom rel BrepSource = <../Brep>.
;;                      Steps aside cleanly to mesh-only on older SMLib kernels
;;                      (such as 8.11.0) that lack GendlUsdBrep_Create.
;;   :mesh           -- emit UsdGeomMesh only.
;;   :brep           -- emit exact omniSolid BrepArray only (or pending marker
;;                      on older SMLib kernels).
;;

(define-lens (usd surface) ()
  :output-functions
  ((shape
    ()
    (multiple-value-bind (control-points weights u-knots v-knots u-degree v-degree)
        (ignore-errors (get-surface-b-spline-data (the geometry-kernel) (the native-surface)))
      (if control-points
          (let ((local-cps (mapcar #'(lambda (row)
                                       (mapcar #'(lambda (pt) (the (global-to-local* pt))) row))
                                   control-points)))
            (geom-base::usd-write-nurbs-patch-prim
             *stream* (format-slot %indent%) "NurbsSurface"
             local-cps weights u-knots v-knots u-degree v-degree self))
          (geom-base::usd-write-welded-object-mesh
           *stream* (format-slot %indent%) "SurfaceMesh" self))))))


(define-lens (usd curve) ()
  :output-functions
  ((shape
    ()
    (let* ((total-points *curve-chords*)
           (pts (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                        (the (equi-spaced-points total-points)))))
      (geom-base::usd-write-basis-curves-prim
       *stream* (format-slot %indent%) "Curve" (list pts) self)))))


;;
;; UsdPhysics mass/inertia specialization for exact B-rep solids.
;;

(defmethod geom-base::usd-object-physics-data ((object brep))
  (multiple-value-bind (area volume raw-mass moments)
      (ignore-errors (the-object object (precise-properties)))
    (declare (ignore area raw-mass))
    (when (and (numberp volume) (> volume 1d-12) (listp moments))
      (let* ((density (coerce (or (ignore-errors (the-object object density)) 1d0) 'double-float))
             (mass (* density (coerce volume 'double-float)))
             (cog (ignore-errors (the-object object center-of-gravity)))
             (vm (getf moments :volume-moments-of-inertia))
             (vp (getf moments :volume-products-of-inertia)))
        (when (and cog vm vp (> mass 0d0))
          (let* ((v (coerce volume 'double-float))
                 (cx (coerce (get-x cog) 'double-float))
                 (cy (coerce (get-y cog) 'double-float))
                 (cz (coerce (get-z cog) 'double-float))
                 ;; Central second moments in world frame (scaled by density)
                 (mxx (* density (- (coerce (aref vm 0) 'double-float) (* v cx cx))))
                 (myy (* density (- (coerce (aref vm 1) 'double-float) (* v cy cy))))
                 (mzz (* density (- (coerce (aref vm 2) 'double-float) (* v cz cz))))
                 ;; SMLib volume-products-of-inertia order is (yz, xz, xy)
                 (myz (* density (- (coerce (aref vp 0) 'double-float) (* v cy cz))))
                 (mxz (* density (- (coerce (aref vp 1) 'double-float) (* v cx cz))))
                 (mxy (* density (- (coerce (aref vp 2) 'double-float) (* v cx cy))))
                 ;; World rigid-body inertia tensor about center of mass
                 (jw (make-array '(3 3) :element-type 'double-float)))
            (setf (aref jw 0 0) (+ myy mzz) (aref jw 0 1) (- mxy)     (aref jw 0 2) (- mxz)
                  (aref jw 1 0) (- mxy)     (aref jw 1 1) (+ mxx mzz) (aref jw 1 2) (- myz)
                  (aref jw 2 0) (- mxz)     (aref jw 2 1) (- myz)     (aref jw 2 2) (+ mxx myy))
            ;; Transform CoM and inertia tensor into object's local frame (rows of R = right, rear, top)
            (let* ((local-cog (the-object object (global-to-local* cog)))
                   (ori (ignore-errors (the-object object orientation*)))
                   (jl (if ori
                           (let ((r (make-array '(3 3) :element-type 'double-float))
                                 (tmp (make-array '(3 3) :element-type 'double-float))
                                 (res (make-array '(3 3) :element-type 'double-float)))
                             (dotimes (i 3)
                               (dotimes (j 3)
                                 (setf (aref r i j) (coerce (aref ori i j) 'double-float))))
                             ;; tmp = R * Jw
                             (dotimes (i 3)
                               (dotimes (j 3)
                                 (setf (aref tmp i j)
                                       (+ (* (aref r i 0) (aref jw 0 j))
                                          (* (aref r i 1) (aref jw 1 j))
                                          (* (aref r i 2) (aref jw 2 j))))))
                             ;; res = tmp * R^T
                             (dotimes (i 3)
                               (dotimes (j 3)
                                 (setf (aref res i j)
                                       (+ (* (aref tmp i 0) (aref r j 0))
                                          (* (aref tmp i 1) (aref r j 1))
                                          (* (aref tmp i 2) (aref r j 2))))))
                             res)
                           jw)))
              (multiple-value-bind (evals evecs)
                  (geom-base:usd-jacobi-eigensolve-3x3
                   (aref jl 0 0) (aref jl 0 1) (aref jl 0 2)
                   (aref jl 1 1) (aref jl 1 2) (aref jl 2 2))
                (list :mass mass
                      :center-of-mass (list (coerce (get-x local-cog) 'double-float)
                                            (coerce (get-y local-cog) 'double-float)
                                            (coerce (get-z local-cog) 'double-float))
                      :diagonal-inertia (list (aref evals 0) (aref evals 1) (aref evals 2))
                      :principal-axes (geom-base:usd-rotation-matrix-to-quat evecs))))))))))


;;
;; Exact omniSolid BrepArray formatting helpers.
;;

(defun usd-write-uint-array-attr (stream indent attr-name vec)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform uint[] ~a = [" attr-name)
  (dotimes (i (length vec))
    (when (plusp i) (write-string ", " stream))
    (geom-base::usd-write-uint stream (aref vec i)))
  (write-char #\] stream) (terpri stream))

(defun usd-write-double-array-attr (stream indent attr-name vec)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform double[] ~a = [" attr-name)
  (dotimes (i (length vec))
    (when (plusp i) (write-string ", " stream))
    (geom-base::usd-write-double stream (aref vec i)))
  (write-char #\] stream) (terpri stream))

(defun usd-write-double2-array-attr (stream indent attr-name vec)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform double2[] ~a = [" attr-name)
  (let ((n (floor (length vec) 2)))
    (dotimes (i n)
      (when (plusp i) (write-string ", " stream))
      (let ((k (* 2 i)))
        (write-char #\( stream)
        (geom-base::usd-write-double stream (aref vec k))
        (write-string ", " stream)
        (geom-base::usd-write-double stream (aref vec (1+ k)))
        (write-char #\) stream))))
  (write-char #\] stream) (terpri stream))

(defun usd-write-vec3d-array-attr (stream indent usd-type attr-name vec)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform ~a[] ~a = [" usd-type attr-name)
  (let ((n (floor (length vec) 3)))
    (dotimes (i n)
      (when (plusp i) (write-string ", " stream))
      (let ((k (* 3 i)))
        (write-char #\( stream)
        (geom-base::usd-write-double stream (aref vec k))
        (write-string ", " stream)
        (geom-base::usd-write-double stream (aref vec (+ k 1)))
        (write-string ", " stream)
        (geom-base::usd-write-double stream (aref vec (+ k 2)))
        (write-char #\) stream))))
  (write-char #\] stream) (terpri stream))

(defun usd-write-int2-array-attr (stream indent attr-name vec)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform int2[] ~a = [" attr-name)
  (let ((n (floor (length vec) 2)))
    (dotimes (i n)
      (when (plusp i) (write-string ", " stream))
      (let ((k (* 2 i)))
        (write-char #\( stream)
        (geom-base::usd-write-int stream (aref vec k))
        (write-string ", " stream)
        (geom-base::usd-write-int stream (aref vec (1+ k)))
        (write-char #\) stream))))
  (write-char #\] stream) (terpri stream))

(defun usd-write-token-array-attr (stream indent attr-name vec lookup)
  (geom-base::usd-write-indent stream indent)
  (format stream "uniform token[] ~a = [" attr-name)
  (dotimes (i (length vec))
    (when (plusp i) (write-string ", " stream))
    (format stream "\"~a\"" (funcall lookup (aref vec i))))
  (format stream "]~%"))

(defun usd-surface-type-token (code)
  (ecase code
    (0 "BrepSurfaceNurbAPI")
    (1 "BrepSurfacePlaneAPI")
    (2 "BrepSurfaceCylinderAPI")
    (3 "BrepSurfaceConeAPI")
    (4 "BrepSurfaceSphereAPI")
    (5 "BrepSurfaceTorusAPI")))

(defun usd-brep-world-to-local (brep)
  "Return a 12-double vector [ox oy oz r0x r0y r0z r1x r1y r1z r2x r2y r2z]
mapping world coordinates into BREP's local Xform frame, or NIL if identity."
  (let ((center (ignore-errors (the-object brep center)))
        (ori (ignore-errors (the-object brep orientation*))))
    (unless (geom-base::usd-identity-transform-p ori center)
      (let ((vec (make-array 12 :element-type 'double-float)))
        (setf (aref vec 0) (if center (coerce (get-x center) 'double-float) 0d0)
              (aref vec 1) (if center (coerce (get-y center) 'double-float) 0d0)
              (aref vec 2) (if center (coerce (get-z center) 'double-float) 0d0)
              (aref vec 3) (if ori (coerce (aref ori 0 0) 'double-float) 1d0)
              (aref vec 4) (if ori (coerce (aref ori 0 1) 'double-float) 0d0)
              (aref vec 5) (if ori (coerce (aref ori 0 2) 'double-float) 0d0)
              (aref vec 6) (if ori (coerce (aref ori 1 0) 'double-float) 0d0)
              (aref vec 7) (if ori (coerce (aref ori 1 1) 'double-float) 1d0)
              (aref vec 8) (if ori (coerce (aref ori 1 2) 'double-float) 0d0)
              (aref vec 9) (if ori (coerce (aref ori 2 0) 'double-float) 0d0)
              (aref vec 10) (if ori (coerce (aref ori 2 1) 'double-float) 0d0)
              (aref vec 11) (if ori (coerce (aref ori 2 2) 'double-float) 1d0))
        vec))))

(defun usd-write-brep-array-prim (stream indent prim-name object data)
  "Write an exact OpenUSD omniSolid BrepArray prim from extracted DATA plist."
  (let* ((a-ind (1+ indent))
         (mat-path (geom-base::usd-register-material object))
         (v-pos (getf data :vertex-point-positions))
         (sp-pos (getf data :shell-point-positions))
         (e-cvs (getf data :edge-nurb-cvs))
         (we-cvs (getf data :wire-edge-nurb-cvs))
         (has-uv? (getf data :has-uv-curves?))
         (p-ori (getf data :surf-plane-origin))
         (cy-rad (getf data :surf-cyl-radius))
         (co-rad (getf data :surf-cone-radius))
         (sp-rad (getf data :surf-sph-radius))
         (to-maj (getf data :surf-tor-major-radius))
         (sn-cvs (getf data :surf-nurb-cvs))
         (extent (getf data :brep-extent))
         (apis nil))
    (when mat-path (push "MaterialBindingAPI" apis))
    (when (plusp (length v-pos))  (push "BrepPointAPI:vertexPoint" apis))
    (when (plusp (length sp-pos)) (push "BrepPointAPI:shellPoint" apis))
    (when (plusp (length e-cvs))  (push "BrepCurve3dNurbAPI:edge3dNurb" apis))
    (when (plusp (length we-cvs)) (push "BrepCurve3dNurbAPI:wireEdge3dNurb" apis))
    (when has-uv?                 (push "BrepCurveUvNurbAPI" apis))
    (when (plusp (length p-ori))  (push "BrepSurfacePlaneAPI" apis))
    (when (plusp (length cy-rad)) (push "BrepSurfaceCylinderAPI" apis))
    (when (plusp (length co-rad)) (push "BrepSurfaceConeAPI" apis))
    (when (plusp (length sp-rad)) (push "BrepSurfaceSphereAPI" apis))
    (when (plusp (length to-maj)) (push "BrepSurfaceTorusAPI" apis))
    (when (plusp (length sn-cvs)) (push "BrepSurfaceNurbAPI" apis))
    (setq apis (nreverse apis))

    (geom-base::usd-write-indent stream indent)
    (format stream "def BrepArray \"~a\" (~%" (geom-base::usd-prim-name prim-name "Brep"))
    (when apis
      (geom-base::usd-write-indent stream a-ind)
      (format stream "prepend apiSchemas = [~{\"~a\"~^, ~}]~%" apis))
    (geom-base::usd-write-indent stream a-ind)
    (format stream "customData = {~%")
    (geom-base::usd-write-indent stream (1+ a-ind))
    (format stream "string source = \"Gendl\"~%")
    (geom-base::usd-write-indent stream a-ind)
    (format stream "}~%")
    (geom-base::usd-write-indent stream indent)
    (format stream ")~%")
    (geom-base::usd-write-indent stream indent)
    (format stream "{~%")

    ;; Boundable extent (float3[]) & material binding
    (when (= (length extent) 6)
      (geom-base::usd-write-indent stream a-ind)
      (format stream "uniform float3[] extent = [(~a, ~a, ~a), (~a, ~a, ~a)]~%"
              (geom-base::usd-number (aref extent 0))
              (geom-base::usd-number (aref extent 1))
              (geom-base::usd-number (aref extent 2))
              (geom-base::usd-number (aref extent 3))
              (geom-base::usd-number (aref extent 4))
              (geom-base::usd-number (aref extent 5))))
    (when mat-path
      (geom-base::usd-write-indent stream a-ind)
      (format stream "rel material:binding = <~a>~%" mat-path))

    ;; Base BrepArray topology attributes
    (usd-write-vec3d-array-attr stream a-ind "double3" "brep:extent" extent)
    (usd-write-double-array-attr stream a-ind "brep:intersectTol3d" (getf data :brep-intersect-tol3d))
    (usd-write-uint-array-attr stream a-ind "brep:regionCount" (getf data :brep-region-count))

    (usd-write-uint-array-attr stream a-ind "region:shellCount" (getf data :region-shell-count))
    (usd-write-token-array-attr stream a-ind "region:type" (getf data :region-type)
                                #'(lambda (c) (if (zerop c) "solidRegion" "voidRegion")))

    (usd-write-uint-array-attr stream a-ind "shell:faceuseCount" (getf data :shell-faceuse-count))
    (usd-write-token-array-attr stream a-ind "shell:pointType" (getf data :shell-point-type)
                                #'(lambda (c) (if (zerop c) "none" "BrepPointAPI")))
    (usd-write-uint-array-attr stream a-ind "shell:wireEdgeCount" (getf data :shell-wire-edge-count))

    (usd-write-uint-array-attr stream a-ind "faceuse:faceIndex" (getf data :faceuse-face-index))
    (usd-write-token-array-attr stream a-ind "faceuse:orientationType" (getf data :faceuse-orientation-type)
                                #'(lambda (c) (if (zerop c) "same" "opposite")))

    (usd-write-uint-array-attr stream a-ind "face:loopCount" (getf data :face-loop-count))
    (usd-write-double2-array-attr stream a-ind "face:range" (getf data :face-range))
    (usd-write-token-array-attr stream a-ind "face:surfaceType" (getf data :face-surface-type)
                                #'usd-surface-type-token)
    (usd-write-token-array-attr stream a-ind "face:trimType" (getf data :face-trim-type)
                                #'(lambda (c) (if (zerop c) "general" "rectangular")))

    (usd-write-uint-array-attr stream a-ind "loop:edgeuseCount" (getf data :loop-edgeuse-count))
    (usd-write-uint-array-attr stream a-ind "loop:vertexIndex" (getf data :loop-vertex-index))

    (usd-write-uint-array-attr stream a-ind "edgeuse:edgeIndex" (getf data :edgeuse-edge-index))
    (usd-write-uint-array-attr stream a-ind "edgeuse:nextRadialEUIndex" (getf data :edgeuse-next-radial-eu-index))
    (usd-write-token-array-attr stream a-ind "edgeuse:orientationType" (getf data :edgeuse-orientation-type)
                                #'(lambda (c) (if (zerop c) "same" "opposite")))
    (usd-write-token-array-attr stream a-ind "edgeuse:thisRadialEntryType" (getf data :edgeuse-this-radial-entry)
                                #'(lambda (c) (if (zerop c) "topEntry" "bottomEntry")))

    (usd-write-token-array-attr stream a-ind "edge:curveType" (getf data :edge-curve-type)
                                #'(lambda (c) (declare (ignore c)) "BrepCurve3dNurbAPI"))
    (usd-write-double-array-attr stream a-ind "edge:range" (getf data :edge-range))
    (usd-write-int2-array-attr stream a-ind "edge:vertexIndices" (getf data :edge-vertex-indices))

    (usd-write-token-array-attr stream a-ind "wireEdge:curveType" (getf data :wire-edge-curve-type)
                                #'(lambda (c) (declare (ignore c)) "BrepCurve3dNurbAPI"))
    (usd-write-double-array-attr stream a-ind "wireEdge:range" (getf data :wire-edge-range))
    (usd-write-int2-array-attr stream a-ind "wireEdge:vertexIndices" (getf data :wire-edge-vertex-indices))

    (usd-write-token-array-attr stream a-ind "vertex:pointType" (getf data :vertex-point-type)
                                #'(lambda (c) (declare (ignore c)) "BrepPointAPI"))

    ;; Populated geometry APIs
    (when (plusp (length v-pos))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:vertexPoint:point:position" v-pos))
    (when (plusp (length sp-pos))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:shellPoint:point:position" sp-pos))

    (when (plusp (length e-cvs))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:edge3dNurb:curve3d:nurb:controlVertices" e-cvs)
      (usd-write-double-array-attr stream a-ind "brep:edge3dNurb:curve3d:nurb:knots" (getf data :edge-nurb-knots))
      (usd-write-uint-array-attr stream a-ind "brep:edge3dNurb:curve3d:nurb:order" (getf data :edge-nurb-order))
      (usd-write-uint-array-attr stream a-ind "brep:edge3dNurb:curve3d:nurb:vertexCount" (getf data :edge-nurb-vertex-count))
      (usd-write-double-array-attr stream a-ind "brep:edge3dNurb:curve3d:nurb:weights" (getf data :edge-nurb-weights)))

    (when (plusp (length we-cvs))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:wireEdge3dNurb:curve3d:nurb:controlVertices" we-cvs)
      (usd-write-double-array-attr stream a-ind "brep:wireEdge3dNurb:curve3d:nurb:knots" (getf data :wire-edge-nurb-knots))
      (usd-write-uint-array-attr stream a-ind "brep:wireEdge3dNurb:curve3d:nurb:order" (getf data :wire-edge-nurb-order))
      (usd-write-uint-array-attr stream a-ind "brep:wireEdge3dNurb:curve3d:nurb:vertexCount" (getf data :wire-edge-nurb-vertex-count))
      (usd-write-double-array-attr stream a-ind "brep:wireEdge3dNurb:curve3d:nurb:weights" (getf data :wire-edge-nurb-weights)))

    (when has-uv?
      (usd-write-double2-array-attr stream a-ind "brep:curveUv:nurb:controlVertices" (getf data :uv-nurb-cvs))
      (usd-write-double-array-attr stream a-ind "brep:curveUv:nurb:knots" (getf data :uv-nurb-knots))
      (usd-write-uint-array-attr stream a-ind "brep:curveUv:nurb:order" (getf data :uv-nurb-order))
      (usd-write-uint-array-attr stream a-ind "brep:curveUv:nurb:vertexCount" (getf data :uv-nurb-vertex-count))
      (usd-write-double-array-attr stream a-ind "brep:curveUv:nurb:weights" (getf data :uv-nurb-weights)))

    (when (plusp (length p-ori))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:plane:axis" (getf data :surf-plane-axis))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:plane:origin" p-ori)
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:plane:refDirection" (getf data :surf-plane-ref-dir)))

    (when (plusp (length cy-rad))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:cylinder:axis" (getf data :surf-cyl-axis))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:cylinder:origin" (getf data :surf-cyl-origin))
      (usd-write-double-array-attr stream a-ind "brep:surface:cylinder:radius" cy-rad)
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:cylinder:refDirection" (getf data :surf-cyl-ref-dir)))

    (when (plusp (length co-rad))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:cone:axis" (getf data :surf-cone-axis))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:cone:origin" (getf data :surf-cone-origin))
      (usd-write-double-array-attr stream a-ind "brep:surface:cone:radius" co-rad)
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:cone:refDirection" (getf data :surf-cone-ref-dir))
      (usd-write-double-array-attr stream a-ind "brep:surface:cone:semiAngle" (getf data :surf-cone-semi-angle)))

    (when (plusp (length sp-rad))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:sphere:axis" (getf data :surf-sph-axis))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:sphere:center" (getf data :surf-sph-center))
      (usd-write-double-array-attr stream a-ind "brep:surface:sphere:radius" sp-rad)
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:sphere:refDirection" (getf data :surf-sph-ref-dir)))

    (when (plusp (length to-maj))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:torus:axis" (getf data :surf-tor-axis))
      (usd-write-double-array-attr stream a-ind "brep:surface:torus:majorRadius" to-maj)
      (usd-write-double-array-attr stream a-ind "brep:surface:torus:minorRadius" (getf data :surf-tor-minor-radius))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:torus:origin" (getf data :surf-tor-origin))
      (usd-write-vec3d-array-attr stream a-ind "vector3d" "brep:surface:torus:refDirection" (getf data :surf-tor-ref-dir)))

    (when (plusp (length sn-cvs))
      (usd-write-vec3d-array-attr stream a-ind "point3d" "brep:surface:nurb:controlVertices" sn-cvs)
      (usd-write-double-array-attr stream a-ind "brep:surface:nurb:uKnots" (getf data :surf-nurb-u-knots))
      (usd-write-uint-array-attr stream a-ind "brep:surface:nurb:uOrder" (getf data :surf-nurb-u-order))
      (usd-write-uint-array-attr stream a-ind "brep:surface:nurb:uVertexCount" (getf data :surf-nurb-u-vertex-count))
      (usd-write-double-array-attr stream a-ind "brep:surface:nurb:vKnots" (getf data :surf-nurb-v-knots))
      (usd-write-uint-array-attr stream a-ind "brep:surface:nurb:vOrder" (getf data :surf-nurb-v-order))
      (usd-write-uint-array-attr stream a-ind "brep:surface:nurb:vVertexCount" (getf data :surf-nurb-v-vertex-count))
      (usd-write-double-array-attr stream a-ind "brep:surface:nurb:weights" (getf data :surf-nurb-weights)))

    (geom-base::usd-write-indent stream indent)
    (format stream "}~%")
    t))


(defun usd-brep-mesh-data (brep)
  "Extract combined local-frame (values points face-counts face-indices) from
BREP's triangle-data, welding co-located seam vertices across faces."
  (let ((faces (ignore-errors (the-object brep triangle-data)))
        (pts (make-array 0 :adjustable t :fill-pointer t))
        (weld (make-hash-table :test #'equal))
        (counts nil)
        (indices nil))
    (flet ((intern-pt (pt)
             (let* ((key (list (round (* (coerce (get-x pt) 'double-float) 1d6))
                               (round (* (coerce (get-y pt) 'double-float) 1d6))
                               (round (* (coerce (get-z pt) 'double-float) 1d6))))
                    (existing (gethash key weld)))
               (or existing
                   (let ((idx (length pts)))
                     (vector-push-extend pt pts)
                     (setf (gethash key weld) idx)
                     idx)))))
      (dolist (face faces)
        (let* ((f-pts (coerce (getf face :3d-points) 'vector))
               (f-idx (coerce (getf face :vertex-indices) 'vector))
               (remap (make-array (length f-pts) :element-type 'fixnum)))
          (dotimes (i (length f-pts))
            (setf (aref remap i)
                  (intern-pt (the-object brep (global-to-local* (aref f-pts i))))))
          (do ((k 0 (+ k 3)))
              ((> (+ k 3) (length f-idx)))
            (let ((i0 (aref remap (aref f-idx k)))
                  (i1 (aref remap (aref f-idx (+ k 1))))
                  (i2 (aref remap (aref f-idx (+ k 2)))))
              (unless (or (= i0 i1) (= i1 i2) (= i0 i2))
                (push 3 counts)
                (push i0 indices)
                (push i1 indices)
                (push i2 indices)))))))
    (values (coerce pts 'simple-vector) (coerce (nreverse counts) 'simple-vector) (coerce (nreverse indices) 'simple-vector))))


(defun usd-brep-exact-shape (brep)
  (let* ((kernel (the-object brep geometry-kernel))
         (data (when (usd-brep-export-available? kernel)
                 (ignore-errors
                   (brep-extract-usd-data kernel brep
                                          :export-uv-curves? t
                                          :world-to-local (usd-brep-world-to-local brep))))))
    (when data
      (usd-write-brep-array-prim *stream* (format-slot %indent%) "Brep" brep data)
      (geom-base::usd-sibling-prim-path "Brep"))))

(defun usd-brep-metadata-attrs (brep)
  (let ((attrs nil)
        (rep (format-slot representation)))
    (push (cons "representationMode" (string-downcase (symbol-name rep))) attrs)
    (let ((n-faces (ignore-errors (length (the-object brep %native-faces%))))
          (n-edges (ignore-errors (length (the-object brep %native-edges%)))))
      (when (integerp n-faces) (push (cons "faceCount" n-faces) attrs))
      (when (integerp n-edges) (push (cons "edgeCount" n-edges) attrs)))
    (nreverse attrs)))

(defun usd-brep-mesh-shape (brep &key brep-source-rel)
  (multiple-value-bind (pts counts indices) (usd-brep-mesh-data brep)
    (let ((extra (usd-brep-metadata-attrs brep)))
      (if (and (plusp (length pts)) (plusp (length counts)))
          (geom-base::usd-write-mesh-prim
           *stream* (format-slot %indent%) "Mesh"
           pts counts indices brep
           :subdivision-scheme (geom-base::usd-object-subdivision-scheme brep)
           :brep-source-rel brep-source-rel
           :extra-attrs extra)
          (geom-base::usd-write-welded-object-mesh
           *stream* (format-slot %indent%) "Mesh" brep
           :extra-attrs extra)))))

(define-lens (usd brep) ()
  :output-functions
  ((shape
    ()
    (let ((rep (format-slot representation)))
      (ecase rep
        (:mesh
         (usd-brep-mesh-shape self))
        (:both
         (let ((brep-rel (usd-brep-exact-shape self)))
           (usd-brep-mesh-shape self :brep-source-rel brep-rel)))
        (:brep
         (let ((brep-rel (usd-brep-exact-shape self)))
           (unless brep-rel
             ;; Older SMLib kernel (e.g., 8.11.0) without GendlUsdBrep_* exports:
             ;; step aside gracefully while emitting valid USD metadata.
             (let ((indent (format-slot %indent%)))
               (dolist (pair (usd-brep-metadata-attrs self))
                 (geom-base::usd-write-custom-attr *stream* indent (car pair) (cdr pair)))
               (geom-base::usd-write-custom-attr *stream* indent "exactBrepPending" t))))))))))


(define-lens (usd box-solid) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (eq (format-slot representation) :mesh))
        (geom-base::usd-write-native-cube *stream* (format-slot %indent%) "Box" self)
        (call-next-method)))))

(define-lens (usd cylinder-solid) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (eq (format-slot representation) :mesh) (the simple?))
        (geom-base::usd-write-native-cylinder *stream* (format-slot %indent%) "Cylinder" self)
        (call-next-method)))))

(define-lens (usd cone-solid) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (eq (format-slot representation) :mesh)
             (the simple?) (zerop (the radius-2)))
        (geom-base::usd-write-native-cone *stream* (format-slot %indent%) "Cone" self)
        (call-next-method)))))
