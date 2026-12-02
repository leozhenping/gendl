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
;; OpenUSD lenses for NURBS curves, NURBS surfaces, and exact B-rep solids.
;;
;; Representation modes on the usd format:
;;   :both (default) -- emit exact B-rep representation (via brep-exact-shape hook)
;;                      paired with a companion UsdGeomMesh proxy for universal viewers.
;;   :mesh           -- emit UsdGeomMesh only.
;;   :brep           -- emit exact B-rep representation only (brep-exact-shape hook).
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


(defun usd-brep-mesh-data (brep)
  "Extract combined local-frame (values points face-counts face-indices) from
BREP's triangle-data (merging all faces into one welded-per-face mesh)."
  (let ((faces (ignore-errors (the-object brep triangle-data)))
        (pts (make-array 0 :adjustable t :fill-pointer t))
        (counts nil)
        (indices nil))
    (dolist (face faces)
      (let* ((f-pts (coerce (getf face :3d-points) 'vector))
             (f-idx (coerce (getf face :vertex-indices) 'vector))
             (base (length pts)))
        (dotimes (i (length f-pts))
          (vector-push-extend (the-object brep (global-to-local* (aref f-pts i))) pts))
        (do ((k 0 (+ k 3)))
            ((> (+ k 3) (length f-idx)))
          (push 3 counts)
          (push (+ base (aref f-idx k)) indices)
          (push (+ base (aref f-idx (+ k 1))) indices)
          (push (+ base (aref f-idx (+ k 2))) indices))))
    (values (coerce pts 'simple-vector) (nreverse counts) (nreverse indices))))


(define-lens (usd brep) ()
  :output-functions
  ((brep-exact-shape
    ()
    ;; Extension hook for Phase 2 exact omniSolid BrepArray emission from SmBrepData.
    ;; Returns the relative prim path (e.g. "../ExactBrep") when an exact BrepArray
    ;; prim was written, or nil if no exact B-rep serializer is active yet.
    nil)

   (brep-metadata-attrs
    ()
    (let ((attrs nil)
          (rep (format-slot representation)))
      (push (cons "representationMode" (string-downcase (symbol-name rep))) attrs)
      (let ((n-faces (ignore-errors (length (the %native-faces%))))
            (n-edges (ignore-errors (length (the %native-edges%)))))
        (when (integerp n-faces) (push (cons "faceCount" n-faces) attrs))
        (when (integerp n-edges) (push (cons "edgeCount" n-edges) attrs)))
      (nreverse attrs)))

   (brep-mesh-shape
    (&key brep-source-rel)
    (multiple-value-bind (pts counts indices) (usd-brep-mesh-data self)
      (let ((extra (write-the brep-metadata-attrs)))
        (if (and (plusp (length pts)) (plusp (length counts)))
            (geom-base::usd-write-mesh-prim
             *stream* (format-slot %indent%) "Mesh"
             pts counts indices self
             :subdivision-scheme (geom-base::usd-object-subdivision-scheme self)
             :brep-source-rel brep-source-rel
             :extra-attrs extra)
            (geom-base::usd-write-welded-object-mesh
             *stream* (format-slot %indent%) "Mesh" self
             :extra-attrs extra)))))

   (shape
    ()
    (let ((rep (format-slot representation)))
      (ecase rep
        (:mesh
         (write-the brep-mesh-shape))
        (:both
         (let ((brep-rel (write-the brep-exact-shape)))
           (write-the (brep-mesh-shape :brep-source-rel brep-rel))))
        (:brep
         (let ((brep-rel (write-the brep-exact-shape)))
           (unless brep-rel
             ;; Until Phase 2 BrepArray serializer is linked, emit valid metadata
             ;; attributes on the parent Xform so the stage stays 100% valid USD.
             (let ((indent (format-slot %indent%)))
               (dolist (pair (write-the brep-metadata-attrs))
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
