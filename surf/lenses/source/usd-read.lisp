;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;
;; Inbound OpenUSD (.usda and .usdz) reader reconstructing live Gendl
;; surf:brep solids (via omniSolid BrepArray -> SmBrep::MakeTopologyFromData),
;; geom-base:mesh-solid meshes, UsdPhysics / gendl:* / sysml:* metadata,
;; plus the SysML v2 -> Gendl -> OpenUSD digital-thread demo.

(in-package :surf)

;;; ---------------------------------------------------------------------------
;;; omniSolid BrepArray prim -> flat typed array plist
;;; ---------------------------------------------------------------------------

(defun %usd-prim-attr (prim name)
  (let ((a (find name (getf prim :attributes)
                 :key #'(lambda (x) (getf x :name)) :test #'string=)))
    (when a (getf a :value))))

(defun %usd-flat-doubles (seq)
  (when seq
    (let ((out nil))
      (labels ((emit (x)
                 (cond
                   ((consp x) (dolist (e x) (emit e)))
                   ((numberp x) (push (coerce x 'double-float) out)))))
        (emit seq))
      (make-array (length out) :element-type 'double-float :initial-contents (nreverse out)))))

(defun %usd-flat-uint32s (seq)
  (when seq
    (let ((out nil))
      (labels ((emit (x)
                 (cond
                   ((consp x) (dolist (e x) (emit e)))
                   ((integerp x) (push (logand x #xFFFFFFFF) out)))))
        (emit seq))
      (make-array (length out) :element-type '(unsigned-byte 32) :initial-contents (nreverse out)))))

(defun %usd-flat-int32s (seq)
  (when seq
    (let ((out nil))
      (labels ((emit (x)
                 (cond
                   ((consp x) (dolist (e x) (emit e)))
                   ((integerp x) (push x out)))))
        (emit seq))
      (make-array (length out) :element-type '(signed-byte 32) :initial-contents (nreverse out)))))

(defun %usd-map-tokens (seq fn)
  (when seq
    (let* ((n (length seq))
           (arr (make-array n :element-type '(signed-byte 32)))
           (i 0))
      (dolist (tok seq arr)
        (setf (aref arr i) (funcall fn tok))
        (incf i)))))

(defun %usd-surface-type-code (tok)
  (cond
    ((string= tok "BrepSurfaceNurbAPI")     0)
    ((string= tok "BrepSurfacePlaneAPI")    1)
    ((string= tok "BrepSurfaceCylinderAPI") 2)
    ((string= tok "BrepSurfaceConeAPI")     3)
    ((string= tok "BrepSurfaceSphereAPI")   4)
    ((string= tok "BrepSurfaceTorusAPI")    5)
    (t 0)))

(defun %usd-curve-type-code (tok)
  (cond
    ((string= tok "BrepCurve3dNurbAPI")    0)
    ((string= tok "BrepCurve3dLineAPI")    1)
    ((string= tok "BrepCurve3dCircleAPI")  2)
    ((string= tok "BrepCurve3dEllipseAPI") 3)
    (t 0)))

(defun %usd-brep-array-prim-to-plist (prim)
  "Convert a parsed USD def BrepArray prim plist into the flat typed-array
plist expected by surf:brep-import-usd-data."
  (flet ((a (nm) (%usd-prim-attr prim nm)))
    (list
     :brep-intersect-tol3d (%usd-flat-doubles (a "brep:intersectTol3d"))
     :brep-extent (%usd-flat-doubles (a "brep:extent"))
     :brep-region-count (%usd-flat-uint32s (a "brep:regionCount"))
     :region-shell-count (%usd-flat-uint32s (a "region:shellCount"))
     :region-type (%usd-map-tokens (a "region:type")
                                   #'(lambda (s) (if (string= s "solidRegion") 1 0)))
     :shell-faceuse-count (%usd-flat-uint32s (a "shell:faceuseCount"))
     :shell-wire-edge-count (%usd-flat-uint32s (a "shell:wireEdgeCount"))
     :shell-point-type (%usd-map-tokens (a "shell:pointType")
                                        #'(lambda (s) (if (string= s "BrepPointAPI") 1 0)))
     :shell-point-positions (%usd-flat-doubles (a "brep:shellPoint:point:position"))
     :faceuse-face-index (%usd-flat-uint32s (a "faceuse:faceIndex"))
     :faceuse-orientation-type (%usd-map-tokens (a "faceuse:orientationType")
                                                #'(lambda (s) (if (string= s "same") 1 0)))
     :face-loop-count (%usd-flat-uint32s (a "face:loopCount"))
     :face-surface-type (%usd-map-tokens (a "face:surfaceType") #'%usd-surface-type-code)
     :face-trim-type (%usd-map-tokens (a "face:trimType")
                                      #'(lambda (s) (if (string= s "rectangular") 1 0)))
     :face-range (%usd-flat-doubles (a "face:range"))
     :loop-edgeuse-count (%usd-flat-uint32s (a "loop:edgeuseCount"))
     :loop-vertex-index (%usd-flat-uint32s (a "loop:vertexIndex"))
     :edgeuse-edge-index (%usd-flat-uint32s (a "edgeuse:edgeIndex"))
     :edgeuse-orientation-type (%usd-map-tokens (a "edgeuse:orientationType")
                                                #'(lambda (s) (if (string= s "same") 1 0)))
     :edgeuse-next-radial-eu-index (%usd-flat-uint32s (a "edgeuse:nextRadialEUIndex"))
     :edgeuse-this-radial-entry (%usd-map-tokens (a "edgeuse:thisRadialEntryType")
                                                 #'(lambda (s) (if (string= s "topEntry") 1 0)))
     :edge-curve-type (%usd-map-tokens (a "edge:curveType") #'%usd-curve-type-code)
     :edge-range (%usd-flat-doubles (a "edge:range"))
     :edge-vertex-indices (%usd-flat-int32s (a "edge:vertexIndices"))
     :wire-edge-curve-type (%usd-map-tokens (a "wireEdge:curveType") #'%usd-curve-type-code)
     :wire-edge-range (%usd-flat-doubles (a "wireEdge:range"))
     :wire-edge-vertex-indices (%usd-flat-int32s (a "wireEdge:vertexIndices"))
     :vertex-point-type (%usd-map-tokens (a "vertex:pointType")
                                         #'(lambda (s) (if (string= s "BrepPointAPI") 1 0)))
     :vertex-point-positions (%usd-flat-doubles (a "brep:vertexPoint:point:position"))
     :edge-nurb-cvs (%usd-flat-doubles (a "brep:edge3dNurb:curve3d:nurb:controlVertices"))
     :edge-nurb-weights (%usd-flat-doubles (a "brep:edge3dNurb:curve3d:nurb:weights"))
     :edge-nurb-knots (%usd-flat-doubles (a "brep:edge3dNurb:curve3d:nurb:knots"))
     :edge-nurb-order (%usd-flat-uint32s (a "brep:edge3dNurb:curve3d:nurb:order"))
     :edge-nurb-vertex-count (%usd-flat-uint32s (a "brep:edge3dNurb:curve3d:nurb:vertexCount"))
     :wire-edge-nurb-cvs (%usd-flat-doubles (a "brep:wireEdge3dNurb:curve3d:nurb:controlVertices"))
     :wire-edge-nurb-weights (%usd-flat-doubles (a "brep:wireEdge3dNurb:curve3d:nurb:weights"))
     :wire-edge-nurb-knots (%usd-flat-doubles (a "brep:wireEdge3dNurb:curve3d:nurb:knots"))
     :wire-edge-nurb-order (%usd-flat-uint32s (a "brep:wireEdge3dNurb:curve3d:nurb:order"))
     :wire-edge-nurb-vertex-count (%usd-flat-uint32s (a "brep:wireEdge3dNurb:curve3d:nurb:vertexCount"))
     :uv-nurb-cvs (%usd-flat-doubles (a "brep:curveUv:nurb:controlVertices"))
     :uv-nurb-weights (%usd-flat-doubles (a "brep:curveUv:nurb:weights"))
     :uv-nurb-knots (%usd-flat-doubles (a "brep:curveUv:nurb:knots"))
     :uv-nurb-order (%usd-flat-uint32s (a "brep:curveUv:nurb:order"))
     :uv-nurb-vertex-count (%usd-flat-uint32s (a "brep:curveUv:nurb:vertexCount"))
     :surf-plane-origin (%usd-flat-doubles (a "brep:surface:plane:origin"))
     :surf-plane-axis (%usd-flat-doubles (a "brep:surface:plane:axis"))
     :surf-plane-ref-dir (%usd-flat-doubles (a "brep:surface:plane:refDirection"))
     :surf-cyl-origin (%usd-flat-doubles (a "brep:surface:cylinder:origin"))
     :surf-cyl-axis (%usd-flat-doubles (a "brep:surface:cylinder:axis"))
     :surf-cyl-ref-dir (%usd-flat-doubles (a "brep:surface:cylinder:refDirection"))
     :surf-cyl-radius (%usd-flat-doubles (a "brep:surface:cylinder:radius"))
     :surf-cone-origin (%usd-flat-doubles (a "brep:surface:cone:origin"))
     :surf-cone-axis (%usd-flat-doubles (a "brep:surface:cone:axis"))
     :surf-cone-ref-dir (%usd-flat-doubles (a "brep:surface:cone:refDirection"))
     :surf-cone-radius (%usd-flat-doubles (a "brep:surface:cone:radius"))
     :surf-cone-semi-angle (%usd-flat-doubles (a "brep:surface:cone:semiAngle"))
     :surf-sph-center (%usd-flat-doubles (a "brep:surface:sphere:center"))
     :surf-sph-axis (%usd-flat-doubles (a "brep:surface:sphere:axis"))
     :surf-sph-ref-dir (%usd-flat-doubles (a "brep:surface:sphere:refDirection"))
     :surf-sph-radius (%usd-flat-doubles (a "brep:surface:sphere:radius"))
     :surf-tor-origin (%usd-flat-doubles (a "brep:surface:torus:origin"))
     :surf-tor-axis (%usd-flat-doubles (a "brep:surface:torus:axis"))
     :surf-tor-ref-dir (%usd-flat-doubles (a "brep:surface:torus:refDirection"))
     :surf-tor-major-radius (%usd-flat-doubles (a "brep:surface:torus:majorRadius"))
     :surf-tor-minor-radius (%usd-flat-doubles (a "brep:surface:torus:minorRadius"))
     :surf-nurb-cvs (%usd-flat-doubles (a "brep:surface:nurb:controlVertices"))
     :surf-nurb-weights (%usd-flat-doubles (a "brep:surface:nurb:weights"))
     :surf-nurb-u-knots (%usd-flat-doubles (a "brep:surface:nurb:uKnots"))
     :surf-nurb-v-knots (%usd-flat-doubles (a "brep:surface:nurb:vKnots"))
     :surf-nurb-u-order (%usd-flat-uint32s (a "brep:surface:nurb:uOrder"))
     :surf-nurb-v-order (%usd-flat-uint32s (a "brep:surface:nurb:vOrder"))
     :surf-nurb-u-vertex-count (%usd-flat-uint32s (a "brep:surface:nurb:uVertexCount"))
     :surf-nurb-v-vertex-count (%usd-flat-uint32s (a "brep:surface:nurb:vVertexCount"))
     :edge-line-origin (%usd-flat-doubles (a "brep:edge3dLine:curve3d:line:origin"))
     :edge-line-direction (%usd-flat-doubles (a "brep:edge3dLine:curve3d:line:direction"))
     :edge-circle-center (%usd-flat-doubles (a "brep:edge3dCircle:curve3d:circle:center"))
     :edge-circle-axis (%usd-flat-doubles (a "brep:edge3dCircle:curve3d:circle:axis"))
     :edge-circle-ref-dir (%usd-flat-doubles (a "brep:edge3dCircle:curve3d:circle:refDirection"))
     :edge-circle-radius (%usd-flat-doubles (a "brep:edge3dCircle:curve3d:circle:radius"))
     :edge-ellipse-center (%usd-flat-doubles (a "brep:edge3dEllipse:curve3d:ellipse:center"))
     :edge-ellipse-axis (%usd-flat-doubles (a "brep:edge3dEllipse:curve3d:ellipse:axis"))
     :edge-ellipse-ref-dir (%usd-flat-doubles (a "brep:edge3dEllipse:curve3d:ellipse:refDirection"))
     :edge-ellipse-x-radius (%usd-flat-doubles (a "brep:edge3dEllipse:curve3d:ellipse:xRadius"))
     :edge-ellipse-y-radius (%usd-flat-doubles (a "brep:edge3dEllipse:curve3d:ellipse:yRadius"))
     :wire-line-origin (%usd-flat-doubles (a "brep:wireEdge3dLine:curve3d:line:origin"))
     :wire-line-direction (%usd-flat-doubles (a "brep:wireEdge3dLine:curve3d:line:direction"))
     :wire-circle-center (%usd-flat-doubles (a "brep:wireEdge3dCircle:curve3d:circle:center"))
     :wire-circle-axis (%usd-flat-doubles (a "brep:wireEdge3dCircle:curve3d:circle:axis"))
     :wire-circle-ref-dir (%usd-flat-doubles (a "brep:wireEdge3dCircle:curve3d:circle:refDirection"))
     :wire-circle-radius (%usd-flat-doubles (a "brep:wireEdge3dCircle:curve3d:circle:radius"))
     :wire-ellipse-center (%usd-flat-doubles (a "brep:wireEdge3dEllipse:curve3d:ellipse:center"))
     :wire-ellipse-axis (%usd-flat-doubles (a "brep:wireEdge3dEllipse:curve3d:ellipse:axis"))
     :wire-ellipse-ref-dir (%usd-flat-doubles (a "brep:wireEdge3dEllipse:curve3d:ellipse:refDirection"))
     :wire-ellipse-x-radius (%usd-flat-doubles (a "brep:wireEdge3dEllipse:curve3d:ellipse:xRadius"))
     :wire-ellipse-y-radius (%usd-flat-doubles (a "brep:wireEdge3dEllipse:curve3d:ellipse:yRadius")))))

(defun %usd-stage-import (stage &key (geometry-kernel *geometry-kernel*)
                                     (heal? nil)
                                     (import-meshes? t)
                                     (apply-xform? t)
                                     variant-selections)
  (let* ((brep-prims (geom-base::usd-collect-prims stage :type "BrepArray" :variant-selections variant-selections))
         (mesh-prims (geom-base::usd-collect-prims stage :type "Mesh" :variant-selections variant-selections))
         (can-import? (and geometry-kernel (usd-brep-import-available? geometry-kernel)))
         (brep-records nil)
         (breps nil)
         (meshes nil))
    (when can-import?
      (dolist (bp brep-prims)
        (let* ((plist (%usd-brep-array-prim-to-plist bp))
               (xf (when apply-xform? (getf bp :world-xform)))
               (native-list (brep-import-usd-data geometry-kernel plist
                                                  :heal? heal?
                                                  :world-xform xf)))
          (dolist (native native-list)
            (let ((obj (make-object 'brep :from-iges? t :%native-brep% native)))
              (push obj breps)
              (push (list :path (getf bp :path)
                          :name (getf bp :name)
                          :brep obj)
                    brep-records))))))
    (when import-meshes?
      (dolist (mp mesh-prims)
        (let ((ms (usd-node-mesh-solid mp :apply-xform? apply-xform?)))
          (when ms
            (push (list :path (getf mp :path)
                        :name (getf mp :name)
                        :mesh ms)
                  meshes)))))
    (list :stage stage
          :up-axis (getf stage :up-axis)
          :z-up? (getf stage :z-up?)
          :meters-per-unit (getf stage :meters-per-unit)
          :default-prim (getf stage :default-prim)
          :brep-import-available? (and can-import? t)
          :brep-prim-count (length brep-prims)
          :breps (nreverse breps)
          :brep-records (nreverse brep-records)
          :meshes (nreverse meshes)
          :physics (geom-base::usd-extract-prefixed-attrs stage "physics:")
          :gendl-attributes (geom-base::usd-extract-prefixed-attrs stage "gendl:")
          :sysml-attributes (geom-base::usd-extract-prefixed-attrs stage "sysml:"))))

(defun read-usd (source &key (string? nil)
                             (geometry-kernel *geometry-kernel*)
                             (heal? nil)
                             (import-meshes? t)
                             (apply-xform? t)
                             (z-up? t)
                             variant-selections)
  "Read an OpenUSD ASCII (.usda) file (or string when STRING? is true) into
live Gendl objects.  When the loaded geometry kernel exports the
GendlUsdBrepImport_* entry points, every omniSolid BrepArray prim is
reconstructed via SmBrep::MakeTopologyFromData into live surf:brep objects.
On older kernels (e.g., SMLib 8.11.0) or without a solids kernel, steps aside
cleanly with :breps NIL and :brep-import-available? NIL while still returning
parsed meshes, stage metadata, UsdPhysics, gendl:*, and sysml:* attributes.
A Y-up stage is brought to Gendl's Z-up unless Z-UP? is nil
(geom-base:parse-usd-string)."
  (let ((stage (if string?
                   (parse-usd-string source :z-up? z-up?)
                   (parse-usd-file source :z-up? z-up?))))
    (%usd-stage-import stage
                       :geometry-kernel geometry-kernel
                       :heal? heal?
                       :import-meshes? import-meshes?
                       :apply-xform? apply-xform?
                       :variant-selections variant-selections)))

(defun read-usdz (source &key (verify-crc? t)
                              (geometry-kernel *geometry-kernel*)
                              (heal? nil)
                              (import-meshes? t)
                              (apply-xform? t)
                              (z-up? t)
                              variant-selections)
  "Unpack a 64-byte-aligned OpenUSD (.usdz) archive (pathname or byte vector)
and reconstruct live Gendl surf:brep solids, meshes, and metadata, as
read-usd does."
  (let ((stage (usd-parse-usdz source :verify-crc? verify-crc? :z-up? z-up?)))
    (%usd-stage-import stage
                       :geometry-kernel geometry-kernel
                       :heal? heal?
                       :import-meshes? import-meshes?
                       :apply-xform? apply-xform?
                       :variant-selections variant-selections)))

(defun usd-read-breps (source &key (string? nil) (usdz? nil)
                                   (geometry-kernel *geometry-kernel*)
                                   (heal? nil) (apply-xform? t) (z-up? t) variant-selections)
  "Convenience wrapper returning the list of live surf:brep objects imported
from SOURCE (.usda pathname, .usda string with :string? t, or .usdz archive
with :usdz? t)."
  (getf (if usdz?
            (read-usdz source :geometry-kernel geometry-kernel :heal? heal? :apply-xform? apply-xform?
                              :z-up? z-up? :variant-selections variant-selections)
            (read-usd source :string? string? :geometry-kernel geometry-kernel :heal? heal?
                             :apply-xform? apply-xform? :z-up? z-up? :variant-selections variant-selections))
        :breps))

;;; ---------------------------------------------------------------------------
;;; SysML v2 -> Gendl -> OpenUSD Digital-Thread Demo
;;; ---------------------------------------------------------------------------

(defparameter *default-sysml-v2-bracket-spec*
  "package MountingBracketDigitalThread {
    part def MountingBracket {
      doc \"Parametric aerospace mounting bracket with center bore\"
      attribute width : Real = 40.0;
      attribute length : Real = 30.0;
      attribute height : Real = 12.0;
      attribute boreRadius : Real = 6.0;
      attribute lightBoreRadius : Real = 8.5;
      attribute density : Real = 0.0027;
    }
    requirement def MaxMassRequirement {
      doc \"Bracket mass shall not exceed 40 g (Al-6061, 0.0027 g/mm^3)\"
      attribute maxMass : Real = 40.0;
      require constraint { mass <= maxMass }
    }
  }")

(defun %sysml-part-attr (part name default)
  (or (cdr (assoc name (getf part :attributes) :test #'string-equal)) default))

(defun sysml-v2-usd-demo (&key (sysml-text *default-sysml-v2-bracket-spec*)
                               (usdz? t)
                               (round-trip? t))
  "Execute a complete pure-CL SysML v2 -> Gendl -> OpenUSD digital thread:
1. Parse SysML v2 textual part parameters and requirement constraints.
2. Instantiate parametric Gendl solids (standard + lightweight variants) via
   surf:subtracted-solid and compute exact SMLib mass/volume/inertia properties.
3. Evaluate SysML v2 requirement satisfaction (PASS/FAIL + mass margin).
4. Emit OpenUSD (.usda and optionally 64-byte-aligned .usdz) carrying exact
   omniSolid BrepArray, companion Mesh, UsdPhysics, parametric variantSets,
   and sysml:* requirement/verification/traceability attributes.
5. Optionally round-trip the emitted .usda back into live Gendl surf:brep
   solids and verify volume/mass parity."
  (let* ((parsed (parse-sysml-v2-subset sysml-text))
         (part (first (getf parsed :parts)))
         (w (%sysml-part-attr part "width" 40d0))
         (l (%sysml-part-attr part "length" 30d0))
         (h (%sysml-part-attr part "height" 12d0))
         (r-std (%sysml-part-attr part "boreRadius" 6d0))
         (r-lt (%sysml-part-attr part "lightBoreRadius" 8.5d0))
         (rho (%sysml-part-attr part "density" 0.0027d0))
         (bore-ori (alignment :rear (make-vector 0 0 1) :right (make-vector 1 0 0)))
         (std-solid (make-object 'subtracted-solid
                                 :brep (make-object 'box-solid :width w :length l :height h)
                                 :other-brep (make-object 'cylinder-solid :radius r-std :length (+ h 6d0)
                                                          :orientation bore-ori)))
         (lt-solid (make-object 'subtracted-solid
                                :brep (make-object 'box-solid :width w :length l :height h)
                                :other-brep (make-object 'cylinder-solid :radius r-lt :length (+ h 6d0)
                                                         :orientation bore-ori)))
         (std-vol (abs (nth-value 1 (the-object std-solid (precise-properties)))))
         (lt-vol (abs (nth-value 1 (the-object lt-solid (precise-properties)))))
         (std-mass (* std-vol rho))
         (lt-mass (* lt-vol rho))
         (std-eval (sysml-v2-evaluate-requirements
                    parsed (list (cons "mass" std-mass) (cons "volume" std-vol))))
         (lt-eval (sysml-v2-evaluate-requirements
                   parsed (list (cons "mass" lt-mass) (cons "volume" lt-vol))))
         (req-name (or (getf (first std-eval) :name) "MaxMassRequirement"))
         (req-status (or (getf (first std-eval) :status) "PASS"))
         (req-check (first (getf (first std-eval) :checks)))
         (sysml-attrs (list :package (or (getf parsed :package) "SysMLModel")
                            :part-def (or (getf part :name) "Part")
                            :requirement-id req-name
                            :requirement-status req-status
                            :measured-mass std-mass
                            :max-mass (or (getf req-check :limit) 0d0)
                            :mass-margin (or (getf req-check :margin) 0d0)
                            :lightweight-mass lt-mass
                            :density rho))
         (usda (usd-string std-solid
                           :physics? t
                           :custom-namespace "sysml"
                           :custom-attributes sysml-attrs
                           :variants (list (list "configuration"
                                                 :default "standard"
                                                 :choices (list (cons "standard" std-solid)
                                                                (cons "lightweight" lt-solid))))))
         (usdz-bytes (when usdz?
                       (usdz-octets std-solid
                                    :physics? t
                                    :custom-namespace "sysml"
                                    :custom-attributes sysml-attrs
                                    :variants (list (list "configuration"
                                                          :default "standard"
                                                          :choices (list (cons "standard" std-solid)
                                                                         (cons "lightweight" lt-solid)))))))
         (rt (when round-trip? (read-usd usda :string? t)))
         (rt-brep (first (getf rt :breps)))
         (rt-vol (when rt-brep (abs (nth-value 1 (the-object rt-brep (precise-properties))))))
         (rt-rel-err (when (and rt-vol (plusp std-vol))
                       (/ (abs (- rt-vol std-vol)) std-vol))))
    (list :parsed parsed
          :standard-volume std-vol
          :standard-mass std-mass
          :lightweight-volume lt-vol
          :lightweight-mass lt-mass
          :standard-evaluation std-eval
          :lightweight-evaluation lt-eval
          :usda usda
          :usdz-octets usdz-bytes
          :round-trip rt
          :round-trip-volume rt-vol
          :round-trip-rel-vol-err rt-rel-err)))
