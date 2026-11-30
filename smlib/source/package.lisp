;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :common-lisp-user)

;;
;; FLAG -- try to remove the using of :surf here.
;;
(gdl:define-package :smlib (:use :surf) 
  (:documentation #.(glisp:system-description :smlib))
  (:shadow #:point)
  ;; The MOP calls in zzinit: Allegro's own MOP, closer-mop everywhere else
  ;; (closer-mop is not in the curated quicklisp the Allegro build loads from).
  (:import-from #+allegro :mop #-allegro :c2mop
                #:generic-function-methods #:method-specializers
                #:generic-function-lambda-list #:generic-function-name
                #:specializer-direct-generic-functions)
  #+(or allegro lispworks) (:shadowing-import-from :surf #:step)
  (:import-from :surf   #:*finalize-lofted-surfaces?*
                #:write-iges-file #:read-iges-file #:write-iges-file* #:read-iges-file*
                #:write-step-file* #:read-step-file*
                #:write-native-file #:read-native-file
                #:read-brep-from-file
                #:native
                #:nurbs-to-beziers
                #:reduce-curve-degree
                #:decomposed-curves
                #:make-linear-curve 
                #:make-spherical-surface
                #:make-revolved-surface
                #:make-planar-surface
                #:make-ruled-surface
                #:make-offset-surface
                #:make-coons-patch
                #:make-offset-brep
                #:make-shelled-brep
                #:make-brep-manifold
                #:drop-curve
                #:project-curve
                #:surface-create-silhouette-curves
                #:brep-hidden-line-curves
                #:curve-convert-uv-to-3d
                #:curve-subdivide-at-discontinuities
                #:face-compute-precise-properties
                #:surface-area
                #:get-surface-curve-intersection-points
                #:get-faces-from-brep
                #:get-edges-from-brep
                #:get-regions-from-brep
                #:get-shells-from-brep
                #:get-shells-from-region
                #:get-edges-from-face
                #:get-vertices-from-brep
                #:get-bspline-curve-from-edge
                #:get-uv-curve-from-edge
                #:get-3d-point-from-vertex
                                  
                #:in?
                                  
                #:get-surface-from-face
                #:get-nurbs-from-surface
                #:get-nurbs-from-curve
                #:extract-face-hole-curves
                #:extract-face-island-curves
                #:bounding-box
                                  
                #:vanilla-geometry-kernel
                #:make-arc-curve
                #:make-elliptical-curve
                #:get-curve-control-points
                #:is-curve-rational
                #:is-surface-rational
                #:max-second-deriv
                #:curve-extent
                #:get-curve-parameter-bounds
                #:curve-on-plane?
                #:get-curve-dropped-point
                #:get-curve-plane-intersection-point
                #:get-offset-point-along
                #:get-curve-minimum-radius
                #:get-curve-curve-intersection-point
                #:global-curve-solve
                #:global-surface-curve-solve
                #:global-surface-surface-solve
                #:surface-evaluate-geometric
                #:surface-global-line-intersect
                #:surface-get-domain-components
                #:global-curve-point-solve
                #:make-b-spline-curve
                #:curve-reverse
                #:make-offset-curve
                #:get-curve-b-spline-data
                #:get-surface-b-spline-data
                #:%get-point-on-curve
                #:get-point-at-arc-length
                #:get-curve-tangent
                #:get-curve-curvature
                #:get-curve-total-length
                #:get-curve-first-derivative
                #:get-curve-second-derivative
                #:get-surface-control-points
                #:make-b-spline-surface
                #:get-iso-curves
                #:%get-point-on-surface
                #:get-surface-normal
                #:interpolate-curve
                #:interpolate-surface
                #:approximate-surface
                #:interpolate-c11-surface
                #:return-compatible-surfaces
                #:split-surface-at-param
                #:gprcap
                #:return-compatible-curves
                #:join-surfaces
                #:brep-intersect
                
           
                #:make-brep
                #:make-poly-brep
                #:poly-brep-write-to-stl-file
                #:poly-brep-get-brep-mesh
                #:make-b-spline-curve*-2d
                #:make-b-spline-curve*
                #:make-b-spline-surface*
                #:make-trimmed-face
                #:create-planar-face
                #:make-trimmed-iso-curves
                #:make-face-boundary-curves
                #:get-b-spline-curve*-data
                #:add-box-primitive
		#:add-torus-primitive
                #:add-cone-primitive
                #:add-linear-sweep-primitive
                                  
                #:iw-copy-curve
                #:iw-trim-curve
                                  
                #:get-levels
                #:get-color
                #:set-long
                #:get-long
                #:reduce-surface-knot             
                #:build-composites-from-curves
                #:build-composite-curve
                #:intersect-surface-with-plane
                                  
                #:surface-drop-point
                                  
                #:get-triangles
                                  
                #:make-merge-container
                #:do-boolean-merge-operation
                                  
                #:do-boolean-separate-operation
                #:merge-brep
                #:merge-breps
                #:sew-brep
                #:make-linear-swept-brep
                #:make-transformed-brep
                #:make-stitched-solid-brep
                #:make-blended-brep
                #:loft-surface
                #:loft-surface*
                #:make-faces-from-surface
                #:make-edge-from-curve
                                  
                #:brep-get-wires
                #:brep-get-edges
                #:brep-get-curves
                #:brep-get-my-curves
                #:brep-compute-precise-properties
                #:brep-compute-properties
                #:brep-calculate-tight-bounding-box
                #:brep-planar-section-curves
                #:brep-assert-valid
                #:iwbrep-sew-faces
                #:brep-copy
                #:brep-get-tolerance
                #:brep-reset-tolerance
                #:copy-face-to-new-brep
                                  
                #:tag-edges
                                  
                #:*3d-approximation-tolerance-default*
                #:*angle-tolerance-radians-default*
                #:*isos-default*
                #:iwbrep-sew-and-orient
                #:get-filled-regions
                #:make-brep-from-regions
                #:brep-validate-and-update-tolerances
                
                #:make-extended-surface
                
                #:make-approximated-curve
		#:make-degree-elevated-curve
                
                #:skin-with-spine
                
                #:interpolate-conic
                
                #:make-approximated-subsurface
                #:tooccl
                #:curve-knot-scale
                #:surf-grid-points
                #:make-extend-curve
                #:approximated-compatible-curves

		#:make-tx-assembly-instance
		#:tx-assembly-add-subassembly
		#:tx-assembly-add-brep
		#:tx-assembly-add-curve
		#:tx-assembly-add-point

		#:rational-to-nonrational
		#:make-spiral
		#:make-cardinal-spline
		#:make-degenerate-curve
                ))


(setf (documentation (find-package :smlib) t) #.(glisp:system-description :smlib))
