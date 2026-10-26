;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

;;
;; Exact hidden-line curves of a brep, the shape of silhouette-curves:
;; the geometry kernel does the work (brep-hidden-line-curves; SMLib
;; answers through its IwHCR object), this object holds the resulting
;; curves as children.  Per brep only -- an assembly's cross-object
;; occlusion is the job of base-view's hidden-lines mode
;; (geom-base/drawing/source/hidden-line.lisp), which can take these
;; exact curves as its candidate edges for a brep in place of the
;; tessellation's crease and silhouette edges.
;;

(define-object hidden-line-curves (geometry-kernel-mixin base-object)

  :documentation
  (:description "The visible edge and silhouette curves of a brep seen along
a viewing direction, computed exactly by the geometry kernel's hidden-curve
removal (SMLib's IwHCR).  The curves are copies of the brep's edge curves and
surface silhouettes trimmed to their visible intervals, in model
coordinates.  Requires a kernel with brep-hidden-line-curves; the vanilla
kernel signals an error."
   :author "Genworks International")

  :input-slots
  ("GDL object of type brep." brep

   ("3D Vector. Points from the model toward the eye, as base-view's
projection-vector does; defaults to this object's top face normal."
    projection-vector (the (face-normal-vector :top)))

   ("Number. 3D approximation tolerance for the curve intervals; 0 lets the kernel
choose from the brep's tolerance and size, as its own hidden-line draw does."
    tolerance 0.0)

   ("Number. Angular tolerance in radians for walking the silhouettes."
    angle-tolerance-radians *angle-tolerance-radians-default*)

   ("Boolean. Whether surface seams count as visible edges. Defaults to t."
    display-seams? t)

   ("Boolean. Whether smooth (G1) edges between faces count as visible edges.
Defaults to nil, the drafting convention."
    display-smooth-edges? nil))

  :computed-slots
  ((native-curves (brep-hidden-line-curves (the geometry-kernel)
                                           :brep (the brep)
                                           :view-vector (reverse-vector (the projection-vector))
                                           :tolerance (the tolerance)
                                           :angle-tolerance (the angle-tolerance-radians)
                                           :display-seams? (the display-seams?)
                                           :display-smooth-edges? (the display-smooth-edges?))))

  :objects
  ((curves :type 'curve
           :sequence (:size (length (the native-curves)))
           :native-curve-iw (nth (the-child index) (the native-curves)))))
