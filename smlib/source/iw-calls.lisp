;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;; (\([A-Za-z0-9-_]*\) \("[^"]*"\))      (\2 \1)

;; SMLib type definitions

(uffi:def-foreign-type iw-object '(* void))
(uffi:def-foreign-type iw-aobject '(* void))
(uffi:def-foreign-type iw-context '(* void))
(uffi:def-foreign-type iw-extent1d '(* void))
(uffi:def-foreign-type iw-extent2d '(* void))
(uffi:def-foreign-type iw-extent3d '(* void))
(uffi:def-foreign-type iw-point2d '(* void))
(uffi:def-foreign-type iw-point3d '(* void))
(uffi:def-foreign-type iw-bsplinecurve '(* void))
(uffi:def-foreign-type iw-edge '(* void))
(uffi:def-foreign-type iw-vertex '(* void))
(uffi:def-foreign-type iw-compositecurve '(* void))
(uffi:def-foreign-type iw-axis2placement '(* void))
(uffi:def-foreign-type iw-curve '(* void))
(uffi:def-foreign-type iw-compositecurve '(* void))
(uffi:def-foreign-type iw-offsetcurve '(* void))
(uffi:def-foreign-type iw-bsplinesurface '(* void))
(uffi:def-foreign-type iw-surface '(* void))
(uffi:def-foreign-type iw-brep '(* void))
(uffi:def-foreign-type iw-poly-brep '(* void))
(uffi:def-foreign-type iw-merge '(* void))
(uffi:def-foreign-type iw-tarrayulong '(* void))
(uffi:def-foreign-type iw-tarraylong '(* void))
(uffi:def-foreign-type iw-tarraydouble '(* void))
(uffi:def-foreign-type iw-tarrayorientationtype '(* void))
(uffi:def-foreign-type iw-tarraypoint3d '(* void))
(uffi:def-foreign-type iw-tarraypoint2d '(* void))
(uffi:def-foreign-type iw-tarrayvector3d '(* void))
(uffi:def-foreign-type iw-tarraybsplinecurvep '(* void))
(uffi:def-foreign-type iw-tarrayedgep '(* void))
(uffi:def-foreign-type iw-tarrayvertexp '(* void))
(uffi:def-foreign-type iw-tarraycompositecurvep '(* void))
(uffi:def-foreign-type iw-tarraycurvep '(* void))
(uffi:def-foreign-type iw-tarraysurfacep '(* void))
(uffi:def-foreign-type iw-tarraybrepp '(* void))
(uffi:def-foreign-type iw-tarrayfacep '(* void))
(uffi:def-foreign-type iw-tarrayregionp '(* void))
(uffi:def-foreign-type iw-tarrayshellp '(* void))
(uffi:def-foreign-type iw-tarrayassemblyinstancep '(* void))

(uffi:def-foreign-type iw-tarrayattributep '(* void))

(uffi:def-foreign-type iw-tarraygdlfacedatap '(* void))

(uffi:def-foreign-type iw-status :unsigned-long)
;; The kernel's enums are ints of four bytes (usd-brep; so the compiler says
;; of each one that is sent from here).  This one is SmOrientType, and an
;; argument that is another enum of the kernel is declared :int where it has
;; no type of its own here.  Until 2026-12-05's sixth round this was an
;; unsigned long, as were three such arguments.
(uffi:def-foreign-type iw-orientationtype :int)

;; The kernel's SmBoolean is an int (usd-brep, inc/SmTypes.h): four bytes
;; where c-boolean, which is NLib's NL_BOOLEAN, is a long of eight.  A
;; variable the kernel writes an SmBoolean to is declared, made and read as
;; this type.  Until 2026-12-05 the four there are were made as c-boolean,
;; and three of them read whole (the poly brep conversion's was zeroed
;; first and read through a mask): what was read then had four bytes the
;; kernel had never written, and whatever was in memory there decided the
;; answer.
;;
;; An entry that returns an SmBoolean is declared as returning this type
;; too, and its answer is true when it is not zero, as in C.  The three
;; there are (IwBrep_BrepIntersect_or_not, IwBrep_AssertValid and
;; IwRegion_IsVoid) were declared c-boolean until 2026-12-05's sixth round:
;; eight bytes were read of a register of which the callee is only bound to
;; set four.
;;
;; An argument the kernel takes as an SmBoolean is declared so as well.
;; Seventeen were c-boolean until that round, and two more that are read
;; only with the feature smlib-hcr.  For those nothing changes in what the
;; callee gets on x86-64 or arm64 Linux: an integer argument of either size
;; is handed over in a register or a stack place of eight bytes, of which
;; the callee reads the lower four.
(uffi:def-foreign-type sm-boolean :int)
(uffi:def-foreign-type iw-face '(* void))
(uffi:def-foreign-type iw-shell '(* void))
(uffi:def-foreign-type iw-region '(* void))
(uffi:def-foreign-type iw-assemblyinstance '(* void))

(uffi:def-foreign-type iw-attribute '(* void))
(uffi:def-foreign-type iw-vector3dattribute '(* void))
(uffi:def-foreign-type iw-longattribute '(* void))

(uffi:def-foreign-type iw-solution '(* void))
(uffi:def-foreign-type iw-solution-array '(* void))

(uffi:def-foreign-type iw-copy-brep-map '(* void))


(uffi:def-foreign-type iw-assertarray '(* void))
(uffi:def-foreign-type iw-tarrayassertreport '(* void))
(uffi:def-foreign-type iw-assertreport '(* void))


;;
;; The lists below are the kernel's own enums (usd-brep: SmFileType and
;; SmContinuityType in inc/SmTypes.h, SmCurvePropertyType in
;; inc/SmCurveTypes.h, SmSolverOperationType and SmBooleanOperationType in
;; inc/SmCoreTypes.h), and a name here has the number of the name it
;; stands for there.  def-enum counts from 0 as C does, so a list that is
;; not written with its numbers has the kernel's names in the kernel's
;; order from the first, with none left out before the last it has; the
;; kinds of continuity are numbered in the kernel's header and so they
;; are here.
;;
;; Until 2026-12-05 four of the lists lacked names the kernel has, and
;; every name after a missing one was sent as the number of another:
;;
;;   curve property     :iw-cp-point-inversion was 23, which is the
;;                      kernel's DISTANCE_TO_POINT; it is 25.
;;   solver operation   3D_SIGNED_DIRECTED_MAXIMIZE and the three kinds of
;;                      projected intersection were missing: the names from
;;                      :iw-so-signed-directed-minimize to
;;                      :iw-so-projected-intersect were one too low, and
;;                      those from :iw-so-angle-minimize on four too low.
;;   continuity         the kernel's list starts with UNDEFINED and has the
;;                      G3 kinds: every name was too low, by one up to
;;                      :iw-ct-g1-g2 (:iw-ct-c0 was DISCONTINUOUS, so a brep
;;                      asked of a surface with a crease was one face) and
;;                      by two to five after it.
;;   boolean operation  :extract_separate was 7, which is IMPRINT; it is 9.
;;
;; The file types were right, and so was boolean-operation, which is no
;; enum of the kernel: its numbers are the ones the kernel's merge of a
;; list of breps takes for its operation (SmMerge::merge_breps in
;; src/SmMerge.cpp: 0 union, 1 intersection, 2 difference, 3 merge), which
;; are not those of SmBooleanOperationType.  merge-breps looks them up by
;; name.
;; smlib-kernel-interface-test (regression/surf/source/) holds every name
;; here against the kernel's number.
;;
(uffi:def-enum iw-file-type
    (:iw-ascii :iw-binary))

(uffi:def-enum iw-curve-property-type
    (:iw-cp-perpendicular-to-vector :iw-cp-inflection-points
     :iw-cp-radius-of-curvature :iw-cp-first-derivative-length
     :iw-cp-parallel-to-vector :iw-cp-silhouette-vector
     :iw-cp-silhouette-point :iw-cp-x-normal
     :iw-cp-y-normal :iw-cp-z-normal
     :iw-cp-xyz-normal :iw-cp-minimize-first-derivative
     :iw-cp-maximize-first-derivative :iw-cp-minimize-radius-of-curvature
     :iw-cp-maximize-radius-of-curvature :iw-cp-plane-classify
     :iw-cp-plane-intersection :iw-cp-minimize-angle-to-plane
     :iw-cp-minimize-directed-angle :iw-cp-minimize-ccw-angle
     :iw-cp-projected-point-minimize :iw-cp-projected-point-maximize
     :iw-cp-cylinder-intersection :iw-cp-distance-to-point
     :iw-cp-tangent-to-circle :iw-cp-point-inversion
     :iw-cp-maxima-to-line :iw-cp-maxima-to-plane
     :iw-cp-projected-tangent-through-point))

(uffi:def-enum iw-solver-operation-type
    (:iw-so-intersect :iw-so-intersect-wireframe :iw-so-intersection-test
     :iw-so-minimize :iw-so-maximize :iw-so-normalize :iw-so-at-distance
     :iw-so-find :iw-so-rayfire :iw-so-3d-signed-directed-minimize
     :iw-so-3d-signed-directed-maximize
     :iw-so-signed-directed-minimize :iw-so-directed-minimize
     :iw-so-directed-maximize :iw-so-projected-minimize
     :iw-so-projected-maximize :iw-so-projected-intersect
     :iw-so-rotated-projected-intersect :iw-so-perspective-intersect
     :iw-so-surface-projected-intersect
     :iw-so-angle-minimize :iw-so-signed-angle-minimize
     :iw-so-projected-tangency :iw-so-signed-pivot-minimize
     :iw-so-projected-tangent-through-point))


(uffi:def-enum iw-continuity-type
    ((:iw-ct-undefined 0) (:iw-ct-discontinuous 1) (:iw-ct-c0 2)
     (:iw-ct-g1 3) (:iw-ct-g1r 4) (:iw-ct-g1-g2 5) (:iw-ct-g1-g2-g3 6)
     (:iw-ct-c1 7) (:iw-ct-c1-g2 8) (:iw-ct-c1-g2-g3 9)
     (:iw-ct-c1-c2 10) (:iw-ct-c1-c2-g3 11) (:iw-ct-c1-c2-c3 12)
     (:iw-ct-cinfinity 13)))


(uffi:def-enum iw-boolean-operation-type (:unknown :union :intersection :difference
                                          :exclusive_or :merge :partial_merge
                                          :imprint :imprint_classify
                                          :extract_separate :slice))

(uffi:def-enum boolean-operation (:union :intersection :difference :merge))

(uffi:def-enum iw-file-type (:ascii :binary))




;;;iwaobject
(uffi:def-function ("IwAObject_GetAttributes" iwaobject-getattributes) 
    ((object iw-aobject) (attributes iw-tarrayattributep))
  :returning x-void)

(uffi:def-function ("IwAObject_AddLong" iwaobject-addlong) 
    ((object iw-aobject) (context iw-context) (value :long))
  :returning x-void)

(uffi:def-function ("IwAObject_AddColor" iwaobject-addcolor) ((object iw-aobject) (context iw-context) (r :double) (g :double) (b :double))
  :returning x-void)

(uffi:def-function ("IwAObject_FindAttribute" iwaobject-findattribute) ((object iw-aobject) (attribute-type :unsigned-long))
  :returning (* void))

(uffi:def-function ("IwAObject_RemoveAttribute" iwaobject-removeattribute) ((object iw-aobject) (attribute iw-attribute))
  :returning x-void)

;;iwattribute
(uffi:def-function ("IwAttribute_Dump" iwattribute-dump) ((attribute iw-attribute)) :returning x-void)

;;iwvector3dattribute
;;
;; FLAG -- caller must delete returned object
;;

(uffi:def-function ("IwVector3dAttribute_GetValue" iwvector3dattribute-getvalue) ((attribute iw-vector3dattribute))
  :returning iw-point3d)

(uffi:def-function ("IwLongAttribute_GetValue" iwlongattribute-getvalue) ((attribute iw-longattribute))
  :returning :long)

;;;iwcontext
(uffi:def-function ("IwContext_IwContext" new-iwcontext) () :returning iw-context)
(uffi:def-function ("IwContext_finalize" delete-iwcontext) ((a iw-context)) :returning x-void)

;;;iwextent1d
(uffi:def-function ("IwExtent1d_IwExtent1d" new-iwextent1d) ((a :double) (b :double)) :returning iw-extent1d)
(uffi:def-function ("IwExtent1d_finalize" delete-iwextent1d) ((a iw-extent1d)) :returning x-void)

;;;iwextent2d
(uffi:def-function ("IwExtent2d_IwExtent2d" new-iwextent2d) ((a iw-point2d) (b iw-point2d)) :returning iw-extent2d)
(uffi:def-function ("IwExtent2d_finalize" delete-iwextent2d) ((a iw-extent2d)) :returning x-void)
(uffi:def-function ("IwExtent2d_Evaluate" iw-extent2d-evaluate) ((extent iw-extent2d) (u :double) (v :double)) :returning iw-point2d)

;;;iwextent3d
(uffi:def-function ("IwExtent3d_IwExtent3d" new-iwextent3d) ((a iw-point3d) (b iw-point3d)) :returning iw-extent3d)
(uffi:def-function ("IwExtent3d_finalize" delete-iwextent3d) ((a iw-extent3d)) :returning x-void)
(uffi:def-function ("IwExtent3d_getMax" iw-extent3d_getMax) ((a iw-extent3d)) :returning iw-point3d)
(uffi:def-function ("IwExtent3d_getMin" iw-extent3d_getMin) ((a iw-extent3d)) :returning iw-point3d)
;; The C function takes three doubles, a place along each of the extent's
;; sides from 0 to 1, and answers a new point that is the caller's to
;; delete.  Two were declared until 2026-12-05, which left the third to
;; whatever its register held.  Nothing calls this.
(uffi:def-function ("IwExtent3d_Evaluate" iw-extent3d-evaluate) 
    ((extent iw-extent3d) (x :double) (y :double) (z :double)) :returning iw-point3d)


;;;iwpoint2d
(uffi:def-function ("IwPoint2d_IwPoint2d" new-iwpoint2d) ((a :double) (b :double)) :returning iw-point2d)
(uffi:def-function ("IwPoint2d_finalize" delete-iwpoint2d) ((a iw-point2d)) :returning x-void)
(uffi:def-function ("IwPoint2d_index" iwpoint2d-index) ((a iw-point2d) (b :unsigned-long)) :returning :double)

;;; iwpoint3d
(uffi:def-function ("IwPoint3d_IwPoint3d" new-iwpoint3d) ((a :double) (b :double) (c :double)) :returning iw-point3d)
(uffi:def-function ("IwPoint3d_finalize" delete-iwpoint3d) ((a iw-point3d)) :returning x-void)
(uffi:def-function ("IwPoint3d_index" iwpoint3d-index) ((a iw-point3d) (b :unsigned-long)) :returning :double)

;; iwbsplinecurve
(uffi:def-function ("IwBSplineCurve_IwBSplineCurve" new-iwbsplinecurve) 
    ((a iw-context) (b :unsigned-long) (c (* nurbs-curve)))
  :returning iw-bsplinecurve)

(uffi:def-function ("IwBSplineCurve_CreateDegenerateCurve" iwbsplinecurve-createdegeneratecurve)
    ((a iw-context) (b :unsigned-long) (c iw-point3d) (d  (* iw-bsplinecurve)))
  :returning iw-status)


(uffi:def-function ("IwBSplineCurve_CreateCardinalSpline" iwbsplinecurve-createcardinalspline)
    ((a iw-context) (b iw-tarraypoint3d) (c iw-tarraydouble) (d sm-boolean) (e (* iw-bsplinecurve))
     (f :int) ; an SmCurveParameterizationType
     )
  :returning iw-status)



#+nil
(uffi:def-function ("IwBSplineCurve_CreateCardinalSpline" iwbsplinecurve-createcardinalspline)
    ((a iw-context) (b iw-tarraypoint3d) (c iw-tarraydouble) (d c-boolean))
  :returning iw-bsplinecurve)

(uffi:def-function ("IwBSplineCurve_IwBSplineCurve_1" new-iwbsplinecurve-1) ((a iw-context) (b :unsigned-long))
  :returning iw-bsplinecurve)
(uffi:def-function ("IwBSplineCurve_finalize" delete-iwbsplinecurve) ((a iw-bsplinecurve)) :returning x-void)
(uffi:def-function ("IwBSplineCurve_ConvertTo2D" iwbsplinecurve-convertto2d) ((a iw-bsplinecurve)) :returning iw-status)
(uffi:def-function ("IwBSplineCurve_GetControlPolygon" iwbsplinecurve-getcontrolpolygon) ((a iw-bsplinecurve) (b iw-tarraypoint3d) (c iw-tarraydouble))
  :returning iw-status)
(uffi:def-function ("IwBSplineCurve_GetDegree" iwbsplinecurve-getdegree) ((a iw-bsplinecurve)) :returning :unsigned-long)
(uffi:def-function ("IwBSplineCurve_GetKnots" iwbsplinecurve-getknots) ((a iw-bsplinecurve) (b iw-tarraydouble) (c iw-tarrayulong))
  :returning iw-status)

(uffi:def-function ("IwCurve_GetGwNurbPointer" iw-curve-get-nurbs-pointer) ((curve iw-bsplinecurve)) 
  :returning (* nurbs-curve))

;; iwcurve
(uffi:def-function ("IwCurve_finalize" delete-iwcurve) ((a iw-curve)) :returning x-void)


(uffi:def-function ("IwBSplineCurve_SubdivideAtDiscontinuity" iwbsplinecurve-subdivideatdiscontinuity)
    ((curve iw-bsplinecurve) 
     (context iw-context) (continuity-type :unsigned-int)
     (result-curves iw-tarraybsplinecurvep) (continuity-angle :double))
  :returning iw-status)
			     

;; iwcompositecurve

(uffi:def-function ("BuildCompositesFromCurves" call-build-composites-from-curves) ((a iw-context) 
										    (b iw-tarraybsplinecurvep)
										    (c :double) (d :double)
										    (e iw-tarraycompositecurvep)) 
  :returning iw-status)

(uffi:def-function ("IwCompositeCurve_IwCompositeCurve" new-iwcompositecurve) ((a iw-context) (b iw-tarraybsplinecurvep))
  :returning iw-compositecurve)


(uffi:def-function ("MakeCompositeNurb" make-composite-nurb) ((a iw-compositecurve) (b iw-context) (c (* iw-bsplinecurve)))
  :returning iw-status)

(uffi:def-function ("IwCompositeCurve_Dump" iw-compositecurve-dump) ((object iw-compositecurve)) :returning :void)


;; iwcurve
(uffi:def-function ("IwCompositeCurve_finalize" delete-iwcompositecurve) ((a iw-compositecurve)) :returning x-void)


;; iwoffsetcurve
(uffi:def-function ("IwOffsetCurve_IwOffsetCurve" iwoffsetcurve-iwoffsetcurve)
    ((context iw-context)(dimension :unsigned-long)(curve iw-curve) (interval iw-extent1d)
			 (plane-normal iw-point3d) (offset-distance :double) (tolerance :double))
  :returning iw-bsplinecurve)

(uffi:def-function ("IwCurve_ApproximateCurve" iwcurve_approximatecurve)
    ((context iw-context)
     (curve iw-curve)
     (break-parameters iw-tarraydouble)
     (tolerance :double)
     (achieved-tolerance (* :double))
     (create-analytics? sm-boolean)
     (match-parameterization? sm-boolean))
  :returning iw-bsplinecurve)

 
;; iwcurve
(uffi:def-function ("IwCurve_Length" iwcurve-length) ((a iw-curve) (b iw-extent1d) (c :double) (d (* :double)))
  :returning :long)

(uffi:def-function ("IwCurve_GlobalPropertyAnalysis" iwcurve-global-property-analysis) ((curve iw-curve) 
											(extent iw-extent1d) 
											(property iw-curve-property-type) 
											(property-value (* :double)) 
											(vector-1 iw-point3d)
											(distance-tolerance :double) 
											(solutions iw-solution-array)) 
  :returning iw-status)



(uffi:def-function ("IwCurve_FindEndParameterByLength" iwcurve-find-end-parameter-by-length) ((curve iw-curve)
											      (parameter :double)
											      (distance :double)
											      (end-parameter (* :double)))
  :returning iw-status)




(uffi:def-function ("IwCurve_IsOnPlane" iwcurve-on-plane?) ((curve iw-curve)
							    (plane-point iw-point3d)
							    (plane-normal iw-point3d)
							    (distance-tolerance :double)
							    (result (* sm-boolean))
							    (max-distance-from-plane (* :double)))
  :returning iw-status)

(uffi:def-function ("IwCurve_DropPoint" iwcurve-get-dropped-point) ((curve iw-curve)
								    (point iw-point3d)
								    (distance-tolerance :double)
								    (dropped-parameter (* :double))
								    (success (* sm-boolean))
								    (distance-to-curve (* :double)))
  :returning iw-status)


(uffi:def-function ("IwCurve_GlobalPointSolve" iwcurve-global-curve-point-solve) ((curve iw-curve)
										  (point iw-point3d)
										  (operation-type iw-solver-operation-type)
										  (distance-tolerance :double)
										  (solutions iw-solution-array))
  :returning iw-status)


(uffi:def-function ("IwCurve_GlobalCurveSolve" iwcurve-global-curve-solve) 
    ((curve iw-curve)
     (other-curve iw-curve)
     (operation-type iw-solver-operation-type)
     (distance-tolerance :double)
     (solutions iw-solution-array))
  :returning iw-status)


(uffi:def-function ("IwCurve_GlobalCurveIntersect" iwcurve-global-curve-intersect) ((curve iw-curve) 
										    (other-curve iw-curve)
										    (distance-tolerance :double) 
										    (solutions iw-solution-array))
  :returning iw-status)

#+nil
(uffi:def-function ("IwCurve_Copy" iwcurve-copy) ((curve iw-curve) (context iw-context) (new-curve (* iw-curve)))
  :returning iw-status)

(uffi:def-function ("IwCurve_Copy" iwcurve-copy) ((curve iw-curve) (context iw-context) (new-curve (* iw-curve)))
  :returning iw-status)

(uffi:def-function ("IwSurface_Copy" iwsurface-copy) ((surface iw-surface) (context iw-context) (new-surface (* iw-surface)))
  :returning iw-status)

(uffi:def-function ("IwCurve_Trim" iwcurve-trim) ((curve iw-curve) (extent iw-extent1d))
  :returning iw-status)




;;;iwbsplinesurface
(uffi:def-function ("IwBSplineSurface_IwBSplineSurface" new-iwbsplinesurface) ((a iw-context) (b (* nurbs-surface))) 
  :returning iw-bsplinesurface)

;;
;; FLAG -- remove in 1577
;;
(uffi:def-function ("IwBSplineSurface_CreateSkinnedSurface" iwsplinesurface_createskinnedsurface) 
    ((a iw-context) (b iw-tarraybsplinecurvep) (synchronized sm-boolean) 
		    (c iw-bsplinecurve) 
		    (d :unsigned-long) (e :double))
  :returning iw-bsplinesurface)


#+nil
(uffi:def-function ("IwBSplineSurface_CreateSkinnedSurface2" iwsplinesurface_createskinnedsurface2) 
    ((a iw-context) (b iw-tarraybsplinecurvep) (synchronized sm-boolean) 
		    (c iw-bsplinecurve) (c2 iw-bsplinecurve)
		    (d :unsigned-long) (e :double))
  :returning iw-bsplinesurface)


(uffi:def-function ("IwBSplineSurface_CreateSkinnedSurface3" iwsplinesurface_createskinnedsurface3) 
    ((a iw-context) 
     (b iw-tarraybsplinecurvep) 
     (synchronized sm-boolean) 
     (c iw-bsplinecurve) 
     (c2 iw-bsplinecurve) 
     (d :unsigned-long) 
     (e :double) 
     (f iw-tarraydouble)
     (g sm-boolean)
     )
  :returning iw-bsplinesurface)

(uffi:def-function ("IwBSplineSurface_finalize" delete-iwbsplinesurface) ((a iw-bsplinesurface)) :returning x-void)

;;iwsurface

(uffi:def-function ("IwSurface_finalize" delete-iwsurface) ((a iw-surface)) :returning x-void)

(uffi:def-function ("IwSurface_GlobalCurveIntersect" iwsurface-global-curve-intersect) ((surface iw-surface)
											(curve iw-curve)
											(3d-tolerance :double)
											(solutions iw-solution-array))
  :returning iw-status)


(uffi:def-function ("IwSurface_GlobalCurveSolve" iwsurface-global-curve-solve) ((surface iw-surface)
										(curve iw-curve)
										(operation-type iw-solver-operation-type)
										(distance-tolerance :double)
										(solutions iw-solution-array))
  :returning iw-status)


(uffi:def-function ("IwSurface_GlobalSurfaceSolve" iwsurface-global-surface-solve) ((surface iw-surface)
										  (other-surface iw-surface)
										  (operation-type iw-solver-operation-type)
										  (distance-tolerance :double)
										  (solutions iw-solution-array))
  :returning iw-status)

(uffi:def-function ("IwSurface_EvaluateGeometric" iwsurface-evaluate-geometric) ((surface iw-surface)
										 (point2d iw-point2d)
										 (u-from-left sm-boolean)
										 (v-from-left sm-boolean)
										 (gaussian-curvature (* :double))
										 (normal-curvature (* :double))
										 (principle-curvature-1 (* :double))
										 (principle-curvature-2 (* :double))
										 (first-fund-form iw-point3d)
										 (second-fund-form iw-point3d)
										 (principle-curvature-vector-1 iw-point3d)
										 (principle-curvature-vector-2 iw-point3d))
  :returning iw-status)
										 
(uffi:def-function ("IwSurface_GlobalLineIntersect" iwsurface-global-line-intersect) ((surface iw-surface)
										      (point iw-point3d)
										      (vector iw-point3d)
										      (distance-tolerance :double)
										      (solutions iw-solution-array))
  :returning iw-status)


(uffi:def-function ("IwSurface_GetDomainComponents" iwsurface-get-domain-components) ((surface iw-surface)
										      (umin (* :double))
										      (vmin (* :double))
										      (umax (* :double))
										      (vmax (* :double)))
  ;; the C function is void (declared as answering a status until 2026-12-05)
  :returning x-void)





(uffi:def-function ("IwSurface_DropCurve" iw-surface-drop-curve)
    ((a iw-bsplinesurface) (b iw-context) (c iw-extent2d) (d iw-bsplinecurve) (e iw-extent1d)
		    (f :double) (g (* :double)) (h (* :double)) (i iw-tarraybsplinecurvep)) :returning iw-status)
(uffi:def-function ("IwSurface_CreateParallelProjectionCurves" iw-surface-create-parallel-projection-curves)
    ((a iw-bsplinesurface) (b iw-context) (c iw-extent2d) (d iw-bsplinecurve) (e iw-point3d)
			   (f (* :double)) (g (* :double)) (h (* :double)) (i iw-tarraycurvep) (j iw-tarraycurvep)) :returning iw-status)
(uffi:def-function ("IwSurface_Area" iw-surface-area) ((surface iw-surface) 
						       (uv-domain iw-extent2d) (desired-accuracy :double) (area (* :double)))
  :returning iw-status)
(uffi:def-function ("IwSurface_GetGwNurbPointer" iw-surface-get-nurbs-pointer) ((surface iw-bsplinesurface)) :returning (* nurbs-surface))


;;
;; FLAG -- caller must delete returned object
;;

(uffi:def-function ("IWSurface_GetNaturalUVDomain" iw-surface-get-natural-uv-domain) ((surface iw-surface))
  :returning iw-extent2d)

(uffi:def-function ("IWSurface_CreatePlanarSectionCurves" iw-surface-create-planar-section-curves)
    ((surface iw-surface) 
     (context iw-context) (extent iw-extent2d) (plane-point iw-point3d)
     (plane-normal iw-point3d) (3d-approximation-tolerance (* :double)) (angle-tolerance-radians (* :double))
     (3d-curve-array iw-tarraycurvep) (uv-curve-array iw-tarraycurvep))
    :returning iw-status)


(uffi:def-function ("IwSurface_CreateSilhouetteCurves" iw-surface-create-silhouette-curves)
    ((surface iw-surface)
     (context iw-context)
     (extent iw-extent2d)
     (eye-point-or-vector iw-point3d)
     (perspective sm-boolean)
     (approximation-tolerance (* :double))
     (angle-tolerance-radians (* :double))
     (3d-silhouette-curves iw-tarraycurvep)
     (uv-silhouette-curves iw-tarraycurvep))
  :returning iw-status)


(uffi:def-function ("IwSurface_GlobalPointSolve" iwsurface-global-point-solve) ((surface iw-curve)
										(point iw-point3d)
										(operation-type iw-solver-operation-type)
										(distance-tolerance :double)
										(solutions iw-solution-array))
  :returning iw-status)

;;iwmerge

(uffi:def-function ("Closed_Boolean" closed-boolean)
    ((context iw-context)
     (operation :int)
     (brep iw-brep)
     (other-brep iw-brep)
     (approximation-tolerance :double)
     (angle-tolerance :double))
  :returning iw-brep)

(uffi:def-function ("Closed_Boolean_Separate" closed-boolean-separate)
    ((context iw-context)
     (brep iw-brep)
     (other-brep iw-brep)
     (approxoimation-tolerance :double)
     (angle-tolerance :double))
  :returning iw-tarraybrepp)


(uffi:def-function ("IwMerge_IwMerge" new-iwmerge) ((a iw-context) 
						    (brep iw-brep) (other-brep iw-brep) 
						    (approximation-tolerance :double)
						    (angle-tolerance :double)) :returning iw-merge)
(uffi:def-function ("IwMerge_finalize" delete-iwmerge) ((a iw-merge)) :returning x-void)


(uffi:def-function ("IwMerge_ManifoldBoolean" merge-manifold-boolean) ((merge iw-merge) (operation :int) (brep-pointer (* iw-brep)))
  :returning iw-status)

(uffi:def-function ("IwMerge_ManifoldBoolean2" merge-manifold-boolean2) ((merge iw-merge) (operation :int) (manifold? sm-boolean))
  :returning iw-brep)

(uffi:def-function ("IwMerge_ManifoldSeparate" merge-manifold-separate) ((merge iw-merge) (manifold? sm-boolean))
  :returning iw-tarraybrepp)




;;iwbrep

(uffi:def-function ("IwBrep_GlobalBrepSolve" iwbrep-global-brep-solve)
    ((brep iw-brep)
     (other-brep iw-brep)
     (operation-type iw-solver-operation-type)
     (distance-tolerance :double)
     (solutions iw-solution-array))
  :returning iw-status)

(uffi:def-function ("MergeBreps" iwbrep-merge-breps) ((breps iw-tarraybrepp)
						      (operation :long)
						      (brep iw-brep))
  :returning iw-brep)


;; The C function answers the kernel's status, not a brep (declared as
;; answering a brep until 2026-12-06, while the library had no such
;; function).
(uffi:def-function ("IwBrep_MergeBrep" iwbrep-merge-brep) ((brep iw-brep)
							   (brep-to-merge iw-brep)
							   (opt-brep-map iw-copy-brep-map))
  :returning iw-status)




(uffi:def-function ("IwBrep_CopyFaces" iwbrep-copyfaces) ((brep iw-brep)
							  (new-brep iw-brep)
							  (face-array iw-tarrayfacep)
							  (new-face-array iw-tarrayfacep))
  :returning iw-status)

;; The bare entry.  Callers use iwbrep-sew-and-orient (iw-methods.lisp),
;; which holds the kernel lock around it (2026-09-28).
(uffi:def-function ("IwBrep_SewAndOrient" %iwbrep-sew-and-orient) ((brep iw-brep)) :returning iw-status)

;; Bare too: iwbrep-sew-and-orient-with-tolerance (iw-methods.lisp) is the
;; one callers get.
(uffi:def-function ("IwBrep_SewAndOrientWithTolerance" %iwbrep-sew-and-orient-with-tolerance) 
    ((brep iw-brep) (tolerance :double)) :returning iw-status)

;; REGION becomes BREP's infinite region and the one that was infinite an
;; ordinary region.  A library built before 2026-12-04 does not have it;
;; reset-infinite-region-present? (iw-methods.lisp) asks before it is called.
(uffi:def-function ("IwBrep_ResetInfiniteRegion" %iwbrep-reset-infinite-region)
    ((brep iw-brep) (region iw-region)) :returning iw-status)

(uffi:def-function ("IwBrep_ShrinkGeometry" iwbrep-shrink-geometry) ((brep iw-brep)) :returning iw-status)

(uffi:def-function ("IwBrep_MakeManifold" iwbrep-make-manifold) ((brep iw-brep)
								 (regions-to-keep iw-tarrayregionp)
								 (keep-internal-faces sm-boolean))
  :returning iw-status)

(uffi:def-function ("IwBrep_BrepIntersect" iwbrep-brep-intersect) ((brep iw-brep)
								   (context iw-context)
								   (other-brep iw-brep)
								   (tolerance :double)
								   (angle-tolerance :double)
								   (curves iw-tarraycurvep)
								   (points iw-tarraypoint3d))
  :returning iw-status)



(uffi:def-function ("IwBrep_BrepIntersect_or_not" iwbrep-brep-intersect?) 
    ((brep iw-brep)
     (context iw-context)
     (other-brep iw-brep)
     (tolerance :double)
     (angle-tolerance :double)
     (curves iw-tarraycurvep)
     (points iw-tarraypoint3d))
  :returning sm-boolean)



(uffi:def-function ("IwBrep_Copy" iwbrep-copy) ((context iw-context) (brep iw-brep)) :returning iw-brep)

(uffi:def-function ("IwBrep_AssertValid" iwbrep-assert-valid) ((brep iw-brep)) :returning sm-boolean)
 
;; The C function is commented out in kernel/c++-wrappers.cpp and the
;; library has none.  As its source stands it takes the array itself and
;; answers the kernel's SmBoolean, an int: declared with a pointer to the
;; array and a long until 2026-12-06.  Nothing calls it.
(uffi:def-function ("IwBrep_AssertValid2" iwbrep-assert-valid2) ((brep iw-brep) (ass-array iw-assertarray))
  :returning sm-boolean)

(uffi:def-function ("IwBrep_ValidateAndUpdateTolerances" iwbrep-validate-and-update-tolerances)
    ((brep iw-brep)
     (bValidateOnly sm-boolean)
     (rbTolerancesViolatedOrUpdated (* sm-boolean))
     (rdMaxEdgeUVTrimCurveGap (* :double))
     (rdMaxVertexEdgeGap (* :double))
     (rdMaxVertexFaceGap (* :double)))
 :returning iw-status)

(uffi:def-function ("Brep_Brep_to_PolyBrep_Conversion" brep-to-poly-brep-conversion)
    (;;(context iw-context)
     (brep iw-brep) 
     (dCHTol :double) 
     (dCrvTessAngle :double)
     (dSrfTessAngle :double) 
     (dMax3DEdge :double) 
     (dMaxAspect :double)
     (bSmoothResults sm-boolean) 
     (rbFailedFaces (* sm-boolean))
     (rlNumLamina (* :unsigned-long))
     )
  :returning iw-poly-brep)

;; Gives a poly brep back.  A library built before 2026-12-05 does not have
;; it; delete-iwpolybrep-present? (iw-methods.lisp) asks before it is called.
(uffi:def-function ("IwPolyBrep_finalize" delete-iwpolybrep) ((poly-brep iw-poly-brep))
  :returning x-void)


;; Answers the kernel's status, and a bad one as well when the file could
;; not be opened or not all of it could be written (the kernel's own entry
;; that takes a file name answers success for those; see the wrapper in
;; kernel/tesselation.cpp).  Declared without an answer until 2026-12-05.
(uffi:def-function ("IwPolyBrep_WriteToSTLFile" iwpolybrep-write-to-stl-file) 
    ((poly-brep iw-poly-brep) (file-name :cstring) (format iw-file-type))
  :returning iw-status)


(uffi:def-function ("IwPolyBrep_OutputBrepMesh" iwpolybrep-get-brep-mesh)
    ((poly-brep iw-poly-brep) 
     
     (vertex-counts iw-tarrayulong)
     (vertex-indices iw-tarrayulong)
     (normal-indices iw-tarrayulong)
     (3d-points iw-tarraypoint3d)
     (surface-normals iw-tarrayvector3d)
     (brep-faces iw-tarrayfacep)
     )
  :returning iw-status)


(uffi:def-function ("IwBrep_IwBrep" new-iwbrep) ((a iw-context) (b :double)) :returning iw-brep)
(uffi:def-function ("IwBrep_finalize" delete-iwbrep) ((a iw-brep)) :returning x-void)
(uffi:def-function ("IwBrep_GetInfiniteRegion" iwbrep-getinfiniteregion) ((a iw-brep)) :returning iw-region)


(uffi:def-function ("IwBrep_CreatePlanarFaceWith3DCurves" iwbrep-createplanarfacewith3dcurves) 
    ((a iw-brep) (pr iw-region) (d iw-tarraycurvep) (tolerance :double)  (m (* iw-facep))) :returning iw-status)

(uffi:def-function ("IwBrep_CreateFacesWithCurves" iwbrep-createfaceswithcurves) 
    ((a iw-brep) (pr iw-region) (cl iw-tarrayulong) (d iw-tarraycurvep) 
		 (f iw-tarrayorientationtype) (h iw-bsplinesurface) 
                 (l (* iw-shell)) (m iw-tarrayfacep)) :returning iw-status)

(uffi:def-function ("IwBrep_MakeFaceWithCurves" iwbrep-makefacewithcurves) 
    ((a iw-brep) (pr iw-region) (cl iw-tarrayulong) (d iw-tarraycurvep) (e iw-tarraybsplinecurvep)
		 (f iw-tarrayorientationtype) (g iw-tarraypoint3d) (h iw-bsplinesurface) (i iw-extent2d)
		 (j iw-orientationtype) (k (* iw-region)) (l (* iw-shell)) (m (* iw-face))) :returning iw-status)

(uffi:def-function ("IwBrep_CreatePlanarSectionCurves" iwbrep-createplanarsectioncurves)
    ((brep iw-brep)
     (context iw-context)
     (plane-point iw-point3d)
     (plane-normal iw-point3d)
     (approximation-tolerance :double)
     (angle-tolerance :double)
     (section-curves-3D iw-tarraycurvep)
     (section-curves-UV iw-tarraycurvep)
     (faces-of-uv-curves iw-tarrayfacep)
     (force-uv-classify sm-boolean))
  :returning iw-status)


(uffi:def-function ("IwBrep_CreateFacesFromSurface" iwbrep-createfacesfromsurface)
    ((brep iw-brep) (surface iw-surface) (eOptContinuityToSplit iw-continuity-type) (new-faces iw-tarrayfacep)) :returning iw-status)

(uffi:def-function ("IwBrep_CreateEndCapsFromSurface" iwbrep-createendcapsfromsurface)
    ((brep iw-brep) (surface iw-surface)) :returning iw-status)

(uffi:def-function ("IwBrep_CreateWireEdgeFromCurve" iwbrep/create-wire-edge-from-curve) ((brep iw-brep) (curve iw-curve))
  :returning iw-status)


(uffi:def-function ("IwBrep_GetFaces" iw-brep-get-faces) ((brep iw-brep) (faces iw-tarrayfacep)) :returning x-void)
(uffi:def-function ("IwBrep_GetEdges" iw-brep-get-edges) ((brep iw-brep) (edges iw-tarrayedgep)) :returning x-void)
(uffi:def-function ("IwBrep_GetVertices" iw-brep-get-vertices) ((brep iw-brep) (vertices iw-tarrayvertexp)) :returning x-void)
(uffi:def-function ("IwBrep_GetRegions" iw-brep-get-regions) ((brep iw-brep) (regions iw-tarrayregionp)) :returning x-void)
(uffi:def-function ("IwBrep_GetShells" iw-brep-get-shells) ((brep iw-brep) (shells iw-tarrayshellp)) :returning x-void)
(uffi:def-function ("IwRegion_GetShells" iw-region-get-shells) ((region iw-region) (shells iw-tarrayshellp)) :returning x-void)
(uffi:def-function ("IwRegion_IsVoid" iw-region-is-void) ((region iw-region)) :returning sm-boolean)


(uffi:def-function ("IwBrep_Fillet" iw-brep-fillet) 
    ((context iw-context) (brep iw-brep) (radius :double) (edges iw-tarrayulong))
  :returning iw-brep)


(uffi:def-function ("IwEdge_CreateBsplineCurve" iw-edge-create-bspline-curve) 
    ((context iw-context) (edge iw-edge)) :returning iw-bsplinecurve)

(uffi:def-function ("IwEdge_CreateUVCurve" iw-edge-create-uv-curve) 
    ((edge iw-edge) (surface iw-surface)) :returning iw-bsplinecurve)

(uffi:def-function ("IwEdge_GetFaces" iw-edge-get-faces)
    ((edge iw-edge) (face-array iw-tarrayfacep)) :returning x-void)

(uffi:def-function ("IwVertex_GetPoint" iw-vertex-get-point) 
    ((vertex iw-vertex) (x (* :double)) (y (* :double)) (z (* :double))) :returning x-void)


(uffi:def-function ("IwBrep_AddBoxPrimitive" iw-brep-add-box-primitive) 
    ((brep iw-brep) (length :double) (width :double) (height :double)
		    (x :double) (y :double) (z :double)
		    (xx :double) (xy :double) (xz :double)
		    (yx :double) (yy :double) (yz :double))
  :returning x-void)


(uffi:def-function ("IwBrep_AddTorusPrimitive" iw-brep-add-torus-primitive) 
    ((brep iw-brep) (major-radius :double) (minor-radius :double)
		    (start-angle :double)(end-angle :double)
		    (x :double) (y :double) (z :double)
		    (xx :double) (xy :double) (xz :double)
		    (yx :double) (yy :double) (yz :double))
  :returning x-void)


(uffi:def-function ("IwBrep_AddConePrimitive" iw-brep-add-cone-primitive) 
    ((brep iw-brep) (context iw-context) (height :double) 
		    (base-radius :double) (top-radius :double)
		    (start-angle :double) (end-angle :double) 
		    (x :double) (y :double) (z :double)
		    (xx :double) (xy :double) (xz :double)
		    (yx :double) (yy :double) (yz :double))
  :returning x-void)

(uffi:def-function ("IwBrep_AddLinearSweepPrimitive" iw-brep-add-linear-sweep-primitive) 
    ((brep iw-brep) 
     (curves iw-tarraycurvep)
     (x :double) (y :double) (z :double)
     (distance :double))
  :returning x-void)



(uffi:def-function ("TessBug" tess-bug) () :returning :int)

(uffi:def-function ("writeTriangles" write-triangles) 
    ((file-name :cstring)
     (brep iw-brep) 
     (context iw-context) 
     (minimum-number-of-segments :unsigned-long) 
     (maximum-3d-distance-between-points :double) 
     (minimum-parametric-ratio :double) 
     (chord-height :double)
     (angle-tolerance-degrees :double) 
     (max-edge-length :double)
     (min-edge-length :double) 
     (min-edge-length-ratio-uv :double)
     (max-aspect-ratio :double))
  :returning :int)


(uffi:def-function ("writeTrianglesInMem" write-triangles-in-mem) 
    ((brep iw-brep) 
     (context iw-context) 
     (min-number-of-segments :unsigned-long) 
     (min-3d-edge  :double)
     (min-parametric-ratio :double)
     (min-edge-ratio-uv :double)
     (max-3d-edge :double)
     (max-chord-height :double)
     (max-angle-degrees :double)
     (max-aspect-ratio :double)
     (vertex-counts iw-tarrayulong)
     (vertex-indices iw-tarrayulong)
     (3d-points iw-tarraypoint3d)
     (uv-points iw-tarraypoint2d)
     (surface-normals iw-tarrayvector3d)
     (face-vertex-count-counts iw-tarrayulong)
     (face-vertex-index-counts iw-tarrayulong)
     (face-vertex-counts iw-tarrayulong))

  :returning :int)


(uffi:def-function ("IwLinearSweep" iw-linear-sweep) 
    ((context iw-context) (brep iw-brep) (x :double) (y :double) (z :double))
  :returning iw-brep)

(uffi:def-function ("IwBrepMakeTransformedCopy" iw-brep-make-transformed-copy) 
    ((context iw-context) (brep iw-brep) 
			  (x :double) (y :double) (z :double)
			  (xx :double) (xy :double) (xz :double)
			  (yx :double) (yy :double) (yz :double))
  :returning iw-brep)


(uffi:def-function ("IwBrepMakeScaledTransformedCopy" iw-brep-make-scaled-transformed-copy) 
    ((context iw-context) (brep iw-brep) 
			  (x :double) (y :double) (z :double)
			  (xx :double) (xy :double) (xz :double)
			  (yx :double) (yy :double) (yz :double)
			  (sx :double) (sy :double) (sz :double))
  :returning iw-brep)

			  

(uffi:def-function ("IwBrep_CreateFaceFromSurface" iw-brep-create-face-from-surface) ((brep iw-brep) (surface iw-surface))
  :returning iw-status)

;; Answers an int: 1 for a point on or inside the brep, 0 for one outside
;; it or in a void of it, -1 when the kernel could not say.  Declared with
;; a surface for the point and a long for the answer until 2026-12-06,
;; while the library had no such function.
(uffi:def-function ("IwBrep_Point_Classify" iw-brep-point-classify) ((brep iw-brep) (point iw-point3d))
  :returning :int)

(uffi:def-function ("IwBrep_ComputePreciseProperties" iwbrep-compute-precise-properties)
    ((brep iw-brep) (tolerance :double) (area (* :double)) (volume (* :double)) (mass (* :double)) (moments iw-tarraypoint3d))
  :returning iw-status)

(uffi:def-function ("IwBrep_ComputeProperties" iwbrep-compute-properties)
    ((brep iw-brep) (edge_tess_tolerance :double)
     (face_tess_tolerance :double)
     (origin iw-point3d)
     (area (* :double)) 
     (volume (* :double))
     (barycenter iw-point3d))
  :returning iw-status)


(uffi:def-function ("IwBrep_CalculateTightBoundingBox" iwbrep-calculate-tight-bounding-box)
    ((brep iw-brep) (extent iw-extent3d))
  :returning iw-status)


(uffi:def-function ("IwBrep_SewFaces" iwbrep-sewfaces) ((brep iw-brep) 
							 (tolerance :double) (sewn-edges (* :long))
							 (lamina-edges (* :long)) (max-vertex-gap (* :double))
							 (max-edges (* :double)))
  :returning iw-status)
									


#|
(uffi:def-function ("IwBrep_GetWireEdges" iwbrep-getwireedges) ((brep iw-brep) (edges iw-tarrayedgep)) :returning x-void)
(uffi:def-function ("IwBrep_GetEdges" iwbrep-getedges) ((brep iw-brep) (edges iw-tarrayedgep)) :returning x-void)
(uffi:def-function ("IwEdge_GetCurve" iwedge-get-curve) ((edge iw-edge)) :returning iw-curve)
(uffi:def-function ("IwBrep_GetCurves" brep_get-curves) ((brep iw-brep) (curves iw-tarraycurvep)) :returning x-void)
|#


;;iwface

(uffi:def-function ("IwFace_finalize" delete-iwface) ((a iw-face)) :returning x-void)

(uffi:def-function ("IwFace_CreateCurvesByTrimming" iwface-createcurvesbytrimming) 
    ((a iw-face) (b iw-context) (c (* :double)) (d iw-tarraycurvep) (e iw-tarraycurvep)
		 (f iw-tarraycurvep) (g iw-tarraycurvep) (h :int)) :returning iw-status)
(uffi:def-function ("IwFace_CreateOrientedTrimBoundary" iwface-createorientedtrimboundary) 
    ((a iw-face) (b iw-context) (c :int) (d :int) (e iw-tarrayulong) (f iw-tarraybsplinecurvep))
  :returning iw-status)
(uffi:def-function ("IwFace_ComputePreciseProperties" iwface-compute-precise-properties)
    ((face iw-face) (orientation iw-orientationtype) (desired-accuracy :double) (origin iw-point3d)
		 (estimated-area :double) (face-thickness :double) (delta-area (* :double)) (delta-volume (* :double))
		 (delta-moments iw-tarraypoint3d)) :returning iw-status)

;;(uffi:def-function ("IwFace_GetSurface" iw-face-get-surface) ((face iw-face)) :returning iw-surface)

(uffi:def-function ("IwFace_GetSurface" iw-face-get-surface) ((face iw-face)) :returning iw-bsplinesurface)

(uffi:def-function ("IwFace_GetEdges" iw-face-get-edges) ((face iw-face) (edges iw-tarrayedgep)) :returning x-void)

 
;;tarrayulong
(uffi:def-function ("IwTArrayULong_IwTArrayULong" new-tarrayulong) ((c iw-context)) :returning iw-tarrayulong)
(uffi:def-function ("IwTArrayULong_finalize" delete-tarrayulong) ((a iw-tarrayulong)) :returning x-void)
(uffi:def-function ("IwTArrayULong_GetSize" tarrayulong-getsize) ((a iw-tarrayulong)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayULong_GetAt" tarrayulong-getat) ((a iw-tarrayulong) (i :unsigned-long)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayULong_Add" tarrayulong-add) ((a iw-tarrayulong) (d :unsigned-long)) :returning :unsigned-long)


;;tarraylong
(uffi:def-function ("IwTArrayLong_IwTArrayLong" new-tarraylong) ((c iw-context)) :returning iw-tarraylong)
(uffi:def-function ("IwTArrayLong_finalize" delete-tarraylong) ((a iw-tarraylong)) :returning x-void)
(uffi:def-function ("IwTArrayLong_GetSize" tarraylong-getsize) ((a iw-tarraylong)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayLong_GetAt" tarraylong-getat) ((a iw-tarraylong) (i :unsigned-long)) :returning :long)
(uffi:def-function ("IwTArrayLong_Add" tarraylong-add) ((a iw-tarraylong) (d :long)) :returning :unsigned-long)


;;tarraydouble
(uffi:def-function ("IwTArrayDouble_IwTArrayDouble" new-tarraydouble) ((c iw-context)) :returning iw-tarraypoint3d)
(uffi:def-function ("IwTArrayDouble_finalize" delete-tarraydouble) ((a iw-tarraydouble)) :returning x-void)
(uffi:def-function ("IwTArrayDouble_GetSize" tarraydouble-getsize) ((a iw-tarraydouble)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayDouble_GetAt" tarraydouble-getat) ((a iw-tarraydouble) (i :unsigned-long)) :returning :double)
(uffi:def-function ("IwTArrayDouble_Add" tarraydouble-add) ((a iw-tarraydouble) (d :double)) :returning :unsigned-long)

;;tarrayorientationtype
(uffi:def-function ("IwTArrayIwOrientationType_IwTArrayIwOrientationType" new-tarrayorientationtype) ((c iw-context)) :returning iw-tarrayorientationtype)
(uffi:def-function ("IwTArrayIwOrientationType_finalize" delete-tarrayorientationtype) ((a iw-tarrayorientationtype)) :returning x-void)
(uffi:def-function ("IwTArrayIwOrientationType_GetSize" tarrayorientationtype-getsize) ((a iw-tarrayorientationtype)) :returning :unsigned-long)
;; returns an SmOrientType, an enum of four bytes (declared :unsigned-long until 2026-12-05)
(uffi:def-function ("IwTArrayIwOrientationType_GetAt" tarrayorientationtype-getat) ((a iw-tarrayorientationtype) (i :unsigned-long)) :returning :int)
(uffi:def-function ("IwTArrayIwOrientationType_Add" tarrayorientationtype-add) ((a iw-tarrayorientationtype) (d iw-orientationtype)) :returning :unsigned-long)

;;tarraypoint3d
(uffi:def-function ("IwTArrayIwPoint3d_IwTArrayIwPoint3d" new-tarraypoint3d) ((c iw-context)) :returning iw-tarraypoint3d)
(uffi:def-function ("IwTArrayIwPoint3d_finalize" delete-tarraypoint3d) ((a iw-tarraypoint3d)) :returning x-void)
(uffi:def-function ("IwTArrayIwPoint3d_GetSize" tarraypoint3d-getsize) ((a iw-tarraypoint3d)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwPoint3d_GetAt" tarraypoint3d-getat) ((a iw-tarraypoint3d) (i :unsigned-long)) :returning iw-point3d)
(uffi:def-function ("IwTArrayIwPoint3d_Add" tarraypoint3d-add) ((a iw-tarraypoint3d) (d iw-point3d)) :returning :unsigned-long)


;;tarraypoint2d
(uffi:def-function ("IwTArrayIwPoint2d_IwTArrayIwPoint2d" new-tarraypoint2d) ((c iw-context)) :returning iw-tarraypoint2d)
(uffi:def-function ("IwTArrayIwPoint2d_finalize" delete-tarraypoint2d) ((a iw-tarraypoint2d)) :returning x-void)
(uffi:def-function ("IwTArrayIwPoint2d_GetSize" tarraypoint2d-getsize) ((a iw-tarraypoint2d)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwPoint2d_GetAt" tarraypoint2d-getat) ((a iw-tarraypoint2d) (i :unsigned-long)) :returning iw-point2d)
(uffi:def-function ("IwTArrayIwPoint2d_Add" tarraypoint2d-add) ((a iw-tarraypoint2d) (d iw-point2d)) :returning :unsigned-long)


;;tarraybsplinecurvep
(uffi:def-function ("IwTArrayIwBSplineCurveP_IwTArrayIwBSplineCurveP" new-tarraybsplinecurvep) ((c iw-context)) :returning iw-tarraybsplinecurvep)
(uffi:def-function ("IwTArrayIwBSplineCurveP_finalize" delete-tarraybsplinecurvep) ((a iw-tarraybsplinecurvep)) :returning x-void)
(uffi:def-function ("IwTArrayIwBSplineCurveP_GetSize" tarraybsplinecurvep-getsize) ((a iw-tarraybsplinecurvep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwBSplineCurveP_GetAt" tarraybsplinecurvep-getat) ((a iw-tarraybsplinecurvep) (i :unsigned-long)) :returning iw-bsplinecurve)
(uffi:def-function ("IwTArrayIwBSplineCurveP_Add" tarraybsplinecurvep-add) ((a iw-tarraybsplinecurvep) (d iw-bsplinecurve)) :returning :unsigned-long)


;;tarrayedgep
(uffi:def-function ("IwTArrayIwEdgeP_IwTArrayIwEdgeP" new-tarrayedgep) ((c iw-context)) :returning iw-tarrayedgep)
(uffi:def-function ("IwTArrayIwEdgeP_finalize" delete-tarrayedgep) ((a iw-tarrayedgep)) :returning x-void)
(uffi:def-function ("IwTArrayIwEdgeP_GetSize" tarrayedgep-getsize) ((a iw-tarrayedgep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwEdgeP_GetAt" tarrayedgep-getat) ((a iw-tarrayedgep) (i :unsigned-long)) :returning iw-edge)
(uffi:def-function ("IwTArrayIwEdgeP_Add" tarrayedgep-add) ((a iw-tarrayedgep) (d iw-edge)) :returning :unsigned-long)

;;tarrayvertexp
(uffi:def-function ("IwTArrayIwVertexP_IwTArrayIwVertexP" new-tarrayvertexp) ((c iw-context)) :returning iw-tarrayvertexp)
(uffi:def-function ("IwTArrayIwVertexP_finalize" delete-tarrayvertexp) ((a iw-tarrayvertexp)) :returning x-void)
(uffi:def-function ("IwTArrayIwVertexP_GetSize" tarrayvertexp-getsize) ((a iw-tarrayvertexp)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwVertexP_GetAt" tarrayvertexp-getat) ((a iw-tarrayvertexp) (i :unsigned-long)) :returning iw-vertex)
(uffi:def-function ("IwTArrayIwVertexP_Add" tarrayvertexp-add) ((a iw-tarrayvertexp) (d iw-vertex)) :returning :unsigned-long)



;;tarrayregionp
(uffi:def-function ("IwTArrayIwRegionP_IwTArrayIwRegionP" new-tarrayregionp) ((c iw-context)) :returning iw-tarrayregionp)
(uffi:def-function ("IwTArrayIwRegionP_finalize" delete-tarrayregionp) ((a iw-tarrayregionp)) :returning x-void)
(uffi:def-function ("IwTArrayIwRegionP_GetSize" tarrayregionp-getsize) ((a iw-tarrayregionp)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwRegionP_GetAt" tarrayregionp-getat) ((a iw-tarrayregionp) (i :unsigned-long)) :returning iw-region)
(uffi:def-function ("IwTArrayIwRegionP_Add" tarrayregionp-add) ((a iw-tarrayregionp) (d iw-region)) :returning :unsigned-long)

;;tarrayshellp
(uffi:def-function ("IwTArrayIwShellP_IwTArrayIwShellP" new-tarrayshellp) ((c iw-context)) :returning iw-tarrayshellp)
(uffi:def-function ("IwTArrayIwShellP_finalize" delete-tarrayshellp) ((a iw-tarrayshellp)) :returning x-void)
(uffi:def-function ("IwTArrayIwShellP_GetSize" tarrayshellp-getsize) ((a iw-tarrayshellp)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwShellP_GetAt" tarrayshellp-getat) ((a iw-tarrayshellp) (i :unsigned-long)) :returning iw-shell)
(uffi:def-function ("IwTArrayIwShellP_Add" tarrayshellp-add) ((a iw-tarrayshellp) (d iw-shell)) :returning :unsigned-long)




;;tarraycompositecurvep
(uffi:def-function ("IwTArrayIwCompositeCurveP_IwTArrayIwCompositeCurveP" new-tarraycompositecurvep) ((c iw-context)) :returning iw-tarraycompositecurvep)
(uffi:def-function ("IwTArrayIwCompositeCurveP_finalize" delete-tarraycompositecurvep) ((a iw-tarraycompositecurvep)) :returning x-void)
(uffi:def-function ("IwTArrayIwCompositeCurveP_GetSize" tarraycompositecurvep-getsize) ((a iw-tarraycompositecurvep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwCompositeCurveP_GetAt" tarraycompositecurvep-getat) ((a iw-tarraycompositecurvep) (i :unsigned-long)) :returning iw-compositecurve)
(uffi:def-function ("IwTArrayIwCompositeCurveP_Add" tarraycompositecurvep-add) ((a iw-tarraycompositecurvep) (d iw-compositecurve)) :returning :unsigned-long)


;;tarraycurvep
(uffi:def-function ("IwTArrayIwCurveP_IwTArrayIwCurveP" new-tarraycurvep) ((c iw-context)) :returning iw-tarraycurvep)
(uffi:def-function ("IwTArrayIwCurveP_finalize" delete-tarraycurvep) ((a iw-tarraycurvep)) :returning x-void)
(uffi:def-function ("IwTArrayIwCurveP_GetSize" tarraycurvep-getsize) ((a iw-tarraycurvep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwCurveP_GetAt" tarraycurvep-getat) ((a iw-tarraycurvep) (i :unsigned-long)) :returning iw-curve)
(uffi:def-function ("IwTArrayIwCurveP_Add" tarraycurvep-add) ((a iw-tarraycurvep) (d iw-curve)) :returning :unsigned-long)

;;tarraysurfacep
(uffi:def-function ("IwTArrayIwSurfaceP_IwTArrayIwSurfaceP" new-tarraysurfacep) ((c iw-context)) :returning iw-tarraysurfacep)
(uffi:def-function ("IwTArrayIwSurfaceP_finalize" delete-tarraysurfacep) ((a iw-tarraysurfacep)) :returning x-void)
(uffi:def-function ("IwTArrayIwSurfaceP_GetSize" tarraysurfacep-getsize) ((a iw-tarraysurfacep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwSurfaceP_GetAt" tarraysurfacep-getat) ((a iw-tarraysurfacep) (i :unsigned-long)) :returning iw-surface)
(uffi:def-function ("IwTArrayIwSurfaceP_Add" tarraysurfacep-add) ((a iw-tarraysurfacep) (d iw-surface)) :returning :unsigned-long)

;;tarraybrepp
(uffi:def-function ("IwTArrayIwBrepP_IwTArrayIwBrepP" new-tarraybrepp) ((c iw-context)) :returning iw-tarraybrepp)
(uffi:def-function ("IwTArrayIwBrepP_finalize" delete-tarraybrepp) ((a iw-tarraybrepp)) :returning x-void)
(uffi:def-function ("IwTArrayIwBrepP_GetSize" tarraybrepp-getsize) ((a iw-tarraybrepp)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwBrepP_GetAt" tarraybrepp-getat) ((a iw-tarraybrepp) (i :unsigned-long)) :returning iw-brep)
(uffi:def-function ("IwTArrayIwBrepP_Add" tarraybrepp-add) ((a iw-tarraybrepp) (d iw-brep)) :returning :unsigned-long)

;;tarrayfacep
(uffi:def-function ("IwTArrayIwFaceP_IwTArrayIwFaceP" new-tarrayfacep) ((c iw-context)) :returning iw-tarrayfacep)
(uffi:def-function ("IwTArrayIwFaceP_finalize" delete-tarrayfacep) ((a iw-tarrayfacep)) :returning x-void)
(uffi:def-function ("IwTArrayIwFaceP_GetSize" tarrayfacep-getsize) ((a iw-tarrayfacep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwFaceP_GetAt" tarrayfacep-getat) ((a iw-tarrayfacep) (i :unsigned-long)) :returning iw-face)
(uffi:def-function ("IwTArrayIwFaceP_Add" tarrayfacep-add) ((a iw-tarrayfacep) (d iw-face)) :returning :unsigned-long)



;;tarrayassemblyinstancep
(uffi:def-function ("IwTArrayIwAssemblyInstanceP_IwTArrayIwAssemblyInstanceP" new-tarrayassemblyinstancep) ((c iw-context)) :returning iw-tarrayassemblyinstancep)
(uffi:def-function ("IwTArrayIwAssemblyInstanceP_finalize" delete-tarrayassemblyinstancep) ((a iw-tarrayassemblyinstancep)) :returning x-void)
(uffi:def-function ("IwTArrayIwAssemblyInstanceP_GetSize" tarrayassemblyinstancep-getsize) ((a iw-tarrayassemblyinstancep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwAssemblyInstanceP_GetAt" tarrayassemblyinstancep-getat) ((a iw-tarrayassemblyinstancep) (i :unsigned-long)) :returning iw-assemblyinstance)
(uffi:def-function ("IwTArrayIwAssemblyInstanceP_Add" tarrayassemblyinstancep-add) ((a iw-tarrayassemblyinstancep) (d iw-assemblyinstance)) :returning :unsigned-long)

;;tarrayattributep
(uffi:def-function ("IwTArrayIwAttributeP_IwTArrayIwAttributeP" new-tarrayattributep) ((c iw-context)) :returning iw-tarrayattributep)
(uffi:def-function ("IwTArrayIwAttributeP_finalize" delete-tarrayattributep) ((a iw-tarrayattributep)) :returning x-void)
(uffi:def-function ("IwTArrayIwAttributeP_GetSize" tarrayattributep-getsize) ((a iw-tarrayattributep)) :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwAttributeP_GetAt" tarrayattributep-getat) ((a iw-tarrayattributep) (i :unsigned-long)) :returning iw-attribute)
(uffi:def-function ("IwTArrayIwAttributeP_Add" tarrayattributep-add) ((a iw-tarrayattributep) (d iw-attribute)) :returning :unsigned-long)

;;iw-solution-array
(uffi:def-function ("IwSolutionArray_IwSolutionArray" new-iwsolutionarray) ((c iw-context) (size :unsigned-long))
  :returning iw-solution-array)
(uffi:def-function ("IwSolutionArray_finalize" iwsolutionarray-finalize) ((sarray iw-solution-array)) :returning x-void)
(uffi:def-function ("IwSolutionArray_GetSize" iwsolution-array-getsize) ((a iw-solution-array)) :returning :unsigned-long)
(uffi:def-function ("IwSolutionArray_GetAt" iwsolution-array-getat) ((a iw-solution-array) (i :unsigned-long)) :returning iw-solution)
(uffi:def-function ("IwSolutionArray_GetvStartAt" iwsolution-array-get-vstart-at) ((a iw-solution-array) (i :unsigned-long) (j :unsigned-long))
  :returning :double)
(uffi:def-function ("IwSolutionArray_GetvEndAt" iwsolution-array-get-vend-at) ((a iw-solution-array) (i :unsigned-long) (j :unsigned-long))
  :returning :double)													 

(uffi:def-function ("IwSolution_finalize" iwsolution-finalize) ((solution iw-solution)) :returning x-void)


(uffi:def-function ("IwSolution_GetPoint" iwsolution-getpoint)
    ((solution iw-solution)
     (solution-point iw-point3d)
     (solution-param iw-point3d))
  :returning iw-status)


;;
;; assertarray
;;

(uffi:def-function ("IwAssertArray_GetReports" iwassertarray-getreports) ((a iw-assertarray))
  :returning iw-tarrayassertreport)

;;
;; tarray-assertreport
;;

(uffi:def-function ("IwTArrayIwAssertReport_GetSize" tarrayassertreport-getsize) ((a iw-tarrayassertreport)) 
  :returning :unsigned-long)
(uffi:def-function ("IwTArrayIwAssertReport_GetAt" tarrayassertreport-getat) ((a iw-tarrayassertreport)
									      (i :unsigned-long)) 
  :returning iw-assertreport)
(uffi:def-function ("IwAssertReport_Dump" assertreport-dump) ((a iw-assertreport))
  :returning x-void)




(uffi:def-function ("IwBrep_GetTolerance" iwbrep-gettolerance)
  ((brep iw-brep))
  :returning :double)

(uffi:def-function ("IwBrep_ReSetTolerance"  iwbrep-resettolerance)
    ((brep iw-brep))
  :returning x-void)

(uffi:def-function ("IwBrep_MakeOffsetBrep" iwbrep-makeoffsetbrep)
    ((context iw-context) (brep iw-brep) 
     (distance :double)  (extended-offset-p sm-boolean) (self-intersect-p sm-boolean))
  :returning iw-brep)

(uffi:def-function ("IwBrep_MakeShelledBrep" iwbrep-makeshelledbrep)
    ((context iw-context) (brep iw-brep) 
     (distance :double) (tolerance :double))
  :returning iw-brep)


(uffi:def-function ("IwBrep_ReadFromFile" iwbrep-readfromfile)
    ((context iw-context) (file-name :cstring) (type iw-file-type))
  :returning iw-brep)

;; functional interface to native IWPart writer/reader
(uffi:def-function ("IwBrepData_WritePartToFile" iwbrepdata-write-part-to-file) ((file-name :cstring) 
										 (curves iw-tarraycurvep) 
										 (surfaces iw-tarraysurfacep) 
										 (trees iw-tarrayulong)
										 (breps iw-tarraybrepp)
										 (type iw-file-type))
  :returning iw-status)

(uffi:def-function ("IwBrepData_ReadPartFromFile" iwbrepdata-read-part-from-file) ((context iw-context)
										   (file-name :cstring) 
										   (curves iw-tarraycurvep) 
										   (surfaces iw-tarraysurfacep) 
										   (trees iw-tarrayulong)
										   (breps iw-tarraybrepp)
										   (type iw-file-type))
  :returning iw-status)




(uffi:def-function ("IwBSplineCurve_CreateDegreeElevatedCurve" iwbsplinecurve-createdegreeelevatedcurve)
    ((context iw-context) (curve iw-bsplinecurve) (target-degree :int))
  :returning iw-status)


;;
;; Hidden-line curves through IwHCR (c++-wrappers.cpp,
;; IwBrep_HiddenLineCurves).  A skeleton, not yet under test: this
;; binding is read only with :smlib-hcr on *features*.
;;

#+smlib-hcr
(uffi:def-function ("IwBrep_HiddenLineCurves" iwbrep-hidden-line-curves)
    ((brep iw-brep)
     (context iw-context)
     (view-vector iw-point3d)
     (tolerance :double)
     (angle-tolerance-radians :double)
     (display-seams sm-boolean)
     (display-smooth-edges sm-boolean)
     (visible-curves iw-tarraycurvep))
  :returning iw-status)


;;
;; misc tests
;;

(uffi:def-function ("my_test_properties" brep-test-properties) ((brep iw-brep) (tolerance :double)) :returning iw-status)




