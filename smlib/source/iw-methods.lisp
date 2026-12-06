;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

(defparameter *booleans-to-delete* nil)
(defparameter *breps-to-delete* nil)
(defparameter *points3d-to-delete* nil)


(defconstant iw-ok 1000)

;; *smlib-lock*, the kernel lock, lives in parameters.lisp (2026-09-23).
(defparameter *smlib-dlock* (bt:make-lock "smlib finalizer lock"))

;;
;; A native array made for one kernel call (2026-12-05).
;;
;; The make-tarray... functions answer an array the kernel library
;; allocated, and nothing gives it back but the matching delete-tarray...
;; function.  An array that only carries arguments to a call, or holds a
;; call's results until they are read into a list, is made with this macro,
;; so that it goes back on the way out, by an error too.  What is deleted is
;; the array: the curves, faces and the like that its elements point to are
;; not touched.  It is not for an array the kernel is handed to keep.
;;
;; Some kernel calls take over what the elements point to: the linear sweep
;; keeps the curves it is handed in the new edges, and the composite curve
;; deletes the curves it joins.  That is between the caller and the call,
;; whatever becomes of the array: such a call is handed copies nothing else
;; frees, made with (copy-new :finalize? nil).
;;
(defmacro with-native-array ((variable make delete) &body body)
  "Runs BODY with VARIABLE bound to the native array the form MAKE answers,
and calls the function named DELETE on that array when BODY is left, however
it is left."
  `(let ((,variable ,make))
     (unwind-protect (progn ,@body)
       (,delete ,variable))))

(defmacro with-native-object ((variable make delete) &body body)
  "As with-native-array, for any other native object made for one call and
not kept by it: a copy of a brep the kernel works on and leaves, a point."
  `(with-native-array (,variable ,make ,delete) ,@body))

;;
;; The natural parameter domain of a surface comes from the kernel library
;; as a 2D extent allocated for its caller.  The calls that take one read it
;; and keep nothing of it, so it goes back as soon as the call is done.
;; Until 2026-12-05 six functions here asked for one and none gave it back:
;; one extent for every face trimmed, curve dropped or projected, area
;; computed, and plane section or silhouette made of a surface.
;;
(defmacro with-natural-uv-domain ((variable surface) &body body)
  "Runs BODY with VARIABLE bound to a native 2D extent holding the natural
parameter domain of the native surface SURFACE, and deletes that extent when
BODY is left, however it is left."
  `(let ((,variable (iw-surface-get-natural-uv-domain ,surface)))
     (unwind-protect (progn ,@body)
       (delete-iwextent2d ,variable))))

;;
;; Curves the kernel makes for its caller and puts in a native array: the
;; sections of a brep or a surface by a plane, the intersections of two
;; breps, the silhouettes and the boundary curves of a face.  The array is
;; only the carrier and is deleted once it is read; each curve is deleted
;; by a finalizer on the pointer that is answered, when nothing holds that
;; pointer any more.
;;
(defun own-native-curves (curves)
  "The native curves in the list CURVES, each a tagged pointer with a
finalizer that deletes the curve: for curves that are the caller's to
delete and that nothing else deletes."
  (mapcar #'(lambda (curve)
              (let ((curve (tag-pointer curve 'iw-curve)))
                (finalize curve #'(lambda (obj) (delete-iwcurve obj)))
                curve))
          curves))

;;
;; A sewn solid that comes out inside out (2026-12-04).
;;
;; Sewing leaves a closed solid with two regions: its material and the
;; infinite region, everything outside.  Which of the two is the infinite
;; one is the kernel's to find, and for some solids it finds the wrong one:
;; a thin ring of elliptic section about certain oblique axes is the known
;; case (regression/surf/source/smlib-sewn-orientation.lisp), the same ring
;; about a nearby axis or about a coordinate axis being right.  The solid is
;; then inside out -- its volume the right size and negative, a box minus it
;; the ring itself, the half of it a half-space keeps the whole half-space --
;; and nothing says so.
;;
;; So after a sew that succeeds, a brep with exactly two regions is asked
;; for its volume, loosely, for the sign; when it is negative the two
;; regions change places.  Flipping the faces does not do it: they are
;; consistent with one another already, and it is the choice of region that
;; is wrong.  A brep with one region (an open sheet) or more than two (a
;; solid with a cavity, several solids) is left as the kernel made it, and
;; so is one whose volume the kernel will not compute.
;;
;; The kernel's own validity check finds the infinite region by the same
;; means the sew does, so it calls a solid corrected here one whose
;; infinite region is incorrect, and the uncorrected one valid.
;;
(defun reset-infinite-region-present? ()
  "True when the kernel's library has the entry that makes another region
the infinite one.  A library built before the entry was added has not."
  #+allegro (not (null (ignore-errors (ff:get-entry-point "IwBrep_ResetInfiniteRegion"))))
  #+(or lispworks cmu) nil
  #-(or allegro lispworks cmu)
  (not (null (ignore-errors (cffi:foreign-symbol-pointer "IwBrep_ResetInfiniteRegion")))))

(defun native-brep-volume-sign (brep)
  "-1, 0 or 1: the sign of the volume of BREP, a native brep, computed to
*inside-out-check-accuracy*; nil when the kernel does not compute it."
  (uffi:with-foreign-objects ((area :double) (volume :double) (mass :double))
    (let* ((moments (make-tarraypoint3d
                     (make-list 8 :initial-element (iw-make-point3d 0.0 0.0 0.0))))
           (status (iwbrep-compute-precise-properties
                    brep (to-double-float *inside-out-check-accuracy*) area volume mass moments))
           (value (uffi:deref-pointer volume :double)))
      (delete-tarraypoint3d moments)
      (and (eql status iw-ok) (realp value) (round (signum value))))))

(defvar *inside-out-uncorrected-warned?* nil)

(defun correct-inside-out-brep (brep)
  "BREP, a native brep just sewn, turned right side out when it is one
closed solid with a negative volume.  True when it was turned.  Called with
the kernel lock held."
  (when *correct-inside-out-solids?*
    (let* ((array (make-tarrayregionp))
           (regions (progn (iw-brep-get-regions brep array) (extract-tarrayregionp array))))
      (delete-tarrayregionp array)
      (when (and (= (length regions) 2) (eql (native-brep-volume-sign brep) -1))
        (let* ((infinite (iwbrep-getinfiniteregion brep))
               (other (find-if-not #'(lambda (region) (same-native-pointer? region infinite))
                                   regions)))
          (cond ((not (reset-infinite-region-present?))
                 (unless *inside-out-uncorrected-warned?*
                   (setq *inside-out-uncorrected-warned?* t)
                   (warn "A sewn solid has a negative volume: the kernel took its inside for ~
                          its outside.  This kernel library cannot correct that; one built ~
                          from the current smlib/kernel can.  (Said once.)"))
                 nil)
                ((and other (= (count-if #'(lambda (region) (same-native-pointer? region infinite))
                                         regions)
                               1))
                 (let ((status (%iwbrep-reset-infinite-region brep other)))
                   (cond ((and (eql status iw-ok) (eql (native-brep-volume-sign brep) 1)) t)
                         (t (warn "A sewn solid has a negative volume and could not be ~
                                   turned right side out (status ~a)." status)
                            nil))))))))))

;;
;; IwBrep_SewAndOrient is the one kernel entry gendl calls as a bare
;; function rather than through a geometry-kernel method (step-reader,
;; iges-reader, sewn-solid and brep-from-surface call it from a slot),
;; so the :around lock that serialize-kernel-access installs never
;; covered it.  The finalizer thread freeing the previous reader's C++
;; objects under the lock while a request thread sewed the next brep
;; outside it corrupted the malloc heap -- "double free or corruption
;; (!prev)" in the STEP round trip under SMP, one run in three.  The
;; raw entry is %iwbrep-sew-and-orient
;; (iw-calls.lisp); this is the one callers get.
;;
(defun iwbrep-sew-and-orient (brep)
  (with-smlib-lock
    (let ((status (%iwbrep-sew-and-orient brep)))
      (when (eql status iw-ok) (correct-inside-out-brep brep))
      status)))

(defun iwbrep-sew-and-orient-with-tolerance (brep tolerance)
  (with-smlib-lock
    (let ((status (%iwbrep-sew-and-orient-with-tolerance brep tolerance)))
      (when (eql status iw-ok) (correct-inside-out-brep brep))
      status)))


(defparameter *suppress-gc-hooks?* nil)

(defmacro with-smlib-status (&body body)
  (let ((status (gensym)))
    `(let ((,status ,@body))
       (unless (= ,status iw-ok)
         (error "~s failed with code ~a~%" ',body ,status)))))

;;
;; FLAG make generic function for validate
;;
(defmethod validate-brep (native-brep)
  (let ((validation-result (brep-assert-valid *smlib-geometry-kernel* native-brep)))
    (unless validation-result
      (error "Brep failed validation test."))))

;;IwOrientationType UNKNOWN 0, SAME 1, OPPOSITE 2

;;Note: all finalizations must be scheduled on foreign-pointers, not foreign addresses (Allegro)


;;IwAObject
(defun get-attributes (object)
  (let ((attributes (make-tarrayattributep)))
    (iwaobject-getattributes object attributes)
    (let ((result (tag-pointer attributes 'tarrayattributep)))
      (finalize result #'(lambda(result)
                           (when *debug?* (format t "Deleting tarrayattributep ~a.~%" result))
                           (delete-tarrayattributep result)))
      result)))

(defmethod get-color ((geometry-kernel geometry-kernel) object)
  
  (let* ((attribute (iwaobject-findattribute 
                     (etypecase object 
                       (brep  (the-object object %native-brep%))
                       (trimmed-surface (the-object object %native-brep%))
                       (surface (kernel-native-surface-iw geometry-kernel object))
                       (edge (the-object object %native-edge%))
                       (curve (kernel-native-curve-iw geometry-kernel object)))
                     (attribute-type :iw-ai-color)))
         (color-vector (when (not (null-pointer-p attribute)) (iwvector3dattribute-getvalue attribute))))
    (when color-vector
      (prog1 (let ((vector (iw-point3d-to-gdl color-vector)))
               (map 'vector #'(lambda(value) (to-single-float value)) vector))
        (delete-iwpoint3d color-vector)))))


(defmethod set-long ((geometry-kernel geometry-kernel) object value)
  (let ((native (etypecase object 
                  (brep  (the-object object %native-brep%))
                  (trimmed-surface (the-object object %native-brep%))
                  (surface (kernel-native-surface-iw geometry-kernel object))
                  (edge (the-object object %native-edge%))
                  (curve (kernel-native-curve-iw geometry-kernel object)))))
    (iwaobject-addlong native (iw-context geometry-kernel) value)))


(defmethod get-long ((geometry-kernel geometry-kernel) object)
  (let ((attribute (iwaobject-findattribute  
                    (typecase object 
                      (brep  (the-object object %native-brep%))
                      (trimmed-surface (the-object object %native-brep%))
                      (surface (kernel-native-surface-iw geometry-kernel object))
                      (edge (the-object object %native-edge%))
                      (curve (kernel-native-curve-iw geometry-kernel object))
                      (otherwise (glisp::e-foreign-pointer object)))
                     (attribute-type :iw-ai-user-1))))
    (when (not (null-pointer-p attribute)) (iwlongattribute-getvalue attribute))))

(defmethod set-color ((geometry-kernel geometry-kernel) object)
  (let* ((native (etypecase object 
                   (brep  (the-object object %native-brep%))
                   (trimmed-surface (the-object object %native-brep%))
                   (surface (kernel-native-surface-iw geometry-kernel object))
                   (edge (the-object object %native-edge%))
                   (curve (kernel-native-curve-iw geometry-kernel object))))
         (attribute 
          (iwaobject-findattribute native 
                                   (attribute-type :iw-ai-color)))
         (color-vector 
          (when (not (null-pointer-p attribute)) 
            (iwvector3dattribute-getvalue attribute)))
         (color-vector 
          (when color-vector 
            (prog1 (iw-point3d-to-gdl color-vector)
              (delete-iwpoint3d color-vector)))))
    (let ((current-color 
           (let ((color (lookup-color (the-object object color-decimal))))
             (make-vector (get-x color) (get-y color) (get-z color))))
          need-new?)
      (when (and current-color color-vector (not (equalp color-vector current-color)))
        (when *debug?* (format t "removing old color...~%"))
        (iwaobject-removeattribute native attribute) (setq need-new? t))
      (when (and current-color (or need-new? (not color-vector)))
        (when *debug?* (format t "setting new color...~%"))
        (iwaobject-addcolor native (iw-context geometry-kernel)
                            (get-x current-color)
                            (get-y current-color)
                            (get-z current-color))))))

;; Levels (layers) are attributes that file translators set on what they
;; read and look for on what they write.  This system has no translator, so
;; an object here carries no level and setting one does nothing; a layer
;; that adds a translator replaces these two methods.
(defmethod get-levels ((geometry-kernel geometry-kernel) object)
  (declare (ignore object))
  nil)


(defmethod set-level ((geometry-kernel geometry-kernel) object)
  (declare (ignore object))
  nil)


;;;IwContext
(defun make-iw-context ()
  (progn ;;bt:with-lock-held (*smlib-lock*)
    (let ((context (new-iwcontext)))
      (when (null-pointer-p context)
	(error "IwContext allocation failed"))
      (let ((result (tag-pointer context 'iw-context)))
	(finalize result #'(lambda(res)
			     (when *debug?* (format t "Deleting context ~a.~%" res))
			     (delete-iwcontext res)))
	result))))

;; This kernel writes files: its own format here, and IGES and STEP where a
;; translator layer is loaded on top.  surf's writers choose the kernel
;; that writes a file by this (surf/source/kernel-natives.lisp).
(pushnew 'geometry-kernel *file-writing-kernel-classes*)

(defmethod make-geometry-kernel
    ((type (eql :smlib))
     &key (lib-path (library-path)) (in-memory t) (host nil) (login nil) (password nil))
  "Load the kernel's library from LIB-PATH (default: where library-path finds
it) and make a kernel on it the global geometry kernel.  The kernel holds a
native context that lives only as long as the process does: an image saved
with a kernel in it makes a new one at startup (initialize does)."
  (declare (ignore in-memory host login password))
  (unless (and lib-path (probe-file lib-path))
    (error "The geometry kernel's library (~a) was not found~@[ at ~a~].~%~
            Build it with smlib/kernel/Makefile, then name the file with :lib-path, ~
            smlib::*library-path* or the environment variable GENDL_SMLIB_LIBRARY, ~
            or put it in geom-kernel/SMLib~a/ under the Gendl home directory."
           (glisp:smlib-name) lib-path *release*))
  (unless (glisp:unload-if-loaded (glisp:smlib-name) lib-path)
    (uffi:load-foreign-library lib-path :force-load t))
  (setq *geometry-kernel*
        (setq *smlib-geometry-kernel*
              (make-instance 'geometry-kernel :iw-context (make-iw-context)))))




;;IwExtent1d
(defun iw-make-extent1d (min max)
  (let ((extent (new-iwextent1d min max)))
    (when (null-pointer-p extent)
      (error "IwExtent1d allocation failed"))
    (let ((result (tag-pointer extent 'iw-extent1d)))
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting extent1d ~a.~%" res))
                           (delete-iwextent1d res)))
      result)))


;;IwPoint2d
(defun iw-make-point2d (x y)
  (let ((point (new-iwpoint2d x y)))
    (when (null-pointer-p point)
      (error "IwPoint2d allocation failed"))
    (let ((result (tag-pointer point 'iw-point2d)))
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting point2d ~a.~%" res))
                           (delete-iwpoint2d res)))
      result)))
    

(defun iw-point2d-x (p)
  (iwpoint2d-index p 0))

(defun iw-point2d-y (p)
  (iwpoint2d-index p 1))

(defun iw-point2d-to-gdl (p)
  (make-vector (iw-point2d-x p) (iw-point2d-y p)))

;;IwPoint3d
(defun iw-make-point3d (x y z)
  (let ((point (new-iwpoint3d x y z)))
    (when (null-pointer-p point)
      (error "IwPoint3d allocation failed"))
    (let ((result (tag-pointer point 'iw-point3d)))

      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting point3d ~a.~%" res))
                           (delete-iwpoint3d res)))
       result)))

(defun iw-point3d-x (p)
  (iwpoint3d-index p 0))

(defun iw-point3d-y (p)
  (iwpoint3d-index p 1))

(defun iw-point3d-z (p)
  (iwpoint3d-index p 2))


(defun iw-point3d-to-gdl (p)
  (make-vector (iw-point3d-x p) (iw-point3d-y p) (iw-point3d-z p)))


;;IwExtent2d
(defun iw-make-extent2d (min max)
  (let ((extent (new-iwextent2d min max)))
    (when (null-pointer-p extent)
      (error "IwExtent2d allocation failed"))
    (let ((result (tag-pointer extent 'iw-extent2d)))
      ;; the finalizer is handed the pointer to free.  Until 2026-12-05 it
      ;; freed RESULT instead, so held it, and what a finalizer holds is
      ;; never garbage: the extent was never freed.
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting extent2d ~a.~%" res))
                           (delete-iwextent2d res)))
      result)))

;;IwExtent3d
(defun iw-make-extent3d (min max)
  (let ((extent (new-iwextent3d min max)))
    (when (null-pointer-p extent)
      (error "IwExtent3d allocation failed"))
    (let ((result (tag-pointer extent 'iw-extent3d)))
      ;; as for the 2D extent above: one extent leaked for every tight
      ;; bounding box computed
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting extent3d ~a.~%" res))
                           (delete-iwextent3d res)))
      result)))


(defun iw-extent3d-get-min (extent)
  (iw-extent3d_getMin extent))

(defun iw-extent3d-get-max (extent)
  (iw-extent3d_getMax extent))



(defmethod make-degenerate-curve ((geometry-kernel geometry-kernel) &key degree point)
  
  ;; The cell the new curve's address is written to goes back when this
  ;; returns; from allocate-foreign-object, until 2026-12-05, it never did.
  (let ((point (iw-make-point3d (get-x point) (get-y point) (get-z point))))
   (uffi:with-foreign-object (bspline '(* iw-bsplinecurve))

    (setf (uffi:deref-pointer bspline '(* iw-bsplinecurve))
      (uffi:make-null-pointer 'iw-bsplinecurve))


    (let ((status (iwbsplinecurve-createdegeneratecurve (iw-context geometry-kernel)
							degree point bspline)))

      (when (not (= status iw-ok))
        (error "iwbsplinecurve-createdegeneratecurve: Status Not OK~%"))

      ;;(delete-iwpoint3d point)

      (let ((bspline (tag-pointer (uffi:deref-pointer bspline '(* iw-bsplinecurve))
                                  'iw-bsplinecurve)))

        (finalize bspline #'(lambda(obj) (delete-iwbsplinecurve obj)))

        bspline)))))


;;
;; 0 - uniform
;; 1 - chordlength
;; 2 - centripetal
;;
(defmethod make-cardinal-spline ((geometry-kernel geometry-kernel)
                                     &key control-points tension-params periodic? (parameterization :uniform))
  ;;
  ;; The two arrays carry the points and the tensions to the one call and
  ;; go back on the way out, by an error too; so does the cell the new
  ;; curve's address is written to.  Until 2026-12-05 the arrays went back
  ;; only when the call succeeded, the array of doubles through the deleter
  ;; of an array of longs, and the cell never.
  ;;
  (let ((periodic? (if periodic? 1 0))
        (tension-params (or tension-params (make-list (length control-points) :initial-element 0.0))))

    (unless (and (every #'numberp tension-params) (= (length tension-params) (length control-points)))
      (error "Tension-params must be all numbers and same length as control-points.~%"))

    (with-native-array (points (make-tarraypoint3d (mapcar #'(lambda(point)
                                                               (iw-make-point3d (get-x point)
                                                                                (get-y point)
                                                                                (get-z point)))
                                                           control-points))
                               delete-tarraypoint3d)
      (with-native-array (tensions (make-tarraydouble (mapcar #'to-double-float tension-params))
                                   delete-tarraydouble)
        (uffi:with-foreign-object (bspline '(* iw-bsplinecurve))
          (setf (uffi:deref-pointer bspline '(* iw-bsplinecurve)) (uffi:make-null-pointer 'iw-bsplinecurve))
          (let ((status (iwbsplinecurve-createcardinalspline
                         (iw-context geometry-kernel)
                         points (tag-pointer tensions 'tarraydouble) periodic? bspline
                         (ecase parameterization (:uniform 0) ((:chord-length :chordal) 1) (:centripetal 2)))))

            (when (not (= status iw-ok)) (error "iwbsplinecurve-createcardinalspline: Status Not OK~%"))
            (let ((bspline (tag-pointer (uffi:deref-pointer bspline '(* iw-bsplinecurve)) 'iw-bsplinecurve)))
              (finalize bspline #'(lambda(obj) (delete-iwbsplinecurve obj))) bspline)))))))



(defmethod make-b-spline-curve* ((geometry-kernel geometry-kernel) curve &key (schedule-finalization? t))
  (let ((bspline (uffi:with-cast-pointer (curv curve 'nurbs-curve)
                   (new-iwbsplinecurve (iw-context geometry-kernel) 
                                       3
                                       curv))))
    (when (null-pointer-p bspline)
      (error "IwBSplineCurve allocation failed"))
    (let ((result (tag-pointer bspline 'iw-bsplinecurve)))
      (when schedule-finalization?
        (finalize result #'(lambda(res) 
                             (when *debug?* (format t "deleting curve ~a.~%" res))
                             (delete-iwbsplinecurve res))))
      result)))
    
(defmethod make-b-spline-curve*-2d ((geometry-kernel geometry-kernel) curve) ;;XXX Hack
  (let ((status (iwbsplinecurve-convertto2d curve)))
    (when (/= status iw-ok)
      (error "iw-curve-b-spline-curve*-2d: IwStatus not OK"))
    curve))

(defun iw-bsplinecurve-getcontrolpolygon (curve)
  (let ((result-points (make-tarraypoint3d nil))
        (result-weights (make-tarraydouble nil)))
    (let ((status (iwbsplinecurve-getcontrolpolygon curve result-points result-weights)))
      (when (/= status iw-ok)
        (error "iw-bsplinecurve-getcontrolpolygon: IwStatus not OK"))
      (let ((weights (extract-tarraydouble result-weights))
            (points (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d result-points))))
        (delete-tarraypoint3d result-points)
        (delete-tarraydouble result-weights)
        (let ((weights (or weights (make-list (length points) :initial-element 1.0))))
          (let ((points (mapcar #'(lambda (pt wt) (make-vector (* (aref pt 0) wt) 
							       (* (aref pt 1) wt) (* (aref pt 2) wt))) points weights)))
            (values points weights)))))))

      
(defun iw-bsplinecurve-getknots (curve)
  (let ((result-knots (make-tarraydouble nil))
        (result-multiplicities (make-tarrayulong nil)))
    (let ((status (iwbsplinecurve-getknots curve result-knots result-multiplicities)))
      (when (/= status iw-ok)
        (error "iw-bsplinecurve-getcontrolpolygon: IwStatus not OK"))
      (let ((knots (extract-tarraydouble result-knots))
            (multiplicities (extract-tarrayulong result-multiplicities)))
        (delete-tarraydouble result-knots)
        (delete-tarrayulong result-multiplicities)
        (values knots multiplicities)))))

(defun iw-bsplinecurve-getdegree (curve)
  (iwbsplinecurve-getdegree curve))

(defmethod get-b-spline-curve*-data ((geometry-kernel geometry-kernel) curve)
  (multiple-value-bind (points weights)
      (iw-bsplinecurve-getcontrolpolygon curve)
    (multiple-value-bind (knots multiplicities)
        (iw-bsplinecurve-getknots curve)
      (let ((degree (iw-bsplinecurve-getdegree curve)))
        (let ((knot-result (mapcan #'(lambda (knot mult) (make-list mult :initial-element knot)) knots multiplicities)))
          (values points weights knot-result degree))))))

(defun iw-curve-length (curve min max accuracy)
  (let ((extent (iw-make-extent1d min max)))
    (uffi:with-foreign-object (ret :double)
      (let ((status (iwcurve-length curve extent accuracy ret)))
        (when (/= status iw-ok)
          (error "iw-curve-length: IwStatus not OK"))
        (uffi:deref-pointer ret :double)))))


(defmethod get-nurbs-from-curve ((geometry-kernel geometry-kernel) iw-curve)
  (handler-case
      (progn
	(assert (not (null-pointer-p iw-curve)))
	(iw-curve-get-nurbs-pointer iw-curve))
    (error (e)
      (declare (ignore e))
      (warn "null pointer passed to smlib::get-nurbs-from-curve.~%")
      nil)))

;;
;; iwsolutionarray
;;

(defun iw-make-solutions-array (context size)
  
  (let ((solutions (tag-pointer (new-iwsolutionarray context size) 'iw-solution-array)))
    (finalize solutions #'(lambda(obj)
                            (when *iw-debug?*
                              (format t "~%~% deleting iw-solution-array ~%~%"))
                            (iwsolutionarray-finalize obj)
			    ))
    solutions))

;;
;; iwcurve
;;

;;
;; FLAG -- recently changed this to with-foreign-object
;;
(defmethod iw-copy-curve ((geometry-kernel geometry-kernel) iw-curve &key finalize?)
  (uffi:with-foreign-object (new-curve '(* iw-curve))
    (let ((status (iwcurve-copy iw-curve (iw-context geometry-kernel)  new-curve)))
      (when (/= status iw-ok)
        (error "iw-curve-copy: IwStatus not OK"))
      (let ((new-curve (tag-pointer (uffi:deref-pointer new-curve '(* iw-curve))
                                    'iw-curve)))
        
        (when finalize?
          (finalize new-curve #'(lambda(obj) 
                                  (when *iw-debug?*
                                    (format t "~%~% deleting curve copy ~%~%"))
                                  (delete-iwcurve obj))))
        
        new-curve))))


(defmethod iw-copy-surface (iw-surface)
  ;; the cell goes back when this returns (never, until 2026-12-05)
  (uffi:with-foreign-object (new-surface '(* iw-surface))
    (let ((status (iwsurface-copy iw-surface (iw-context *smlib-geometry-kernel*)  new-surface)))
      (when (/= status iw-ok)
        (error "iw-surface-copy: IwStatus not OK"))
      (let ((new-surface (tag-pointer (uffi:deref-pointer new-surface '(* iw-surface))
                                      'iw-surface)))
        
        ;;(finalize new-surface #'(lambda(obj) (delete-iwsurface obj)))
        
        new-surface))))

(defmethod iw-trim-curve ((geometry-kernel geometry-kernel) iw-curve u1 u2)
  (let ((extent1d (iw-make-extent1d (to-double-float u1) (to-double-float u2))))
    (let ((status (iwcurve-trim iw-curve extent1d)))
      (when (/= status iw-ok)
        (error "iwcurve-trim: IwStatus not OK"))
      ;;(delete-iwextent1d extent1d)
      iw-curve)))





(defmethod curve-on-plane? ((geometry-kernel geometry-kernel) curve plane-point plane-normal &key distance-tolerance)
  (uffi:with-foreign-objects ((result 'sm-boolean) (max-distance-from-plane :double))
    (let ((plane-point (iw-make-point3d (get-x plane-point) (get-y plane-point) (get-z plane-point)))
          (plane-normal (iw-make-point3d (get-x plane-normal) (get-y plane-normal) (get-z plane-normal))))
      (let ((status (iwcurve-on-plane? (kernel-native-curve-iw geometry-kernel curve) plane-point plane-normal 
				       (to-double-float distance-tolerance) result max-distance-from-plane)))
        (when (/= status iw-ok) (error "iwcurve-on-plane?: IwStatus not OK"))
        (let ((result (uffi:deref-pointer result 'sm-boolean)) (max-distance-from-plane 
							       (uffi:deref-pointer max-distance-from-plane :double)))
          ;; the kernel's answer is a number, 0 for a curve that is not on
          ;; the plane.  Until 2026-12-05 it was asked whether it was a null
          ;; pointer, which on the CFFI Lisps no number is, so that every
          ;; curve was answered to be on every plane.
          (values (not (zerop result)) max-distance-from-plane))))))

(defmethod get-curve-dropped-point ((geometry-kernel geometry-kernel) curve point &key distance-tolerance)
  (uffi:with-foreign-objects ((dropped-parameter :double) (success 'sm-boolean) (distance-to-curve :double))
    (let ((point3d (iw-make-point3d (get-x point) (get-y point) (get-z point))))
      (let ((status (iwcurve-get-dropped-point (kernel-native-curve-iw geometry-kernel curve) point3d 
					       (to-double-float distance-tolerance)
                                               dropped-parameter success distance-to-curve)))
        (when (/= status iw-ok) (error "get-curve-dropped-point: IwStatus not OK")))
      (let ((success (uffi:deref-pointer success 'sm-boolean))
            (dropped-parameter (uffi:deref-pointer dropped-parameter :double))
            (distance-to-curve (uffi:deref-pointer distance-to-curve :double)))
        (when (not (zerop success)) (values dropped-parameter distance-to-curve))))))


(defmethod global-curve-solve ((geometry-kernel geometry-kernel) 
                               curve &key other-curve operation-type 
                                          (distance-tolerance *3d-tolerance-default*))
  (let ((curve (kernel-native-curve-iw geometry-kernel curve))
        (other-curve (kernel-native-curve-iw geometry-kernel other-curve))
        (operation-type (symbol-value (glisp:intern (make-keyword 
                                               (string-append "iw-solver-operation-type#iw-so-" 
                                                              (string operation-type))) :smlib)))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    
    (let ((status (iwcurve-global-curve-solve curve other-curve operation-type distance-tolerance solutions)))
      (when (/= status iw-ok) (error "iwcurve-global-curve-solve: IwStatus not OK"))
      (extract-iw-solution-value-array solutions :number-of-objects 2))))



(defmethod global-curve-point-solve ((geometry-kernel geometry-kernel) curve 
                                     &key point operation-type 
                                          (distance-tolerance 10000.0))
  (let ((curve (kernel-native-curve-iw geometry-kernel curve))
        (point (iw-make-point3d (get-x point) (get-y point) (get-z point)))
        (operation-type (symbol-value (glisp:intern (make-keyword (string-append "iw-solver-operation-type#iw-so-" 
										 (string operation-type))) :smlib)))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (let ((status (iwcurve-global-curve-point-solve curve point operation-type 
                                                    (to-double-float distance-tolerance)
                                                    solutions)))
      (when (/= status iw-ok) (error "iwcurve-global-curve-solve: IwStatus not OK"))
      (extract-iw-solution-value-array solutions :number-of-objects 1))))




(defmethod get-offset-point-along ((geometry-kernel geometry-kernel) curve parameter distance)
  (let ((gdl-curve curve)
        (curve (kernel-native-curve-iw geometry-kernel curve))
        (parameter (to-double-float parameter))
        (distance (to-double-float distance)))
    (uffi:with-foreign-object (end-parameter :double)
      (let ((status (iwcurve-find-end-parameter-by-length curve parameter distance end-parameter)))
        (when (/= status iw-ok) (error "iwcurve-find-end-parameter-by-length: IwStatus not OK")))
      (let ((result (uffi:deref-pointer end-parameter :double))
            (u-max (the-object gdl-curve u-max)))
        ;;
        ;; The kernel silently pins the result to u-max when distance
        ;; exceeds the remaining length; warn about that, as curve's
        ;; point function does for an out-of-range parameter. The 1%
        ;; slack matches total-length's default relative tolerance, so
        ;; passing (the total-length) as the distance does not warn.
        ;;
        (when (>= result u-max)
          (let ((remaining (get-curve-total-length geometry-kernel gdl-curve parameter u-max
                                                   *3d-tolerance-default* :absolute)))
            (when (> (- distance remaining) (max *3d-tolerance-default* (* 0.01 remaining)))
              (warn "~&Asked for point at distance ~a from parameter ~a, but the curve length from there
to u-max is only ~a, pinning to the u-max value.~%" distance parameter remaining))))
        result))))

(defmethod get-curve-curve-intersection-point ((geometry-kernel geometry-kernel) curve other-curve 
                                               &key (distance-tolerance *3d-tolerance-default*))
  (let* ((solutions (iw-make-solutions-array (iw-context geometry-kernel) 10))
         
         (status (iwcurve-global-curve-intersect  (kernel-native-curve-iw geometry-kernel curve) 
                                                  (kernel-native-curve-iw geometry-kernel other-curve) distance-tolerance solutions)))
    (when (/= status iw-ok) (error "iw-curve-global-property-analysis: IwStatus not OK"))
    (extract-iw-solution-value-array solutions :include-ends? t :number-of-objects 2)))

      

(defmethod get-curve-minimum-radius ((geometry-kernel geometry-kernel) curve)
  (iw-curve-global-property-analysis geometry-kernel curve
                                     :property iw-curve-property-type#iw-cp-minimize-radius-of-curvature))



(defmethod get-curve-plane-intersection-point ((geometry-kernel geometry-kernel) curve plane-point plane-normal)
  (let ((plane-d-value (- (dot-vectors plane-point plane-normal))))
    (iw-curve-global-property-analysis geometry-kernel curve 
                                       :property iw-curve-property-type#iw-cp-plane-intersection
                                       :property-vectors (list plane-normal)
                                       :property-value plane-d-value)))



(defmethod iw-curve-global-property-analysis ((geometry-kernel geometry-kernel) curve 
                                              &key (extent (iw-make-extent1d (the-object curve u1)
                                                                             (the-object curve u2)))
                                                   property
                                                   (property-value 0.0)
                                                   (property-vectors (list (make-vector 1 0 0)))
                                                   ;; FLAG -- make parameter for this tolerance
                                                   (distance-tolerance *3d-tolerance-default*))
  ;;
  ;; FLAG -- why is this necessary?
  ;;
  ;;
  ;; FLAG -- finalize everything
  ;;
  ;;(the-object curve total-length)
  
  (uffi:with-foreign-object (property-valuep :double)
    (setf (uffi:deref-pointer property-valuep :double) (to-double-float property-value))
    (let ((vector-1 (iw-make-point3d (get-x (first property-vectors))
                                     (get-y (first property-vectors))
                                     (get-z (first property-vectors))))
          (native-curve-iw (kernel-native-curve-iw geometry-kernel curve))
          (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
      (let ((status (iwcurve-global-property-analysis native-curve-iw extent property property-valuep 
						      vector-1 distance-tolerance solutions)))
        (when (/= status iw-ok)
          (error "iw-curve-global-property-analysis: IwStatus not OK"))
        (extract-iw-solution-value-array solutions)))))



;;
;; FLAG -- take care of deletion of the arrays and pointers made here
;;
;;
;; FLAG -- can probably be uffi:with-foreign-object
;;
#+nil
(defmethod build-composites-from-curves ((geometry-kernel geometry-kernel) 
                                         curves &key (same-point-tolerance 0.01)
                                                     (distance-to-create-line 0.1))
  (let ((curve-array (make-tarraybsplinecurvep 
                      (mapcar #'(lambda(iw-curve)
                                  (iw-copy-curve geometry-kernel iw-curve))
                              (mapsend curves :native-curve-iw))))
        (composite-array (make-tarraycompositecurvep)))
    
    (call-build-composites-from-curves 
     (iw-context geometry-kernel) curve-array
     (to-double-float same-point-tolerance)
     (to-double-float distance-to-create-line) composite-array)
    
    (dolist (composite (extract-tarraycompositecurvep composite-array))
      (delete-iwcompositecurve composite))
            
    (delete-tarraycompositecurvep composite-array)
    
    #+nil
    (dolist (curve (extract-tarraybsplinecurvep curve-array))
      (delete-iwbsplinecurve curve))


    (delete-tarraybsplinecurvep curve-array)
      
    nil))

(defmethod build-composites-from-curves ((geometry-kernel geometry-kernel) 
                                         curves &key (same-point-tolerance 0.01)
                                                     (distance-to-create-line 0.1))
  (let ((curve-array (make-tarraybsplinecurvep 
                      (mapcar #'(lambda(iw-curve)
                                  (iw-copy-curve geometry-kernel iw-curve))
                              (mapsend curves :native-curve-iw))))
        (composite-array (make-tarraycompositecurvep)))
    

    (call-build-composites-from-curves (iw-context geometry-kernel) curve-array
                                       (to-double-float same-point-tolerance)
                                       (to-double-float distance-to-create-line) composite-array)
    
    (let ((result
           (let ((composites (extract-tarraycompositecurvep composite-array)))
             (mapcar #'(lambda(composite)
                         (uffi:with-foreign-object (nurb 'iw-bsplinecurve)
                           (make-composite-nurb composite (iw-context geometry-kernel) nurb)
                           (let ((curve 
                                  (tag-pointer (uffi:deref-pointer nurb 'iw-bsplinecurve)
                                               'iw-bsplinecurvep)))
                             (finalize curve #'(lambda(curve)
                                                 (delete-iwbsplinecurve curve)))
                             curve)))
                     composites))))
      
      (dolist (composite (extract-tarraycompositecurvep composite-array))
        (delete-iwcompositecurve composite))
      
      (delete-tarraycompositecurvep composite-array)
      
      (delete-tarraybsplinecurvep curve-array)
      
      result)))



(defmethod build-composite-curve ((geometry-kernel geometry-kernel) curves)
  ;; The kernel makes one new curve of the curves the array names and
  ;; DELETES those curves before it returns (the composite it builds of
  ;; them owns its segments, and is destroyed inside the call).  So CURVES
  ;; are objects whose native curves nothing else frees, copies made with
  ;; (copy-new :finalize? nil); one with a finalizer of its own would be
  ;; freed twice.  The array is not kept, and goes back here.
  (with-native-array (curve-array (make-tarraycompositecurvep (mapsend curves :native-curve-iw))
                                  delete-tarraycompositecurvep)

    (new-iwcompositecurve (iw-context geometry-kernel) curve-array)
    
    #+nil
    (uffi:with-foreign-object (nurb '(* iw-bsplinecurve))
      (make-composite-nurb (new-iwcompositecurve (iw-context geometry-kernel) curve-array)
                           (iw-context geometry-kernel) nurb)
      (uffi:deref-pointer nurb 'iw-bsplinecurve))))
    

(defparameter *continuity-types-by-place*
  '(:discontinuous :c0 :g1 :g1r :g1-g2 :c1 :c1-g2 :c1-c2 :cinfinity)
  "The kinds of continuity the surf system's subdivided-curve offers, in its
order.  It asks for one by its place in its own list, counted from 1.")

(defun kernel-continuity-type (continuity-type)
  "The kernel's number, an SmContinuityType, for CONTINUITY-TYPE, which is
the name of one of the kernel's kinds as a keyword (:c0, :g1-g2 or :g1_g2,
:c1-c2-g3 ...) or an integer from 1 to 9: the place of a kind in
*continuity-types-by-place*.

An integer is what subdivided-curve sends, and until 2026-12-05 it was
handed to the kernel as it came.  A place is the kernel's number only up to
5, :g1-g2: asked for :c1, :c1_g2, :c1_c2 or :cinfinity, places 6 to 9, the
kernel was told G1_G2_G3, C1, C1_G2 and C1_G2_G3, where its numbers for the
four are 7, 8, 10 and 13 (usd-brep, inc/SmTypes.h)."
  (let* ((name (if (integerp continuity-type)
                   (or (and (plusp continuity-type)
                            (nth (1- continuity-type) *continuity-types-by-place*))
                       (error "~s is not the place of a kind of continuity: the places are 1 to ~d, of ~s."
                              continuity-type (length *continuity-types-by-place*)
                              *continuity-types-by-place*))
                   continuity-type))
         ;; glisp:upcase, because these names are in lower case in a Lisp
         ;; that keeps case (Allegro CL's modern mode) and in upper case
         ;; in the others
         (symbol (find-symbol (glisp:upcase
                               (string-append "iw-continuity-type#iw-ct-"
                                              (substitute #\- #\_ (string-downcase (string name)))))
                              :smlib)))
    (if (and symbol (boundp symbol))
        (symbol-value symbol)
        (error "~s is not a kind of continuity the kernel has." continuity-type))))

(defmethod curve-subdivide-at-discontinuities ((geometry-kernel geometry-kernel)
                                               &key curve
                                                    continuity-type
                                                    continuity-angle)
  
  ;;
  ;; The array holds the pieces until they are read into a list.  The
  ;; pieces are the caller's; the array goes back here.
  ;;
  (with-native-array (curve-array (make-tarraybsplinecurvep) delete-tarraybsplinecurvep)
    (let ((result
           (iwbsplinecurve-subdivideatdiscontinuity (kernel-native-curve-iw geometry-kernel curve)
                                                    (iw-context geometry-kernel)
                                                    (kernel-continuity-type continuity-type)
                                                    curve-array
                                                    (to-double-float continuity-angle))))
      (unless (= result iw-ok)
        (error "iwbsplinecurve-subdivideatdiscontinuity failed"))
      (extract-tarraybsplinecurvep curve-array))))

;;
;; IwOffsetCurve
;;

(defmethod make-offset-curve ((geometry-kernel geometry-kernel)
                              &key curve plane-normal offset-distance tolerance)
  (let ((context (iw-context geometry-kernel))
        (dimension 3) (interval (iw-make-extent1d (the-object curve u1) (the-object curve u2)))
        ;; the kernel entry reads the normal and keeps nothing of it: it is
        ;; deleted when the call is done.  Until 2026-12-05 it never was.
        (plane-normal (new-iwpoint3d (get-x plane-normal)(get-y plane-normal)(get-z plane-normal)))
        (offset-distance (to-double-float offset-distance))
        (tolerance (to-double-float tolerance)))

    (let ((result 
           (unwind-protect
                (iwoffsetcurve-iwoffsetcurve context dimension (kernel-native-curve-iw geometry-kernel curve)
                                             interval plane-normal offset-distance tolerance)
             (delete-iwpoint3d plane-normal))))
      (when (null-pointer-p result) (error "iwoffsetcurve failed."))
      (setq result (tag-pointer result 'iw-curve))
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting offset curve ~a.~%" res))
                           (delete-iwcurve res)))
      result)))


(defmethod make-approximated-curve ((geometry-kernel geometry-kernel)
                                    &key curve tolerance pinned-parameters
                                         create-analytics? match-parameterization?)

  ;; the kernel entry copies the parameters out of the array
  (with-native-array (break-parameters (make-tarraydouble pinned-parameters) delete-tarraydouble)

    (uffi:with-foreign-objects ((achieved-tolerance :double))
      
      (let ((new-b-spline-curve
             (iwcurve_approximatecurve (iw-context geometry-kernel)
                                       curve
                                       break-parameters
                                       (to-double-float tolerance)
                                       achieved-tolerance
                                       (if create-analytics? 0 1)
                                       (if match-parameterization? 0 1))))

        
        (when (null-pointer-p new-b-spline-curve)
          (error "~%iwcurve_approximatecurve failed.~%~%"))
        
        (let ((result (tag-pointer new-b-spline-curve 'iw-bsplinecurve)))

          (finalize result #'(lambda(res)
			       (when *debug?* (format t "Deleting approximated curve ~a.~%" res))
			       (delete-iwbsplinecurve res)))
	
          (list result (uffi:deref-pointer achieved-tolerance :double)))))))


(defmethod make-degree-elevated-curve ((geometry-kernel geometry-kernel) &key curve target-degree)
  (let* ((elevated (theo curve (copy-new :finalize? nil))) ;; otherwise finalizes automatically by default
	 (iw-status (iwbsplinecurve-createdegreeelevatedcurve (iw-context geometry-kernel)
							      (theo elevated native-curve-iw)
							      target-degree)))

    (when (/= iw-status iw-ok)
      (error "IwBSplineCurve_CreateElevatedDegreeCurve failed"))
    
    (setq elevated (theo elevated native-curve-iw))
    
    (let ((result elevated))
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting elevated degree curve ~a.~%" res))
                           (delete-iwcurve res)))
      result)))


;;IwBSplineSurface
(defmethod make-b-spline-surface* ((geometry-kernel geometry-kernel) surface &key (schedule-finalization? t))
  (let ((bspline ;;(new-iwbsplinesurface *iwcontext* surface 1)
         (uffi:with-cast-pointer (surf surface 'nurbs-surface)
         (new-iwbsplinesurface (iw-context geometry-kernel) surf))
         ))
    (when (null-pointer-p bspline)
      (error "IwBSplineSurface allocation failed"))
    (let ((result (tag-pointer bspline 'iw-bsplinesurface)))
      (when schedule-finalization?
        (finalize result #'(lambda(res)
                             (when *debug?* (format t "Deleting b-spline-surface ~a.~%" res))
                             (delete-iwbsplinesurface* res))))
      result)))
    



(defmethod loft-surface* ((geometry-kernel geometry-kernel) curves 
                          &key synchronized?
                               rail-1 rail-2 
                               (v-degree 3)
                               (tolerance 0.0)
                               rail-1-params
                               rail-1-is-spine?)
  
  ;;
  ;; rail-1-params is accepted and not used: the kernel entry called below
  ;; takes no rail parameters.  Until 2026-12-05 a native array was made of
  ;; them all the same, handed to nothing and never given back.
  ;;
  (declare (ignore rail-2 rail-1-is-spine? rail-1-params))

  (when *debug?*
    (print-variables v-degree tolerance))

  (setq tolerance (to-double-float tolerance))

  (let ((context (iw-context geometry-kernel)))

    ;;
    ;; The kernel reads the section curves from the array and keeps neither
    ;; it nor them: the surface is made of new data.
    ;;
    (with-native-array (curve-array (make-tarraybsplinecurvep
                                     (mapcar #'(lambda(curve)
                                                 (kernel-native-curve-iw geometry-kernel curve))
                                             curves))
                                    delete-tarraybsplinecurvep)
     (let ((result
            (progn

	     (iwsplinesurface_createskinnedsurface context
						   curve-array 
						   (if synchronized? 1 0)
                                                    
                                                    (if rail-1 (kernel-native-curve-iw geometry-kernel rail-1)
                                                        (tagged-pointer-address (uffi:make-null-pointer 'void)))
                                                          
                                                    v-degree
                                                    tolerance 
                                                    )
	     

	     #+nil
             (iwsplinesurface_createskinnedsurface3 context 
                                                    curve-array 
                                                    (if synchronized? 1 0)
                                                    
                                                    (if rail-1 (kernel-native-curve-iw geometry-kernel rail-1)
                                                        (tagged-pointer-address (uffi:make-null-pointer 'void)))

						    (tagged-pointer-address (uffi:make-null-pointer 'void))
						    #+nil
                                                    (if rail-2 (kernel-native-curve-iw geometry-kernel rail-2)
                                                        (tagged-pointer-address (uffi:make-null-pointer 'void)))
                                                          
                                                    v-degree
                                                    tolerance

						    (tagged-pointer-address (uffi:make-null-pointer 'void))
                                                    ;;rail-1-params

						    
                                                    0 ;;(if rail-1-is-spine? 1 0)
						    
                                                    ))))
      
      (when (null-pointer-p result) (error "iwsplinesurface_createskinnedsurface failed"))

      
      (when *finalize-lofted-surfaces?*
        (finalize result #'(lambda(res)
                             (when *debug?* (format t "Deleting b-spline-surface ~a.~%" res))
                             (delete-iwbsplinesurface* res))))
      result))))






      

;;IwBrep

(defun delete-merge-breps-array (array)
  "Deletes the native array of brep copies that merge-breps made for its
kernel call, and first every copy still in it.  The kernel entry empties the
array, so a copy is still in it only when the entry was never reached."
  (dolist (brep (extract-tarraybrepp array))
    (delete-iwbrep* brep))
  (delete-tarraybrepp array))

(defmethod merge-breps ((geometry-kernel geometry-kernel) &key breps operation)
  ;;
  ;; The kernel entry takes over the copies it is handed, whatever it
  ;; answers: on success one of them is the result and it has deleted the
  ;; others; when an operation fails it deletes them all (a kernel library
  ;; built before 2026-12-05 leaves them allocated then).  The array that
  ;; carries them is made for the one call and goes back however the call
  ;; is left, with any copy still in it, which is every copy made when an
  ;; error is signaled before the kernel has them.  Until 2026-12-05 the
  ;; error for a failed operation was signaled with the array still
  ;; allocated, and a list of no breps went to the kernel, which read
  ;; before the start of the empty array.
  ;;
  (unless breps
    (error "merge-breps needs at least one brep, and was given none."))
  (let ((brep-dummy (make-brep geometry-kernel))
        (operation-num (symbol-value
                        (glisp:intern (concatenate 'string
                                             (symbol-name 'boolean-operation)
                                             "#"
                                             (symbol-name operation)) :smlib))))

    (let ((brep (with-native-array (native-breps-array (make-tarraybrepp) delete-merge-breps-array)
                  (dolist (brep breps)
                    (tarraybrepp-add native-breps-array
                                     (iwbrep-copy (iw-context geometry-kernel)
                                                  (the-object brep %native-brep%))))
                  (tag-pointer (iwbrep-merge-breps native-breps-array operation-num brep-dummy)
                               'iw-brep))))

      (when (null-pointer-p brep)
        (error "iwbrep-merge-breps failed for ~s~%" (mapsend breps :root-path)))

      (finalize brep #'(lambda(obj) (delete-iwbrep* obj)))

      brep)))




(defmethod merge-brep ((geometry-kernel geometry-kernel)
                       &key brep ;; native
                            brep-to-merge  ;; native
                            copy-brep-map)
  ;;
  ;; BREP is changed: a copy of all of BREP-TO-MERGE is added to it, with
  ;; nothing intersected and nothing joined, and BREP is the answer.
  ;; BREP-TO-MERGE is left as it was.  The kernel entry answers a status,
  ;; which was read as a brep until 2026-12-06 (the library had no such
  ;; entry then, and the call ended in the Lisp's error for a C function
  ;; that is not there).
  ;;
  (when copy-brep-map (error "merge-brep: a copy-brep-map is not handled"))
  (let ((status (iwbrep-merge-brep brep brep-to-merge
                                   (uffi:make-null-pointer 'iw-copy-brep-map))))
    (when (/= status iw-ok)
      (error "merge-brep: IwStatus not OK (~a)" status))
    brep))


(defmethod sew-brep ((geometry-kernel geometry-kernel) &key brep tolerances)
  ;;
  ;; BREP is changed, and the answer is BREP: the pointer that was given
  ;; when it is a tagged one already, which is the one its finalizer is
  ;; on.  Until 2026-12-06 the answer was always a newly tagged pointer; on
  ;; Allegro CL that is another object to the same address, and keeping it
  ;; in place of the one given would leave the brep to be deleted as soon
  ;; as the given one is dropped.  A bare address is tagged as before.
  ;;
  (dolist (tolerance tolerances (if (foreign-pointer? brep) brep (tag-pointer brep 'iw-brep)))
      (let ((sew-status (iwbrep-sew-and-orient-with-tolerance brep tolerance)))
        (unless (= sew-status iw-ok) 
          (error "sewing failed at tolerance ~a.~%" tolerance)))))


(defmethod brep-assert-valid ((geometry-kernel geometry-kernel) native-brep &key warn?)
  (progn ;;bt:with-lock-held (*smlib-lock*)
    ;; an SmBoolean: true when not zero
    (let ((valid? (not (zerop (iwbrep-assert-valid native-brep)))))
      (if valid? t 
	  (if warn? (warn "Brep failed validation test, please check tolerances and upstream geometry.~%")
	      (error "Brep failed validation test, please check tolerances and upstream geometry.
You may be able to specify :error-on-invalid? nil into the failing operation, to force
this to be a warning instead of an error.~%"))))))

(defmethod brep-validate-and-update-tolerances ((geometry-kernel geometry-kernel) native-brep)
  (uffi:with-foreign-objects ((rbTolerancesViolatedOrUpdated 'sm-boolean)
                              (rdMaxEdgeUVTrimCurveGap :double)
                              (rdMaxVertexEdgeGap :double)
                              (rdMaxVertexFaceGap :double))
    (let ((new-brep (iwbrep-copy (iw-context geometry-kernel) native-brep)))
      (iwbrep-validate-and-update-tolerances new-brep 0 rbTolerancesViolatedOrUpdated
                                             rdMaxEdgeUVTrimCurveGap rdMaxVertexEdgeGap
                                             rdMaxVertexFaceGap)
      ;; the finalizer goes on the tagged pointer that is answered, as
      ;; everywhere else; until 2026-12-05 it went on the untagged one
      (setq new-brep (tag-pointer new-brep 'iw-brep))
      (finalize new-brep #'(lambda(brep) (delete-iwbrep* brep)))
      (values new-brep
              (uffi:deref-pointer rbTolerancesViolatedOrUpdated  'sm-boolean)
              (uffi:deref-pointer rdMaxEdgeUVTrimCurveGap :double)
              (uffi:deref-pointer rdMaxVertexEdgeGap :double)
              (uffi:deref-pointer rdMaxVertexFaceGap :double)))))
              


(defmethod brep-planar-section-curves ((geometry-kernel geometry-kernel)
                                       native-brep
                                       plane-point
                                       plane-normal
                                       &key
                                       (tolerance *3d-approximation-tolerance-default*)
                                       (angle-tolerance-radians *angle-tolerance-radians-default*))
  (let ((plane-point (iw-make-point3d (get-x plane-point) (get-y plane-point) (get-z plane-point)))
        (plane-normal (iw-make-point3d (get-x plane-normal) (get-y plane-normal) (get-z plane-normal))))
    ;; The three arrays only carry the answer and are deleted once it is
    ;; read, or when the call fails.  Until 2026-12-05 each was left to a
    ;; finalizer, registered only after a call that succeeded.
    (with-native-array (3d-curves (make-tarraycurvep) delete-tarraycurvep)
      (with-native-array (uv-curves (make-tarraycurvep) delete-tarraycurvep)
        (with-native-array (faces (make-tarrayfacep) delete-tarrayfacep)
          (let ((status (iwbrep-createplanarsectioncurves native-brep
                                                          (iw-context geometry-kernel)
                                                          plane-point
                                                          plane-normal
                                                          tolerance
                                                          angle-tolerance-radians
                                                          3d-curves
                                                          uv-curves
                                                          faces
                                                          1)))
            (when (/= status iw-ok)
              (error "brep-planar-section-curves failed.~%"))

            ;; The curves are ours to delete (the faces belong to the brep):
            ;; each rides its own wrapper, finalized as project-curve does
            ;; its results.  Until 2026-09-23 only the arrays were freed and
            ;; every section leaked its curves (~100 KB per five-curve
            ;; section of a cylinder).
            (values (own-native-curves (extract-tarraycurvep 3d-curves))
                    (own-native-curves (extract-tarraycurvep uv-curves))
                    (extract-tarrayfacep faces))))))))
                                                    
                                                    
        

(defmethod brep-intersect ((geometry-kernel geometry-kernel) 
                           brep other-brep
                           &key (tolerance *3d-approximation-tolerance-default*)
                           (angle-tolerance 
                            (radians-to-degrees *angle-tolerance-radians-default*)))
  ;;
  ;; The curves are the caller's: each is answered with a finalizer that
  ;; deletes it, and their array is deleted once it is read.  Until
  ;; 2026-12-05 nothing deleted the curves.
  ;;
  ;; The points are answered as 3D points, read out of their native array
  ;; before it is deleted.  Until later on 2026-12-05 they were answered as
  ;; pointers INTO that array, which was left to a finalizer of its own.
  ;; Nothing tied the array to the pointers, so it was deleted as soon as
  ;; the garbage collector saw it dropped, which is when this returned, and
  ;; the pointers a caller still held then read whatever the freed memory
  ;; was used for next.
  ;;
  (with-native-array (points (make-tarraypoint3d) delete-tarraypoint3d)
    (with-native-array (curves (make-tarraycurvep) delete-tarraycurvep)
      (let ((status (iwbrep-brep-intersect brep (iw-context geometry-kernel) other-brep 
                                           (to-double-float tolerance)
                                           (to-double-float angle-tolerance)
                                           curves points)))
        (when (/= status iw-ok)
          (error "iwbrep-brep-intersect failed.~%"))
        (values (own-native-curves (extract-tarraycurvep curves))
                (read-tarraypoint3d points))))))


(defmethod brep-intersect? ((geometry-kernel geometry-kernel) 
                            brep other-brep
                            &key (tolerance *3d-approximation-tolerance-default*)
                                 (angle-tolerance 
                                  (radians-to-degrees *angle-tolerance-radians-default*)))
  ;;
  ;; The kernel entry stops at the first curve or point it finds and leaves
  ;; it in one of the two arrays.  Only whether there was one is wanted:
  ;; the curves are deleted here, then both arrays, before this answers.
  ;; Until 2026-12-05 the arrays were left to finalizers and the curves in
  ;; them were never deleted.
  ;;
  (with-native-array (curves (make-tarraycurvep) delete-tarraycurvep)
    (with-native-array (points (make-tarraypoint3d) delete-tarraypoint3d)
      (let ((result (unwind-protect
                         (iwbrep-brep-intersect? brep (iw-context geometry-kernel) other-brep 
                                                 (to-double-float tolerance)
                                                 (to-double-float angle-tolerance)
                                                 curves points)
                      (mapc #'delete-iwcurve (extract-tarraycurvep curves)))))
        ;; an SmBoolean: true when not zero
        (not (zerop result))))))




(defmethod brep-copy ((geometry-kernel geometry-kernel) brep)
  ;;
  ;; The copy is the caller's: it is answered as a tagged pointer with a
  ;; finalizer that deletes it once nothing holds that pointer, as the
  ;; other entries that answer a new brep give theirs.  The pointer
  ;; answered is the one to keep.  Until 2026-12-06 the bare copy was
  ;; answered and nothing ever deleted it: a merged-brep, which starts from
  ;; one, left 113 kB for every merge of two boxes (measured on SBCL and on
  ;; CCL).  A copy that a kernel call takes over, or that is deleted where
  ;; it is made, is made with iwbrep-copy instead.
  ;;
  (let ((copy (iwbrep-copy (iw-context geometry-kernel) (the-object brep %native-brep%))))
    (when (null-pointer-p copy)
      (error "brep-copy: the kernel made no copy of ~s" brep))
    (let ((copy (tag-pointer copy 'iw-brep)))
      (finalize copy #'(lambda (obj) (delete-iwbrep* obj)))
      copy)))


(defmethod copy-face-to-new-brep ((geometry-kernel geometry-kernel) brep face)
  ;;
  ;; One array names the face to copy and the other receives the copy's
  ;; address, which nothing here reads: both go back when the call is done.
  ;; Until 2026-12-05 the first never did, and the second was left to a
  ;; finalizer on a pointer nothing kept.
  ;;
  (let ((new-brep (make-brep geometry-kernel)))
    (with-native-array (face-array (make-tarrayfacep (list face)) delete-tarrayfacep)
      (with-native-array (new-face-array (make-tarrayfacep) delete-tarrayfacep)
        (iwbrep-copyfaces brep new-brep face-array new-face-array)))
    new-brep))


(defmethod make-brep ((geometry-kernel geometry-kernel) &key tolerance)
  (let ((brep (new-iwbrep* (iw-context geometry-kernel) (or tolerance 0.0))))
    ;;XXX probably need to set brep tolerance
    (when (null-pointer-p brep)
      (error "IwBrep allocation failed"))
    (let ((result (tag-pointer brep 'iw-brep)))
      (let ((brep-id (read-from-string (subseq (string (gensym)) 1))))
        (iwaobject-addlong result (iw-context geometry-kernel) brep-id))
      
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting made b-rep ~a.~%" res))
			   (unless *suppress-gc-hooks?*
			     (delete-iwbrep* res))))
      result)))

(defmethod tag-edges ((geometry-kernel geometry-kernel) brep brep-id)
  (dolist (edge (get-edges-from-brep geometry-kernel brep))
    (let ((attribute (iwaobject-findattribute edge (attribute-type :iw-ai-user-1))))
      (when (null-pointer-p attribute)
        (iwaobject-addlong edge (iw-context geometry-kernel) brep-id)))))

(defun iw-brep-getinfiniteregion (brep)
  (let ((region (iwbrep-getinfiniteregion brep)))
    (when (null-pointer-p region)
      (error "getinfiniteregion failed"))
    (tag-pointer region 'iw-region)))

(defmethod get-non-infinite-regions ((geometry-kernel geometry-kernel) brep)
  (iw-brep-getnoninfiniteregions (the-object brep %native-brep%)))

(defun iw-brep-getnoninfiniteregions (brep)
 (remove (tagged-pointer-address (iw-brep-getinfiniteregion brep))
          (get-regions-from-brep *smlib-geometry-kernel* brep) :test #'same-native-pointer?))

(defmethod get-filled-regions ((geometry-kernel geometry-kernel) brep)
  (remove nil (mapcar #'(lambda (r)
                          (when (zerop (iw-region-is-void r))
                            r))
                      (get-non-infinite-regions geometry-kernel brep))))

(defmethod make-brep-from-regions ((geometry-kernel geometry-kernel) brep-in regions)

  (when (not (typep brep-in 'surf:brep))
    (error "~s is Wrong type" brep-in))

  ;;
  ;; A region that is not one of BREP-IN's is refused before anything is
  ;; made.  Until 2026-12-06 the copy of the brep and the array of regions
  ;; were made first, and that error left both behind: 47 kB a call for a
  ;; box (measured on SBCL and on CCL).  The array goes back however this
  ;; is left.  The copy gets its tag and its finalizer once the kernel has
  ;; been asked to make it manifold.
  ;;
  (let ((in-regions (get-non-infinite-regions geometry-kernel brep-in)))
    (dolist (region regions)
      (when (not (member region in-regions :test #'same-native-pointer?))
        (error "Region ~a is not a valid region" region)))
    (let* ((new-native-brep (iwbrep-copy (iw-context geometry-kernel)
                                         (the-object brep-in %native-brep%)))
           (all-regions (iw-brep-getnoninfiniteregions new-native-brep)))
      (with-native-array (to-keep (new-tarrayregionp (iw-context geometry-kernel))
                                  delete-tarrayregionp)
        (dolist (region regions)
          (tarrayregionp-add to-keep (nth (position region in-regions :test #'same-native-pointer?)
                                          all-regions)))
        (let ((status (iwbrep-make-manifold new-native-brep to-keep 1)))
          (unless (= status iw-ok)
            (warn "Bummer! the make-manifold operation failed with code ~a~%" status))))
      (let ((new-native-brep (tag-pointer new-native-brep 'iw-brep)))
        (finalize new-native-brep #'(lambda(obj) (delete-iwbrep* obj)))
        new-native-brep))))

(defmethod make-offset-brep ((geometry-kernel geometry-kernel) brep 
                             &key distance extended-offset-p self-intersect-p)
  ;;
  ;; The kernel entry works from a copy of the brep, which it neither keeps
  ;; nor deletes: the copy is deleted when the call is done.  The brep it
  ;; answers is the caller's and gets a finalizer.  Until 2026-12-05 the
  ;; copy was never deleted and the answer had no finalizer.
  ;;
  (let ((context (iw-context geometry-kernel))
        (distance (to-double-float distance)))
    (let ((new-brep (with-native-object (copy (iwbrep-copy context brep) delete-iwbrep*)
                      (iwbrep-makeoffsetbrep context copy distance extended-offset-p self-intersect-p))))
      (when (null-pointer-p new-brep)
        (error "Bummer! The offset-brep did not succeed.~%"))
      (setq new-brep (tag-pointer new-brep 'iw-brep))
      (finalize new-brep #'(lambda (item)
                             (when *debug?* (format t "Deleting offset solid ~a~%" item))
                             (delete-iwbrep* item)))
      new-brep)))



(defmethod make-shelled-brep ((geometry-kernel geometry-kernel) brep
                              &key distance tolerance)
  
  (let ((context (iw-context geometry-kernel))
        
        (distance (to-double-float distance))
        
        (brep (iwbrep-copy (iw-context geometry-kernel) brep))
        
        )

    (let ((new-brep (tag-pointer  (progn ;; bt:with-lock-held (*smlib-lock*)
				    (iwbrep-makeshelledbrep context brep distance tolerance))
                                 'iw-brep)))
      
      (if (not (null-pointer-p new-brep))
        
          (progn
            
            (finalize new-brep #'(lambda(item) 
                                   (when *debug?* (format t "Deleting swept solid ~a~%" item))
                                   (delete-iwbrep* item)))
            
            new-brep)
        
          (error "Bummer! The shelled-brep did not succeed.~%")))))


;;
;; IwPolyBrep
;;

;;
;; A poly brep is the caller's own: the kernel makes it from a copy of the
;; brep and keeps nothing of it.  It is given back once the pointer
;; make-poly-brep answers is garbage.  Until 2026-12-05 it never was: the
;; finalizer only said that it ought to be.  That needs an entry of the
;; kernel library that one built before then does not have.
;;
(defun delete-iwpolybrep-present? ()
  "True when the kernel's library has the entry that gives a poly brep back.
A library built before the entry was added has not."
  #+allegro (not (null (ignore-errors (ff:get-entry-point "IwPolyBrep_finalize"))))
  #+(or lispworks cmu) nil
  #-(or allegro lispworks cmu)
  (not (null (ignore-errors (cffi:foreign-symbol-pointer "IwPolyBrep_finalize")))))

(defvar *poly-brep-kept-warned?* nil)

;;
;; The conversion counts the lamina edges of the poly brep it makes (a
;; closed one has none) and says whether any face failed to tessellate.
;; Until 2026-12-05 the kernel library printed both on the C standard
;; output at every conversion, where a program could not read them and
;; could not stop them, and never wrote them to the two variables it is
;; passed for them.  It now writes them there and prints nothing;
;; make-poly-brep answers them as its second and third values and prints
;; them when *debug?* is on.  A library built before then leaves the
;; variables as they were: the count is set to this value before the call,
;; and one that is still this value afterwards was not answered.
;;
(defparameter *lamina-edges-unanswered* #xFFFFFFFF
  "What make-poly-brep sets the count of lamina edges to before the kernel
call: a count no poly brep has.  Still there afterwards, it says that the
kernel library does not answer the count.")

(defmethod make-poly-brep ((geometry-kernel geometry-kernel) brep
                           &key (dCHTol 0.0) (dCrvTessAngle 0.0) (dSrfTessAngle 0.0) (dMax3DEdge 0.0)
                                (dMaxAspect 0.0)  (bSmoothResults 1))
  "Three values: the native poly brep made of the native BREP; how many lamina
edges it has (none when it is closed); and whether any face failed to
tessellate.  The second and third are nil with a kernel library that does not
answer them (*lamina-edges-unanswered*)."
  (uffi:with-foreign-objects ((rbFailedFaces 'sm-boolean) (rlNumLamina :unsigned-long))

    ;; a kernel library that does not answer them writes neither
    (setf (uffi:deref-pointer rbFailedFaces 'sm-boolean) 0
          (uffi:deref-pointer rlNumLamina :unsigned-long) *lamina-edges-unanswered*)

    (let ((result (brep-to-poly-brep-conversion 
                   ;;(iw-context geometry-kernel)
                   brep 
                   (to-double-float dCHTol)
                   (to-double-float dCrvTessAngle )
                   (to-double-float dSrfTessAngle )
                   (to-double-float dMax3DEdge)
                   (to-double-float dMaxAspect )
                   bSmoothResults
                   rbFailedFaces
                   rlNumLamina)))
      
      (when (null-pointer-p result) (error "IwPolyBrep creation failed~%"))
      (let* ((result (tag-pointer result 'iw-poly-brep))
             (answered? (/= (uffi:deref-pointer rlNumLamina :unsigned-long) *lamina-edges-unanswered*))
             (lamina-edges (and answered? (uffi:deref-pointer rlNumLamina :unsigned-long)))
             (failed-faces? (and answered?
                                 (not (zerop (uffi:deref-pointer rbFailedFaces 'sm-boolean))))))
        (when *debug?* (print-variables lamina-edges failed-faces?))
        (cond ((delete-iwpolybrep-present?)
               (finalize result #'(lambda (poly-brep) (delete-iwpolybrep poly-brep))))
              ((not *poly-brep-kept-warned?*)
               (setq *poly-brep-kept-warned?* t)
               (warn "The memory of a poly brep is not given back: this kernel library ~
                      cannot do that; one built from the current smlib/kernel can.  ~
                      (Said once.)")))
        (values result lamina-edges failed-faces?)))))



(defmethod poly-brep-write-to-stl-file ((geometry-kernel geometry-kernel) 
                                        poly-brep file-name format)
  (let ((format (ecase format 
                  (:ascii iw-file-type#iw-ascii)
                  (:binary iw-file-type#iw-binary))))
    ;; Until 2026-12-05 the status was not looked at, and a file that could
    ;; not be opened or not written whole was no error.
    (let ((status (uffi:with-cstring (cfile-name file-name)
                    (iwpolybrep-write-to-stl-file poly-brep cfile-name format))))
      (when (/= status iw-ok)
        (error "poly-brep-write-to-stl-file: IwStatus not OK (~a) for ~a" status file-name))
      (values))))
  
(defmethod poly-brep-get-brep-mesh ((geometry-kernel geometry-kernel) native-poly-brep)
  ;;
  ;; Six arrays receive the mesh and are read into lists; each goes back
  ;; when its reading is done, by an error too.  Until 2026-12-05 a read
  ;; that signaled left all six behind.
  ;;
  (with-native-array (vertex-counts (make-tarrayulong) delete-tarrayulong)
    (with-native-array (vertex-indices (make-tarrayulong) delete-tarrayulong)
      (with-native-array (normal-indices (make-tarrayulong) delete-tarrayulong)
        (with-native-array (3d-points (make-tarraypoint3d) delete-tarraypoint3d)
          (with-native-array (surface-normals (make-tarraypoint3d) delete-tarraypoint3d)
            (with-native-array (brep-faces (make-tarrayfacep) delete-tarrayfacep)

              (when *debug?*
                (print-variables vertex-counts vertex-indices normal-indices 3d-points surface-normals brep-faces))

              (let ((status (iwpolybrep-get-brep-mesh native-poly-brep
                                                      vertex-counts
                                                      vertex-indices
                                                      normal-indices
                                                      3d-points
                                                      surface-normals
                                                      brep-faces
                                                      )))

                (when *debug?* (print-variables status))

                (list :vertex-counts (extract-tarrayulong vertex-counts)
                      :vertex-indices (extract-tarrayulong vertex-indices)
                      :normal-indices (extract-tarrayulong normal-indices)
                      :3d-points (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d 3d-points))
                      :surface-normals (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d surface-normals))
                      :brep-faces (extract-tarrayfacep brep-faces))))))))))

(defmethod make-faces-from-surface ((geometry-kernel geometry-kernel) brep surface 
                                    &key (continuity-type :c0) end-caps?)
  (if end-caps?
      (let ((iw-status (iwbrep-createendcapsfromsurface 
                        brep 
                        (iw-copy-surface (kernel-native-surface-iw geometry-kernel surface)))))
        (when (/= iw-status iw-ok)
          (error "iwbrep-createendcapsfromsurface: IwStatus not OK")))
  
    (let ((surface (iw-copy-surface (kernel-native-surface-iw geometry-kernel surface)))
          ;;(surface (the-object surface native-surface-iw))
          (new-faces (make-tarrayfacep)))
      (let ((iw-status 
             (iwbrep-createfacesfromsurface 
              brep surface 
              (kernel-continuity-type continuity-type)
              new-faces)))
        (when (/= iw-status iw-ok)
          (error "iwbrep-createfacesfromsurface: IwStatus not OK"))
        
        (let ((result (mapcar #'(lambda(face) (tag-pointer face 'iw-face))
                              (extract-tarrayfacep new-faces))))
          (delete-tarrayfacep new-faces)
          
          result)
        ))))
  
(defmethod make-edge-from-curve ((geometry-kernel geometry-kernel) brep curve)
  (let ((iw-status (iwbrep/create-wire-edge-from-curve brep (kernel-native-curve-iw geometry-kernel curve))))
    (when (/= iw-status iw-ok)
      (error "iwbrep/create-wire-edge-from-curve: IwStatus not OK"))))



(defun planar-face-curves-status-present? ()
  "True when the kernel's library has the entry that says whether curves will
do for a planar face.  A library built before the entry was added has not."
  #+allegro (not (null (ignore-errors (ff:get-entry-point "IwBrep_PlanarFaceCurvesStatus"))))
  #+(or lispworks cmu) nil
  #-(or allegro lispworks cmu)
  (not (null (ignore-errors (cffi:foreign-symbol-pointer "IwBrep_PlanarFaceCurvesStatus")))))

(defmethod create-planar-face ((geometry-kernel geometry-kernel) brep curves-3d tolerance)
  ;;
  ;; The kernel takes the curves for the new face's edges and reads them
  ;; from the array, which stays ours: it goes back here, and so does the
  ;; cell the new face's address is written to (never freed until
  ;; 2026-12-05, nor the array).  The curves themselves become the new
  ;; face's edges and are the brep's from then on (usd-brep,
  ;; SmBrep::CreatePlanarFaceWith3DCurves in src/SmBrep.cpp): they are to
  ;; be curves that nothing else owns.  Until 2026-12-06 the kernel library
  ;; had no such entry, and this ended in the Lisp's error for a C
  ;; function that is not there.
  ;;
  ;; Curves the kernel will not take are deleted here.  It begins by
  ;; ordering the curves into loops and finding their plane, and gives up
  ;; there when a loop is open, a curve has no length or the curves are not
  ;; in one plane.  It has touched no curve then, and nothing else was ever
  ;; going to delete them: until 2026-12-06 a planar trimmed-surface-2 that
  ;; failed so left its copies of the island curves behind.  That first
  ;; step is therefore asked for by itself before the face is.  When it
  ;; fails, the curves are deleted and the error is the one the face would
  ;; have ended in.  When the face fails after that step has passed, the
  ;; curves stay as the kernel left them, some of them the brep's by then.
  ;; A kernel library without the entry for the first step is asked
  ;; nothing first, and curves it refuses stay behind as they did.
  ;;
  (let ((region (iw-brep-getinfiniteregion brep))
        (tolerance (to-double-float tolerance)))
    (with-native-array (3d-curves-tarry (make-tarraybsplinecurvep curves-3d)
                                        delete-tarraybsplinecurvep)
      (when (planar-face-curves-status-present?)
        (let ((status (iwbrep-planarfacecurvesstatus brep 3d-curves-tarry tolerance)))
          (when (/= status iw-ok)
            (dolist (curve curves-3d) (delete-iwcurve curve))
            (error "create-planar-face: IwStatus not OK (~a)" status))))
      (uffi:with-foreign-object (new-face '(* iw-face))
        (let ((status (iwbrep-createplanarfacewith3dcurves
                       brep region 3d-curves-tarry tolerance new-face)))
          (when (/= status iw-ok)
            (error "create-planar-face: IwStatus not OK (~a)" status))
          (let ((result (uffi:deref-pointer new-face '(* iw-face))))
            (tag-pointer result 'iw-face)))))))


#+nil
(defmethod make-trimmed-face ((geometry-kernel geometry-kernel) brep loops-3d loops-uv orientations-list loop-points-list basis* basis-orientation)
  (declare (ignore loop-points-list))
  (let ((region (iw-brep-getinfiniteregion brep))
        (opt-3d-curves-list (apply #'append loops-3d))
        (opt-uv-curves-list (apply #'append loops-uv)))
    (let ((curve-loops-list (mapcar #'length (if opt-3d-curves-list loops-3d loops-uv)))
          ;;(uv-domain (iw-make-extent2d (iw-make-point2d 0.0 0.0) (iw-make-point2d 1.0 1.0))) ;;XXX hack: probably uv extents may vary
          (uv-domain (iw-surface-get-natural-uv-domain basis*))
          )
          
      (let ((curve-loops (make-tarrayulong curve-loops-list))
            (3d-curves (if opt-3d-curves-list (make-tarraybsplinecurvep opt-3d-curves-list) (uffi:make-null-pointer 'void)))
            (uv-curves (if opt-uv-curves-list (make-tarraybsplinecurvep opt-uv-curves-list) (uffi:make-null-pointer 'void)))
            (curve-orientations (make-tarrayorientationtype orientations-list))
            (loop-points (make-tarraypoint3d nil))
            ;; FLAG -- check why these don't have to be
            ;; pointer-to-pointer and then dereferenced
            ;;
            (new-region (uffi:allocate-foreign-object '(* iw-region)))
            (new-shell (uffi:allocate-foreign-object '(* iw-shell)))
            (new-face (uffi:allocate-foreign-object '(* iw-face))))
        (let ((status (iwbrep-makefacewithcurves brep region curve-loops 3d-curves uv-curves curve-orientations loop-points
                                                 basis* uv-domain basis-orientation new-region new-shell new-face)))
          (when (/= status iw-ok)
            (error "iw-brep-makefacewithcurves: IwStatus not OK"))
          ;;XXX delete tarrays? be careful with arrays of values passed in, the object might be using them
          (let ((result (uffi:deref-pointer new-face '(* iw-face))))
            (tag-pointer result 'iw-face)))))))

;;
;; FLAG -- suspect finalizations
;;
(defmethod make-trimmed-face ((geometry-kernel geometry-kernel) brep loops-3d loops-uv 
			      orientations-list loop-points-list basis* basis-orientation)
  (declare (ignore loop-points-list))
  (let* ((region (iw-brep-getinfiniteregion brep))
         (opt-3d-curves-list (apply #'append (remove nil loops-3d)))
         (opt-uv-curves-list (apply #'append (remove nil loops-uv)))
         (curve-loops-list (mapcar #'length (if opt-3d-curves-list loops-3d loops-uv))))
    ;;
    ;; The kernel entry reads the surface's domain and the five arrays and
    ;; keeps none of them: all go back when the call is done, however it
    ;; ends.  Until 2026-12-05 the domain never did, and the arrays only
    ;; after a call that succeeded.  An array of curves is made only for a
    ;; list that has curves; the entry takes a null pointer for the other.
    ;;
    (flet ((curve-array (curves)
             (if curves (make-tarraybsplinecurvep curves) (uffi:make-null-pointer 'void)))
           (delete-curve-array (array)
             (unless (null-pointer-p array) (delete-tarraybsplinecurvep array))))
      (with-natural-uv-domain (uv-domain basis*)
        (with-native-array (curve-loops (make-tarrayulong curve-loops-list) delete-tarrayulong)
          (with-native-array (3d-curves (curve-array opt-3d-curves-list) delete-curve-array)
            (with-native-array (uv-curves (curve-array opt-uv-curves-list) delete-curve-array)
              (with-native-array (curve-orientations (make-tarrayorientationtype orientations-list)
                                                     delete-tarrayorientationtype)
                (with-native-array (loop-points (make-tarraypoint3d nil) delete-tarraypoint3d)
                  ;; FLAG -- check why these don't have to be
                  ;; pointer-to-pointer and then dereferenced
                  (uffi:with-foreign-objects ((new-region '(* iw-region))
                                              (new-shell '(* iw-shell))
                                              (new-face '(* iw-face)))
                    (let ((status (iwbrep-makefacewithcurves brep region curve-loops 3d-curves uv-curves
                                                             curve-orientations loop-points
                                                             basis* uv-domain basis-orientation
                                                             new-region new-shell new-face)))
                      (when (/= status iw-ok)
                        (error "iw-brep-makefacewithcurves: IwStatus is ~a -- not OK" status))
                      nil)))))))))))


;;
;; Each of the seven functions below has the kernel fill a native array
;; with the addresses of a brep's (a region's, an edge's) parts and reads
;; them into a list.  The parts stay the brep's; the array goes back here.
;; Until 2026-12-05 it never did: one array for every time a brep was asked
;; its faces, edges, vertices, regions or shells.
;;
;;FLAG in a while, revisit whether these checks need to stay.
;;FLAG and maybe conditionalize them. 
;;
(defmethod get-faces-from-brep ((geometry-kernel geometry-kernel) brep)
  (assert (not (null-pointer-p brep)))
  (with-native-array (faces (make-tarrayfacep) delete-tarrayfacep)
    (iw-brep-get-faces brep faces)
    (let ((candidates (extract-tarrayfacep faces)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-edges-from-brep ((geometry-kernel geometry-kernel) brep)
  (assert (not (null-pointer-p brep)))
  (with-native-array (edges (make-tarrayedgep) delete-tarrayedgep)
    (iw-brep-get-edges brep edges)
    (let ((candidates (extract-tarrayedgep edges)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-vertices-from-brep ((geometry-kernel geometry-kernel) brep)
  (assert (not (null-pointer-p brep)))
  (with-native-array (vertices (make-tarrayvertexp) delete-tarrayvertexp)
    (iw-brep-get-vertices brep vertices)
    (let ((candidates (extract-tarrayvertexp vertices)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-regions-from-brep ((geometry-kernel geometry-kernel) brep)
  (assert (not (null-pointer-p brep)))
  (with-native-array (regions (make-tarrayregionp) delete-tarrayregionp)
    (iw-brep-get-regions brep regions)
    (let ((candidates (extract-tarrayregionp regions)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-shells-from-brep ((geometry-kernel geometry-kernel) brep)
  (assert (not (null-pointer-p brep)))
  (with-native-array (shells (make-tarrayshellp) delete-tarrayshellp)
    (iw-brep-get-shells brep shells)
    (let ((candidates (extract-tarrayshellp shells)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-shells-from-region ((geometry-kernel geometry-kernel) region)
  (assert (not (null-pointer-p region)))
  (with-native-array (shells (make-tarrayshellp) delete-tarrayshellp)
    (iw-region-get-shells region shells)
    (let ((candidates (extract-tarrayshellp shells)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))

(defmethod get-bspline-curve-from-edge ((geometry-kernel geometry-kernel) edge)
  (assert (not (null-pointer-p edge)))
  (iw-edge-create-bspline-curve (iw-context geometry-kernel) edge))


(defmethod get-uv-curve-from-edge ((geometry-kernel geometry-kernel) edge surface)
  (assert (not (or (null-pointer-p edge) (null-pointer-p surface))))
  ;;
  ;; NULL when surface is not the surface of a face adjacent to edge; return
  ;; nil rather than a null pointer (the caller signals the error).
  ;;
  (let ((uv-curve (iw-edge-create-uv-curve edge surface)))
    (unless (null-pointer-p uv-curve) uv-curve)))

(defmethod get-faces-from-edge ((geometry-kernel geometry-kernel) edge)
  (assert (not (null-pointer-p edge)))
  (with-native-array (face-array (make-tarrayfacep) delete-tarrayfacep)
    (iw-edge-get-faces edge face-array)
    (let ((candidates (extract-tarrayfacep face-array)))
      (mapc #'(lambda(candidate)(assert (not (null-pointer-p candidate))))
	    candidates) candidates)))      


(defmethod get-3d-point-from-vertex ((geometry-kernel geometry-kernel) vertex)
  (assert (not (null-pointer-p vertex)))
  (uffi:with-foreign-objects ((x :double)(y :double) (z :double))
    (iw-vertex-get-point vertex x y z)
    (make-vector (uffi:deref-pointer x :double) (uffi:deref-pointer y :double) (uffi:deref-pointer z :double))))


(defmethod add-box-primitive ((geometry-kernel geometry-kernel) 
                              brep length width height x y z xx xy xz yx yy yz)

  ;; The kernel takes a box with a zero or negative edge without
  ;; complaint and leaves a solid with no faces, or one of the wrong
  ;; size, in the brep.
  (unless (and (realp length) (realp width) (realp height)
               (plusp length) (plusp width) (plusp height))
    (error "Cannot make a box of ~a by ~a by ~a: every edge must be a positive number."
           length width height))

  (progn ;;bt:with-lock-held (*smlib-lock*)
    (iw-brep-add-box-primitive brep (to-double-float length) 
			       (to-double-float width) (to-double-float height) 
			       (to-double-float x) (to-double-float y) (to-double-float z)
			       (to-double-float xx) (to-double-float xy) (to-double-float xz)
			       (to-double-float yx) (to-double-float yy) (to-double-float yz))))


(defmethod add-torus-primitive ((geometry-kernel geometry-kernel) 
				brep major-radius minor-radius start-angle end-angle
				x y z xx xy xz yx yy yz)
  (progn ;;bt:with-lock-held (*smlib-lock*)
    (iw-brep-add-torus-primitive brep
				 (to-double-float major-radius) (to-double-float minor-radius)
				 (to-double-float start-angle) (to-double-float end-angle)
				 (to-double-float x) (to-double-float y) (to-double-float z)
				 (to-double-float xx) (to-double-float xy) (to-double-float xz)
				 (to-double-float yx) (to-double-float yy) (to-double-float yz))))

(defmethod add-cone-primitive ((geometry-kernel geometry-kernel) brep height base-radius top-radius 
			       start-angle end-angle x y z
                               xx xy xz yx yy yz)
  (progn ;;bt:with-lock-held (*smlib-lock*)
    (let ((start-angle (radians-to-degrees start-angle))
	  (end-angle (radians-to-degrees end-angle)))


      
      (iw-brep-add-cone-primitive brep (iw-context geometry-kernel) (to-double-float height) 
				  (to-double-float base-radius) (to-double-float top-radius) 
				  (to-double-float start-angle) (to-double-float end-angle) 
				  (to-double-float x) (to-double-float y) (to-double-float z)
				  (to-double-float xx) (to-double-float xy) (to-double-float xz) 
				  (to-double-float yx) (to-double-float yy) (to-double-float yz)))))


(defmethod add-linear-sweep-primitive ((geometry-kernel geometry-kernel) brep curve-list axis-vector distance)
  ;; The sweep takes the curves; the array that names them stays ours and
  ;; goes back here.
  (let ((x (get-x axis-vector)) (y (get-y axis-vector)) (z (get-z axis-vector))
        (distance (to-double-float distance)))
    (with-native-array (curves (make-tarraycurvep (mapsend curve-list :native-curve-iw))
                               delete-tarraycurvep)
      (iw-brep-add-linear-sweep-primitive brep curves x y z distance))))



(defmethod get-triangles 
    ((geometry-kernel geometry-kernel) 
     brep 
     &key (min-number-of-segments 0)
          (min-3d-edge  0)
          (min-parametric-ratio 0)
          (min-edge-ratio-uv 0)
          (max-3d-edge 0)
          (max-chord-height 0)
          (max-angle-degrees 0)
          (max-aspect-ratio 0)
          (in-memory? t)
     ;; the vanilla kernel's method names its keywords differently; EGCL
     ;; holds every method to the first method's names (CLHS 7.6.4)
     &allow-other-keys)

  (if in-memory?
      
      (let ((vertex-counts (make-tarrayulong))
            (vertex-indices (make-tarrayulong))
            (3d-points (make-tarraypoint3d))
            (uv-points (make-tarraypoint2d))
            (surface-normals (make-tarraypoint3d))
            (vertex-count-counts (make-tarrayulong))
            (vertex-index-counts (make-tarrayulong))
            (face-vertex-counts (make-tarrayulong)))
        

        (write-triangles-in-mem brep 
                                (iw-context geometry-kernel) 
                                (truncate min-number-of-segments) 
                                (to-double-float min-3d-edge)
                                (to-double-float min-parametric-ratio)
                                (to-double-float min-edge-ratio-uv)
                                (to-double-float max-3d-edge)
                                (to-double-float max-chord-height)
                                (to-double-float max-angle-degrees)
                                (to-double-float max-aspect-ratio)
                                vertex-counts 
                                vertex-indices
                                3d-points
                                uv-points
                                surface-normals
                                vertex-count-counts 
                                vertex-index-counts
                                face-vertex-counts)

        (let ((result
               (list :vertex-counts (extract-tarrayulong vertex-counts)
                     :vertex-indices (extract-tarrayulong vertex-indices)
                     :3d-points (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d 3d-points))
                     :uv-points (mapcar #'iw-point2d-to-gdl (extract-tarraypoint2d uv-points))
                     :surface-normals (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d surface-normals))
                     :vertex-count-counts (extract-tarrayulong vertex-count-counts)
                     :vertex-index-counts (extract-tarrayulong vertex-index-counts)
                     :face-vertex-counts (extract-tarrayulong face-vertex-counts))))
          
          (when (null (getf result :vertex-indices))
            (setf (getf result :vertex-indices) (list-of-numbers 0 (length (getf result :3d-points)))))
          
          (delete-tarrayulong vertex-counts)
          (delete-tarrayulong vertex-indices)
          (delete-tarraypoint3d 3d-points)
          (delete-tarraypoint2d uv-points)
          (delete-tarraypoint3d surface-normals)
          (delete-tarrayulong vertex-count-counts)
          (delete-tarrayulong vertex-index-counts)
          (delete-tarrayulong face-vertex-counts)

          result))
    
    ;; The other way wrote the triangles to a text file with the kernel
    ;; entry writeTriangles and read them back.  That entry's C source is
    ;; commented out (kernel/tesselation.cpp) and the library has no such
    ;; function, so this ended in the Lisp's error for a C function that is
    ;; not there.  It is said here instead (2026-12-06).
    (error "get-triangles: :in-memory? nil asks for the triangles by way of a ~
            file, which needs the kernel entry writeTriangles; the kernel ~
            library has no such entry.  Ask with :in-memory? t.")))


(defparameter *sheet-faces-measured-once?* t
  "True in an smlib system whose kernel library, built from smlib/kernel/
of the same tree, measures a face that bounds no solid (an open sheet, a
face hanging off a solid) once in a brep's area and gives it no volume.
Until 2026-12-03 the library gave such a face a thickness of 0.1: twice
its area, and a volume of a tenth of it.  A test of the new answer looks
for this variable and stands aside where it is not defined.")

;;
;; The kernel is asked for surf:*precise-properties-relative-accuracy*, a
;; fraction of the answer.  TOLERANCE, a length (the brep's tolerance by
;; default), is not what the kernel takes here and is not handed to it;
;; the argument stays, as the protocol's.
;;
(defmethod brep-compute-precise-properties
    ((geometry-kernel geometry-kernel) brep tolerance)
  (declare (ignore tolerance))
  (uffi:with-foreign-objects ((area :double) (volume :double) (mass  :double))
    
    (let ((moments (make-tarraypoint3d 
                    (make-list 8 :initial-element (iw-make-point3d 0.0 0.0 0.0)))))
      (let ((status 
	     (progn ;; bt:with-lock-held (*smlib-lock*)
	       (iwbrep-compute-precise-properties 
		(the-object brep %native-brep%)
		(to-double-float surf:*precise-properties-relative-accuracy*)
		area volume mass moments))))
        (when (/= status iw-ok)
          (error "iwbrep-compute-precise-properties: IwStatus not OK")))
      (let ((values (list (uffi:deref-pointer area :double)
                          (uffi:deref-pointer volume :double)
                          (uffi:deref-pointer mass :double)
                          (mapcan #'(lambda(key value)
                                      (list key value))
                                  (list :area-static-moments :area-moments-of-inertia 
                                        :area-products-of-inertia 
                                        :area-second-moment-about-coordinate-axii
                                        :volume-static-moments 
                                        :volume-moments-of-inertia 
                                        :volume-products-of-inertia 
                                        :volume-second-moment-about-coordinate-axii)
                                  (mapcar #'iw-point3d-to-gdl  
                                          (extract-tarraypoint3d moments))))))
        (delete-tarraypoint3d moments)
        (apply #'values values)))))


(defmethod brep-compute-properties ((geometry-kernel geometry-kernel) brep 
                                    &key (edge-tess-tolerance (the-object brep adaptive-tolerance))
                                    (face-tess-tolerance (the-object brep adaptive-tolerance)))
  (uffi:with-foreign-objects ((area :double) (volume :double))
    
    (let ((origin (iw-make-point3d 0.0 0.0 0.0))
          (barycenter (iw-make-point3d 0.0 0.0 0.0)))
      (let ((status (iwbrep-compute-properties 
                     (the-object brep %native-brep%) 
                     (to-double-float edge-tess-tolerance)
                     (to-double-float face-tess-tolerance)
                     origin
                     area
                     volume
                     barycenter)))
        (when (/= status iw-ok)
          (error "iwbrep-compute-properties: IwStatus not OK")))
      ;;
      ;; The C wrapper computes these on the brep's infinite region, whose
      ;; boundary faces the solid from outside, so its signed volume is the
      ;; negative of the enclosed volume. Negate to match precise-properties.
      ;;
      (list :area (uffi:deref-pointer area :double)
            :volume (- (uffi:deref-pointer volume :double))
            :barycenter (iw-point3d-to-gdl barycenter)))))


(defmethod brep-calculate-tight-bounding-box ((geometry-kernel geometry-kernel) brep)
  (let ((extent (iw-make-extent3d (iw-make-point3d 0.0 0.0 0.0)
                                  (iw-make-point3d 0.0 0.0 0.0))))
    (let ((status (iwbrep-calculate-tight-bounding-box brep extent)))
      (when (/= status iw-ok) (error "iwbrep/calculate-tight-bounding-box: IwStatus not OK"))
      
      (let ((min (iw-extent3d-get-min extent))
            (max (iw-extent3d-get-max extent)))
        (prog1 
            (list (iw-point3d-to-gdl min)
                  (iw-point3d-to-gdl max))
          (delete-iwpoint3d min)
          (delete-iwpoint3d max))))))





;;IwFace
(defmethod make-trimmed-iso-curves ((geometry-kernel geometry-kernel) face tolerance curves-3d curves-uv)
  (declare (ignore curves-uv tolerance))
  ;;
  ;; Both arrays are arrays of curves and are deleted as such when the call
  ;; is done, however it ends.  Until 2026-12-05 they were deleted, after a
  ;; call that returned, by the function for an array of B-spline curves.
  ;; The curves to trim stay their owner's; the trimmed ones are new.
  ;;
  (with-native-array (3d-curves (make-tarraycurvep curves-3d) delete-tarraycurvep)
    (with-native-array (result-3d-curves (make-tarraycurvep nil) delete-tarraycurvep)
      (let ((uv-curves (uffi:make-null-pointer 'void))
            (tolerance (uffi:make-null-pointer :double)) ;;NULL pointer for now
            (result-uv-curves (uffi:make-null-pointer 'void)))
        (let ((status 
               (iwface-createcurvesbytrimming face 
                                              (iw-context geometry-kernel) 
                                              tolerance 3d-curves uv-curves 
                                              result-3d-curves result-uv-curves 0)))
          (when (/= status iw-ok)
            (warn "iw-face-createcurvesbytrimming: IwStatus not OK"))
          ;;
          ;; FLAG -- consider OPTIONALLY computing & returning the uv curves and make 
          ;;    them available in the GDL face object as well.
          ;;
          (let ((result (mapcar #'(lambda(curve)
                                    (tag-pointer curve 'iw-curve))
                                (extract-tarraycurvep result-3d-curves))))
            (mapc #'(lambda(curve)
                      (finalize curve #'(lambda(cur)
                                          (when  *debug?* (format t "Deleting iso trim iwcurve ~a.~%" cur))
                                          (delete-iwcurve cur)))) result)
            result))))))

(defmethod extract-face-island-curves ((geometry-kernel geometry-kernel) face)
  (let ((result-loops (make-tarrayulong nil))
        (result-3d-curves (make-tarraybsplinecurvep nil)))
    (let ((status (iwface-createorientedtrimboundary face (iw-context geometry-kernel) 0 0 
						     result-loops result-3d-curves)))
      (when (/= status iw-ok)
        (error "iw-face-createcurvesbytrimming: IwStatus not OK"))
      (let ((indices (extract-tarrayulong result-loops)))
        (let ((result (mapcar #'(lambda(curve)
                                (tag-pointer curve 'iw-curve))
                              (extract-tarraybsplinecurvep result-3d-curves 0 (first indices)))))
          (mapc #'(lambda(curve)
                  (finalize curve #'(lambda(cur)
                                      (when  *debug?* (format t "Deleting face island iwcurve ~a.~%" cur))
                                      (delete-iwcurve cur)))) result)
          (delete-tarraybsplinecurvep result-3d-curves) (delete-tarrayulong result-loops)
          result)))))

(defmethod extract-face-hole-curves ((geometry-kernel geometry-kernel) face)
  (let ((result-loops (make-tarrayulong nil))
        (result-3d-curves (make-tarraybsplinecurvep nil)))
    (let ((status (iwface-createorientedtrimboundary face (iw-context geometry-kernel) 0 0 
						     result-loops result-3d-curves)))
      (when (/= status iw-ok)
        (error "iw-face-createcurvesbytrimming: IwStatus not OK"))
      (let ((indices (extract-tarrayulong result-loops)) result)
        (let ((base-index (first indices)) (hole-indices (rest indices)))
          (dolist (hole-index hole-indices)
            (push 
             (let ((result (mapcar #'(lambda(curve)
                                       (tag-pointer curve 'iw-curve))
                                   (extract-tarraybsplinecurvep result-3d-curves base-index 
								(+ base-index hole-index)))))
               (mapc #'(lambda(curve)
                         (finalize curve #'(lambda(cur)
                                             (when  *debug?* (format t "Deleting face hole iwcurve ~a.~%" cur))
                                             (delete-iwcurve cur)))) result)
               result) result)
            (incf base-index hole-index)))
        (delete-tarraybsplinecurvep result-3d-curves) (delete-tarrayulong result-loops)
        (nreverse result)))))


(defmethod make-face-boundary-curves ((geometry-kernel geometry-kernel) face)
  ;;
  ;; Both arrays go back when the call is done, however it ends, and each
  ;; curve is answered with a finalizer that deletes it.  Until 2026-12-05
  ;; the array of loop sizes was never deleted, the array of curves only
  ;; after a call that succeeded, and what was answered was whatever the
  ;; registering of each finalizer answered: a list of nils on the Lisps
  ;; where that is nil, with the curves left for nothing to delete.
  ;;
  (with-native-array (result-loops (make-tarrayulong nil) delete-tarrayulong)
    (with-native-array (result-3d-curves (make-tarraybsplinecurvep nil) delete-tarraybsplinecurvep)
      (let ((status (iwface-createorientedtrimboundary face (iw-context geometry-kernel) 0 0 
                                                       result-loops result-3d-curves)))
        (when (/= status iw-ok)
          (error "iwface-createorientedtrimboundary: IwStatus not OK"))
        (own-native-curves (extract-tarraybsplinecurvep result-3d-curves))))))


(defun face-estimated-area (geometry-kernel face)
  "Number. The estimate SmBrep::ComputePreciseProperties hands each face,
(largest bounding-box side)^2 / 100, from the box of FACE's surface.  The
face integration scales its error control by it; on SMLib 10 an estimate
of 0 leaves that control purely relative, which fails on faces with a
moment near zero."
  (destructuring-bind (min max)
      (bounding-box geometry-kernel
                    (get-nurbs-from-surface geometry-kernel (get-surface-from-face geometry-kernel face)))
    (let ((side (max (- (get-x max) (get-x min)) (- (get-y max) (get-y min)) (- (get-z max) (get-z min)))))
      (/ (* side side) 100d0))))


(defmethod face-compute-precise-properties ((geometry-kernel geometry-kernel) 
                                            face 
                                            desired-accuracy 
                                            origin 
                                            estimated-area 
                                            face-thickness)
  (let ((orientation 1)
        (desired-accuracy (coerce desired-accuracy 'double-float))
        (origin (iw-make-point3d (get-x origin) (get-y origin) (get-z origin)))
        (estimated-area (coerce (if (plusp estimated-area)
                                    estimated-area
                                    (face-estimated-area geometry-kernel face))
                                'double-float))
        (face-thickness (coerce face-thickness 'double-float)))

    (uffi:with-foreign-objects ((delta-area :double)(delta-volume :double))
      (let ((delta-moments (make-tarraypoint3d (make-list 8 :initial-element (iw-make-point3d 0.0 0.0 0.0)))))
        (let ((status (iwface-compute-precise-properties face orientation desired-accuracy origin estimated-area
                                                         face-thickness delta-area delta-volume delta-moments)))
          (when (/= status iw-ok)
            (error "compute-precise-properties: IwStatus not OK"))
          (let ((values 
                 (list (uffi:deref-pointer delta-area :double) (uffi:deref-pointer delta-volume :double) 
                       (mapcan #'(lambda(key value)
                                   (list key value))
                               (list :area-static-moments :area-moments-of-inertia :area-products-of-inertia 
				     :area-second-moment-about-coordinate-axii
                                     :volume-static-moments :volume-moments-of-inertia :volume-products-of-inertia 
				     :volume-second-moment-about-coordinate-axii)
                               (mapcar #'iw-point3d-to-gdl  (extract-tarraypoint3d delta-moments))))))
            (delete-tarraypoint3d delta-moments)
            (apply #'values values)))))))


(defmethod get-surface-from-face ((geometry-kernel geometry-kernel) face)
  (let ((surface-iw (tag-pointer (iw-face-get-surface face) 'iw-bsplinesurface)))
    (when (null-pointer-p surface-iw)
      (error "Unable to extract IwBSplineSurface from face ~s, please contact Genworks with these inputs...~%"
             face))
    
    ;;
    ;; Causes seg viol.
    ;;
    #+nil
    (finalize surface-iw #'(lambda(object)
                             (delete-iwbsplinesurface object)))
    
    surface-iw))


(defmethod get-edges-from-face ((geometry-kernel geometry-kernel) face)
  (let ((edges (make-tarrayedgep))) 
    (iw-face-get-edges face edges) 
    
    (let ((result (extract-tarrayedgep edges)))
      (delete-tarrayedgep edges)
      result)))

(defmethod make-linear-swept-brep ((geometry-kernel geometry-kernel) facial-brep vector distance)
  (let ((vector (scalar*vector distance (unitize-vector vector))))
    (let ((brep (tag-pointer 
                 (iw-linear-sweep (iw-context geometry-kernel) facial-brep 
                                  (get-x vector) (get-y vector) (get-z vector)) 'iw-brep)))
      (if brep
          (progn 
            (finalize brep #'(lambda(res) 
                                 (when  *debug?* (format t "Deleting swept b-rep ~a.~%" res))
                                 (delete-iwbrep* res)))
            brep)
        (error "iw-linear-sweep failed to produce a result.")))))
      

(defmethod make-transformed-brep ((geometry-kernel geometry-kernel) old-brep 
                                  &key translation x-vector y-vector scale-vector
                                       sew-and-orient? shrink?)
  (let ((x (get-x translation))
        (y (get-y translation))
        (z (get-z translation))
        (xx (get-x x-vector))
        (xy (get-y x-vector))
        (xz (get-z x-vector))
        (yx (get-x y-vector))
        (yy (get-y y-vector))
        (yz (get-z y-vector))
        (sx (when scale-vector (get-x scale-vector)))
        (sy (when scale-vector (get-y scale-vector)))
        (sz (when scale-vector (get-z scale-vector))))

    (let ((brep 
           (if scale-vector
               (iw-brep-make-scaled-transformed-copy 
                (iw-context geometry-kernel) (the-object old-brep %native-brep%) x y z xx xy xz yx yy yz sx sy sz)
             (iw-brep-make-transformed-copy (iw-context geometry-kernel) (the-object old-brep %native-brep%) 
                                            x y z xx xy xz yx yy yz))))
      
      
      (if (not (null-pointer-p brep))
          (progn
            (when sew-and-orient?
              (let ((sew-orient-status (iwbrep-sew-and-orient brep)))
                (when *debug?* (print-variables sew-orient-status))))

            (when shrink?
              (let ((shrink-status (iwbrep-shrink-geometry brep)))
                (when *debug?* (print-variables shrink-status))))
            
            
            (finalize brep #'(lambda(res) 
                               (when  *debug?* (format t "Deleting transformed b-rep ~a.~%" res))
                               (delete-iwbrep* res)))
            
            brep)
        (error "iw-brep-make-transformed-copy failed to produce a result.")))))


(defmethod make-stitched-solid-brep ((geometry-kernel geometry-kernel) 
				       &key surfaces proper-faces (tolerance *3d-tolerance-default*)
					 (shrink? nil))
    (declare (ignore proper-faces)) ;; flag -- use copy-faces to get the faces into the new brep.
    (let ((brep (make-brep geometry-kernel :tolerance tolerance)))
      (dolist (surface surfaces) (create-face-from-surface brep surface))
      ;;(iwbrep-sew-and-orient brep)
      (iwbrep-sew-and-orient-with-tolerance brep tolerance)
      (when shrink? (iwbrep-shrink-geometry brep))
      brep))



(defmethod make-blended-brep ((geometry-kernel geometry-kernel) brep &key default-radius specs)
  
  (let ((result 
         (tag-pointer 
          ;; the kernel entry reads the edge indices and keeps nothing of
          ;; them: their array is deleted when the call is done.  Until
          ;; 2026-12-05 it never was.
          (with-native-array (edge-indices
                              (make-tarrayulong
                               (or (mapcar #'(lambda(edge) (the-object edge index))
                                           (getf specs :edges))
                                   (list-of-numbers 0 (1- (the-object brep edges number-of-elements)))))
                              delete-tarrayulong)
            (iw-brep-fillet 
             (iw-context geometry-kernel) 
             (the-object brep %native-brep%) (to-double-float default-radius)
             edge-indices))
          'iw-brep)))
    
    (when (null-pointer-p (tagged-pointer-address result))
      (error "Bummer! Failed to make blended solid for ~s~%" brep))
    
    (let ((attribute (iwaobject-findattribute result (attribute-type :iw-ai-user-1))))
      (if (null-pointer-p attribute) (warn "NULL attribute on blend result ~s" result)
        (iwaobject-removeattribute result attribute)))

    (let ((brep-id (read-from-string (subseq (string (gensym)) 1))))
      (iwaobject-addlong result (iw-context geometry-kernel) brep-id))
    
    (finalize result #'(lambda(res) 
                         (when  *debug?* (format t "Deleting blended b-rep ~a.~%" res))
                         (delete-iwbrep* res)))
    
    result))



(defun create-face-from-surface (brep surface)
  
  (let ((surface (iw-copy-surface (kernel-native-surface-iw *smlib-geometry-kernel* surface))))
    (let ((status (iw-brep-create-face-from-surface brep surface)))
      (when (/= status iw-ok) 
        (print-variables status) (error "create-face-from-surface: IwStatus not OK")))))
  
  



(defparameter *dropped-curve-in-pieces?* t
  "True in an smlib system whose kernel library, built from smlib/kernel/
of the same tree, drops a curve that crosses the seam of a closed surface
or runs off an edge as one uv curve for each stretch within the surface's
parameter domain.  Until 2026-12-03 the library answered such a curve
with no curves and no error.  A test of the new answer looks for this
variable and stands aside where it is not defined.")

(defparameter *drop-curve-tolerance* 0.001
  "The distance in model units drop-curve allows the SMLib kernel between a
dropped curve and the exact normal projection of the curve onto the surface.
A curve that drop-curve breaks at a seam may also stop this much short of
the seam on either side of it (see drop-curve-seam-stretch).")

(defparameter *drop-curve-seam-samples* 64
  "How many equal stretches of its parameter range drop-curve divides a curve
into when it looks for the places where the curve's closest points on a
closed surface cross the surface's seam.  The closest points of a stretch
must go less than half way round the surface for a crossing in it to be
seen.")

(defun drop-curve-stretch (geometry-kernel iw-surface iw-curve-in start end)
  "List of native uv curves. The kernel library's drop of the stretch from
parameter START to END of IW-CURVE-IN onto IW-SURFACE, empty when the
library makes none.  The native array the library puts the curves in is
deleted before this returns, by whatever way it returns; the curves are
not the array's and stay.  Until 2026-12-05 the array was never deleted:
one leaked for each stretch dropped."
  (let ((iw-extent2d (iw-surface-get-natural-uv-domain iw-surface))
        (iw-extent1d (iw-make-extent1d (to-double-float start) (to-double-float end)))
        (curves-out (make-tarraybsplinecurvep nil)))
    (unwind-protect
         (uffi:with-foreign-object (max-distance-to-surface :double)
           (uffi:with-foreign-object (theoretical-deviation :double)
             (let ((status (iw-surface-drop-curve iw-surface
                                                  (iw-context geometry-kernel)
                                                  iw-extent2d
                                                  iw-curve-in
                                                  iw-extent1d
                                                  (to-double-float *drop-curve-tolerance*)
                                                  max-distance-to-surface
                                                  theoretical-deviation
                                                  curves-out)))
               (when (/= status iw-ok)
                 (error "drop-curve: IwStatus not OK"))
               (extract-tarraybsplinecurvep curves-out))))
      (delete-tarraybsplinecurvep curves-out)
      ;; the surface's domain was allocated for this call
      (delete-iwextent2d iw-extent2d))))

(defun drop-curve-seam-stretch (geometry-kernel iw-surface iw-curve-in curve start end
                                start-at-seam? end-at-seam?)
  "List of native uv curves, empty when the kernel library makes none. The
drop of the stretch from parameter START to END of CURVE, whose native curve
is IW-CURVE-IN, onto IW-SURFACE, where START-AT-SEAM? and END-AT-SEAM? say
which ends are where the closest points of CURVE cross a seam of the
surface.  Within about the library's own tolerance of a seam, the side a
point of the surface is on is not well defined, and the library may take a
stretch ending there for one that crosses the seam and make nothing.  Such a
stretch is asked for again with those ends moved away from the seam by a
margin, a growing fraction of the curve's parameter range, for as long as
the curve moves less than *drop-curve-tolerance* over the margin."
  (let ((range (- (the-object curve u2) (the-object curve u1))))
    (do ((fraction 0d0 (if (zerop fraction) 1d-9 (* fraction 10)))
         (curves nil))
        (curves curves)
      (let* ((margin (* fraction range))
             (from (if start-at-seam? (+ start margin) start))
             (to (if end-at-seam? (- end margin) end)))
        (when (or (>= from to)
                  (and start-at-seam?
                       (> (3d-distance (the-object curve (point start)) (the-object curve (point from)))
                          *drop-curve-tolerance*))
                  (and end-at-seam?
                       (> (3d-distance (the-object curve (point end)) (the-object curve (point to)))
                          *drop-curve-tolerance*)))
          (return nil))
        (setq curves (drop-curve-stretch geometry-kernel iw-surface iw-curve-in from to))))))

(defun drop-curve-closest-uv (geometry-kernel curve surface parameter)
  "List of two numbers, or nil. The u and v of the point of SURFACE closest to
the point of CURVE at PARAMETER."
  (let* ((point (the-object curve (point parameter)))
         (solutions (surface-drop-point geometry-kernel surface point
                                        :3d-tolerance *3d-tolerance-default*)))
    (least #'(lambda (uv) (3d-distance point (the-object surface (point (first uv) (second uv)))))
           solutions)))

(defun drop-curve-closed-directions (surface tolerance)
  "List of (index period) for each of u (index 0) and v (index 1) in which
SURFACE is closed: its points at the least and the greatest value of that
parameter are within TOLERANCE of each other all along the other one."
  (let ((u-min (the-object surface u-min)) (u-max (the-object surface u-max))
        (v-min (the-object surface v-min)) (v-max (the-object surface v-max)))
    (flet ((closed? (point-at across-min across-max)
             (every #'(lambda (fraction)
                        (let ((across (+ across-min (* fraction (- across-max across-min)))))
                          (< (3d-distance (funcall point-at t across) (funcall point-at nil across))
                             tolerance)))
                    (list 0 1/4 1/2 3/4 1))))
      (append (when (closed? #'(lambda (low? v) (the-object surface (point (if low? u-min u-max) v)))
                             v-min v-max)
                (list (list 0 (- u-max u-min))))
              (when (closed? #'(lambda (low? u) (the-object surface (point u (if low? v-min v-max))))
                             u-min u-max)
                (list (list 1 (- v-max v-min))))))))

(defun drop-curve-bisect-seam (geometry-kernel curve surface index before after from to)
  "Cons of two parameters of CURVE between BEFORE and AFTER, next to each
other in floating point, the closest point on SURFACE of the first having
its INDEX-th surface parameter nearer FROM, and of the second nearer TO."
  (do ((before (to-double-float before)) (after (to-double-float after)))
      ((let ((middle (/ (+ before after) 2)))
         (or (<= middle before) (>= middle after)))
       (cons before after))
    (let* ((middle (/ (+ before after) 2))
           (uv (drop-curve-closest-uv geometry-kernel curve surface middle))
           (value (nth index uv)))
      (if (and uv (< (abs (- value from)) (abs (- value to))))
          (setq before middle)
          (setq after middle)))))

(defun drop-curve-seam-crossings (geometry-kernel curve surface)
  "List of (before . after), one for each place where the closest points of
CURVE on SURFACE cross a seam of the surface, in the order of the curve's
parameter. BEFORE and AFTER are parameters of CURVE next to each other in
floating point, whose closest points lie on the two sides of the seam."
  (let ((closed (drop-curve-closed-directions surface *drop-curve-tolerance*)))
    (when closed
      (let* ((u1 (to-double-float (the-object curve u1)))
             (u2 (to-double-float (the-object curve u2)))
             (samples *drop-curve-seam-samples*)
             (parameters (mapcar #'(lambda (n) (+ u1 (* (/ n samples) (- u2 u1))))
                                 (list-of-numbers 0 samples)))
             (uvs (mapcar #'(lambda (parameter) (drop-curve-closest-uv geometry-kernel curve surface parameter))
                          parameters)))
        (when (every #'identity uvs)
          (sort (mapcan #'(lambda (before after before-uv after-uv)
                            (mapcan #'(lambda (direction)
                                        (destructuring-bind (index period) direction
                                          (let ((from (nth index before-uv)) (to (nth index after-uv)))
                                            (when (> (abs (- to from)) (/ period 2))
                                              (list (drop-curve-bisect-seam geometry-kernel curve surface
                                                                            index before after from to))))))
                                    closed))
                        (butlast parameters) (rest parameters) (butlast uvs) (rest uvs))
                #'< :key #'first))))))

(defun drop-curve-negligible-stretch? (curve start end)
  "True when CURVE, from parameter START to END, stays within
*drop-curve-tolerance* of its point at START."
  (let ((from (the-object curve (point start))))
    (every #'(lambda (fraction)
               (<= (3d-distance from (the-object curve (point (+ start (* fraction (- end start))))))
                   *drop-curve-tolerance*))
           '(1/4 1/2 3/4 1))))

(defun drop-curve-stretches (curve u1 u2 crossings)
  "List of (start end start-at-seam? end-at-seam?), one for each stretch of
CURVE that drop-curve drops by itself: from U1 to the first of CROSSINGS (as
drop-curve-seam-crossings lists them), between each two, and from the last
to U2, the four values being drop-curve-seam-stretch's last four arguments.

A stretch over which the curve moves no further than *drop-curve-tolerance*
is left out.  A curve that passes over the corner of a surface closed in
both directions (a torus) crosses both seams at one place, and the two
crossings, found one seam at a time, have between them a stretch some 1e-8
of the parameter range long, or none, or less than none when they overlap;
a crossing right at an end of the curve leaves the same between it and that
end.  The kernel library makes nothing of such a stretch, and until
2026-12-05 the whole drop was then an error.  What is left out is shorter
than the gap drop-curve already allows at a seam.  When every stretch is
that short, all are kept."
  (let* ((at-seam (make-list (length crossings) :initial-element t))
         (stretches (mapcar #'list
                            (cons u1 (mapcar #'rest crossings))
                            (append (mapcar #'first crossings) (list u2))
                            (cons nil at-seam)
                            (append at-seam (list nil)))))
    (or (remove-if #'(lambda (stretch)
                       (drop-curve-negligible-stretch? curve (first stretch) (second stretch)))
                   stretches)
        stretches)))

;;
;; A curve that crosses the seam of a closed surface is dropped by the
;; library's DropAndTrimCurve (the wrapper falls back on it when DropCurve
;; gives nothing), which finds where to break the curve by intersecting it
;; with the surface's boundary curves, the seam among them.  A curve that
;; lies off the surface never meets the seam, so it is not broken there,
;; and the library answers success with no curves.  drop-curve then breaks
;; the curve itself where its closest points on the surface cross the seam,
;; drops each stretch, and answers the stretches' curves in order.  A
;; curve it still cannot drop is an error, never an empty answer.
;;
(defmethod drop-curve ((geometry-kernel geometry-kernel) curve-in surface)
  (let* ((iw-surface (kernel-native-surface-iw geometry-kernel surface))
         (iw-curve-in (kernel-native-curve-iw geometry-kernel curve-in))
         (u1 (the-object curve-in u1))
         (u2 (the-object curve-in u2))
         (whole (drop-curve-stretch geometry-kernel iw-surface iw-curve-in u1 u2)))
    (if whole
        whole
        (let* ((crossings (drop-curve-seam-crossings geometry-kernel curve-in surface))
               (pieces (when crossings
                         (mapcar #'(lambda (stretch)
                                     (destructuring-bind (start end start-at-seam? end-at-seam?) stretch
                                       (drop-curve-seam-stretch geometry-kernel iw-surface iw-curve-in curve-in
                                                                start end start-at-seam? end-at-seam?)))
                                 (drop-curve-stretches curve-in u1 u2 crossings)))))
          (cond ((null crossings)
                 (error "drop-curve: the geometry kernel drops no part of ~s onto ~s." curve-in surface))
                ((some #'null pieces)
                 (error "drop-curve: ~s crosses the seam of ~s ~a time~:p, and the geometry kernel
drops ~a of the ~a stretches between the crossings onto it."
                        curve-in surface (length crossings)
                        (count-if-not #'null pieces) (length pieces)))
                (t (apply #'append pieces)))))))



(defmethod surface-drop-point ((geometry-kernel geometry-kernel) surface point &key 3d-tolerance)
  (let ((surface (kernel-native-surface-iw geometry-kernel surface))
        (point (iw-make-point3d (get-x point) (get-y point) (get-z point)))
        (3d-tolerance (to-double-float 3d-tolerance))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (let ((status (iwsurface-global-point-solve surface point iw-solver-operation-type#iw-so-normalize 
						3d-tolerance solutions)))
      (when (/= status iw-ok) (error "surface-drop-point: IwStatus not OK")))
    (extract-iw-solution-value-array solutions :number-of-objects 2)))




(defmethod global-surface-curve-solve ((geometry-kernel geometry-kernel) surface &key curve operation-type 
				       (distance-tolerance *3d-tolerance-default*))
  (let ((surface (kernel-native-surface-iw geometry-kernel surface))
        (curve (kernel-native-curve-iw geometry-kernel curve))
        (operation-type (symbol-value (glisp:intern (make-keyword (string-append "iw-solver-operation-type#iw-so-" 
										 (string operation-type))) :smlib)))
        (solutions (iw-make-solutions-array  (iw-context geometry-kernel) 10)))
    (let ((status (iwsurface-global-curve-solve surface curve operation-type distance-tolerance solutions)))
      (when (/= status iw-ok) (error "iwsurface-global-curve-solve: IwStatus not OK"))
      (extract-iw-solution-value-array solutions :number-of-objects 3))))



(defmethod in? ((geometry-kernel geometry-kernel) brep point)
  ;;
  ;; True for a point on a face, an edge or a vertex of BREP or in a
  ;; region of it that is filled; nil for a point outside it or in a void
  ;; inside it.  The kernel is asked once, and when it cannot say that is
  ;; an error and not an answer.  Until 2026-12-06 the kernel library had
  ;; no such entry and this ended in the Lisp's error for a C function
  ;; that is not there.
  ;;
  (let ((result (iw-brep-point-classify (the-object brep %native-brep%)
                                        (iw-make-point3d (get-x point) (get-y point) (get-z point)))))
    (when (minusp result)
      (error "in?: the kernel could not classify the point ~s with respect to ~s" point brep))
    (plusp result)))

(defmethod global-surface-surface-solve ((geometry-kernel geometry-kernel) surface &key other-surface operation-type 
					 (distance-tolerance *3d-tolerance-default*))
  (let ((surface (kernel-native-surface-iw geometry-kernel surface))
        (other-surface (kernel-native-surface-iw geometry-kernel other-surface))
        (operation-type (symbol-value (glisp:intern (make-keyword (string-append "iw-solver-operation-type#iw-so-" 
										 (string operation-type))) :smlib)))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (let ((status (iwsurface-global-surface-solve surface other-surface operation-type distance-tolerance solutions)))
      (when (/= status iw-ok) (error "iwsurface-global-surface-solve: IwStatus not OK"))
      (extract-iw-solution-value-array solutions :number-of-objects 4))))




(defmethod global-brep-brep-solve ((geometry-kernel geometry-kernel) brep 
                                   &key other-brep operation-type (distance-tolerance *3d-tolerance-default*))
  ;;
  ;; The kernel entry is handed copies of the two breps, which it neither
  ;; keeps nor deletes, and each solution read from the array it fills is a
  ;; copy made for this caller.  The point is read from the first solution
  ;; while the copies of the breps are still there; then the solutions and
  ;; the copies are deleted, however this is left.  Until 2026-12-05 none of
  ;; them ever was.
  ;;
  (let ((operation-type (symbol-value (glisp:intern (make-keyword (string-append "iw-solver-operation-type#iw-so-" 
                                                                           (string operation-type))) :smlib)))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (with-native-object (brep (iwbrep-copy (iw-context geometry-kernel) (the-object brep %native-brep%))
                              delete-iwbrep*)
      (with-native-object (other-brep (iwbrep-copy (iw-context geometry-kernel)
                                                   (the-object other-brep %native-brep%))
                                      delete-iwbrep*)
        (let ((status (iwbrep-global-brep-solve brep other-brep operation-type 
                                                distance-tolerance solutions)))
          (when (/= status iw-ok) (error "iwbrep-global-brep-solve: IwStatus not OK"))
          (let ((try (extract-iw-solution-array solutions)))
            (unwind-protect
                 (let ((solution (first try))
                       (result-point (iw-make-point3d 0.0 0.0 0.0))
                       (result-param (iw-make-point3d 0.0 0.0 0.0)))
                   (let ((status (iwsolution-getpoint solution result-point result-param)))
                     (unless (= status iw-ok)
                       (error "Brep-brep solve failed.~%"))
                     (values (iw-point3d-to-gdl result-point)
                             (iw-point3d-to-gdl result-param))))
              (mapc #'iwsolution-finalize try))))))))




(defmethod surface-evaluate-geometric ((geometry-kernel geometry-kernel) surface u v)
  (let ((u (to-double-float u))
        (v (to-double-float v)))
    (let ((surface (kernel-native-surface-iw geometry-kernel surface))
          (point2d (iw-make-point2d u v))
          (u-from-left 1) (v-from-left 1)
          (first-fund-form (iw-make-point3d 0.0 0.0 0.0))
          (second-fund-form (iw-make-point3d 0.0 0.0 0.0))
          (principle-curvature-vector-1 (iw-make-point3d 0.0 0.0 0.0))
          (principle-curvature-vector-2 (iw-make-point3d 0.0 0.0 0.0)))
      (uffi:with-foreign-objects ((gaussian-curvature :double) 
                                  (normal-curvature :double)
                                  (principle-curvature-1 :double)
                                  (principle-curvature-2 :double))
      
        (let ((status (iwsurface-evaluate-geometric surface point2d u-from-left v-from-left 
                                                    gaussian-curvature normal-curvature principle-curvature-1 
						    principle-curvature-2
                                                    first-fund-form second-fund-form principle-curvature-vector-1 
						    principle-curvature-vector-2)))
          (when (/= status iw-ok) (error "iwsurface-evaluate-geometric: IwStatus not OK"))
          (values (uffi:deref-pointer gaussian-curvature :double) (uffi:deref-pointer normal-curvature :double)
                  (uffi:deref-pointer principle-curvature-1 :double) 
		  (uffi:deref-pointer principle-curvature-2 :double)))))))

(defmethod surface-global-line-intersect ((geometry-kernel geometry-kernel) surface point vector 
					  &key (distance-tolerance *3d-tolerance-default*))
  (let ((surface (kernel-native-surface-iw geometry-kernel surface))
        (point (iw-make-point3d (get-x point) (get-y point) (get-z point)))
        (vector (iw-make-point3d (get-x vector) (get-y vector) (get-z vector)))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (let ((status (iwsurface-global-line-intersect surface point vector distance-tolerance solutions)))
      (when (/= status iw-ok) (error "iwsurface-global-line-intersect: IwStatus not OK"))
      (mapcar #'rest (extract-iw-solution-value-array solutions :number-of-objects 3)))))


(defmethod surface-get-domain-components ((geometry-kernel geometry-kernel) surface)
  (let ((surface (kernel-native-surface-iw geometry-kernel surface)))
    (uffi:with-foreign-objects ((umin :double) (vmin :double) (umax :double) (vmax :double))
      (iwsurface-get-domain-components surface umin vmin umax vmax)
      (let ((umin (uffi:deref-pointer umin :double))
            (vmin (uffi:deref-pointer vmin :double))
            (umax (uffi:deref-pointer umax :double))
            (vmax (uffi:deref-pointer vmax :double)))
        (list :min (make-point umin vmin) :max (make-point umax vmax))))))

(defmethod project-curve ((geometry-kernel geometry-kernel) curve-in surface projection-vector
                          approximation-tolerance angle-tolerance-radians)
  (let ((iw-surface (kernel-native-surface-iw geometry-kernel surface))
        (cr-curve-to-project (kernel-native-curve-iw geometry-kernel curve-in))
        (cr-projection-vector (iw-make-point3d (get-x projection-vector)
                                               (get-y projection-vector)
                                               (get-z projection-vector)))
        (cp-d-opt-projection-distance (uffi:make-null-pointer :double)))
    ;;
    ;; The surface's domain and the two arrays go back when the call is
    ;; done, however it ends.  Until 2026-12-05 the domain never did, and the
    ;; arrays only after a call that succeeded.
    ;;
    (with-natural-uv-domain (cr-uv-domain iw-surface)
      (with-native-array (p-opt-3d-projected-curves (make-tarraycurvep nil) delete-tarraycurvep)
        (with-native-array (p-opt-UV-projected-curves (make-tarraycurvep nil) delete-tarraycurvep)
          (uffi:with-foreign-objects ((cp-d-opt-3d-approximation-tol :double)
                                      (cp-d-opt-angle-tol-radians :double))
            ;; A tolerance not given goes to the kernel as a null pointer.  The
            ;; variables with-foreign-objects binds are not assigned to: CCL
            ;; binds them to stack blocks and does not allow it.
            (when approximation-tolerance
              (setf (uffi:deref-pointer cp-d-opt-3d-approximation-tol :double)
                    (to-double-float approximation-tolerance)))
            (when angle-tolerance-radians
              (setf (uffi:deref-pointer cp-d-opt-angle-tol-radians :double)
                    (to-double-float angle-tolerance-radians)))
    
            (let ((status (iw-surface-create-parallel-projection-curves iw-surface
                                                                        (iw-context geometry-kernel)
                                                                        cr-uv-domain
                                                                        cr-curve-to-project
                                                                        cr-projection-vector
                                                                        cp-d-opt-projection-distance
                                                                        (if approximation-tolerance
                                                                            cp-d-opt-3d-approximation-tol
                                                                            (uffi:make-null-pointer :double))
                                                                        (if angle-tolerance-radians
                                                                            cp-d-opt-angle-tol-radians
                                                                            (uffi:make-null-pointer :double))
                                                                        p-opt-3d-projected-curves
                                                                        p-opt-UV-projected-curves)))
              (when (/= status iw-ok) (error "project-curve: IwStatus not OK"))
              ;; the uv curves are answered; the 3D curves are not, and are
              ;; deleted by their finalizers as soon as they are garbage
              (let ((uv-curve-list (own-native-curves (extract-tarraycurvep p-opt-UV-projected-curves))))
                (own-native-curves (extract-tarraycurvep p-opt-3d-projected-curves))
                uv-curve-list))))))))



(defmethod surface-area ((geometry-kernel geometry-kernel) native-surface-iw desired-accuracy)
  (let ((desired-accuracy (coerce desired-accuracy 'double-float)))
    (with-natural-uv-domain (uv-domain native-surface-iw)
      (uffi:with-foreign-object (area :double)
        (let ((status (iw-surface-area native-surface-iw uv-domain  desired-accuracy area)))
          (when (/= status iw-ok) (print-variables status) (error "surface area: IwStatus not OK"))
          (uffi:deref-pointer area :double))))))


(defmethod get-surface-curve-intersection-points ((geometry-kernel geometry-kernel) surface curve &key 3d-tolerance)
  (let ((surface (kernel-native-surface-iw geometry-kernel surface))
        (curve (kernel-native-curve-iw geometry-kernel curve))
        (3d-tolerance (to-double-float 3d-tolerance))
        (solutions (iw-make-solutions-array (iw-context geometry-kernel) 10)))
    (let ((status (iwsurface-global-curve-intersect surface curve 3d-tolerance solutions)))
      (when (/= status iw-ok) (error "iwsurface-global-curve-intersect: IwStatus not OK")))
    (extract-iw-solution-value-array solutions :number-of-objects 3 :include-ends? t)))


(defmethod get-nurbs-from-surface ((geometry-kernel geometry-kernel) iw-surface)
  (handler-case
      (progn
	(assert (not (null-pointer-p iw-surface)))
	(iw-surface-get-nurbs-pointer iw-surface))
    (error (e)
      (declare (ignore e))
      (warn "null pointer passed to smlib::get-nurbs-from-surface.~%")
      nil)))


(defmethod intersect-surface-with-plane ((geometry-kernel geometry-kernel) surface plane-normal plane-point
                                         &key (3d-approximation-tolerance *3d-approximation-tolerance-default*)
                                              (angle-tolerance-radians *angle-tolerance-radians-default*)
                                              finalize-on)
  ;;
  ;; The curves are the caller's: each is answered with a finalizer that
  ;; deletes it.  The surface's domain and the two arrays, which only carry
  ;; the curves, go back when the call is done, however it ends.  Until
  ;; 2026-12-05 nothing deleted the curves or the domain, and the arrays
  ;; were left to finalizers that were registered only when FINALIZE-ON was
  ;; given.  FINALIZE-ON is still accepted and no longer needed.
  ;;
  (declare (ignore finalize-on))
  (uffi:with-foreign-objects ((3d-approximation-tolerancep :double) (angle-tolerance-radiansp :double))
    (let ((context (iw-context geometry-kernel))
          (native-surface (kernel-native-surface-iw geometry-kernel surface))
          (plane-normal (iw-make-point3d (get-x plane-normal) (get-y plane-normal) (get-z plane-normal)))
          (plane-point (iw-make-point3d (get-x plane-point) (get-y plane-point) (get-z plane-point))))
      (setf (uffi:deref-pointer 3d-approximation-tolerancep :double) 3d-approximation-tolerance)
      (setf (uffi:deref-pointer angle-tolerance-radiansp :double) angle-tolerance-radians)
      (with-natural-uv-domain (extent native-surface)
        (with-native-array (3d-curve-array (make-tarraycurvep) delete-tarraycurvep)
          (with-native-array (uv-curve-array (make-tarraycurvep) delete-tarraycurvep)
            (let ((status (iw-surface-create-planar-section-curves native-surface
                                                                   context extent plane-point plane-normal
                                                                   3d-approximation-tolerancep angle-tolerance-radiansp
                                                                   3d-curve-array uv-curve-array)))
              (when (/= status iw-ok) (error "iw-surface-create-planar-section-curves: iwstatus not OK")))
            (values (own-native-curves (extract-tarraycurvep 3d-curve-array))
                    (own-native-curves (extract-tarraycurvep uv-curve-array))
                    (uffi:deref-pointer 3d-approximation-tolerancep :double)
                    (uffi:deref-pointer angle-tolerance-radiansp :double))))))))



(defmethod surface-create-silhouette-curves ((geometry-kernel geometry-kernel)
                                             &key surface eye-point-or-vector 
                                                  perspective? tolerance angle-tolerance)
  ;;
  ;; As intersect-surface-with-plane above: the curves are answered with
  ;; finalizers that delete them, and the surface's domain and the two
  ;; arrays go back when the call is done.  Until 2026-12-05 nothing deleted
  ;; the curves or the domain.
  ;;
  (let ((native-surface (kernel-native-surface-iw geometry-kernel surface))
        (context (iw-context geometry-kernel)))
    (with-natural-uv-domain (iw-extent2d native-surface)
      (with-native-array (curves (make-tarraycurvep) delete-tarraycurvep)
        (with-native-array (uv-curves (make-tarraycurvep) delete-tarraycurvep)
          (uffi:with-foreign-objects ((tolerance-p :double) (angle-tolerance-p :double))
            (setf (uffi:deref-pointer tolerance-p :double) (to-double-float tolerance))
            (setf (uffi:deref-pointer angle-tolerance-p :double) (to-double-float angle-tolerance))
            (let ((status (iw-surface-create-silhouette-curves native-surface
                                                               context
                                                               iw-extent2d
                                                               (iw-make-point3d (get-x eye-point-or-vector)
                                                                                (get-y eye-point-or-vector)
                                                                                (get-z eye-point-or-vector))
                                                               (if perspective? 1 0)
                                                               tolerance-p
                                                               angle-tolerance-p
                                                               curves
                                                               uv-curves)))
              (when (/= status iw-ok) (error "iw-surface-create-planar-section-curves: iwstatus not OK")))
            (values (own-native-curves (extract-tarraycurvep curves))
                    (own-native-curves (extract-tarraycurvep uv-curves))
                    (uffi:deref-pointer tolerance-p :double)
                    (uffi:deref-pointer angle-tolerance-p :double))))))))


;;
;; Hidden-line curves of a whole brep for one viewing direction, via
;; IwHCR (IwBrep_HiddenLineCurves in c++-wrappers.cpp).  A skeleton,
;; live only with :smlib-hcr on *features* -- see iw-calls.lisp.
;; VIEW-VECTOR is the direction
;; of looking; surf:hidden-line-curves reverses Gendl's model-to-eye
;; projection-vector before calling.  Returns the visible curve
;; intervals as native IwCurve pointers, the same shape as the first
;; value of surface-create-silhouette-curves.
;;
#+smlib-hcr
(defmethod brep-hidden-line-curves ((geometry-kernel geometry-kernel)
                                    &key brep view-vector
                                         (tolerance 0.0)
                                         (angle-tolerance *angle-tolerance-radians-default*)
                                         (display-seams? t)
                                         (display-smooth-edges? nil))
  (let ((curves (tag-pointer (make-tarraycurvep) 'iw-tarraycurvep))
        (context (iw-context geometry-kernel)))
    (let ((status (iwbrep-hidden-line-curves (the-object brep %native-brep%)
                                             context
                                             (iw-make-point3d (get-x view-vector)
                                                              (get-y view-vector)
                                                              (get-z view-vector))
                                             (to-double-float tolerance)
                                             (to-double-float angle-tolerance)
                                             (if display-seams? 1 0)
                                             (if display-smooth-edges? 1 0)
                                             curves)))
      (when (/= status iw-ok) (error "iwbrep-hidden-line-curves: iwstatus ~a not OK" status)))
    (finalize curves
              #'(lambda(obj)
                  (when *iw-debug?*
                    (format t "Deleting curves from hidden-line-curves~%"))
                  (delete-tarraycurvep obj)))
    (extract-tarraycurvep curves)))


;;IwMerge


(defmethod closed-boolean-separate-operation ((geometry-kernel geometry-kernel) 
                                              &key first-brep
                                                   other-brep
                                                   approximation-tolerance
                                                   angle-tolerance
                                                   sew-and-orient?
                                                   manifold?
                                                   &allow-other-keys)
  
  (declare (ignore manifold?))

  ;;
  ;; The kernel entry is handed a copy of each brep.  When it succeeds the
  ;; kernel has deleted both; when it fails it has deleted neither (see
  ;; closed-boolean-operation), and they are deleted here.  Until 2026-12-05
  ;; a failure left both allocated.
  ;;
  (let (;; asked for before anything is copied: an object that is no brep
        ;; signals its error here
        (natives (list (the-object first-brep %native-brep%) (the-object other-brep %native-brep%)))
        (copies nil)
        (in-kernel? nil)
        ;; the kernel entry answers an array of its own; until 2026-12-05 one
        ;; was made here first, replaced by that answer and never given back
        (result-array nil))

    (unwind-protect
         (progn
           (dolist (native natives)
             (setq copies (nconc copies (list (iwbrep-copy (iw-context geometry-kernel) native)))))

           (setq in-kernel? t)
           (setq result-array (closed-boolean-separate (iw-context geometry-kernel)
                                                       (first copies)
                                                       (second copies)
                                                       approximation-tolerance
                                                       angle-tolerance))
           (setq in-kernel? nil)
    
           (if (null-pointer-p result-array)
               (error "Bummer! The extract-separate operation failed.~%")
               (let ((breps (progn
                              ;; the kernel has deleted both copies
                              (setq copies nil)
                              (mapcar #'(lambda(address)
                                          (tag-pointer address 'iw-brep))
                                      (extract-tarraybrepp (tag-pointer  result-array 'iw-tarraybrepp))))))
        
                 (dolist (brep breps)  
          
                   (when sew-and-orient?
                     (iwbrep-sew-and-orient brep)
                     (iwbrep-shrink-geometry brep))
                   (let ((brep-id (read-from-string (subseq (string (gensym)) 1))))
                     (iwaobject-addlong brep (iw-context geometry-kernel) brep-id))
          

                   (finalize brep #'(lambda(res)
                                      (when *debug?* (format t "Deleting merged b-rep ~a.~%" res))
                                      (delete-iwbrep* (tagged-pointer-address res)))))
        
                 ;; The array is the kernel entry's own copy of its list of the
                 ;; breps, made for this caller.  The breps have their finalizers;
                 ;; the array goes back now.  Until 2026-12-05 it never did.
                 (delete-tarraybrepp result-array)
        
                 breps)))

      ;; A call that was left with the kernel still in it (an error signaled
      ;; from inside the kernel) leaves the copies in a state nothing is
      ;; known of: those are left alone.
      (unless in-kernel?
        (dolist (copy copies)
          (delete-iwbrep* copy))))))

                


(defmethod closed-boolean-operation ((geometry-kernel geometry-kernel) 
                                     &key first-brep
                                          rest-breps
                                          operation
                                          approximation-tolerance
                                          angle-tolerance
                                          sew-and-orient?
                                          manifold?
                                          ;;object
                                          )
  
  (declare (ignore sew-and-orient? manifold?))

  ;;
  ;; A copy is made of every brep, and the first is combined with each of
  ;; the others in turn.  An operation that succeeds answers its first
  ;; operand, changed in place, and the kernel has deleted the second.  One
  ;; that fails has deleted neither: SmMerge::ManifoldBoolean (usd-brep,
  ;; SmMerge.cpp) deletes its other brep as the last thing it does before
  ;; it answers success, and returns from every error before that.  So when
  ;; an operation fails, or an error is signaled anywhere else on the way,
  ;; the copies no operation has consumed are deleted here: the two
  ;; operands, and the copies not reached yet.  Until 2026-12-05 they were
  ;; all left allocated, as the one copy made was when a later object
  ;; turned out to be no brep; and with no brep to combine the first with,
  ;; the copy of the first was left and nil was answered or finalized.
  ;;
  (unless rest-breps
    (error "closed-boolean-operation needs a brep to combine the first with, and was given none."))

  (let ((operation (symbol-value (glisp:intern (make-keyword (string-append "iw-boolean-operation-type#" 
									      (string operation))) :smlib)))
        ;; asked for before anything is copied: an object that is no brep
        ;; signals its error here
        (natives (cons (the-object first-brep %native-brep%) (mapsend rest-breps :%native-brep%)))
        ;; the copies no operation has consumed, the result so far first
        (copies nil)
        (in-kernel? nil))

    (unwind-protect
         (progn
           (dolist (native natives)
             (setq copies (nconc copies (list (iwbrep-copy (iw-context geometry-kernel) native)))))

           (loop while (rest copies)
                 do (setq in-kernel? t)
                    (let ((result (closed-boolean (iw-context geometry-kernel)
                                                  operation
                                                  (first copies)
                                                  (second copies)
                                                  approximation-tolerance
                                                  angle-tolerance)))
                      (setq in-kernel? nil)

                      (when (null-pointer-p result)
                        (error "Bummer, the boolean operation failed.~%"))

                      (setq copies (cons result (cddr copies)))))

           (let ((result-brep (tag-pointer (first copies) 'iw-brep)))
             ;; the result is its finalizer's from here
             (setq copies nil)
             (finalize result-brep #'(lambda(res)
                                       (when *debug?* (format t "Deleting boolean result ~a.~%" res))
                                       (delete-iwbrep*  res)))
             result-brep))

      ;; A call that was left with the kernel still in it (an error signaled
      ;; from inside the kernel) leaves its two operands in a state nothing
      ;; is known of: those are left alone, and the copies after them go.
      (dolist (copy (if in-kernel? (cddr copies) copies))
        (delete-iwbrep* copy)))))



;;#+nil
(defmethod make-merge-container ((geometry-kernel geometry-kernel) 
                                 brep
                                 other-brep approximation-tolerance angle-tolerance)
  ;;
  ;; The kernel entry copies both breps for the merge to work on.  Until
  ;; 2026-12-05 it was handed a copy of BREP made here, which it copied in
  ;; its turn and which nothing ever deleted.
  ;;
  (let ((merge (new-iwmerge (iw-context geometry-kernel)
                            brep
                            other-brep (to-double-float approximation-tolerance)
                            (to-double-float angle-tolerance))))
    (when (null-pointer-p merge)
      (error "IwMerge allocation failed"))
    (let ((result (tag-pointer merge 'iw-merge)))
      (finalize result #'(lambda(res) (when *debug?* (format t "Deleting merge ~a.~%" res)) 
                                 (delete-iwmerge res)))
      result)))


;;#+nil
(defmethod do-boolean-merge-operation ((geometry-kernel geometry-kernel) merge-container 
                                       operation manifold? &key make-manifold?
                                                                sew-and-orient?)
  
  (let ((operation (symbol-value (glisp:intern (make-keyword (string-append "iw-boolean-operation-type#" 
                                                                      (string operation))) :smlib))))
    
    
    (let* ((pointer (progn  ;;bt:with-lock-held (*smlib-lock*)
		      (merge-manifold-boolean2 merge-container operation  (if manifold? 1 0))))
           (brep (if (null-pointer-p pointer)
                     (error "Bummer! The boolean operation failed. 
Try adjusting :approximation-tolerance or the :brep-tolerance of the upstream breps.")
                   (tag-pointer  pointer 'iw-brep))))
      
      
      
      (when make-manifold?
        (let ((new-brep (iwbrep-copy (iw-context geometry-kernel) brep)))
          (let ((status (iwbrep-make-manifold  new-brep 
                                               (uffi:make-null-pointer 'iw-tarrayregionp) 1)))
            (if (= status iw-ok)
                ;; The manifold copy takes the place of the merge's result,
                ;; which has no finalizer yet and is deleted here; a copy
                ;; that could not be made manifold is deleted instead.
                ;; Until 2026-12-05 neither was.
                (progn (format t "Manifold Success!~%")
                       (delete-iwbrep* brep)
                       (setq brep (tag-pointer new-brep 'iw-brep)))
                (progn (delete-iwbrep* new-brep)
                       (warn "Bummer! the make-manifold operation failed with code ~a~%" status))))))
      
      
      (when *debug?* (print-variables operation make-manifold? sew-and-orient?))
      
      (unless (and (eql operation smlib::iw-boolean-operation-type#merge)
                   (not make-manifold?)
                   (not sew-and-orient?))
        (let ((sew-orient-result (iwbrep-sew-and-orient brep)))
          (when *debug?* (print-variables sew-orient-result)))
        
        
        (let ((shrink-geom-result (iwbrep-shrink-geometry brep)))
          (when *debug?* (print-variables shrink-geom-result))))
      
      (let ((attribute (iwaobject-findattribute brep (attribute-type :iw-ai-user-1))))
        (if (null-pointer-p attribute) (warn "NULL attribute on boolean result ~s" brep)
          (iwaobject-removeattribute brep attribute)))
      
      
      (let ((brep-id (read-from-string (subseq (string (gensym)) 1))))
        (iwaobject-addlong brep (iw-context geometry-kernel) brep-id))
      
      (finalize brep #'(lambda(res)
                         (when *debug?* (format t "Deleting merged b-rep ~a.~%" res))
                         (delete-iwbrep* (tagged-pointer-address res))))
      

      
      brep)))


(defmethod brep-get-tolerance ((geometry-kernel geometry-kernel) brep)
  (iwbrep-gettolerance brep))

(defmethod brep-reset-tolerance ((geometry-kernel geometry-kernel) brep)
  (iwbrep-resettolerance brep))

(defmethod make-brep-manifold ((geometry-kernel geometry-kernel)
                               brep
                               &key finalize-on regions-to-keep keep-internal-faces?)

  (declare (ignore regions-to-keep))
  
  (let ((new-brep (iwbrep-copy (iw-context geometry-kernel) brep)))
    (let ((status (iwbrep-make-manifold new-brep
                                        (uffi:make-null-pointer 'iw-tarrayregionp)
                                        (if keep-internal-faces? 1 0))))
      (if (= status iw-ok)
          (progn (format t "Manifold Success!~%")
                 (when finalize-on 
                   (finalize finalize-on
                             #'(lambda(obj)
                                 (when *debug?* (format t "Deleting manifold b-rep for ~a.~%" obj))
                                 (delete-iwbrep*  new-brep
                                  ;;(tagged-pointer-address (the-object obj %native-brep%))
                                  ))))
                 new-brep)
          ;; the copy that could not be made manifold is of no use; until
          ;; 2026-12-05 it was left
          (progn (delete-iwbrep* new-brep)
                 (warn "Bummer! the make-manifold operation failed with code ~a~%" status)
                 brep)))))


(defmethod do-boolean-separate-operation ((geometry-kernel geometry-kernel)
                                          merge-container manifold? sew-and-orient?)
  (let ((result (merge-manifold-separate merge-container (if manifold? 1 0))))
    
    (if (null-pointer-p result)
        (error "Bummer! The extract-separate operation failed.~%")
      (let ((breps (extract-tarraybrepp (tag-pointer  result 'iw-tarraybrepp))))
        (dolist (brep breps)  
          (when sew-and-orient?
            (iwbrep-sew-and-orient brep)
            (iwbrep-shrink-geometry brep))
          (let ((brep-id (read-from-string (subseq (string (gensym)) 1))))
            (iwaobject-addlong brep (iw-context geometry-kernel) brep-id))
          (finalize brep #'(lambda(res)
                             (when *debug?* (format t "Deleting merged b-rep ~a.~%" res))
                             (delete-iwbrep* (tagged-pointer-address res))))) breps))))



;;tarray utilities
(defun make-tarrayulong (&optional list)
  (let ((array (new-tarrayulong (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayulong-add array e)) array))
(defun extract-tarrayulong (tarray)
  (let ((size (tarrayulong-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarrayulong-getat tarray i) result))))



(defun make-tarraylong (&optional list)
  (let ((array (new-tarraylong (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraylong-add array e)) array))
(defun extract-tarraylong (tarray)
  (let ((size (tarraylong-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraylong-getat tarray i) result))))




(defun make-tarraydouble (&optional list)
  (let ((array (new-tarraydouble (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraydouble-add array e)) array))
(defun extract-tarraydouble (tarray)
  (let ((size (tarraydouble-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraydouble-getat tarray i) result))))

(defun make-tarraybsplinecurvep (&optional list)
  (let ((array (new-tarraybsplinecurvep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraybsplinecurvep-add array e)) array))
;;
;; FLAG --maybe look at making more efficient for start and end
;;
;; FLAG -- look at propogating to other array extractors without needing too much code.
;;
(defun extract-tarraybsplinecurvep (tarray &optional (start 0) (end (tarraybsplinecurvep-getsize tarray)))
  (let ((size (tarraybsplinecurvep-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarraybsplinecurvep-getat tarray i) result))))
      (subseq all start end))))


(defun make-tarrayedgep (&optional list)
  (let ((array (new-tarrayedgep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayedgep-add array e)) array))
(defun extract-tarrayedgep (tarray &optional (start 0) (end (tarrayedgep-getsize tarray)))
  (let ((size (tarrayedgep-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarrayedgep-getat tarray i) result))))
      (subseq all start end))))

(defun make-tarrayvertexp (&optional list)
  (let ((array (new-tarrayvertexp (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayvertexp-add array e)) array))
(defun extract-tarrayvertexp (tarray &optional (start 0) (end (tarrayvertexp-getsize tarray)))
  (let ((size (tarrayvertexp-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarrayvertexp-getat tarray i) result))))
      (subseq all start end))))


(defun make-tarrayregionp (&optional list)
  (let ((array (new-tarrayregionp (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayregionp-add array e)) array))
(defun extract-tarrayregionp (tarray &optional (start 0) (end (tarrayregionp-getsize tarray)))
  (let ((size (tarrayregionp-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarrayregionp-getat tarray i) result))))
      (subseq all start end))))

(defun make-tarrayshellp (&optional list)
  (let ((array (new-tarrayshellp (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayshellp-add array e)) array))
(defun extract-tarrayshellp (tarray &optional (start 0) (end (tarrayshellp-getsize tarray)))
  (let ((size (tarrayshellp-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarrayshellp-getat tarray i) result))))
      (subseq all start end))))




(defun make-tarraycompositecurvep (&optional list)
  (let ((array (new-tarraycompositecurvep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraycompositecurvep-add array e)) array))

(defun extract-tarraycompositecurvep (tarray &optional (start 0) (end (tarraycompositecurvep-getsize tarray)))
  (let ((size (tarraycompositecurvep-getsize tarray)) result)
    (let ((all (dotimes (i size (nreverse result)) (push (tarraycompositecurvep-getat tarray i) result))))
      (subseq all start end))))


(defun make-tarraypoint3d (&optional list)
  (let ((array (new-tarraypoint3d (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraypoint3d-add array e)) array))
(defun extract-tarraypoint3d (tarray)
  "Pointers to the points of the native array TARRAY.  They point INTO the
array and are good only until it is deleted or changed: what is to outlive
the array is read with read-tarraypoint3d."
  (let ((size (tarraypoint3d-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraypoint3d-getat tarray i) result))))
(defun read-tarraypoint3d (tarray)
  "The points of the native array TARRAY as 3D points: copies, which do not
depend on the array."
  (mapcar #'iw-point3d-to-gdl (extract-tarraypoint3d tarray)))


(defun make-tarraypoint2d (&optional list)
  (let ((array (new-tarraypoint2d (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraypoint2d-add array e)) array))
(defun extract-tarraypoint2d (tarray)
  (let ((size (tarraypoint2d-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraypoint2d-getat tarray i) result))))


(defun make-tarraycurvep (&optional list)
  (let ((array (new-tarraycurvep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraycurvep-add array e)) array))
(defun extract-tarraycurvep (tarray)
  (let ((size (tarraycurvep-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraycurvep-getat tarray i) result))))

(defun make-tarraysurfacep (&optional list)
  (let ((array (new-tarraysurfacep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraysurfacep-add array e)) array))
(defun extract-tarraysurfacep (tarray)
  (let ((size (tarraysurfacep-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraysurfacep-getat tarray i) result))))

(defun make-tarraybrepp (&optional list)
  (let ((array (new-tarraybrepp (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarraybrepp-add array e)) array))
(defun extract-tarraybrepp (tarray)
  (let ((size (tarraybrepp-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarraybrepp-getat tarray i) result))))

(defun make-tarrayassemblyinstancep (&optional list)
  (let ((array (new-tarrayassemblyinstancep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayassemblyinstancep-add array e)) array))
(defun extract-tarrayassemblyinstancep (tarray)
  (let ((size (tarrayassemblyinstancep-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarrayassemblyinstancep-getat tarray i) result))))

(defun make-tarrayfacep (&optional list)
  (let ((array (new-tarrayfacep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayfacep-add array e)) array))
(defun extract-tarrayfacep (tarray)
  (let ((size (tarrayfacep-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarrayfacep-getat tarray i) result))))


(defun make-tarrayattributep (&optional list)
  (let ((array (new-tarrayattributep (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayattributep-add array e)) array))
(defun extract-tarrayattributep (tarray)
  (let ((size (tarrayattributep-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (tarrayattributep-getat tarray i) result))))




(defun make-tarrayorientationtype (&optional list)
  (let ((array (new-tarrayorientationtype (iw-context *smlib-geometry-kernel*))))
    (dolist (e list) (tarrayorientationtype-add array e)) array))



(defun extract-iw-solution-array (tarray)
  (let ((size (iwsolution-array-getsize tarray)) result)
    (dotimes (i size (nreverse result)) (push (iwsolution-array-getat tarray i) result))))

(defun extract-iw-solution-value-array (tarray &key include-ends? (number-of-objects 1))
  (let ((size (iwsolution-array-getsize tarray)) start-result end-result)
    (if (= number-of-objects 1)
        (let ((first-result (dotimes (i size (nreverse start-result)) 
                              (push (iwsolution-array-get-vstart-at tarray i 0) start-result))))
          (if include-ends?
              (values first-result
                      (dotimes (i size (nreverse end-result)) 
                        (push (iwsolution-array-get-vend-at tarray i 0) end-result)))
            first-result))
      (let ((first-result (dotimes (i size (nreverse start-result))
                            (let (inner-result)
                              (dotimes (j number-of-objects)
                                (push (iwsolution-array-get-vstart-at tarray i j) inner-result))
                              (push (nreverse inner-result) start-result)))))
        (if include-ends?
            (values first-result
                    (dotimes (i size (nreverse end-result))
                      (let (inner-result)
                        (dotimes (j number-of-objects)
                          (push (iwsolution-array-get-vend-at tarray i j) inner-result))
                        (push (nreverse inner-result) end-result)))) first-result)))))

      


(defun delete-iwbrep* (brep)

  (progn ;;mp:with-process-lock (*smlib-lock* :timeout 2 :norecursive nil)
    (delete-iwbrep brep))
  
  ;;(bt:with-lock-held (*smlib-lock*) (delete-iwbrep brep))

  )

(defun delete-iwbsplinesurface* (surface)
  (progn ;;bt:with-lock-held (*smlib-lock*)
   (delete-iwbsplinesurface surface)))


(defun new-iwbrep* (context tolerance)
  (progn ;;mp:with-process-lock (*smlib-lock* :timeout 2 :norecursive t)
    (new-iwbrep context tolerance)))

  
#|

(defmethod brep-get-wires ((geometry-kernel geometry-kernel) brep)
  (let ((brep (the-object brep %native-brep%))
        (edges (make-tarrayedgep)))
    (iwbrep-getwireedges brep edges)
    (extract-tarrayedgep edges)))

(defmethod brep-get-edges ((geometry-kernel geometry-kernel) brep)
  (let ((brep (the-object brep %native-brep%))
        (edges (make-tarrayedgep)))
    (iwbrep-getedges brep edges)
    (extract-tarrayedgep edges)))

(defmethod brep-get-curves ((geometry-kernel geometry-kernel) brep)
  (let ((edges (brep-get-edges geometry-kernel brep)))
    (mapcar #'(lambda(edge) (iwedge-get-curve edge)) edges)))

(defmethod brep-get-my-curves ((geometry-kernel geometry-kernel) brep)
  (let ((curves (make-tarraycurvep)))
    (brep_get-curves (the-object brep %native-brep%) curves)
    (extract-tarraycurvep curves)))
|#






#+nil
(defmethod loft-surface* ((geometry-kernel geometry-kernel) curves &key synchronized?
                                                                        rail-1 rail-2 
                                                                        (v-degree 3)
                                                                        (tolerance 0.0)
                                                                        rail-1-params)
  
  
  (setq tolerance (to-double-float tolerance))
  
  (let ((context (iw-context geometry-kernel)))
   (with-native-array (curve-array (make-tarraybsplinecurvep (mapcar #'(lambda(curve)
                                                                         (kernel-native-curve-iw geometry-kernel curve))
                                                                     curves))
                                   delete-tarraybsplinecurvep)

    (let ((result
           (cond ((and rail-1 rail-2)
                  (progn

                    (when (null rail-1-params) (error "rail-1-params must be given.~%"))

                    (with-native-array (rail-1-params (make-tarraydouble rail-1-params) delete-tarraydouble)
                      (iwsplinesurface_createskinnedsurface3 context
                                                             curve-array 
                                                             (if synchronized? 1 0)
                                                          
                                                             (tagged-pointer-address (uffi:make-null-pointer 'void))
                                                             (tagged-pointer-address (uffi:make-null-pointer 'void))
                                                          
                                                             #+nil
                                                             (if rail-1 (kernel-native-curve-iw geometry-kernel rail-1)
                                                               (tagged-pointer-address (uffi:make-null-pointer 'void)))
                                                          
                                                             #+nil
                                                             (if rail-2 (kernel-native-curve-iw geometry-kernel rail-2)
                                                               (tagged-pointer-address (uffi:make-null-pointer 'void)))
                                                          
                                                             v-degree
                                                             tolerance 
                                                             rail-1-params
                                                             ))))
                 
                 (rail-1
                  
                  (iwsplinesurface_createskinnedsurface context curve-array 
                                                   (if synchronized? 1 0)
                                                   (tagged-pointer-address (kernel-native-curve-iw geometry-kernel rail-1))
                                                   v-degree
                                                   tolerance))

                                 
                 (t 
                  
                  (iwsplinesurface_createskinnedsurface context curve-array 
                                                   (if synchronized? 1 0)
                                                   (tagged-pointer-address (uffi:make-null-pointer 'void))
                                                   v-degree
                                                   tolerance)))))
      
      
      (when (null-pointer-p result) (error "iwsplinesurface_createskinnedsurface failed"))
      
      (setq result (tag-pointer result 'iw-bsplinesurface))
      
      (finalize result #'(lambda(res)
                           (when *debug?* (format t "Deleting b-spline-surface ~a.~%" res))
                           (delete-iwbsplinesurface res)))
      result))))

