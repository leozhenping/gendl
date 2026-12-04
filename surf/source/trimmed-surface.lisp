;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(defun trim-curve-orientations (loops island-orientation hole-orientation)
  "List of orientation codes for make-trimmed-face, one for each curve of
LOOPS in order.  LOOPS is a list of lists of curves, the island first and
then the holes; every curve of the island gets ISLAND-ORIENTATION and
every curve of a hole HOLE-ORIENTATION.  The kernel reads one orientation
for each curve, not for each loop: a loop of several curves given a
single one was refused.  A loop with no curves keeps the one entry it
always had."
  (let ((island? t))
    (mapcan #'(lambda (curves)
                (prog1 (make-list (max 1 (length curves))
                                  :initial-element (if island? island-orientation hole-orientation))
                  (setq island? nil)))
            loops)))

(defun trim-loops-in-kernel-order (loops island-reversed? holes-reversed?)
  "LOOPS, a list of lists of curves with the island first and then the
holes, each loop's curves in the order the kernel walks them.  A loop the
kernel is told to take reversed is walked with each curve backwards, so
its curves have to be listed last to first for one to end where the next
begins.  A loop of one curve is the same either way."
  (let ((island? t))
    (mapcar #'(lambda (curves)
                (prog1 (if (and (rest curves) (if island? island-reversed? holes-reversed?))
                           (reverse curves)
                           curves)
                  (setq island? nil)))
            loops)))

(define-object trimmed-surface (face)
  
  :input-slots
  (
   
   ("GDL NURBS Surface. The underlying surface to be trimmed."
    basis-surface (the %extracted-basis%))
   
   
   ("Single GDL NURBS Curve or list of same. These curves make up the outer trimming loop. Normally should
be in counter-clockwise orientation; if not, please specify <tt>reverse-island?</tt> as non-NIL."
    island  (list-elements (the basis-surface brep edges)))
   
   ("List of GDL NURBS Curves or list of lists of GDL NURBS Curves. These curves make up zero or more holes within the outer trimming loop.
Normally should be in counter-clockwise orientation, the same way the island runs, seen from the surface's normal;
if the holes run clockwise, please specify <tt>reverse-holes?</tt> as non-NIL.  A hole running the wrong way
is added to the face instead of cut from it."
    holes nil)
   
   (%native-brep%
    (let ((island-3d (when (the island)
		       (mapcar #'(lambda (curve) (make-b-spline-curve* (the geometry-kernel)
								       (kernel-native-curve (the geometry-kernel) curve)
								       :schedule-finalization? nil))
			       (if (listp (the island)) (the island) (list (the island))))))
                         
          (holes-3d (mapcar #'(lambda (hole) 
                                (mapcar #'(lambda (curve) (make-b-spline-curve* (the geometry-kernel)
                                                                                (kernel-native-curve (the geometry-kernel) curve)
                                                                                :schedule-finalization? nil))
                                        (if (listp hole) hole (list hole))))
                            (the holes)))
          (converted-basis 
           (make-b-spline-surface* (the geometry-kernel) (the native-surface) :schedule-finalization? nil)
            ;;(the basis-surface native-surface-iw)
            )
                    
          (brep (make-brep (the geometry-kernel) :tolerance (the brep-tolerance))))
      (let ((island-uv (when (the uv-inputs) (mapcar #'(lambda (curve) (make-b-spline-curve*-2d (the geometry-kernel) curve))
                                                     island-3d)))
            (holes-uv (when (the uv-inputs) 
                        (mapcar #'(lambda (hole) (mapcar #'(lambda (curve) (make-b-spline-curve*-2d (the geometry-kernel) curve)) hole)) ;;hack
                                holes-3d))))
        (make-trimmed-face (the geometry-kernel) brep
                           (when (not (the uv-inputs))
                             (trim-loops-in-kernel-order (cons island-3d holes-3d)
                                                         (the reverse-island?) (not (the reverse-holes?))))
                           (when (the uv-inputs)
                             (trim-loops-in-kernel-order (cons island-uv holes-uv)
                                                         (the reverse-island?) (not (the reverse-holes?))))
                           (trim-curve-orientations (cons island-3d holes-3d)
                                                    (if (the reverse-island?) 2 1)
                                                    (if (the reverse-holes?) 1 2))
                           nil converted-basis 1)

        (unless (the brep-tolerance) (brep-reset-tolerance (the geometry-kernel) brep))

        brep)))
   
   ("Boolean. NIL if feeding in 3D curves, non-NIL if feeding in UV curves."
    uv-inputs nil)

   ("Boolean. Specify this as non-NIL if the island is given in clockwise orientation. Default is NIL."
    reverse-island? nil)
   
   ("Boolean. Specify this as non-NIL if the holes are given in clockwise orientation, the opposite way from the island. Default is NIL."
    reverse-holes? nil))

  
  :computed-slots
  (("Single GDL 3D NURBS Curve or list of GDL 3D NURBS Curves. These make up the outer trimming loop of the resultant 
trimmed surface. If you specified <tt>island</tt> as an input-slot, normally these should be the same
or very similar. If the trimmed surface was read in from an outside system through a translator such as IGES, 
the <tt>result-island</tt> should return a non-NIL value while the <tt>island</tt> will return NIL."
    result-island (let ((island (list-elements (the %extracted-island%))))
                    (if (consp (rest island)) island (first island))))
   
   ("List of GDL 3D NURBS Curves or list of lists of GDL 3D NURBS Curves. These make up the inner holes of the resultant 
trimmed surface. If you specified <tt>holes</tt> as an input-slot, normally these should be the same
or very similar. If the trimmed surface was read in from an outside system through a translator such as IGES, 
the <tt>result-holes</tt> might return a non-NIL value while the <tt>island</tt> will always return NIL."
    result-holes (let ((holes (list-elements (the %extracted-holes%) (the-element curve-segments))))
                   (if (consp (rest holes)) holes (first holes))))
   
   (%native-face% (first (get-faces-from-brep (the geometry-kernel) (the %native-brep%))))
   
   ;;(%curves-to-draw% (the face %curves-to-draw%))
   
   (native-surface-iw (when (the basis-surface) (kernel-native-surface-iw (the geometry-kernel) (the basis-surface))))
   
   
   (%curves-to-draw% (the brep %curves-to-draw%))
   (outline-objects nil )
   
   
   )

  
  :hidden-objects
  (("GDL Brep Object. The Brep containing the face corresponding to this trimmed surface."
    brep :type 'brep
    :source-surface (the basis-surface)
    :pass-down (%native-brep%))
   

  
  )

  
  :documentation (:description "Creates a surface which is trimmed by outer trimming loop curves (the ``island''), and one or more 
hole curves within the outer trimming loop. The curves can be input either as u-v curves or 3D curves.
If 3D curves are given, they must lie on the surface. If not, please use dropped-curve or projected-curve
to ensure that the curves lie on the surface.
<p>

Note that this object mixes in face, which mixes in surface. So this object should answer all the messages
of both face and surface. However, the local surface messages will operate on the basis, not on the trimmed 
representation. The messages for face will operate on the trimmed representation.

<p>
NOTE: the interface for this object is still under development so please stay apprised of any changes."
                  

			       #+nil
			       :examples
			       #+nil
			       "<pre>

 (in-package :surf)
                  
 (define-object test-trimmed-surface-3 (trimmed-surface)
   :computed-slots
   ((reverse-holes? t)
    (island (the island-container ordered-curves))
    (holes (list (the hole ordered-curves)))
    (display-controls (list :color :periwinkle :line-thickness 2)))
  
   :hidden-objects
   ((basis-surface :type 'test-planar-surface
                   :display-controls (list :color :grey-light-very))
   
    (island-container :type 'global-filleted-polyline-curves
                      :default-radius .05
                      :vertex-list (list (make-point 0 0 0)
                                         (make-point 0.3 0.6 0)
                                         (make-point 0 1 0)
                                         (make-point 1 1 0)
                                         (make-point 1 0 0)
                                         (make-point 0 0 0)))
   
    (island-2 :type 'b-spline-curve 
              :control-points (list (make-point 0 0 0)
                                    (make-point 0 1 0)
                                    (make-point 1 1 0)
                                    (make-point 1 0 0)
                                    (make-point 0 0 0)))
   
    (hole :type 'global-filleted-polyline-curves
          :default-radius .05
          :vertex-list (list (make-point 0.5 0.5 0)
                             (make-point 0.75 0.5 0)
                             (make-point 0.75 0.75 0)
                             (make-point 0.5 0.75 0)
                             (make-point 0.5 0.5 0)))))

 (generate-sample-drawing :objects (make-object 'test-trimmed-surface-3)
                          :projection-direction :trimetric)


</pre>"))


(define-object trimmed-surface-2 (trimmed-surface)
  :input-slots
  ((planar? nil)
   (in-plane-tolerance *3d-tolerance-default*)
   (basis-surface nil)
   )

  :computed-slots
  (
   
   (%native-brep%
    (let ((island-3d (when (the island)
		       (mapcar #'(lambda (curve) (make-b-spline-curve* (the geometry-kernel)
								       (kernel-native-curve (the geometry-kernel) curve)
								       :schedule-finalization? nil))
			       (if (listp (the island)) (the island) (list (the island))))))
                         
          (holes-3d (mapcar #'(lambda (hole) 
                                (mapcar #'(lambda (curve) (make-b-spline-curve* (the geometry-kernel)
                                                                                (kernel-native-curve (the geometry-kernel) curve)
                                                                                :schedule-finalization? nil))
                                        (if (listp hole) hole (list hole))))
                            (the holes)))
          (converted-basis
            (when (the basis-surface)
              (make-b-spline-surface* (the geometry-kernel) (the native-surface) :schedule-finalization? nil))
              ;;(the basis-surface native-surface-iw)
            )
                    
          (brep (make-brep (the geometry-kernel) :tolerance (the brep-tolerance))))
      
      (let ((island-uv (when (the uv-inputs)
                         (mapcar #'(lambda (curve) (make-b-spline-curve*-2d (the geometry-kernel) curve))
                                 island-3d)))
            (holes-uv (when (the uv-inputs) 
                        (mapcar #'(lambda (hole) (mapcar #'(lambda (curve) (make-b-spline-curve*-2d (the geometry-kernel) curve)) hole)) ;;hack
                                holes-3d))))

        (cond ((the holes) (error "Holes are not yet supported in trimmed-surface-2."))
              ((and (the planar?) (null (the holes)))
               (create-planar-face  (the geometry-kernel) brep island-3d (the in-plane-tolerance)))
            ;; FLAG -- replace below with create-trimmed-faces
              (t (make-trimmed-face (the geometry-kernel) brep
                                    (when (not (the uv-inputs))
                                      (trim-loops-in-kernel-order (cons island-3d holes-3d)
                                                                  (the reverse-island?) (not (the reverse-holes?))))
                                    (when (the uv-inputs)
                                      (trim-loops-in-kernel-order (cons island-uv holes-uv)
                                                                  (the reverse-island?) (not (the reverse-holes?))))
                                    (trim-curve-orientations (cons island-3d holes-3d)
                                                             (if (the reverse-island?) 2 1)
                                                             (if (the reverse-holes?) 1 2))
                                    nil converted-basis 1)))

        (unless (the brep-tolerance) (brep-reset-tolerance (the geometry-kernel) brep))
        
        brep)))

   (u-iso-curves (if (the basis-surface) (the basis-surface u-iso-curves)
                     (the %extracted-basis% u-iso-curves)))
   
   (v-iso-curves (if (the basis-surface) (the basis-surface v-iso-curves)
                     (the %extracted-basis% v-iso-curves)))

   ))


;;
;; FLAG -- export later and maybe use in full-blown trimmed-surface. 
;; 
(defun chain-curves (curves)
  (flet ((rectify (start-or-end curve)
	   (ecase start-or-end
	     (:start curve)
	     (:end (theo curve reverse)))))
    (let* ((curve (first curves))
	   (end (theo curve end))
	   (rest (rest curves))
	   (neighbor-plist (dolist (candidate rest)
			     (cond ((coincident-point? end (theo candidate start))
				    (return (list :start candidate)))
				   ((coincident-point? end (theo candidate end))
				    (return (list :end candidate)))
				   (t nil)))))

      (cons curve
	    (when neighbor-plist
	      (chain-curves (let ((neighbor (apply #'rectify neighbor-plist)))
			      (cons neighbor (remove (second neighbor-plist) rest)))))))))
