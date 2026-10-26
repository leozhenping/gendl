;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-lens (x3d surface) ()
  :output-functions
  ((shape
    ()
    ;; a kernel with breps draws the brep made from the surface; one
    ;; without, the surface's own mesh
    (if (kernel-meshes-surfaces-p (the geometry-kernel))
        (write-the mesh-shape)
        (write-the brep shape)))

   (mesh-shape
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|Shape|
        (:|Appearance| (write-the material-properties))
        (:|IndexedFaceSet| :|creaseAngle| "1.571"
          :|solid| "false"
          :|coordIndex| (format nil "~{~{~a~^ ~} -1~^ ~}" (the ifs-indices))
          (:|Coordinate| :|point|
            (format nil "~{~a~^, ~}"
                    (let ((*read-default-float-format* 'single-float))
                      (map 'list #'(lambda (point)
                                     (let ((point (the (global-to-local* point))))
                                       (format nil "~a ~a ~a"
                                               (coerce (get-x point) 'single-float)
                                               (coerce (get-y point) 'single-float)
                                               (coerce (get-z point) 'single-float))))
                           (the ifs-array)))))))))))


(define-lens (x3d brep)()
  :output-functions
  (
   (shape
    ()
    (write-the tri-shape)

    (when (or (getf (the display-controls) :shaded-edges?)
                  *display-shaded-edges?*)
          (dolist (edge (list-elements (the edges)))
            (write-the-object edge shape))))
   
   (tri-shape
    ()
    (mapcar #'(lambda (face)
                (write-the (shape-face face)))
            (the triangle-data)))
   
   (shape-face
    (face)
    (let* ((vertex-list (coerce (getf face :vertex-indices) 'list))
           (3d-point-list (coerce (getf face :3d-points) 'list))
           (formatted-vertices (format nil "~{~a -1 ~}" 
				       (surf::make-triplet-strings vertex-list)))
	   (3d-points (mapcar #'(lambda (coord)
                                  (the (global-to-local* coord)))
                              3d-point-list)))
      
      (cl-who:with-html-output (*stream* nil :indent nil)
        (:|Shape|
	  (:|Appearance| (progn (if (getf (the display-controls) :pixel-texture)
				    (write-the pixel-texture)
				    (write-the material-properties))
				(when (getf (the display-controls) :linetype)
				  (write-the line-properties))))
	  (:|IndexedFaceSet| :|creaseAngle| "1.571"
	    :|solid| "false"
	    :|coordIndex| formatted-vertices
	    (:|Coordinate| :|point| (format nil "~{~a~^, ~}" 
					    (let ((*read-default-float-format* 'single-float))
					      (mapcar #'(lambda(point) 
							  (format nil "~a ~a ~a"
								  (coerce (get-x point) 'single-float)
								  (coerce (get-y point) 'single-float) 
								  (coerce (get-z point) 'single-float)
								  ))
						      3d-points)))))))))))

(define-lens (x3d curve)()
  :output-functions
  ((shape
    ()
    (let* ((total-points *curve-chords* ;;(floor (the total-length))
	     )
           (points (the (equi-spaced-points total-points)))
	   (3d-points (mapcar #'(lambda(point) (the (global-to-local* point))) points)))
      (let ((indices (list-of-numbers 0 (1- (length points)))))
        (cl-who:with-html-output (*stream* nil :indent nil)
          (:|Shape|
           (:|Appearance| (write-the material-properties))
           (:|IndexedLineSet| :|coordIndex| (format nil "~{~a ~}-1" indices)
	     (:|Coordinate| :|point| (format nil "~{~a~^, ~}"
					     (let ((*read-default-float-format* 'single-float))
					       (mapcar #'(lambda(point) 
							   (format nil "~a ~a ~a" 
								   (coerce (get-x point) 'single-float)
								   (coerce (get-y point) 'single-float) 
								   (coerce (get-z point) 'single-float)))
						       3d-points))))))))))))




(defun make-triplet-strings (list)
  (let ((count 0) triplet strings-list)
    (setq strings-list 
      (dolist (item list (nreverse strings-list))
        (if (< count 3)
            (progn (push item triplet) (incf count))
          (progn (push (format nil "~{~a ~}" (nreverse triplet)) strings-list)
                 (setq count 1) (setq triplet (list item))))))
    (setq strings-list (append strings-list (list (format nil "~{~a ~}" 
                                                          (nreverse triplet)))))))



;;
;; Primitive solids: when the underlying analytic primitive is
;; unmolested (simple? -- full arcs, no inner radii, equal end radii
;; for cylinders, zero top radius for cones), emit the compact native
;; X3D primitive node via the *-geometry output-functions in
;; geom-base/lenses/source/x3d.lisp.  Cut, hollow, partial, and
;; truncated cases fall through to the tessellated brep faces via
;; call-next-method (the (x3d brep) lens; brep precedes the wire
;; primitive in each solid's class precedence list, which is why
;; these lenses are needed at all).  torus-solid has no native X3D
;; node and keeps its tessellated output.
;;

(define-lens (x3d box-solid)()
  :output-functions
  ((shape
    ()
    (write-the box-geometry))))


(define-lens (x3d cylinder-solid)()
  :output-functions
  ((shape
    ()
    (if (the simple?)
	(write-the cylinder-geometry)
	(call-next-method)))))


(define-lens (x3d cone-solid)()
  :output-functions
  ((shape
    ()
    (if (the simple?)
	(write-the cone-geometry)
	(call-next-method)))))
