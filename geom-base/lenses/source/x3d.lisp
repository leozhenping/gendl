;;
;; Copyright 2012 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;; 
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;; 
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;; 

(in-package :geom-base)


;;(define-format x3d (vrml))

(define-format x3d (base-format))

(defparameter *onclick* nil)

(define-lens (x3d base-drawing)()
  :output-functions
  ((cad-output
    ()
    (write-the header)
    ;;
    ;; FLAG -- each view should really be in a separate X3D area or scene, but using references if possible. 
    ;;
    (cl-who:with-html-output (*stream* nil)
      (mapc #'(lambda(key viewpoint)
		(let ((position (getf viewpoint :point))
                          
		      (orientation (matrix-to-rotation (getf viewpoint :orientation)))
                          
		      (field-of-view (degree (getf viewpoint :field-of-view))))
                      
		  (cl-who:htm 
		   ((:|Viewpoint|
		     :|id| (format nil "view-~(~a~)" key)
		     :|position| (format nil "~a ~a ~a" (get-x position) (get-y position) (get-z position))
		     :|orientation| (format nil "~a ~a ~a ~a"
					    (get-x orientation)
					    (get-y orientation)
					    (get-z orientation)
					    (get-w orientation))
		     :|fieldOfView| field-of-view
		     :|description| (string-capitalize key)))

		   ((:|NavigationInfo| :type "Examine"
		     :|headlight| "TRUE"
		     :|speed| (format nil "~a" (getf viewpoint :speed)))))))
		 		 
	    (plist-keys (the viewpoints))
	    (plist-values (the viewpoints)))
	   
      (let ((background (lookup-color (the background-color))))
	(cl-who:htm (:|Background| :|skyColor| (format nil "~a ~a ~a" 
						       (to-double-float (get-x background))
						       (to-double-float (get-y background))
						       (to-double-float (get-z background))))))
						     
        
      (mapc #'(lambda(view)
		(let ((object-roots (ensure-list (the-object view object-roots)))
		      (objects (ensure-list (the-object view  objects))))
                      
		  (when *debug?* (print-variables object-roots objects))
                    
		  (mapc #'(lambda(root) (write-the-object root (cad-output-tree :header? nil))) object-roots)
                    
		  (mapc #'(lambda(leaf) (write-the-object leaf (cad-output :header? nil))) objects)))

	    (the views))))))

;;
;; FLAG -- add output functions for point and simple-vector.
;;

(define-lens (x3d t) ()
  :output-functions
  ((cad-output 
    (&key (header? nil))
    (declare (ignore header?)))
   (cad-output-tree
    (&key (header? nil) (from-root? nil))
    (declare (ignore header? from-root?)))
   (shape (&rest args)
	  (declare (ignore args)))
   ))





(define-lens (x3d base-object)()
  :output-functions
  ((header  ())
    
   (rgb-color
    (color)
    (when color
      (let ((fcolor (coerce (lookup-color color) 'list)))
        (format nil "~,3f ~,3f ~,3f" (nth 0 fcolor) (nth 1 fcolor) (nth 2 fcolor)))))
   
   (pixel-texture
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|PixelTexture| :image (getf (the display-controls) :pixel-texture))))
   
   (line-properties
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|LineProperties| :linetype (getf (the display-controls) :linetype))))
   
   (material-properties
    ()
    (let* ((display-controls (find-in-hash self *display-controls*))
           (color (getf display-controls :color))
           (color  (or color (getf (the display-controls) :color) (the color-decimal) :black)))

      (cl-who:with-html-output (*stream* nil :indent nil)
	(:|Material| :|diffuseColor| (write-the (rgb-color color))
	  :|ambientIntensity| (getf (the display-controls) :ambient-intensity)
	  :|emissiveColor| (write-the (rgb-color (getf (the display-controls) :emissive-color)))
	  :|shininess| (getf (the display-controls) :shininess)
	  :|specularColor| (write-the (rgb-color (getf (the display-controls) :specular-color)))
	  :|transparency| (getf (the display-controls) :transparency)
	  ))))
   
   (appearance
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (write-the pixel-texture)
      (write-the material-properties)))
   
   (transform
    ()
    (let* ((rotation (quaternion-to-rotation (matrix-to-quaternion (the orientation*))))
           (x (get-x (the center))) 
           (y (get-y (the center))) 
           (z (get-z (the center))))
      
      (cl-who:with-html-output (*stream* nil :indent nil)
        (:|Transform| :translation (when (not (every #'zerop (list x y z)))
				     (format nil "~3,7f ~3,7f ~3,7f" x y z))
	  :rotation (when rotation
		      (format nil "~3,7f ~3,7f ~3,7f ~3,7f" (get-x rotation) (get-y rotation) 
			      (get-z rotation) (get-w rotation)))
	  (:|Group| (write-the shape))))))
   
   (scene 
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|X3D| :profile "Immersive"
            :version "3.1" 
            :xmlns\:xsd "http://www.w3.org/2001/XMLSchema-instance"
            :xsd\:noNamespaceSchemaLocation "http://www.web3d.org/specifications/x3d-3.1.xsd"
            (:|Scene| (:|Transform| (:|MetadataString| :name "fieldID" 
                                                 :value (the root-path-string)
                                                 :containerField "metadata")
                                (:|Group| (write-the cad-output-tree)))))))

   (cad-output
    (&key (header? t))
    
    (when header? (write-the header))
    
    (let ((orientation (the orientation*)))
      
      (let ((rotation (quaternion-to-rotation (matrix-to-quaternion orientation)))
            (x (get-x (the center)))
            (y (get-y (the center))) 
            (z (get-z (the center)))
            )
        
        (cl-who:with-html-output (*stream* nil :indent nil)
	  ((:|Transform| :|translation| (unless (every #'zerop (list x y z))
				       (format nil "~3,7f ~3,7f ~3,7f" x y z)))
	   ((:|Transform| :|rotation| (when rotation
				   (format nil "~3,7f ~3,7f ~3,7f ~3,7f" 
					   (get-x rotation) (get-y rotation) (get-z rotation) (get-w rotation))))
	    

	    (cond 
	      ((or (getf (the display-controls) :billboard)
		   (getf (the display-controls) :billboard-vector))
	       (cl-who:htm
		((:|Billboard| :|axisOfRotation|  
		   (if (getf (the display-controls) :billboard-vector)
		       (let ((vector (getf (the display-controls) :billboard-vector)))
			 (format nil "~a ~a ~a" (get-x vector) (get-y vector) (get-z vector)))
		       (format nil "0 0 0")))
		 (write-the shape))))

	      (t (write-the shape))))

	   

	   (when (and (typep self 'outline-specialization-mixin)
	      (not (ignore-errors (typep self (read-from-string "surf:surface"))))
		      (not (ignore-errors (typep self (read-from-string "surf:curve")))))
	     (let* ((center (reverse-vector (the center)))
		    (x (get-x center)) (y (get-y center)) (z (get-z center))
		    (inverse (when (the orientation*)
			       (matrix-to-rotation (matrix:transpose-matrix 
						    (the orientation*))))))
	       (cl-who:htm

		
		((:|Transform| :|rotation| (when inverse
					     (format nil "~3,7f ~3,7f ~3,7f ~3,7f" 
						     (get-x inverse) (get-y inverse) (get-z inverse) (get-w inverse))))
		 ((:|Transform| :|translation| (when (not (every #'zerop (list x y z)))
						 (format nil "~3,7f ~3,7f ~3,7f" x y z)))
		  
		  (mapc #'(lambda(outline-object)
			    (write-the-object outline-object (cad-output :header? nil)))
			(the outline-leaves))))))))))))

   (cad-output-tree
    (&key (header? t) (from-root? t))
    
    (when header? (write-the header))
    
    (let ((center (if from-root? (the center) (the local-center*)))
	  (orientation (if from-root? (the orientation*) (the local-orientation*))))
      (let ((rotation (quaternion-to-rotation (matrix-to-quaternion orientation)))
            (x (get-x center)) (y (get-y center)) (z (get-z center)))
	;;
	;; FLAG -- factor out the redundant calls and call directly to
	;; cad-output, which will itself call to the shape.
	;;
        (cl-who:with-html-output (*stream* nil :indent nil)
          ((:|Transform| :|translation| (unless (every #'zerop (list x y z))
				      (format nil "~3,7f ~3,7f ~3,7f" x y z)))
	   ((:|Transform| :|rotation| (when rotation
					(format nil "~3,7f ~3,7f ~3,7f ~3,7f" 
						(get-x rotation) (get-y rotation) (get-z rotation) (get-w rotation))))
	    (if (null (the children))
		(cond 
		  ((or (getf (the display-controls) :billboard)
		       (getf (the display-controls) :billboard-vector))
		   (cl-who:htm
		    ((:|Billboard| :|axisOfRotation|  
		       (if (getf (the display-controls) :billboard-vector)
			   (let ((vector (getf (the display-controls) :billboard-vector)))
			     (format nil "~a ~a ~a" (get-x vector) (get-y vector) (get-z vector)))
			   (format nil "0 0 0")))
		     (write-the shape))))

		  (t (write-the shape)))
		
		(mapc #'(lambda(child) 
			  (write-the-object child (cad-output-tree :header? nil :from-root? nil))) (the children)))
	    
	    (when (and (typep self 'outline-specialization-mixin)
		       (not (ignore-errors (typep self (read-from-string "surf:surface"))))
		       (not (ignore-errors (typep self (read-from-string "surf:curve")))))
	      
	      (let* ((center (reverse-vector (the center)))
		     (x (get-x center)) (y (get-y center)) (z (get-z center))
		     (inverse (when (the orientation*)
				(quaternion-to-rotation (matrix-to-quaternion (matrix:transpose-matrix (the orientation*)))))))
		(cl-who:htm
		 
		 ((:|Transform| :|rotation| (when inverse
					      (format nil "~3,7f ~3,7f ~3,7f ~3,7f" 
						      (get-x inverse) (get-y inverse) (get-z inverse) (get-w inverse))))

		  ((:|Transform| :|translation| (when (not (every #'zerop (list x y z)))
						  (format nil "~3,7f ~3,7f ~3,7f" x y z)))


		   (mapc #'(lambda(outline-object)
			     (write-the-object outline-object (cad-output :header? nil)))
			 (the outline-leaves)))))))))))))))


(define-lens (x3d line)()
  :output-functions
  ((shape
    ()
    
    (let* ((points (mapcar #'(lambda(point) (the (global-to-local* point))) (list (the start) (the end))))
           (indices (list-of-numbers 0 (1- (length points)))))
      (cl-who:with-html-output (*stream* nil :indent nil)
        ((:|Shape| 
          (:|Appearance| (write-the material-properties)))
         ((:|IndexedLineSet| :|coordIndex| (format nil "~{~a ~}-1" indices))
          ((:|Coordinate| :|point| (format nil "~{~a~^ ~}" 
                                       (mapcar #'(lambda(point) (format nil "~a ~a ~a" 
                                                                        (get-x point) 
                                                                        (get-y point) 
                                                                        (get-z point))) points)))))))))))


(define-lens (x3d point) ()
  :output-functions 
  ((shape ()
	  (let ((center (the center)))
	    (when center
	      (cl-who:with-html-output (*stream* nil :indent nil)
		((:|Shape| 
		   (:|Appearance| (write-the material-properties)))
		 ((:|Coordinate| :point (format nil "~a ~a ~a" 
						(get-x center) 
						(get-y center) 
						(get-z center)))))))))))


(define-lens (x3d arc)()
  :output-functions
  ((shape
    ()
    (dolist (bezier (list-elements (the beziers)))
      (let* ((points (mapcar #'(lambda(point) (the (global-to-local* point))) (the-object bezier (equi-spaced-points *curve-chords*))))
             (indices (list-of-numbers 0 (1- (length points)))))
	(cl-who:with-html-output (*stream* nil :indent nil)
	  ((:|Shape| 
	    (:|Appearance| (write-the material-properties)))
	   ((:|IndexedLineSet| :coordIndex (format nil "~{~a ~}-1" indices))
	    ((:|Coordinate| :point (format nil "~{~a~^ ~}" 
					 (mapcar #'(lambda(point) (format nil "~a ~a ~a" 
									  (get-x point) 
									  (get-y point) 
									  (get-z point))) points))))))))))))

;;
;; FLAG -- identical to curve
;;
(define-lens (x3d ellipse)()
  :output-functions
  ((shape
    ()
    (dolist (bezier (list-elements (the beziers)))
      (let* ((points (mapcar #'(lambda(point) (the (global-to-local* point))) (the-object bezier (equi-spaced-points *curve-chords*))))
             (indices (list-of-numbers 0 (1- (length points)))))
	(cl-who:with-html-output (*stream* nil :indent nil)
	  ((:|Shape| 
	    (:|Appearance| (write-the material-properties)))
	   ((:|IndexedLineSet| :coordIndex (format nil "~{~a ~}-1" indices))
	    ((:|Coordinate| :point (format nil "~{~a~^ ~}" 
					 (mapcar #'(lambda(point) (format nil "~a ~a ~a" 
									  (get-x point) 
									  (get-y point) 
									  (get-z point))) points))))))))))))

(define-lens (x3d cone)()
  :output-functions
  (;; The native primitive emission, shared with the solid
   ;; counterpart's lens (surf (x3d cone-solid)).  Note :|bottom|
   ;; must be written explicitly: omitting the attribute would leave
   ;; it at X3D's default of TRUE.
   (cone-geometry
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|Shape|
	(:|Appearance| (write-the material-properties))
	(:|Cone| :|bottomRadius| (to-double-float (the radius-1))
	  :|topRadius| (to-double-float (the radius-2))
	  :|height| (to-double-float (the length))
	  :|bottom| (if (the bottom-cap?) "TRUE" "FALSE")))))

   (shape
    ()
    (if (the simple?)
	(write-the cone-geometry)
	(call-next-method)))))
	

(define-lens (x3d sphere)()
  :output-functions
  ((sphere-geometry
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|Shape|
       (:|Appearance| (if (getf (the display-controls) :pixel-texture)
			  (write-the pixel-texture)
			  (write-the material-properties)))
       (:|Sphere| :|radius| (to-double-float (the radius))))))

   (shape
    ()
    (if (the simple?)
	(write-the sphere-geometry)
	(call-next-method)))))

(define-lens (x3d cylinder)()
  :output-functions
  (;; radius-1 rather than radius: for the plain cylinder they are
   ;; the same (simple? requires radius-1 = radius-2), and the solid
   ;; counterpart (surf cylinder-solid) may be given only
   ;; radius-1/radius-2.  Caps are written explicitly; X3D defaults
   ;; both to TRUE.
   (cylinder-geometry
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|Shape|
	(:|Appearance| (write-the material-properties))
	(:|Cylinder| :|radius| (to-double-float (the radius-1))
	  :|height| (to-double-float (the length))
	  :|top| (if (the top-cap?) "TRUE" "FALSE")
	  :|bottom| (if (the bottom-cap?) "TRUE" "FALSE")))))

   (shape
    ()
    (if (the simple?)
	(write-the cylinder-geometry)
	(call-next-method)))))


(define-lens (x3d box)()
  :output-functions
  ((box-geometry
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
	(:|Shape|
	  (:|Appearance| (write-the material-properties))
	  ((:|Box|
	     :|size| (format nil "~a ~a ~a"
			     (to-double-float (the width))
			     (to-double-float (the length))
			     (to-double-float (the height))))))))

   (shape
    ()
    (write-the box-geometry))))


(define-lens (x3d global-filleted-polyline)()
  :output-functions
  ((shape
    ()
    (let ((points (the interpolated-points)))
      (cl-who:with-html-output (*stream* nil :indent nil)
	(:|Shape|
	 (:|Appearance| (write-the material-properties))
	 (:|IndexedLineSet| 
	  :|coordIndex| (format nil "~{~a~^ ~}" (list-of-numbers 0 (1- (length points))))
	  (:|Coordinate|
	   :|point| (format nil "~{~a~^ ~}" 
			  (mapcar #'(lambda(point) 
				      (let ((point (the (global-to-local* point))))
					(format nil "~a ~a ~a"
						(get-x point) (get-y point) (get-z point))))
				  points))))))))))


(define-lens (x3d global-polyline)()
  :output-functions
  (
   (shape
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (:|Shape|
       (:|Appearance| (progn (when (getf (the display-controls) :linetype)
                             (write-the line-properties))
                           (write-the material-properties)))
       (:|IndexedLineSet| :|coordIndex| (format nil "~{~a ~}-1" (list-of-numbers 0 (1- (length (the vertex-list)))))
                        (:|Coordinate| :|point| (format nil "~{~a~^ ~}" 
                                                    (let ((*read-default-float-format* 'single-float))
                                                      (mapcar #'(lambda(point) (format nil "~a ~a ~a"
                                                                                       (coerce (get-x point) 'single-float)
                                                                                       (coerce (get-y point) 'single-float) 
                                                                                       (coerce (get-z point) 'single-float)
                                                                                       ))
                                                              (mapcar #'(lambda(point) (the (global-to-local* point)))
								      (the vertex-list))))))))))))

(define-lens (x3d ifs-output-mixin)()
  :output-functions
  ((shape
    ()
    (cl-who:with-html-output (*stream* nil :indent t)
      (:|Shape|
        (:|Appearance| (write-the material-properties))
        ((:|IndexedFaceSet| :|solid| "FALSE"
           :|creaseAngle| (format nil "~a" (the crease-angle))
           :|coordIndex| (format nil "~{~{~a~^ ~}~^ -1 ~}" (the ifs-indices)))
         ((:|Coordinate| :|point| (format nil "~{~{~a~^ ~}~^ ~}"
                                          (map 'list #'(lambda(point) 
                                                         (let ((point (the (global-to-local* point))))
                                                           (list (get-x point) (get-y point) (get-z point))) )
                                               (the ifs-array)))))))))))



(define-lens (x3d text-line)()
  :output-functions
  ((shape
    ()
    (let ((font-size (the character-size)))

      (cl-who:with-html-output (*stream* nil :indent t)
	(:|Shape|
	  (:|Appearance| (write-the material-properties))
	  
	  ((:|Text| :|string| (the %text-to-draw%) :|solid| "FALSE")
	   ((:|FontStyle| :|size| font-size :|justify| "CENTER")))))))))
