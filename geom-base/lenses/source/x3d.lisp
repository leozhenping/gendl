;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)


;;(define-format x3d (vrml))

(define-format x3d (base-format))

(defparameter *onclick* nil)

(defparameter *x3d-default-color* :grey-light
  "Keyword or colour. What a shaded part is coloured with when it names no
colour, or one the colour table does not know.")

;;
;; Helpers for authoring a scene Y-UP, the way X3D and WebXR expect
;; it, from geometry that Gendl authors Z-UP.  Promoted from the
;; Galaxy World cockpit (2026-09-05), where a z-up scene under a
;; headset pose lost its roll at every viewpoint bind: X_ITE
;; straightens every bound eye's horizon to +Y while a pose stands,
;; so the cure is to hand it a document whose up already IS +Y --
;; the world wrapped in a quarter turn about +x, and the eyes
;; turned by the same quarter turn, standing outside the wrapper.
;;

(defparameter *z-up->y-up-rotation-string* "1 0 0 -1.5707963"
  "String. The X3D rotation (axis-angle) of the wrapper Transform that turns a z-up
world into y-up: a quarter turn about +x, taking (x y z) to (x z -y).  Matches
z-up->y-up, which applies the same turn to points and vectors.")

(defun z-up->y-up (v)
  "3D point or vector. V turned a quarter about +x: (x y z) -> (x z -y).  The
same turn *z-up->y-up-rotation-string* gives a wrapper Transform, so a
Viewpoint authored with this function stands correctly OUTSIDE that wrapper."
  (make-vector (get-x v) (get-z v) (- (get-y v))))

(defun y-up->z-up (v)
  "3D point or vector. V turned back from the y-up document frame to the
z-up model frame: (x y z) -> (x -z y), the inverse of z-up->y-up."
  (make-vector (get-x v) (- (get-z v)) (get-y v)))

(defun axis-angle-quaternion (axis-angle)
  "The unit quaternion (x y z w) of AXIS-ANGLE, a list (x y z angle) as an
X3D orientation reads; the identity for a zero axis."
  (destructuring-bind (x y z angle) (mapcar #'(lambda (n) (coerce n 'double-float)) axis-angle)
    (let ((length (sqrt (+ (* x x) (* y y) (* z z)))))
      (if (zerop length)
          (list 0d0 0d0 0d0 1d0)
          (let ((s (/ (sin (/ angle 2)) length)))
            (list (* x s) (* y s) (* z s) (cos (/ angle 2))))))))

(defun quaternion-axis-angle (quaternion)
  "The X3D orientation (x y z angle) of the unit QUATERNION (x y z w); the
axis (0 0 1) for no turn."
  (destructuring-bind (x y z w) quaternion
    (let* ((w (max -1d0 (min 1d0 w)))
           (s (sqrt (max 0d0 (- 1 (* w w))))))
      (if (< s 1d-12)
          (list 0d0 0d0 1d0 0d0)
          (list (/ x s) (/ y s) (/ z s) (* 2 (acos w)))))))

(defun quaternion-product (p q)
  "The quaternion of turning by Q, then by P."
  (destructuring-bind (px py pz pw) p
    (destructuring-bind (qx qy qz qw) q
      (list (+ (* pw qx) (* px qw) (* py qz) (- (* pz qy)))
            (+ (* pw qy) (- (* px qz)) (* py qw) (* pz qx))
            (+ (* pw qz) (* px qy) (- (* py qx)) (* pz qw))
            (- (* pw qw) (* px qx) (* py qy) (* pz qz))))))

(defun z-up->y-up-orientation (axis-angle)
  "An eye's orientation AXIS-ANGLE (x y z angle) in the z-up model frame, as
it stands in the y-up document frame: the eye's turn, then the quarter turn
about +x that z-up->y-up makes."
  (quaternion-axis-angle
   (quaternion-product (axis-angle-quaternion (list 1 0 0 (- (/ pi 2))))
                       (axis-angle-quaternion axis-angle))))

(defun y-up->z-up-orientation (axis-angle)
  "The inverse of z-up->y-up-orientation: an eye's orientation in the y-up
document frame, as it stands in the z-up model frame."
  (quaternion-axis-angle
   (quaternion-product (axis-angle-quaternion (list 1 0 0 (/ pi 2)))
                       (axis-angle-quaternion axis-angle))))

(defun look-at-rotation (gaze up)
  "4D vector, an X3D axis-angle rotation for a camera looking along GAZE with its
screen-up as near UP as the gaze allows.  Built through alignment and
matrix-to-rotation, so the 180-degree singularity is handled.  Don't point it
along UP.  The identity view (gaze 0 0 -1, up 0 1 0) gives a zero-angle rotation."
  (let ((rotation (matrix-to-rotation
                   (alignment :top (reverse-vector (unitize-vector gaze))
                              :rear (unitize-vector up)))))
    (or rotation (make-vector 1 0 0 0))))

(defun x3d-rotation-string (rotation)
  "String. ROTATION (a 4D axis-angle vector) formatted for an X3D rotation or
orientation attribute."
  (format nil "~,5f ~,5f ~,5f ~,5f"
          (get-x rotation) (get-y rotation) (get-z rotation) (get-w rotation)))

(defun x3d-point-string (point)
  "String. POINT formatted for an X3D position or translation attribute, with
enough decimals for a meter-scale scene (millimeters)."
  (format nil "~,4f ~,4f ~,4f" (get-x point) (get-y point) (get-z point)))


(define-lens (x3d base-drawing)()
  :output-functions
  (;; The eyes of the drawing, standalone: one X3D Viewpoint per entry
   ;; in (the viewpoints), and one standards-conformant NavigationInfo.
   ;; With :y-up? t every eye is turned by z-up->y-up, for a document
   ;; whose geometry stands inside a *z-up->y-up-rotation-string*
   ;; wrapper Transform (see scene-contents); the eyes themselves go
   ;; OUTSIDE that wrapper.  cad-output below is the legacy shape
   ;; (viewpoints and geometry interleaved, kept byte-for-byte for the
   ;; x3dom renderers); new renderers compose viewpoints + scene-contents.
   (viewpoints
    (&key y-up? (navigation-info? t) (id-prefix "view-") nav-def)
    ;; Written with format, not cl-who: DEF must stay upper-case (cl-who
    ;; downcases an all-caps attribute keyword) and the MFString type
    ;; field needs single-quoted attribute syntax around its strings.
    (progn
      (when navigation-info?
        (format *stream* "<NavigationInfo~@[ DEF=\"~a\"~] type='\"EXAMINE\" \"ANY\"' headlight=\"true\" transitionTime=\"0\"></NavigationInfo>"
                nav-def))
      (mapc #'(lambda(key viewpoint)
                (let* ((position (getf viewpoint :point))
                       (center (the 3d-box-center))
                       (gaze (subtract-vectors center position))
                       (up (let ((vector (getf (the view-vectors) key)))
                             (if (or (same-direction-vectors? vector *nominal-z-vector*)
                                     (same-direction-vectors? vector *nominal-z-vector-r*))
                                 *nominal-y-vector* *nominal-z-vector*)))
                       (position (if y-up? (z-up->y-up position) position))
                       (rotation (if y-up?
                                     (look-at-rotation (z-up->y-up gaze) (z-up->y-up up))
                                     (matrix-to-rotation (getf viewpoint :orientation))))
                       (field-of-view (degree (getf viewpoint :field-of-view)))
                       (id (format nil "~a~(~a~)" id-prefix key)))
                  (format *stream* "<Viewpoint DEF=\"~a\" id=\"~a\" position=\"~a\" orientation=\"~a\" fieldOfView=\"~a\" description=\"~a\"></Viewpoint>"
                          id id
                          (x3d-point-string position)
                          (x3d-rotation-string rotation)
                          field-of-view
                          (string-capitalize key))))
            (plist-keys (the viewpoints))
            (plist-values (the viewpoints)))))

   ;; The scene without its eyes: the background and the geometry of
   ;; every view, as cad-output writes them.  Wrap this in a Transform
   ;; carrying *z-up->y-up-rotation-string* for a y-up document.
   (scene-contents
    ()
    (cl-who:with-html-output (*stream* nil)
      (let ((background (lookup-color (the background-color))))
	(cl-who:htm (:|Background| :|skyColor| (format nil "~a ~a ~a"
						       (to-double-float (get-x background))
						       (to-double-float (get-y background))
						       (to-double-float (get-z background))))))
      (mapc #'(lambda(view)
		(let ((object-roots (ensure-list (the-object view object-roots)))
		      (objects (ensure-list (the-object view  objects))))
		  (mapc #'(lambda(root) (write-the-object root (cad-output-tree :header? nil))) object-roots)
		  (mapc #'(lambda(leaf) (write-the-object leaf (cad-output :header? nil))) objects)))
	    (the views))))

   (cad-output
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
           (color (or color (getf (the display-controls) :color)))
           ;; a part with no colour, or one whose name the table does not
           ;; know under any spelling (lookup-color), is shaded grey: the
           ;; line drawing's black made a silhouette of it.  color-decimal
           ;; counts only where an object computes its own, i.e. it is
           ;; not the default foreground that a missing colour gives.
           (color (cond ((and color (nth-value 1 (lookup-color color))) color)
                        ((and (null color)
                              (not (equalp (the color-decimal) (lookup-color nil))))
                         (the color-decimal))
                        (t *x3d-default-color*))))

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

;; Promoted from the Galaxy World patches (2026-09-05): without this
;; lens a bezier-curve silently emits NOTHING in an x3d scene.  The
;; gap was masked on surf-capable images, whose curves ride surf's
;; (x3d curve) lens instead.  Sampled chords of the cubic, the same
;; emission shape as global-polyline; sixteen chords keep a single
;; cubic segment below pixel scale at any sane zoom.
(define-lens (x3d bezier-curve)()
  :output-functions
  ((shape
    ()
    (let ((points (the (equi-spaced-points 17))))
      (cl-who:with-html-output (*stream* nil :indent nil)
        (:|Shape|
         (:|Appearance| (progn (when (getf (the display-controls) :linetype)
                                 (write-the line-properties))
                               (write-the material-properties)))
         (:|IndexedLineSet| :|coordIndex| (format nil "~{~a ~}-1" (list-of-numbers 0 (1- (length points))))
                            (:|Coordinate| :|point| (format nil "~{~a~^ ~}"
                                                            (let ((*read-default-float-format* 'single-float))
                                                              (mapcar #'(lambda(point) (format nil "~a ~a ~a"
                                                                                               (coerce (get-x point) 'single-float)
                                                                                               (coerce (get-y point) 'single-float)
                                                                                               (coerce (get-z point) 'single-float)))
                                                                      (mapcar #'(lambda(point) (the (global-to-local* point)))
                                                                              points))))))))))))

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

(defun convex-polygon-p (points)
  "Whether the planar polygon POINTS turns the same way at every corner, so
that a viewer may fan it into triangles from any vertex (X3D's convex,
true by default).  A triangle always does; points repeated in a row are
passed over, and a corner within a billionth of straight counts as turning
either way."
  (let* ((points (clean-polygon points))
         (n (length points)))
    (or (<= n 3)
        (let ((normal (polygon-normal points))
              (v (coerce points 'simple-vector)))
          (and (plusp (length-vector normal))
               (dotimes (i n t)
                 (let* ((a (svref v i))
                        (b (svref v (mod (1+ i) n)))
                        (c (svref v (mod (+ i 2) n)))
                        (in (subtract-vectors b a))
                        (out (subtract-vectors c b))
                        (scale (* (length-vector in) (length-vector out) (length-vector normal))))
                   (when (and (plusp scale)
                              (< (/ (dot-vectors (cross-vectors in out) normal) scale) -1d-9))
                     (return nil)))))))))

(define-lens (x3d ifs-output-mixin)()
  :output-functions
  ((shape
    ()
    (cl-who:with-html-output (*stream* nil :indent t)
      (:|Shape|
        (:|Appearance| (write-the material-properties))
        ;; a face that is not convex (a gear's end face, any outline with
        ;; a notch) is said to be so: X3D takes every polygon as convex
        ;; unless told, and a viewer that believes it (X_ITE) fans the
        ;; face into slivers from one vertex
        ((:|IndexedFaceSet| :|solid| "FALSE"
           :|convex| (unless (every #'convex-polygon-p (the polygons-for-ifs)) "FALSE")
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
