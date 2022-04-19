;;
;; Copyright 2022 Genworks International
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

;;(define-format a-frame (x3d))
  
(define-format a-frame (base-format))

(defparameter *onclick* nil)

(define-lens (a-frame base-drawing)()
  :output-functions
  ((cad-output
    ()
    (cl-who:with-html-output (*stream* nil)
      (let ((background (lookup-color (the background-color))))
        (declare (ignore background))
        ;; set skycolor based on this background
	   (mapc #'(lambda(view)
		     (let ((object-roots (ensure-list (the-object view object-roots)))
			   (objects (ensure-list (the-object view  objects))))
		       (when *debug?* (print-variables object-roots objects))
		       (mapc #'(lambda(root) (write-the-object root cad-output-tree)) object-roots)
		       (mapc #'(lambda(leaf) (write-the-object leaf cad-output)) objects)))
		 (the views)))))))

(define-lens (a-frame base-object)()
  :output-functions
  ((cad-output
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (write-the shape)))
   
   (cad-output-tree
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (let ((children (the children)))
        (if children (mapc #'(lambda(child) (write-the-object child cad-output-tree)) (the children))
            (write-the cad-output)))))))


(define-lens (a-frame box)()
  :output-functions
  ((shape
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
	((:a-box 
          :width (number-round (the width) 5)
          :depth (number-round (the length) 5)
          :height (number-round (the height) 5)
          :color (lookup-color (getf (the display-controls) :color) :format :hex)))))))


#+converted   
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


#+converted   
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


#+converted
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
#+converted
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

#+converted
(define-lens (x3d cone)()
  :output-functions
  (
   (shape
    ()
    (if (the simple?)
	(cl-who:with-html-output (*stream* nil :indent nil) ;;with-corrected-orientation
	    (:|Shape|
	      (:|Appearance| (write-the material-properties))
	      (:|Cone| :|bottomRadius| (to-double-float (the radius-1))
		:|topRadius| (to-double-float (the radius-2))
		:|height| (to-double-float (the length))
		:|bottom| (when (the bottom-cap?) "TRUE"))))
	(call-next-method)))))
	

#+converted
(define-lens (x3d sphere)()
  :output-functions
  (
   (shape
    ()
    (if (the simple?)
	(cl-who:with-html-output (*stream* nil :indent nil)
	  (:|Shape|
	   (:|Appearance| (if (getf (the display-controls) :pixel-texture)
			    (write-the pixel-texture)
			    (write-the material-properties)))
	   (:|Sphere| :|radius| (the radius))))
	(call-next-method)))))



;;
;; FLAG -- why doesn't this need the corrected-orientation?
;;
#+converted
(define-lens (x3d cylinder)()
  :output-functions
  (
   (shape
    ()
    (if (the simple?)
	(cl-who:with-html-output (*stream* nil :indent nil)
	  (:|Shape|
	    (:|Appearance| (write-the material-properties))
	    (:|Cylinder| :|radius| (to-double-float (the radius))
	      :|height| (to-double-float (the length)))))
	(call-next-method)))))





#+converted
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
					(format nil "~a ~a ~a" (get-x point) (get-y point) (get-z point)))) points))))))))))

#+converted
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
#+converted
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


#+converted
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

