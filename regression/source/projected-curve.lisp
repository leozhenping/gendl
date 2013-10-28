;;
;; Copyright 2002, 2009 Genworks International and Genworks BV 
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


(in-package :gdl-lift-tests)


(define-object projected-curve-test (projected-curve)
  
  :computed-slots
  ((projection-vector (make-vector 0 0 -1))
   
   
   (regression-test-data (multiple-value-list (the b-spline-data))))
  
  :objects
  ((surface :type 'test-fitted-surface
	    :display-controls (list :color :pink)
	    :grid-length 10 :grid-width 10 :grid-height 5)
   
   (curve-in :type 'b-spline-curve
	     :display-controls (list :color :grey-light-very)
	     :control-points (list (make-point 3 5 7)
				   (make-point 5 8 7) 
				   (make-point 7 10 7) 
				   (make-point 8 5 7) 
				   (make-point 7 0 7) 
				   (make-point 5 0 7) 
				   (make-point 3 5 7)))))


(register-test-definition 'projected-curve-test)


(define-object projected-curve-test-2 (base-object)


  :objects
  ((circles :type 'arc-curve 
	    :sequence (:size 2)
	    :orientation (alignment :top (the (:face-normal-vector :rear)))
	    :radius 10
	    :center (translate (the center)
			       (ecase (the-child index)
				 (0 :rear) (1 :front))
			       (the-child radius)))

   (surface :type 'ruled-surface 
	    :curve-1 (the (circles 0))
	    :curve-2 (the (circles 1)))

   (curve-to-project :type 'arc-curve
		     :radius (* 0.8 (the (circles 0) radius))
		     :center (translate (the center)
					:up 
					(* 1.2 (the-child radius))))
   (projected :type 'projected-curves
	      :approximation-tolerance 0.0001
	      :curve-in (the curve-to-project)
	      :projection-vector (the (face-normal-vector :bottom)))))


(define-object extruded-solid-test-5 (extruded-solid)

  :hidden-objects ((projected :type 'projected-curve-test-2))

  :computed-slots ((display-controls (list :color :purple))
		   (profile (the projected projected (curves 1)))
		   (distance 8)))



(define-object merged-solid-test-2  (base-object)

  :hidden-objects
  ((projected :type 'projected-curve-test-2)

   (top-profile :type 'boxed-curve
		:curve-in (the projected projected (curves 1))
		:center (translate (the-child curve-in center) 
				   :up (the projected (circles 0) radius)))


   (extruded :type 'extruded-solid
	     :profile (the top-profile)
	     :axis-vector (the (face-normal-vector :bottom))
	     :distance (twice (twice (the projected (circles 0) radius)))))

  :objects
  ((merged :type 'merged-solid
	   :brep (the projected surface brep)
	   :other-brep (the extruded)
	   :make-manifold? t
	   :display-controls (list :color :purple))))


;;
;; FLAG -- move this into GDL surf primitives and promote
;; projected-curve to projected-curve-mixin, which is a simple
;; base-object without carrying a curve at the toplevel.
;;

(define-object projected-curves (projected-curve)

  :objects
  ((curves :type 'b-spline-curve
	   :sequence (:size (the uv-curves number-of-elements))
	   :knot-vector (the (uv-curves (the-child index)) knot-vector)
	   :weights (the (uv-curves (the-child index))  weights)
	   :degree (the (uv-curves (the-child index))  degree)
	   :control-points (mapcar #'(lambda(point)
				       (the surface (point (get-x point) (get-y point))))
				   (the (uv-curves (the-child index)) control-points))))
  
  :hidden-objects
  ((uv-curves :type 'curve
	      :sequence (:size (length (the native-curves-uv)))
	      :native-curve (nth (the-child index) (the native-curves-uv)))))

  

(define-object cyl (cylinder-solid)
  :computed-slots 
  ((length 10) (radius 5)))