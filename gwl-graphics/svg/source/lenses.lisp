;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :svg)

;;
;; Standalone (non-web) SVG output for base-drawing: a complete,
;; self-contained <svg> document with no DOM ids, ajax hooks, or other
;; web-application dependencies. The web-drawing lens below remains the
;; specialized web-embedded variant.
;;
;; Coordinate note: the (svg base-view) lens accumulates each view's
;; center plus (width/2, length/2) into *svg-translation* and the
;; view-object-cache lens y-flips against the view length -- a frame
;; designed for a single full-page view. For views positioned on a
;; larger page, each view's output is off by a constant
;; ((page-width - view-width)/2, (page-length - view-length)/2),
;; corrected here with a <g transform=translate(...)> wrapper.
;;
(define-lens (svg base-drawing)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (page-width page-length background-color)
      (let ((background (lookup-color (or background-color :white) :format :hex)))
        (with-html-output (*stream*)
          ((:svg :xmlns "http://www.w3.org/2000/svg"
                 :|viewBox| (format nil "0 0 ~a ~a" page-width page-length)
                 :width page-width
                 :height page-length)
           ((:rect :x 0 :y 0 :width page-width :height page-length
                   :fill background :stroke "none"))
           (dolist (view (the views))
             (htm ((:g :transform
                       (format nil "translate(~a, ~a)"
                               (number-round (half (- page-width (the-object view width))) 4)
                               (number-round (half (- page-length (the-object view length))) 4)))
                   (write-the-object view cad-output)))))))))))


(define-lens (svg web-drawing ;; base-drawing
		  )()
  :output-functions
  ((cad-output
    ()
    (let ((view-center (if (the user-center) 
                           (scalar*vector (the user-scale) (the user-center)) 
                           (make-point 0 0 0))))
      (with-format-slots (view)
        (let ((parent-scale (when view (the-object view view-scale-total)))
	      ;;(width (the width)) (height (the height))
	      )
	  (cl-who:with-html-output (*stream*)
	    ((:svg :id (format-slot id)
		   :style (format-slot style)
		   :onmousedown (when (the parent vector-graphics-onclick?)
				  (the parent (gdl-ajax-call :function-key :dig-point :bashee (the parent)
							     :respondent (the parent :respondent))))
		   :viewBox (format nil "0 0 ~a ~a"
				    (the page-width)
				    (the page-length))
		   
		   :preserveAspectRatio "xMidYMid meet"
		   :class (the svg-class)
		   :width "100%"
		   :height "100%"

		   )
	     (mapc
	      #'(lambda(child-view)
		  (let ((old-scale (the-object child-view user-scale)))
		    (when parent-scale (the-object child-view (set-slot! :user-scale parent-scale))) ;; FLAG ?? 
		    (with-translated-state (:svg (make-point (- (get-x view-center)) 
							     (- (get-y view-center))))
		      (write-the-object child-view cad-output))
		    (when parent-scale (the-object child-view (set-slot! :user-scale old-scale)))))
	      (the views))))))))))
	     


(define-lens (svg base-view)()
  
  :output-functions
  ((cad-output
    ()
    
    (set-format-slot view self)
    
    (let ((geom-base::*svg-view-length* (the length))
          (center (the center)) 

          (view-center (scalar*vector (the view-scale-total)
                                      (keyed-transform*vector (the view-transform)
                                                              (the view-center)))))
      (with-translated-state (:svg 
                              (make-point (+ (get-x center) (half (the width)))
                                          (+ (get-y center) (half (the length)))))
        ;;
        ;; FLAG - look into capturing this translate in the
        ;; vertex-array-2d-scaled in view-object-cache.  so it will
        ;; become unecessary here.
        ;;
        (with-translated-state (:svg (make-vector (- (get-x view-center)) 
                                                  (- (get-y view-center))))
          
          (dolist (cache (list-elements (the object-caches)))

            (write-the-object cache lines-and-curves)))
        
        (dolist (cache (list-elements (the object-caches))) 
          (write-the-object cache object cad-output))
        
        (with-format-slots (view)
          (set-format-slot view nil)
          (dolist (cache (list-elements (the annotation-caches)))
            ;;
            ;; FLAG -- why are these both here?
            ;;
            (write-the-object cache object cad-output) 
            (write-the-object cache lines-and-curves))
          (set-format-slot view view))
        
        ))
    
    (set-format-slot view nil))))



(define-lens (vector-graphics geom-base::view-object-cache) ()
  :output-functions
  ((line-path-string
    (line-index-pairs 2d-vertices)
    (when line-index-pairs
      (let (prev-end (move? t))
	(format nil "~{~a~^ ~}"
		(mapcar 
		 #'(lambda(line-index-pair)
		     (destructuring-bind (start-index end-index) line-index-pair
		       (let ((start (svref 2d-vertices start-index)) 
			     (end (svref 2d-vertices end-index)))

			 (setq move? (not (and prev-end (coincident-point? start prev-end))))
			 (setq prev-end end)

			 (format nil "~a ~a ~a"
				 (if move?
				     (format nil "M ~a ~a "
					     (number-round (get-x start) 4)
					     (number-round (get-y start) 4))
				     " ")
				 (number-round (get-x end) 4)
				 (number-round (get-y end) 4)))))
		 line-index-pairs)))))


   (curve-path-string
    (curve-index-quadruples 2d-vertices)
    (when curve-index-quadruples
      (let (coords)
	(mapc #'(lambda(curve-index-quadruple)
		  (destructuring-bind (start-index c1-index c2-index end-index) 
		      curve-index-quadruple
		    (let ((start (svref 2d-vertices start-index))
			  (end (svref 2d-vertices end-index))
			  (c1 (svref 2d-vertices c1-index))
			  (c2 (svref 2d-vertices c2-index)))
		      (push (list start c1 c2 end) coords)))) curve-index-quadruples)
	(setq coords (nreverse coords))
	(let (prev-end (move? t))
	  (format nil "~{~a~}"
		  (mapcar 
		   #'(lambda(curve)
		       (setq move? t)
		       (destructuring-bind (start c1 c2 end) curve
			 (when (and prev-end (coincident-point? start prev-end))
			   (setq move? nil))
			 (setq prev-end end)
			 (format nil "~aC  ~a ~a ~a ~a ~a ~a "
				 (if move? (format nil "M ~a ~a "
						   (number-round (get-x start) 4)
						   (number-round (get-y start) 4)) "")
				 (number-round (get-x c1) 4)
				 (number-round (get-y c1) 4)
				 (number-round (get-x c2) 4)
				 (number-round (get-y c2) 4)
				 (number-round (get-x end) 4)
				 (number-round (get-y end) 4)
                                                     
				 ))) coords))))))


   (other-path-string
    (path-info)
    (format nil "~{~a~^ ~}" (mapcar #'(lambda(component)
					(if (keywordp component)
					    (ecase component (:move "M") (:line "L") (:curve "C"))
					    (format nil "~a ~a"
						    (number-round (get-x component) 4)
						    (number-round (get-y component) 4)))) path-info)))))
    


(define-lens (svg geom-base::view-object-cache)()
  :output-functions
  ((lines-and-curves
    ()
    (unless (zerop (length (the vertex-array-2d-scaled)))
      (let ((object (the object)) 
            (2d-vertices 
	     (unless (the path-info-2d-scaled)
	       (map 'vector #'(lambda(vertex) 
				(let ((point 
				       (add-vectors (subseq vertex 0 2) 
						    geom-base:*svg-translation*)))
				  (make-point (get-x point) 
					      (- (the length) (get-y point)))))
		    (the vertex-array-2d-scaled))))
	    

	    (path-info (when (the path-info-2d-scaled)
			 (mapcar #'(lambda(component)
				     (if (keywordp component) component
					 (let ((point 
						(add-vectors component geom-base:*svg-translation*)))
					   (make-point (get-x point) 
						       (- (the length) (get-y point))))))
				 (the path-info-2d-scaled)))))


	(let ((line-index-pairs (when 2d-vertices (the-object object %line-vertex-indices%)))
              ;; what the path stands for: in a hidden-line view the
              ;; remover's segment bundle stands in for a model object,
              ;; and it is the model object that is named and selected
              (named (if (typep object 'geom-base::hidden-line-segments)
                         (the-object object source)
                         object))
              (curve-index-quadruples (when 2d-vertices (the-object object %curve-vertex-indices%)))
              (display-controls (or (geom-base::find-in-hash object *display-controls*)
                                    (the object display-controls)))
	      #+nil ;; FLAG -- do we need some kind of unique ID? If so, this name is too long, find something else. 
	      (name (base64-encode-safe 
		     (format nil "~s~s" 
			     (the-object object  root-path)
			     (the  root-path)))))

	  (let ((line-path-string (write-the (line-path-string line-index-pairs 2d-vertices)))
		(curve-path-string (write-the (curve-path-string curve-index-quadruples 2d-vertices)))
		(other-path-string (write-the (other-path-string path-info)))
		(stroke-linejoin (getf display-controls :stroke-linejoin "round"))
		(stroke (or (when (getf display-controls :color)
			      (lookup-color (getf display-controls :color) :format :hex))
			    (the-object object color-hex)))
		(fill (or (when (getf display-controls :fill-color)
			    (lookup-color (getf display-controls :fill-color) :format :hex))
			  (the-object object fill-color-hex) "transparent"))
		(stroke-width (let ((value (getf display-controls :line-thickness)))
				(when value (setq value (number-round value 4))) (or value 1.0)))
		;; (dash gap), the same shape the pdf lens reads; in
		;; screen pixels under non-scaling-stroke.
		(stroke-dasharray (let ((pattern (getf display-controls :dash-pattern)))
				    (when pattern
				      (format nil "~a ~a"
					      (number-round (first pattern) 4)
					      (number-round (second pattern) 4)))))
		(onclick (cond ((the-object named onclick-function)
				(the parent parent parent  ;; FLAG -- pass this in!
				     (gdl-ajax-call :function-key :call-onclick-function!
						    :arguments (list named))))
			       ((and (defaulting (the viewport)) (eql (defaulting (the viewport digitation-mode)) :select-object))
				(the viewport (gdl-ajax-call :function-key :set-object-to-inspect!
							     :arguments (list named))))
			       (t nil)))
		(reference (root-path-reference named)))

	    (when (plusp (length (string-trim " " (string-append line-path-string curve-path-string other-path-string))))
	      (with-html-output (*stream*)
		;; data-root-path names the object to the page as a
		;; sluice's tree names its nodes, so either can light the
		;; other under the pointer
		((:path :d (string-append line-path-string curve-path-string other-path-string)
			:vector-effect "non-scaling-stroke"
			:stroke-linejoin stroke-linejoin
			:stroke stroke :fill fill :stroke-width stroke-width
			;; the part's colour as a custom property too: a
			;; page's stylesheet can then draw it in a colour
			;; computed from it (a dark skin lifting a dark
			;; colour), which it cannot from the attribute
			:style (when (stringp stroke) (format nil "--part:~a" stroke))
			:stroke-dasharray stroke-dasharray
			:data-root-path (escape-string reference)
			:onclick onclick
			:onmouseover (format nil "this.style.strokeWidth = ~a;" (* stroke-width 3))
			:onmouseout (format nil "this.style.strokeWidth = ~a;" stroke-width))
		 ;; the reference, and the object's type under it
		 (:title (esc (format nil "~a~%~(~a~)" reference
				      (ignore-errors (the-object named type)))))))))))))))
	


(defun svg-font-family (font-name)
  "Map a PDF built-in font name to an SVG font-family/weight/style.
Returns (values family weight style)."
  (let* ((name (string-downcase (string font-name)))
         (family (cond ((search "courier" name) "monospace")
                       ((search "times" name) "serif")
                       ((search "symbol" name) "serif")
                       (t "sans-serif")))
         (weight (if (search "bold" name) "bold" "normal"))
         (style (if (or (search "italic" name) (search "oblique" name))
                    "italic" "normal")))
    (values family weight style)))

(define-lens (svg text-line)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (let ((view-scale (if view (the-object view view-scale-total) 1))
            (corner (if view (the-object view (view-point (the corner))) (the corner)))
            (flip-height (or geom-base::*svg-view-length* (the length))))
        (let* ((font-size (* (the character-size) view-scale))
               (rotation (angle-between-vectors-d 
                          (if view 
                              (matrix*vector (the-object view view-transform-inverse) geom-base::+rear-vector+)
                              geom-base::+rear-vector+)
                          (the (face-normal-vector :rear)) geom-base::+top-vector+))
               (point (add-vectors (subseq corner 0 2) geom-base:*svg-translation*))
               (x (number-round (get-x point) 4))
               (y (number-round (- flip-height (get-y point)) 4)))
          (multiple-value-bind (family weight style)
              (svg-font-family (the font))
            (with-html-output (*stream*)
              ((:text :x x :y y
                      :font-family family
                      :font-weight weight
                      :font-style style
                      :font-size (number-round font-size 4)
                      :fill (or (the color-hex) "#000000")
                      :transform (unless (zerop rotation)
                                   (format nil "rotate(~a, ~a, ~a)"
                                           (number-round (- rotation) 4) x y)))
               (esc (the %text-to-draw%)))))))))))


;; Zero-length path + stroke-linecap round + vector-effect
;; non-scaling-stroke: the marker's entire visible size comes from
;; stroke-width alone, the one SVG quantity exempt from the ambient
;; transform, so it stays a constant number of screen pixels through
;; any interactive zoom/pan (svg-pan-zoom included) -- not just across
;; GDL's own per-view scale differences, which is all the legacy pdf
;; lens above addresses. This is deliberately a round dot rather than
;; a literal plus-shaped crosshair: real path geometry (the arms of a
;; plus) has no such exemption and would still grow or shrink with
;; zoom -- a true fixed-length crosshair under live zoom would need
;; JS-side counter-scaling, not attempted here. When scaled? is T the
;; marker instead grows/shrinks with the view like ordinary geometry,
;; via a plain scaled circle.
(define-lens (svg point)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (let* ((center (if view (the-object view (view-point (the center))) (the center)))
             (flip-height (or geom-base::*svg-view-length* 500))
             (screen-point (add-vectors (subseq center 0 2) geom-base:*svg-translation*))
             (x (number-round (get-x screen-point) 4))
             (y (number-round (- flip-height (get-y screen-point)) 4))
             (color (lookup-color (the color-key) :format :hex)))
        (if (the scaled?)
            (let ((view-scale (if view (the-object view view-scale-total) 1)))
              (with-html-output (*stream*)
                ((:circle :cx x :cy y
                          :r (number-round (max 0.1 (* (the crosshair-length) view-scale)) 4)
                          :style (when (stringp color) (format nil "--part:~a" color))
                          :fill color :stroke "none"))))
            (with-html-output (*stream*)
              ((:path :d (format nil "M ~a ~a L ~a ~a" x y x y)
                      :vector-effect "non-scaling-stroke"
                      :stroke-linecap "round"
                      :style (when (stringp color) (format nil "--part:~a" color))
                      :stroke color
                      :stroke-width (number-round (twice (the crosshair-length)) 4))))))))))


;; Bare 3D vector/point (as returned by make-point or make-vector --
;; a plain array, not a point instance): rendered the same
;; view-independent way as (svg point) above, with default size and
;; color since a raw vector carries no crosshair-length / color-key /
;; scaled? slots of its own to read.
(define-lens (svg vector)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (let* ((center (if view (the-object view (view-point self)) self))
             (flip-height (or geom-base::*svg-view-length* 500))
             (screen-point (add-vectors (subseq center 0 2) geom-base:*svg-translation*))
             (x (number-round (get-x screen-point) 4))
             (y (number-round (- flip-height (get-y screen-point)) 4)))
        (with-html-output (*stream*)
          ((:path :d (format nil "M ~a ~a L ~a ~a" x y x y)
                  :vector-effect "non-scaling-stroke"
                  :stroke-linecap "round"
                  :stroke (lookup-color :grey-light-very :format :hex)
                  :stroke-width 6))))))))



