;; Standalone 2D Drawing Generation System for Gendl
;; Created using Gendl's base-drawing/base-view system
;; Provides clean API for generating technical drawings from 3D objects

(in-package :gdl-user)

;;
;; Flexible drawing object that extends base-drawing with configurable parameters
;;
(define-object single-view-drawing (base-drawing)
  :documentation
  (:description
   "A more flexible version of sample-drawing with configurable view
parameters")
  
  :input-slots
  ((projection-vector (getf *standard-views* :trimetric))
   (border-box? nil)
   (display-objects nil) (display-object-roots nil))

  
  :objects
  ((main-view :type 'base-view
              :projection-vector (the projection-vector)
	      :objects (the display-objects)
	      :object-roots (the display-object-roots)
              :border-box? (the border-box?))))

(defun generate-single-view-drawing (&key objects object-roots 
				       (format :pdf)
				       (output-file nil)
				       (projection-vector :trimetric)
				       width length border-box?
				       (background-color :white))
  "Create a standalone drawing from objects or object-roots with various output formats.
   
   :objects - List of GDL objects to draw directly
   :object-roots - List of GDL objects whose leaves will be drawn  
   :format - :svg, :pdf, :png, :jpeg
   :output-file - File path (if nil, auto-generated for non-SVG)
   :projection-vector - View direction keyword (:top, :front, :trimetric, etc.) or vector
   :border-box? - Draw border around view
   :background-color - Background color"
  
  (let* ((drawing (apply #'make-object
			 'single-view-drawing
                         (append
			  (list :display-objects (ensure-list objects)
				:display-object-roots (ensure-list object-roots)
				:projection-vector (if (keywordp projection-vector)
                                                       (getf *standard-views* projection-vector)
                                                       projection-vector)
				:border-box? border-box?)
			  (when width (list :width width))
			  (when length (list :length length)))))
	 (output-file (or output-file
			  (merge-pathnames (format nil "single-view-output.~a" format)
					   (glisp:temporary-folder))))
	 (width (theo drawing width))
	 (length (theo drawing length)))

    (ecase format
      (:pdf
       (with-format (pdf output-file :page-width width
				     :page-length length
				     :background-color background-color)
         (write-the-object drawing cad-output)))
      
      (:png
       (with-format (png output-file 
			    :page-width width :page-length length
			    :background-color background-color)
         (write-the-object drawing cad-output)))
      
      (:jpeg
       (with-format (jpeg output-file 
			  :page-width width :page-length length
			  :background-color background-color)
         (write-the-object drawing cad-output))))
    output-file))


(define-object two-view-drawing (single-view-drawing)

  :objects
  ((main-view :type 'null-object)

   (two-views :type 'base-view
	      :sequence (:size 2)
	      :border-box? (the border-box?)
	      :objects (the display-objects)
	      :object-roots (the display-object-roots)
	      :width (the width)
	      :length (half (the length))
	      :projection-vector (ecase (the-child index)
				   (0 :front) (1 :top))
	      :center (translate (the center)
				 (ecase (the-child index)
				   (0 :rear) (1 :front))
				 (half (the-child length))))))


(defun generate-two-view-drawing (&key objects object-roots 
                                    (format :pdf)
                                    (output-file nil)
                                    width length
                                    (border-box? t)
                                    (background-color :white))
  "Proof of concept of two hardcoded views in a drawing with same objects and object-roots"

  (let* ((drawing (apply #'make-object
			 'two-view-drawing
                         (append
			  (list :display-objects (ensure-list objects)
				:display-object-roots (ensure-list object-roots)
				:border-box? border-box?)
			  (when width (list :width width))
			  (when length (list :length length)))))
	 (output-file (or output-file
			  (merge-pathnames (format nil "two-view-output.~a" format)
					   (glisp:temporary-folder))))
	 (width (theo drawing width))
	 (length (theo drawing length)))
    
    (ecase format
      (:pdf
       (with-format (pdf output-file :page-width width
				     :page-length length
				     :background-color background-color)
         (write-the-object drawing cad-output)))
      
      (:png
       (with-format (png output-file 
			 :page-width width :page-length length
			 :background-color background-color)
         (write-the-object drawing cad-output)))
      
      (:jpeg
       (with-format (jpeg output-file 
			  :page-width width :page-length length
			  :background-color background-color)
         (write-the-object drawing cad-output))))
    output-file))
  



;;
;; Multi-view drawing system. Code from here down is Still broken, needs testing and
;; inspection of resulting pdf and png/jpgs to see that layout is
;; correct on the page.
;;
(define-object multi-view-drawing (two-view-drawing)
  :documentation
  (:description
   "Drawing with multiple views arranged on a single sheet")
  
  :input-slots
  (
   (views-config '((:projection-vector :trimetric)
                   (:projection-vector :top )
                   (:projection-vector :front )))
   
   (view-spacing 5)
   (margin 5)
   (view-border? nil))
  
  :computed-slots
  ((views-per-row (floor (sqrt (length (the views-config)))))
   (views-per-column (ceiling (/ (length (the views-config))
				 (the views-per-row))))
   (available-width (- (the page-width) (* 2 (the margin))))
   (available-length (- (the page-length) (* 2 (the margin))))
   (view-cell-width (/ (- (the available-width)
			  (* (1- (the views-per-row)) (the view-spacing)))
                       (the views-per-row)))
   (view-cell-length (/ (- (the available-length)
			   (* (1- (the views-per-column))
			      (the view-spacing)))
                        (the views-per-column))))
  
  :objects
  ((two-views :type 'null-object)

   (drawing-views :type 'base-view
		  :sequence (:size (length (the views-config)))
		  :pseudo-inputs (view-config)
		  :view-config (nth (the-child index) (the views-config))
		  :projection-vector
		  (let ((key (getf (the-child view-config) :projection-vector)))
		    (if (keywordp key) (getf *standard-views* key) key))
		  :objects (the display-objects)
		  :object-roots (the display-object-roots)
		  :width (the view-cell-width)
		  :length (the view-cell-length)
		  :center (the (center-for-index (the-child index)))
		  :border-box? (the border-box?)))
  
  :functions
  ((center-for-index
    (index)
    (let* ((row (floor index (the views-per-row)))
	   (col (mod index (the views-per-row))))
      (let ((delta-x (+ (- (half (the page-width)))
			(the margin)
			(* col (+ (the view-cell-width) (the view-spacing)))
			(half (the view-cell-width))))
	    (delta-y (- (+ (half (the page-length)) (- (the margin)))
			(* row (+ (the view-cell-length) (the view-spacing)))
			(half (the view-cell-length)))))
	(translate (the center)
		   (if (plusp delta-x) :right :left)
		   (abs delta-x)
		   (if (plusp delta-y) :rear :front)
		   (abs delta-y)))))))


;;
;; Preset layout configurations
;;
(defun get-preset-views-config (layout-type)
  "Return preset view configurations for common multi-view layouts"
  (case layout-type
    (:orthographic-3view
     '((:projection-vector :front :title "Front View")
       (:projection-vector :top :title "Top View") 
       (:projection-vector :right :title "Right View")))
    (:isometric-plus-ortho
     '((:projection-vector :trimetric :title "Isometric")
       (:projection-vector :front :title "Front")
       (:projection-vector :top :title "Top")))
    (:standard-4view
     '((:projection-vector :top :title "Top View")
       (:projection-vector :front :title "Front View")
       (:projection-vector :right :title "Right View")
       (:projection-vector :trimetric :title "Isometric View")))
    (:six-view-standard
     '((:projection-vector :front :title "Front")
       (:projection-vector :top :title "Top")
       (:projection-vector :right :title "Right")
       (:projection-vector :rear :title "Rear")
       (:projection-vector :bottom :title "Bottom")
       (:projection-vector :left :title "Left")))
    (:comparison-views
     '((:projection-vector :trimetric :title "Trimetric")
       (:projection-vector :tri-l :title "Tri-L")
       (:projection-vector :tri-r-r :title "Tri-R-R")
       (:projection-vector :front :title "Front")))
    (otherwise
     (error "Unknown layout type: ~a" layout-type))))

;;
;; Multi-view generation function
;;
(defun generate-multi-view-drawing (&key objects object-roots 
                                      (views-config :orthographic-3view)
                                      (format :pdf)
                                      (output-file nil)
                                      width length
                                      (view-spacing 5)
                                      (margin 5)
                                      (border-box? nil)
                                      (background-color :white))
  "Create a multi-view technical drawing on a single sheet.
   
   :views-config - Either a keyword for preset (:orthographic-3view, :isometric-plus-ortho, 
                   :standard-4view, :six-view-standard, :comparison-views) or custom list of view specs
   Other parameters same as generate-drawing"
  
  (let* ((actual-views-config 
           (if (keywordp views-config)
               (get-preset-views-config views-config)
               views-config))
         (drawing (apply #'make-object
			 'multi-view-drawing
                         (append
			  (list :display-objects objects
				:display-object-roots object-roots
				:views-config actual-views-config
				:border-box? border-box?
				:view-spacing view-spacing
				:margin margin)
			  (when width (list :width width))
			  (when length (list :length length)))))
	 (output-file (or output-file
			  (merge-pathnames (format nil "multi-view-output.~a" format)
					   (glisp:temporary-folder))))
	 (width (theo drawing width))
	 (length (theo drawing length)))
    
    (ecase format

      (:pdf
       (with-format (pdf output-file :page-width width :page-length length
				     :background-color background-color)
         (write-the-object drawing cad-output)))
      
      (:png
       (with-format (png output-file 
			    :page-width width :page-length length
			    :background-color background-color)
         (write-the-object drawing cad-output)))

      (:jpeg
       (with-format (jpeg output-file 
			    :page-width width :page-length length
			    :background-color background-color)
         (write-the-object drawing cad-output))))

    output-file))


