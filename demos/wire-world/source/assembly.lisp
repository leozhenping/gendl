(in-package :wire-world)

(define-object assembly (base-object)

  :objects
  ((hangar :type 'hangar
	   :orientation (alignment :top (the (face-normal-vector :rear)))
	   :center (translate (the center) 
			      :right (half (the-child width))
			      :front (half (the-child height))))

   

   (mudball :type 'sphere
	    :display-controls (list :color :brown)
	    :radius 3
	    :inner-radius 2.5
	    ;;:end-horizontal-arc pi
	    :start-vertical-arc 0
	    :end-vertical-arc (/ pi 4)
	    :center (translate (the center) :left 10 :rear 10 :up (the-child radius)))

   (ground :type 'ground
	   :height 0 :length 50 :width (* +phi+ 50))

   (tree :type 'tree
	 :center (translate (the center) :left 12 :front 12 :top (half (the-child length)))
	 :orientation (alignment :rear (the (face-normal-vector :top)))
	 :length 7
	 :radius-1 3 :radius-2 0)

   (teepee :type 'teepee 
	   :center (translate (the center) :right 4 :front 12 :top (half (the-child length)))
	   :orientation (alignment :rear (the (face-normal-vector :top)))
	   :length 3
	   :arc (* 3/2 pi)
	   :radius-1 2 :radius-2 0.5
	   :inner-radius-1 1.8 :inner-radius-2 0.3)


   (traffic-cone :type 'traffic-cone
		 :center (translate (the center) :left 5 :up (half (the-child length)))
		 :orientation (alignment :rear (the (face-normal-vector :top)))
		 :length 1
		 :radius-1 0.5
		 ;;:arc pi
		 )

   
   (reactor :type 'spherical-cap
	    :display-controls (list :color :purple )
	    :base-radius 3
	    :axis-length 2
	    :center (translate (the center) 
			       :up (half (the-child height))
			       :left 17 :front 5))
   

   #+nil
   (waterslide :type 'route-pipe
	       :vertex-list (list (make-point 20 20 20)
				  (make-point 20 19 15)
				  (make-point 18 19 10)
				  (make-point 18 16 5))
	       :default-radius 5
	       :outer-pipe-radius 1
	       :inner-pipe-radius 0.8
	       :display-controls (list :color :blue-steel
				       :transparency 0.3
				       :shininess 0.7
				       :spectral-color :white))

   (silo :type 'silo
	 :radius 1
	 ;;:arc (* 3/2 pi)
	 :length 5
	 :orientation (alignment :rear (the (face-normal-vector :top)))
	 :center (translate (the center) :right 4 :rear 12 :top (half (the-child length))))

   ;; Additional objects to make the scene more crowded
   (small-tree-1 :type 'tree
		 :center (translate (the center) :left 8 :rear 15 :top (half (the-child length)))
		 :orientation (alignment :rear (the (face-normal-vector :top)))
		 :length 4
		 :radius-1 1.5 :radius-2 0)

   (small-tree-2 :type 'tree
		 :center (translate (the center) :right 15 :rear 8 :top (half (the-child length)))
		 :orientation (alignment :rear (the (face-normal-vector :top)))
		 :length 3.5
		 :radius-1 1.8 :radius-2 0)

   (second-mudball :type 'sphere
		   :display-controls (list :color :orange)
		   :radius 2
		   :inner-radius 1.5
		   :start-vertical-arc 0
		   :end-vertical-arc (/ pi 3)
		   :center (translate (the center) :right 8 :rear 8 :up (the-child radius)))

   (traffic-cone-2 :type 'traffic-cone
		   :center (translate (the center) :right 10 :rear 5 :up (half (the-child length)))
		   :orientation (alignment :rear (the (face-normal-vector :top)))
		   :length 0.8
		   :radius-1 0.4)

   (traffic-cone-3 :type 'traffic-cone
		   :center (translate (the center) :left 15 :rear 3 :up (half (the-child length)))
		   :orientation (alignment :rear (the (face-normal-vector :top)))
		   :length 1.2
		   :radius-1 0.6)

   (mini-silo :type 'silo
	      :radius 0.7
	      :length 3
	      :orientation (alignment :rear (the (face-normal-vector :top)))
	      :center (translate (the center) :left 3 :rear 8 :top (half (the-child length))))

   (reactor-2 :type 'spherical-cap
	      :display-controls (list :color :red)
	      :base-radius 2
	      :axis-length 1.5
	      :center (translate (the center) 
				 :up (half (the-child height))
				 :right 12 :rear 15))

   (small-teepee :type 'teepee 
		 :center (translate (the center) :left 20 :rear 10 :top (half (the-child length)))
		 :orientation (alignment :rear (the (face-normal-vector :top)))
		 :length 2
		 :arc (* 4/3 pi)
		 :radius-1 1.2 :radius-2 0.3
		 :inner-radius-1 1.0 :inner-radius-2 0.2)

   (boulder :type 'sphere
	    :display-controls (list :color :grey)
	    :radius 1.8
	    :center (translate (the center) :right 20 :front 8 :up (the-child radius)))

   (tall-silo :type 'silo
	      :radius 1.5
	      :length 8
	      :orientation (alignment :rear (the (face-normal-vector :top)))
	      :center (translate (the center) :left 25 :front 5 :top (half (the-child length))))

   ;; Sequences of objects for patterns
   (fence-posts :type 'traffic-cone
		:sequence (:size 8)
		:length 0.6
		:radius-1 0.2
		:orientation (alignment :rear (the (face-normal-vector :top)))
		:center (translate (the center) 
				   :right (+ -20 (* (the-child index) 3))
				   :front 20
				   :up (half (the-child length))))

   (rock-garden :type 'sphere
		:sequence (:size 6)
		:display-controls (list :color (nth (the-child index) 
						    '(:grey :brown :dark-grey :tan :olive :charcoal)))
		:radius (nth (the-child index) '(0.8 1.2 0.6 1.0 0.9 0.7))
		:center (translate (the center)
				   :right (+ 18 (* (cos (* (the-child index) (/ (* 2 pi) 6))) 4))
				   :rear (+ 18 (* (sin (* (the-child index) (/ (* 2 pi) 6))) 4))
				   :up (the-child radius)))

   (mini-trees :type 'tree
	       :sequence (:size 5)
	       :length (nth (the-child index) '(2.5 3.0 2.8 3.2 2.6))
	       :radius-1 (nth (the-child index) '(1.0 1.3 1.1 1.4 1.2))
	       :radius-2 0
	       :orientation (alignment :rear (the (face-normal-vector :top)))
	       :center (translate (the center)
				  :left (+ 30 (* (the-child index) 2))
				  :rear (+ -5 (* (the-child index) 1.5))
				  :top (half (the-child length))))

   (lamp-posts :type 'silo
	       :sequence (:size 4)
	       :radius 0.3
	       :length (nth (the-child index) '(4.0 3.5 4.2 3.8))
	       :orientation (alignment :rear (the (face-normal-vector :top)))
	       :center (translate (the center)
				  :left (+ 5 (* (the-child index) 4))
				  :front (+ 15 (* (the-child index) 2))
				  :top (half (the-child length))))

   (mushroom-ring :type 'spherical-cap
		  :sequence (:size 7)
		  :display-controls (list :color (nth (mod (the-child index) 3)
						      '(:red :orange :yellow)))
		  :base-radius (nth (the-child index) '(0.8 1.0 0.6 0.9 0.7 1.1 0.5))
		  :axis-length (nth (the-child index) '(0.5 0.7 0.4 0.6 0.5 0.8 0.3))
		  :center (translate (the center)
				     :right (+ -5 (* (cos (* (the-child index) (/ (* 2 pi) 7))) 8))
				     :rear (+ -2 (* (sin (* (the-child index) (/ (* 2 pi) 7))) 8))
				     :up (half (the-child height))))))


(define-object traffic-cone (cone)
  :computed-slots ((display-controls (list :color :yellow))))

(define-object silo (base-object)
  :input-slots (radius)
  :computed-slots ((display-controls (list :color :blue)))

  :objects
  ((roof :type 'sphere
	 :display-controls (list :color :orange)
	 :center (translate (the center) :rear (half (the length)))
	 :end-horizontal-arc pi
	 :pass-down (radius)
	 )

   (tower :type 'cylinder
	  :display-controls (append (the display-controls) (list :transparency 0.9))
	  :pass-down (radius length))))



(define-object teepee (cone)
   :computed-slots ((display-controls (list :color :brown))
		    (bottom-cap? nil)
		    (closed? t)))


(define-object tree (cone)
   :computed-slots ((display-controls (list :color :green-forest))))


(define-object ground (box)
  :computed-slots ((display-controls (list :color :green-lime :transparency 0.3))))
    

(define-object hangar (base-object)
  
  :computed-slots ((display-controls (list :color :grey :transparency 0.7))
		   (width (- (apply #'max (mapcar #'get-x (the vertex-list-local)))
			     (apply #'min (mapcar #'get-x (the vertex-list-local)))))
		   (height (the shape projection-depth))
		   (length  (- (apply #'max (mapcar #'get-y (the vertex-list-local)))
			       (apply #'min (mapcar #'get-y (the vertex-list-local)))))
		   
		   (vertex-list-local (list (make-point 0 0 0)
					    (make-point 2 2 0)
					    (make-point 4 3 0)
					    (make-point 6 2 0)
					    (make-point 8 0 0)))

		   (vertex-list (mapcar #'(lambda(point)
					    (the (local-to-global point)))
					(the vertex-list-local))))

  :objects
  ((shape :type 'global-polygon-projection
	  :vertex-list (the vertex-list)
	  :projection-depth 10
	  :projection-vector (the (face-normal-vector :top)))))
			     
