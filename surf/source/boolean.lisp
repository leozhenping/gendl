;;
;; Copyright 2002-2011 Genworks International 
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

(in-package :surf)


(define-object boolean-tolerance-mixin ()
  
  :documentation (:description "Implements adaptive tolerancing for certain brep objects.")
  
  :input-slots
  (("Number. Defaults to *approximation-tolerance-factor*. This is multiplied by  the minimum of the 
adaptive-tolerance of any of the input breps to produce the approximation-tolerance-adaptive."
    approximation-tolerance-factor (or *approximation-tolerance-factor* 5))
   

   ("Number. Defaults to the minimum of the adaptive-tolerance of any of the input breps, 
multiplied by the approximation-tolerance-factor, rounded to nearest multiple of 
tenths (e.g. it will be 0.01, 0.001, 0.001), however if this evaluates as zerop, 
*3d-approximation-tolerance-default* will be used instead."
    approximation-tolerance-adaptive 
    (* (the approximation-tolerance-factor)
       (let ((first-tolerance 
              (the first-brep adaptive-tolerance)))
         (if (the rest-breps)
             (max first-tolerance 
                  (apply #'max
                         (mapsend (the rest-breps)
                                  :adaptive-tolerance)))
	     first-tolerance))))
   
   
   ("Number. Defaults to *3d-approximation-tolerance-default* if non-nil. If this value is nil,
then this defaults to the approximation-tolerance-adaptive." 
    approximation-tolerance (or *boolean-operation-tolerance-default*
                                (the approximation-tolerance-adaptive))))

  :computed-slots
  ((first-brep (let ((brep 
                      (cond ((the brep) (the brep))
                            ((consp (the other-brep))
                             (first (the other-brep)))
                            (t (error "If no brep is given, other-brep must be a list of breps.")))))
                 (the (ensure-brep brep))))
   
   
   (rest-breps (let ((breps (cond ((the brep)
                                   (ensure-list (the other-brep)))
                                  (t (rest (ensure-list (the other-brep)))))))
                 (mapcar #'(lambda(brep)
                             (the (ensure-brep brep))) breps)))


   (all-breps-sorted-asc (let ((all (cons (the first-brep) (the rest-breps))))
			   (safe-sort all #'< :key #'(lambda(item) (the-object item max-extent)))))

   (all-breps-sorted-desc (let ((all (cons (the first-brep) (the rest-breps))))
			    (safe-sort all #'> :key #'(lambda(item) (the-object item max-extent)))))

   )


  :functions
  ((ensure-brep (brep)
		(if (typep brep 'brep)
		    brep
		    (let ((brep (ignore-errors (the-object brep brep))))
		      (if (typep brep 'brep)
			  brep
			  (error "Given brep must be of type brep, or contain an object of type brep.")))))))




(define-object boolean-merge (boolean-tolerance-mixin brep)

  :documentation (:description "Generalized Merge container for doing
boolean operations.  This is not to be used directly, but is mixed
into subtracted-solid, united-solid, intersected-solid, and
separated-solid. The specific operation is specified in the respective
subclass.")
  
  :input-slots
  ( 
   ("GDL Brep object or object containing a brep. First of the breps to be merged"
    brep nil)
   
   "GDL Brep object or object containing a brep, or list of brep
objects or object containing a brep.  Second (or rest) of the breps to
be merged into the given <tt>brep</tt>" 
   other-brep
   
   operation 
   
   
   ("Boolean. If set to non-nil, throw warning but not error if any of
 the input breps has more than one non-infinite region. Defaults to
 *boolean-allow-multiple-regions?*, which itself defaults to nil."
 allow-multiple-regions? *boolean-allow-multiple-regions?*)
   
   ("Boolean. If set to non-nil, we throw an error instead of a
warning if the resulting brep does not pass the built-in validation
test. If nil, we throw a warning but continue to return the resulting
brep.  Defaults to *boolean-error-on-invalid-brep?* which itself
defaults to t."  error-on-invalid? *boolean-error-on-invalid-brep?*)
   
   
   ("Number. Defaults to *angle-tolerance-radians-default*."
   angle-tolerance *angle-tolerance-radians-default*)
   
   
   ("Boolean. Indicates whether we should try to sew and orient the
resulting brep. This defaults to t for merge operation and nil otherwise."  
     sew-and-orient? (eql (the operation) :merge))

   ;;
   ;; FLAG -- remove this defunct version. 
   ;;
   #+nil
   ("Boolean. Indicates whether we should try to sew and orient the
resulting brep. Usually a good idea and this is defaulted to t, except
for merged-solid where we default this to nil."  sew-and-orient? t)
   
   (manifold? t))

  
  :computed-slots
  (

   (%native-brep%

    (let  ((first-brep (first (the all-breps-sorted)))
	   (rest-breps (rest (the all-breps-sorted))))
      (when (or (> (theo first-brep regions number-of-elements) 2)
                (not (every #'(lambda(number) (<= number 2))
                            (mapcar #'(lambda(object) (the-object object regions number-of-elements))
                                    rest-breps))))
        (let ((message (format nil "~%~%in ~a -~%~%Attempting booleans where brep has ~~a non-infinite regions.~%"
                               (cons 'the (reverse (the root-path))))))
          (if (the allow-multiple-regions?)
              (warn message (1- (theo first-brep regions number-of-elements)))
              (error message (1- (theo first-brep regions number-of-elements))))))
    
      (if (and (theo first-brep) (null rest-breps))
          (progn 
            (warn "Boolean operation invoked on a single brep, this has no effect and 
returns the original brep. 


This occured in:
 
  ~s~%~%"
                  (cons 'the (reverse (the root-path))))

            (theo first-brep %native-brep%))
        
        (let ((result
               (closed-boolean-operation *geometry-kernel*
                                         ;;:object self
                                         :first-brep first-brep
                                         :rest-breps rest-breps
                                         :operation (the operation)
                                         :approximation-tolerance (the approximation-tolerance)
                                         :angle-tolerance (the angle-tolerance)
                                         :sew-and-orient? (the sew-and-orient?)
                                         :manifold? (the manifold?))))
          
	  ;;
	  ;; FLAG - try to put this back in on a more selective basis. It's too slow with SMLib8.69 and later.
	  ;;
          ;;(brep-assert-valid *geometry-kernel* result :warn? (not (the error-on-invalid?)))
	  ;;

          result)))))


  :functions
  ((ensure-brep
    (brep)
    (if (typep brep 'brep)
        brep
      (let ((brep (ignore-errors (the-object brep brep))))
        (if (typep brep 'brep)
            brep
          (error "Given brep must be of type brep, or contain an object of type brep.")))))))




(define-object merged-solid (boolean-merge)
  :documentation (:description "Given two brep solids or a brep solid and an open face represented as a brep,
performs a merge operation. Optionally (with make-manifold? t) makes the result manifold by trimming 
and throwing away extra pieces of faces and edges.")
  
  :input-slots
  (("Boolean. Indicates whether the resulting brep should be made into a manifold brep, with one or more regions."
    make-manifold? nil)
   
   ("Boolean. Indicates whether we should try to sew and orient the resulting brep. Usually a good idea 
and this is defaulted to t, except for merged-solid where we default this to nil."
    sew-and-orient? nil))

  
  :computed-slots
  ((%merge-and-brep 
    (let  ((first-brep (first (the all-breps-sorted)))
	   (rest-breps (rest (the all-breps-sorted))))
      (when (or (> (the-object first-brep regions number-of-elements) 2)
		(not (every #'(lambda(number) (<= number 2))
			    (mapcar #'(lambda(object) (the-object object regions number-of-elements))
				    rest-breps))))
        
	(let ((message (format nil "~%~%in ~a -~%~%Attempting booleans where brep has ~~a non-infinite regions.~%"
			       (cons 'the (reverse (the root-path))))))
	  (if (the allow-multiple-regions?)
	      (warn message 
		    (1- (the-object first-brep regions number-of-elements)))
	      (error message 
		     (1- (the-object first-brep regions number-of-elements))))))
      
      (let ((count -1) (length (length rest-breps))
	    merge-container current-breps (current-brep (the-object first-brep %native-brep%)))
        
	(dolist (other-brep rest-breps)
	  (incf count)
	  (when *debug?*
	    (print-variables (the root-path) 
			     (the-object first-brep root-path)
			     (the-object other-brep root-path)))
          
	  (when *debug?* (print-variables (the approximation-tolerance) (the angle-tolerance)))
          
	  (setq merge-container (make-merge-container *geometry-kernel* 
						      current-brep 
						      (the-object other-brep %native-brep%)
                                                      
						      (the approximation-tolerance) 
						      (the angle-tolerance)))
          
	  (ecase (the operation)
	    ((:difference :union :intersection)
	     (setq current-brep 
		   (do-boolean-merge-operation *geometry-kernel* merge-container 
					       (the operation) (the make-manifold?)
					       :sew-and-orient? (the sew-and-orient?))))
                          
	    ((:merge)
	     
	     (let ((try-manifold? (and (the make-manifold?) (= count (1- length)))))
	       (setq current-brep (do-boolean-merge-operation  *geometry-kernel* merge-container
							       (the operation) try-manifold?
							       :make-manifold? try-manifold?
							       :sew-and-orient? (the sew-and-orient?)))))
                           
	    (:extract_separate
	     (setq current-breps (do-boolean-separate-operation *geometry-kernel* 
				   merge-container (the make-manifold?) (the sew-and-orient?))))))

	(ecase (the operation)
	  ((:difference :union :intersection :merge) 
	   (list :merge-container merge-container :native-brep current-brep))
                        
	  (:extract_separate (list :merge-container merge-container :native-breps current-breps))))))
		   
		   
   (%native-brep% (getf (the %merge-and-brep) :native-brep))
                   
   (operation :merge)))
  

(define-object separated-solid (base-object surf::boolean-tolerance-mixin)

  :documentation (:description "Given two brep solids or a brep solid and an open face represented as a brep,
performs a split operation")
  
  :input-slots (brep other-brep)

  :computed-slots ((any-manifold-breps? (plusp (the regioned breps number-of-elements)))

		   (new-faces (remove-if #'(lambda(face) (equalp (the-object face bounding-box)
								 (the other-brep bounding-box)))
					 (list-elements (the merged face-breps)))))

  :objects ((breps :type 'brep
		   :sequence (:size (if (the any-manifold-breps?)
					(the regioned breps number-of-elements)
					(length (the new-faces))))
		   :display-controls (append (the display-controls)
					     (the-child built-from display-controls))
		   :built-from (if (the any-manifold-breps?)
				   (the regioned (breps (the-child index)))
				   (nth (the-child index) (the new-faces)))))

  :hidden-objects ((merged :type 'merged-solid
			   :pass-down (brep other-brep approximation-tolerance))

		   
		   (regioned :type 'regioned-solid
			     :brep (the merged))))

  
(define-object subtracted-solid (boolean-merge)
  
  :documentation (:description "Given two brep solids, performs the subtract Boolean of the other-brep from the brep")
  
  :computed-slots ((operation :difference)))


(define-object united-solid (boolean-merge)
  
  :documentation (:description "Given two brep solids, performs the union Boolean between the brep and the other-brep")
  
  :computed-slots ((operation :union)))

(define-object intersected-solid (boolean-merge)
  
  :documentation (:description "Given two brep solids, performs the intersect Boolean between the brep and the other-brep")
  
  :computed-slots ((operation :intersection)))
  

(define-object regioned-solid (base-object)
  :documentation (:description "Given a brep solid that contains multiple regions, splits the regions into separate breps")

  :input-slots
  ("GDL Brep object or object containing a brep. The multi-region brep to be split."
    brep

   (hide-faces? t)
   
   ("List of Color Keywords. These indicate the colors for any child breps if the regioning operation results in
multiple solids. Defaults to a repeating (circular) list with keys: 
<ul>
 <li> :green </li>
 <li> :red </li>
 <li> :blue </li>
 <li> :purple-dark </li>
 <li> :violet </li>
 <li> :cyan. </li> </ul> "
    section-colors (list  :green :red :blue :purple-dark :violet :cyan)))
  
  
  :computed-slots ((filled-regions (get-filled-regions *geometry-kernel* 
                                                       (the (ensure-brep (the brep)))))

                   (number-of-colors (length (the section-colors))))
  
  
  :objects
  ((breps :type 'brep
          :pass-down (hide-faces?)
          :sequence (:size (length (the filled-regions)))
	  :pseudo-inputs (hide-faces? display-controls %native-brep%)
          :display-controls (append (the display-controls)
                                    (list :color (nth (mod (the-child index)
                                                           (the number-of-colors))
                                                      (the section-colors))))
          :%native-brep% (make-brep-from-regions 
                          *geometry-kernel*
                          (the brep) (list (nth (the-child index) (the filled-regions))))))

  :functions
  ((ensure-brep
    (brep)
    (if (typep brep 'brep)
        brep
      (let ((brep (ignore-errors (the-object brep brep))))
        (if (typep brep 'brep)
            brep
          (error "Given brep must be of type brep, or contain an object of type brep.")))))))

                    

(define-object manifold-solid (brep)
  
  :documentation (:description "Attempts to take in a non-manifold brep and yield a manifold version.")
  
  :input-slots ("GDL brep object. The brep to be represented as a manifold brep in this instance."
                brep

                ("Boolean. Indicates whether faces between two non-void regions should be kept.
Defaults to nil."
                 keep-internal-faces? nil))

  :computed-slots ((%native-brep%
                    (make-brep-manifold *geometry-kernel* (the brep %native-brep%)
                                        ;;
                                        ;; FLAG -- suspect finalization
                                        ;;
                                        :finalize-on self
                                        :regions-to-keep nil
                                        :keep-internal-faces? (the keep-internal-faces?)))))


(define-object brep-intersect (base-object)
  

  :documentation (:description "This primitive takes two brep objects and attempts
to intersect the faces of the one with the faces of the other, yielding a 
sequence of edges which also behave as curves.")
  
  :input-slots ("Object of type brep. The first brep for intersecting its faces." 
                brep 

                "Object of type brep. The other brep for intersecting faces." 
                other-brep    

                                                                                                
                ("Number. Defaults to the max of the adaptive-tolerance of any of 
the input breps." 
                 approximation-tolerance 
                 (let ((first-tolerance (the first-brep adaptive-tolerance)))
                   (if (the rest-breps)
                       (max first-tolerance (apply #'max
                                                   (mapsend (the rest-breps)
                                                            :adaptive-tolerance)))
                     first-tolerance)))
                

                ("Number. Defaults to (radians-to-degrees *angle-tolerance-radians-default*)." 
                 angle-tolerance (radians-to-degrees *angle-tolerance-radians-default*))

                ("Boolean. Should edges be children or hidden-children? 
Defaults to nil which makes them display as children."
                 hide-edges? nil)

                ("Boolean. Should points be children or hidden-children? 
Defaults to nil which makes them display as children."
                 hide-points? nil)

                )

  :computed-slots
  ((first-brep (the brep))
   
   (rest-breps (list (the other-brep)))
   
   (edges-and-points (multiple-value-list 
                      (brep-intersect *geometry-kernel*
                                      (the brep %native-brep%)
                                      (the other-brep %native-brep%)
                                      :tolerance (the approximation-tolerance)
                                      :angle-tolerance (the angle-tolerance)))))
  
  
  :objects ((edges :type 'curve
                   :hidden? (the hide-edges?)
                   :sequence (:size (length (first (the edges-and-points))))
                   :native-curve-iw (nth (the-child index) 
                                         (first (the edges-and-points))))
            
            (points :type 'point
                    :hidden? (the hide-points?)
                    :sequence (:size (length (second (the edges-and-points))))
                    ;;
                    ;; FLAG -- when is this really needed?
                    ;;
                    :pseudo-inputs (%native-edge%)
                    :%native-edge% (nth (the-child index) 
                                        (second (the edges-and-points))))))

