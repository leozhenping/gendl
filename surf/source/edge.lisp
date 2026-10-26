;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object edge (curve)
  
  :documentation (:description "Represents one edge in a brep. This object is a type of curve and answers all curve messages.")

  :input-slots (%native-edge%
		%native-brep% 
		brep 
		)
  
  
  :computed-slots ((native-curve-iw 
                    
		    (get-bspline-curve-from-edge (the geometry-kernel) (the %native-edge%)))
                   
                   
		   ("List of GDL Face objects. The faces connected to this edge."
		    faces (let ((faces-ht (the brep faces-ht)))
			    (mapcar #'(lambda(native-face) (gethash native-face faces-ht))
				    (the %native-faces%))))
                   
                   
		   (%native-faces% (get-faces-from-edge (the geometry-kernel) (the %native-edge%)))
                            
                            
                   
                   
		   (%unique-id% (get-long (the geometry-kernel) self)))
  
  :functions (("GDL Curve object. This represents the UV curve for this edge on the given surface. 
Note that you  have to pass in the surface, which should be the basis-surface of a face connected
to this edge. The GDL edge object will be supplemented with a sequence of faces which are connected
with this edge."
	       uv-curve 
	       (surface)
	       (let ((native-curve-iw (or (get-uv-curve-from-edge (the geometry-kernel) (the %native-edge%)
							      (kernel-native-surface-iw (the geometry-kernel) surface))
                                  ;;
                                  ;; A surface's own brep holds a kernel copy of the surface, so
                                  ;; the surface's native pointer is not the face's.  The face
                                  ;; answers the surface as its basis-surface (smlib #73), so
                                  ;; find the adjacent face whose basis-surface it is (or, for a
                                  ;; trimmed-surface passed in, whose basis it shares) and ask
                                  ;; with that face's own native surface.
                                  ;;
                                  (let* ((basis (when (typep surface 'face)
                                                  (the-object surface basis-surface)))
                                         (face (find-if #'(lambda (face)
                                                            (and face
                                                                 (let ((face-basis (the-object face basis-surface)))
                                                                   (or (eq face-basis surface)
                                                                       (and basis (eq face-basis basis))))))
                                                        (the faces))))
                                    (when face
                                      (get-uv-curve-from-edge (the geometry-kernel) (the %native-edge%)
                                                              (kernel-native-surface-iw (the geometry-kernel) face)))))))
		 (unless native-curve-iw
		   (error "uv-curve: surface ~a is not a face adjacent to edge ~a; pass the brep face, e.g. (the brep (faces i))"
			  surface self))
		 (make-object 'curve :geometry-kernel (the geometry-kernel) :native-curve-iw native-curve-iw)))))



  
  

