;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;
;;FLAG -- add support for Boolean Trees
;;
(defmethod write-native-file ((geometry-kernel geometry-kernel) file-name &key curves surfaces breps 
									       (file-type :ascii) 
									       quiet?)
  (let ((curves (progn (mapc #'(lambda(curve) (set-color geometry-kernel curve) (set-level geometry-kernel curve)) curves)
		       (make-tarraycurvep (mapcar #'(lambda(curve) (kernel-native-curve-iw geometry-kernel curve)) curves))))
	(surfaces (progn (mapc #'(lambda(gdl-object) (set-color geometry-kernel gdl-object)(set-level geometry-kernel gdl-object)) surfaces)
			 (make-tarraysurfacep (mapcar #'(lambda(surface) (kernel-native-surface-iw geometry-kernel surface)) surfaces))))
	(trees (make-tarrayulong))
	(breps (progn (mapc #'(lambda(gdl-object) (set-color geometry-kernel gdl-object)(set-level geometry-kernel gdl-object)) breps)
		       (make-tarraybrepp (mapcar  #'(lambda(brep) (the-object brep %native-brep%)) breps))))
        (format (ecase file-type
		  (:ascii iw-file-type#iw-ascii)
		  (:binary iw-file-type#iw-binary))))
    (let ((status (iwbrepdata-write-part-to-file 
		   (file-name-cstring file-name)
		   curves surfaces trees breps format)))
      (when (/= status iw-ok) (error "write-native-file: IwStatus not OK"))
      (delete-tarraycurvep curves) (delete-tarraysurfacep surfaces) 
      (delete-tarraybrepp breps) (delete-tarrayulong trees)
      (unless quiet? (format t "Native SMLib file written to ~a.~%" file-name)))))
  
;;
;;FLAG -- add support for Boolean Trees
;;
(defmethod read-native-file ((geometry-kernel geometry-kernel) file-name 
			     &key quiet? (file-type :ascii) (sew-and-shrink-breps? nil))

  (let ((curves (make-tarraycurvep)) 
	(surfaces (make-tarraysurfacep)) 
	(trees (make-tarraylong)) 
	(breps (make-tarraybrepp))

        (format (ecase file-type
		  (:ascii iw-file-type#iw-ascii)
		  (:binary iw-file-type#iw-binary))))
    
    (let ((status (iwbrepdata-read-part-from-file (iw-context geometry-kernel) 
						  (file-name-cstring file-name)
						  curves surfaces trees breps format)))

      (when (/= status iw-ok)
	(error "read-native-file: IwStatus not OK"))
      (unless quiet? (format t "Native data read from ~a.~%" file-name))
      (let ((result (list :curves (mapcar #'(lambda(curve) 
					      (let ((curve (tag-pointer curve 'iw-curve)))
						(finalize curve #'(lambda(obj)
								    (delete-iwcurve obj)))
						curve))
					  (extract-tarraycurvep curves)) 
			  
			  :trees (extract-tarraylong trees)
			  
			  :surfaces (mapcar #'(lambda(surface) 
						(let ((surface (tag-pointer surface 'iw-surface)))
						  (finalize surface #'(lambda(obj)
									(delete-iwsurface obj)))
						  surface))
					    (extract-tarraysurfacep surfaces))
			  
			  
			  :breps (mapcar #'(lambda(brep) 
					     (when sew-and-shrink-breps?
					       (let ((status (iwbrep-sew-and-orient brep)))
						 (when (/= status iw-ok) (error "Could not sew and orient imported brep.~%"))))
					     (let ((brep (tag-pointer brep 'iw-brep)))
					       (finalize brep #'(lambda(obj)
								  (delete-iwbrep obj)))
					       brep))
					 (extract-tarraybrepp breps)))))

	
	(delete-tarraycurvep curves) 
	(delete-tarraysurfacep surfaces)
	(delete-tarraylong trees)
	(delete-tarraybrepp breps)

	
	
	result))))
      

(defmethod read-brep-from-file ((geometry-kernel geometry-kernel) file-name &key finalize-on )
  (let ((context (iw-context geometry-kernel)))
    (let ((brep (iwbrep-readfromfile context (file-name-cstring file-name))))
      (when finalize-on
	#+(or allegro lispworks) (finalize* finalize-on #'(lambda(object)
							    (declare (ignore object))
							    (delete-iwbrep brep))))
      (tag-pointer brep 'iw-brep))))



