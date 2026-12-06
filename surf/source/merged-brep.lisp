;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object boolean-tree (brep)

  :input-slots (breps
                (operation :merge))

  :computed-slots (
                   (%native-brep% (merge-breps (the geometry-kernel)
                                               :breps (the breps)
                                               :operation (the operation)))))
  
  

(define-object merged-brep (brep)
  
  :input-slots (breps
                (sew-tolerances (the sew-tolerances-default)))

  
  :computed-slots (
                   
                   (sew-tolerances-default 
                    (let ((brep-tolerances (mapsend (the breps) :adaptive-tolerance)))
                      (list (apply #'min brep-tolerances) (apply #'max brep-tolerances))))
                   
                   
                   ;;
                   ;; The copy of the first brep is ours: the kernel answers
                   ;; it with the finalizer that deletes it once its pointer
                   ;; is dropped.  The other breps are merged into it and it
                   ;; is sewn where it is, so that pointer is what is kept
                   ;; here, sewn or not, and a merge or a sew that fails
                   ;; leaves the copy to its finalizer.  Until 2026-12-06 the
                   ;; copy had none and was never deleted: 113 kB stayed for
                   ;; every merged-brep of two boxes made and dropped
                   ;; (measured on SBCL and on CCL).
                   ;;
                   (%native-brep% (let ((new-brep (brep-copy (the geometry-kernel) (first (the breps)))))
                                    (dolist (brep (rest (the breps)))
                                      (merge-brep (the geometry-kernel) :brep new-brep 
                                                  :brep-to-merge (the-object brep %native-brep%)))
                                    (when (the sew-tolerances)
                                      (sew-brep (the geometry-kernel) 
                                                :brep new-brep 
                                                :tolerances (the sew-tolerances)))
                                    new-brep))))
                   

                   
                   
