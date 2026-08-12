;; Copyright (C) 2026 Genworks International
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
                   (%native-brep% (merge-breps *geometry-kernel*
                                               :breps (the breps)
                                               :operation (the operation)))))
  
  

(define-object merged-brep (brep)
  
  :input-slots (breps
                (sew-tolerances (the sew-tolerances-default)))

  
  :computed-slots (
                   
                   (sew-tolerances-default 
                    (let ((brep-tolerances (mapsend (the breps) :adaptive-tolerance)))
                      (list (apply #'min brep-tolerances) (apply #'max brep-tolerances))))
                   
                   
                   (%native-brep% (let ((new-brep (brep-copy *geometry-kernel* (first (the breps)))))
                                    (dolist (brep (rest (the breps))
                                              (if (the sew-tolerances)
                                                  (sew-brep *geometry-kernel* 
                                                            :brep new-brep 
                                                            :tolerances (the sew-tolerances))
                                                new-brep))
                                      (merge-brep *geometry-kernel* :brep new-brep 
                                                  :brep-to-merge (the-object brep %native-brep%)))))))
                   

                   
                   
