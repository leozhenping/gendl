;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object face-set (base-object)
  
  :input-slots (brep spec)
  
  :computed-slots
  ((found-faces (ecase (first (the spec))
                  (cset-nearest-to-point 
                   
                   ))))
  
  :objects
  ((faces :type 'face
          :sequence (:size (length (the found-faces)))
          :%native-face% (the-object (nth (the-child index) (the found-faces)) %native-face%)
          :%native-brep% (the brep %native-brep%)
          :brep (the brep))))
