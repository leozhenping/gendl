;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object region (geometry-kernel-object-mixin base-object)
  
  :input-slots (%native-region% %native-brep% brep)
  
  :computed-slots ((%native-shells% (get-shells-from-region *geometry-kernel* (the %native-region%))))
  
  :hidden-objects
  ((shells :type 'brep-shell
           :sequence (:size (length (the %native-shells%)))
           :%native-shell% (nth (the-child index) (the %native-shells%)))))
