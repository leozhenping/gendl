;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object breps-display (base-object)
  :input-slots (brep-list)
  :objects ((breps :type 'brep
                   :sequence (:size (length (the brep-list)))
                   :%native-brep% (the-object (nth (the-child index) (the brep-list))
                                              %native-brep%))))



