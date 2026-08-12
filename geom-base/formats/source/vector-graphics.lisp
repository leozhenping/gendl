;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-format vector-graphics (2d-output))

(define-format svg (vector-graphics)
  :documentation (:author "David J Cooper Jr [Genworks]"
                  :description "Direct SVG for inline inclusion in a web page or application")
  :slots ((id (string (gensym)))
	  (style nil)))

