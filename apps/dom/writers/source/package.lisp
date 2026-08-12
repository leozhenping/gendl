;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-user)

(#+icad icad:def-icad-package 
	#-icad gdl:define-package :com.genworks.dom-writers 
	(:use :com.genworks.dom)
	(:export plain-text latex html-write xml-write newline-count line-position))
								     
