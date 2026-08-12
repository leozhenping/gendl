;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :genworks.demos.bus)

(define-lens (html-format interior) nil

  :output-functions
  ((model-inputs
    ()
    (html-form (number-of-rows reclined-angle max-reclined-angle 
			       minimum-inter-seat-clearance)
	       :prompts ("Rows" "Displayed Angle" 
				"Max Angle" "Req'd Legroom")))))
