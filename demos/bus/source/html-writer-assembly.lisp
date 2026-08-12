;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :genworks.demos.bus)

(define-lens (html-format assembly) ()
  
  :output-functions
  ((model-inputs
    nil
    (html 
     (:p
      (:table
       (:tr ((:td :bgcolor :yellow) "Wheelbase")
	    (:td
	     ((:input :type :text :size 5 :name :wheelbase :value
		      (the :wheelbase)))))
       (:tr ((:td :bgcolor :yellow) "Track")
	    (:td ((:input :type :text :size 5 
			  :name :track :value (the :track)))))
       (:tr ((:td :bgcolor :yellow) "Height")
	    (:td
	     ((:input :type :text :size 5 
		      :name :height :value (the :height)))))))
     (:p ((:input :type :submit :name :ok :value " OK ")))))))
