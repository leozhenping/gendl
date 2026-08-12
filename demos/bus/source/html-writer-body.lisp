;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :genworks.demos.bus)

(define-lens (html-format body) nil

  :output-functions
  ((model-inputs
    nil
    (html (:p
	   (:table
	    (:tr ((:td :bgcolor :yellow) "Front Overhang")
		 (:td
		  ((:input :type :text :name :front-overhang :value
			   (the :front-overhang)))))
	    (:tr ((:td :bgcolor :yellow) "Rear Overhang")
		 (:td
		  ((:input :type :text :name :rear-overhang :value
			   (the :rear-overhang)))))
	    (:tr ((:td :bgcolor :yellow) "EC Length")
		 (:td ((:input :type :text :name :cab-width :value (the :cab-width)))))
	    (:tr ((:td :bgcolor :yellow) "Headroom")
		 (:td ((:input :type :text :name :height :value (the :height)))))
	    (:tr ((:td :bgcolor :yellow) "Width Exterior")
		 (:td ((:input :type :text :name :length :value (the :length)))))))
	  (:p ((:input :type :submit :name :subbmit :value " OK ")))))))
