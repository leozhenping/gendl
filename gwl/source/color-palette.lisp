;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)




(define-object color-map (base-html-sheet)

  :documentation
  (:description "Shows a list of the default colors. This is published as the URI \"/color-map\" of the running GWL webserver.")

  :functions
  ((write-html-sheet
    nil
    (html (:html (:title "RGB Color Map"))
          (:body (:center (:h2 "RGB Color Map"))
                 ((:table :border 1) (:tr (:th "Color") (:th "Hex") (:th "Decimal"))
                                     (maphash #'(lambda (key hex)
                                                  (html (:tr ((:td :bgcolor hex) (:prin1 key))
                                                             (:td (:princ "\"" hex "\""))
                                                             (:td
                                                              (format *html-stream* "~{~a~^, ~}"
                                                                      (gethash key *color-table-decimal*))))))
                                              *color-table*)))))))


(defun publish-color-map (server)

  (publish :path "/color-map"
	   :server server
	   :function #'(lambda(req ent)
			 (gwl-make-part req ent 'color-map)))

  (publish :path "/color-palette"
	   :server server
	   :function #'(lambda(req ent)
			 (gwl-make-part req ent 'color-map))))

(pushnew 'publish-color-map *publishers*)
