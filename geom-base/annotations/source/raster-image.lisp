;;
;; Copyright 2002-2011 Genworks International 
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;; 
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;; 
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;; 

(in-package :geom-base)

(define-object raster-image (base-object)

  :input-slots
  ((image-file "~/genworks/quicklisp/dists/quicklisp/software/cl-pdf-20230214-git/examples/get_adobe_reader.png")
   ;;(scale 1.0)
   (opacity 1.0)
   )

  :computed-slots
  ((image-info (when (and (the image-file)
			  (probe-file (the image-file)))
                 (handler-case
                     (let ((png-img (pdf::read-png-file (the image-file))))
                       (list :width (pdf::width png-img)
                             :height (pdf::height png-img)))
                   (error (c) 
                     (warn "Error loading image ~a: ~a" (the image-file) c)
		     nil))))))


(define-lens (pdf raster-image)()
  :output-functions
  ((cad-output
    ()

    (format t "At 1~%")
    
    (when (the image-info)
      (let ((image (pdf:make-image (the image-file))))
	(pdf:add-images-to-page image)
	(pdf:with-saved-state
	  (when (< (the opacity) 1.0)
	    (pdf:set-fill-transparency (the opacity)))
	  (pdf:draw-image image
			  (get-x (the center))
			  (get-y (the center))
			  (getf (the image-info) :width)
			  (getf (the image-info) :height)
			  0.0
			  t)))))))

			 
    )))
