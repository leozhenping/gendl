;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-object arrowhead (base-object)
  
  :input-slots
  ((style :wedge)
   (length (* .2 72))
   (width (* .1 72))
   (wedge-ratio 1/3))
   
  
  :computed-slots
  ((height 0)
   (arrow-center (translate (the center)
                            :front (* (the length) (- 1 (the wedge-ratio)))))
   ;;
   ;; FLAG -- remove this when we have more general 2d bounding box machinery
   ;;
   (%lines-to-draw% (append
                     (destructuring-bind (p0 p1 p2 p3)
                         (the outline-points)
                       (list (list p0 p1)
                             (list p1 p2)
                             (list p2 p3)
                             (list p3 p0)))
                     (when (the second-outline-points)
                       (destructuring-bind (p0 p1 p2 p3)
                         (the second-outline-points)
                       (list (list p0 p1)
                             (list p1 p2)
                             (list p2 p3)
                             (list p3 p0))))))

   (path-info (append (list :move (first (the outline-points)))
		      (mapcan #'(lambda(point) (list :line point))
			      (rest (the outline-points)))))
    
   (outline-points (ecase (the style)
                     ((:wedge :double-wedge :triangle)
                      (when (eql (the style) :triangle)
                        (warn "*** ~%~%Triangle not yet supported~%~%"))
                      (list (the center)
                            (translate (the (vertex :front :right :top))
                                       :front (half (the length)))
                            (translate (the center) :front
                                       (* (the length) (- 1 (the wedge-ratio))))
                            (translate (the (vertex :front :left :top))
                                       :front (half (the length)))))))
   
   
   (second-outline-points (when (member (the style) (list :double-wedge))
                            (mapcar #'(lambda(point)
                                        (translate point :front (* (the length) 
								   (- 1 (the wedge-ratio)))))
                                    (the outline-points))))))

;;
;; FLAG -- update for auto-scaling outside base-view
;;
(define-lens (pdf arrowhead)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (ecase (the style)
        ((:wedge :double-wedge :triangle)
         (pdf:with-saved-state
             (write-the line-thickness-setting)
           (destructuring-bind (p0 p1 p2 p3)
               (if view 
                   (mapcar #'(lambda(point) (the-object view (view-point point))) 
			   (the outline-points))
                 (the outline-points))
             (write-the rgb-stroke-setting)
             (pdf:move-to (get-x p0) (get-y p0))
             (pdf:line-to (get-x p1) (get-y p1))
             (pdf:line-to (get-x p2) (get-y p2))
             (pdf:line-to (get-x p3) (get-y p3))
             (pdf:line-to (get-x p0) (get-y p0))
             (pdf:fill-and-stroke))
           (when (the second-outline-points)
             (destructuring-bind (p0 p1 p2 p3)
                 (if view 
                     (mapcar #'(lambda(point) (the-object view (view-point point))) 
			     (the second-outline-points))
                   (the second-outline-points))
               (write-the rgb-stroke-setting)
               (pdf:move-to (get-x p0) (get-y p0))
               (pdf:line-to (get-x p1) (get-y p1))
               (pdf:line-to (get-x p2) (get-y p2))
               (pdf:line-to (get-x p3) (get-y p3))
               (pdf:line-to (get-x p0) (get-y p0))
               (pdf:fill-and-stroke))))))))))


;;
;; The svg counterpart of the pdf lens above: each outline as a closed
;; path, filled and stroked in the arrowhead's colour.  Placed the way
;; the svg text-line lens places its text: through the view when there
;; is one, then shifted by *svg-translation* and flipped against the
;; view's length, since svg's y axis runs down the page.
;;
;; A leader-line already carries its arrowheads in its own path-info,
;; which the drawing's object cache writes, so its svg lens does not
;; call this one (see leader-line.lisp).
;;
(define-lens (svg arrowhead)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (ecase (the style)
        ((:wedge :double-wedge :triangle)
         (let* ((display-controls (or (find-in-hash self *display-controls*)
                                      (the display-controls)))
                (color (or (when (getf display-controls :color)
                             (lookup-color (getf display-controls :color) :format :hex))
                           (the color-hex)
                           "#000000"))
                (flip-height (or *svg-view-length* 0)))
           (flet ((path-string (points)
                    (format nil "M ~{~a ~a~^ L ~} Z"
                            (mapcan #'(lambda(point)
                                        (let ((point (add-vectors
                                                      (subseq (if view
                                                                  (the-object view (view-point point))
                                                                  point) 0 2)
                                                      *svg-translation*)))
                                          (list (number-round (get-x point) 4)
                                                (number-round (- flip-height (get-y point)) 4))))
                                    points))))
             (dolist (points (remove nil (list (the outline-points)
                                               (the second-outline-points))))
               (cl-who:with-html-output (*stream* nil)
                 ((:path :d (path-string points)
                         :vector-effect "non-scaling-stroke"
                         :stroke-linejoin "round"
                         :stroke color :fill color :stroke-width 1.0))))))))))))


(define-lens (dxf arrowhead)()
  :output-functions
  ((cad-output
    ()
    (with-format-slots (view)
      (ecase (the style)
        ((:wedge :double-wedge :triangle)
         ;;(write-the line-thickness-setting)
         ;;(write-the rgb-stroke-setting)
	 (let ((line-format-string "  0~%LINE~% 5~%~a~% 100~%AcDbEntity~% 100~%AcDbLine~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"))
	   (destructuring-bind (p0 p1 p2 p3)
	       (mapcar #'(lambda(point)
			   (add-vectors *dxf-translation* (subseq point 0 2)))
		       (if view (mapcar #'(lambda(point) (the-object view (view-point point))) (the outline-points))
			   (the outline-points)))

	     #+nil
	     (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		     (get-x p0) (get-y p0) (get-x p1) (get-y p1))


	     (format *stream* line-format-string (incf *dxf-entity-id*)
		     (get-x p0) (get-y p0) (get-x p1) (get-y p1))

	   
	     (write-the line-thickness-setting)
	     (write-the rgb-stroke-setting)
	     #+nil
	     (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		     (get-x p1) (get-y p1) (get-x p2) (get-y p2))
	     (format *stream* line-format-string (incf *dxf-entity-id*)
		     (get-x p1) (get-y p1) (get-x p2) (get-y p2))
	   
	     (write-the line-thickness-setting)
	     (write-the rgb-stroke-setting)
	     #+nil
	     (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		     (get-x p2) (get-y p2) (get-x p3) (get-y p3))
	     (format *stream* line-format-string (incf *dxf-entity-id*)
		     (get-x p2) (get-y p2) (get-x p3) (get-y p3))
	     
	   
	     (write-the line-thickness-setting)
	     (write-the rgb-stroke-setting)
	     #+nil
	     (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		     (get-x p3) (get-y p3) (get-x p0) (get-y p0))
	     (format *stream* line-format-string (incf *dxf-entity-id*)
		     (get-x p3) (get-y p3) (get-x p0) (get-y p0))
	   
	     (write-the line-thickness-setting)
	     (write-the rgb-stroke-setting))

         
	   (when (the second-outline-points)
	     (destructuring-bind (p0 p1 p2 p3)
		 (mapcar #'(lambda(point)
			     (add-vectors *dxf-translation* (subseq point 0 2)))
			 (if view 
			     (mapcar #'(lambda(point) (the-object view (view-point point))) (the second-outline-points))
			     (the second-outline-points)))
	       (write-the line-thickness-setting)
	       (write-the rgb-stroke-setting)

	       #+nil
	       (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		       (get-x p0) (get-y p0) (get-x p1) (get-y p1))
	       (format *stream* line-format-string (incf *dxf-entity-id*)
		       (get-x p0) (get-y p0) (get-x p1) (get-y p1))
	       (write-the line-thickness-setting)
	       (write-the rgb-stroke-setting)
	       #+nil
	       (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		       (get-x p1) (get-y p1) (get-x p2) (get-y p2))


	       (format *stream* line-format-string (incf *dxf-entity-id*)
		       (get-x p1) (get-y p1) (get-x p2) (get-y p2))
	       (write-the line-thickness-setting)
	       (write-the rgb-stroke-setting)
	       #+nil
	       (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		       (get-x p2) (get-y p2) (get-x p3) (get-y p3))
	       (format *stream* line-format-string (incf *dxf-entity-id*)
		       (get-x p2) (get-y p2) (get-x p3) (get-y p3))


	       
	       (write-the line-thickness-setting)
	       (write-the rgb-stroke-setting)
	       #+nil
	       (format *stream* "  0~%LINE~% 10~%~3,16f~% 20~%~3,16f~% 11~%~3,16f~% 21~%~3,16f~%"
		       (get-x p3) (get-y p3) (get-x p0) (get-y p0))
	       (format *stream* line-format-string (incf *dxf-entity-id*)
		       (get-x p3) (get-y p3) (get-x p0) (get-y p0))
	       (write-the line-thickness-setting)
	       (write-the rgb-stroke-setting))))))))))
