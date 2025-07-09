;;;; -*- coding: utf-8 -*-
;;
;; Copyright 2020 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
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

(in-package :gwl)

;; Create viewport-html-div for 3D visualization in a page section
(define-object viewport-html-div (base-html-div)
  :input-slots 
  ((display-list-objects nil) 
   (display-list-object-roots nil)
   (width 400)
   (height 300)
   (image-format-default :svg)
   (vector-graphics-onclick? nil)
   (projection-vector (getf *standard-views* :trimetric))

   (background-color (lookup-color (getf *colors-default* :background) :format :decimal))
   (foreground-color (lookup-color (getf *colors-default* :foreground) :format :decimal))

   ;; FLAG drive this with a UI form-control
   (image-format (the image-format-default))
   
   )
   
  :computed-slots
  ((div-style (format nil "width: ~apx; height: ~apx;" (the width) (the height)))

   (inner-html (with-cl-who-string ()
                 (str (ecase (the image-format)
                        (:svg (the svg-content))
                        (:png (the png-content))
                        (:jpeg (the jpeg-content))
                        (:x3dom (the x3dom-content))
                        (:a-frame (the a-frame-content))))
                 (:script (str (the viewport-js-text)))))
   
   (svg-content (if (the no-graphics?)
                    (with-cl-who-string ()
                      ((:div :id "empty-viewport" :class "empty-viewport")
                       (:p "No graphics objects specified")))
                    (with-error-handling ()
                      (with-cl-who-string ()
                        (str (with-output-to-string (ss)
                               (with-format (svg ss
						 :id (the svg-id)
                                                 :background-color (the background-color)
                                                 :foreground-color (the foreground-color))
                                 (write-the view-object cad-output))))))))

   (png-content  "<p>PNG graphics not implemented yet</p>")
   (jpeg-content "<p>JPEG graphics not implemented yet</p>")
   (x3dom-content "<p>X3DOM graphics not implemented yet</p>")
   (a-frame-content "<p>A-Frame graphics not implemented yet</p>")
   
   

   (no-graphics? (and (null (the display-list-objects))
                      (null (the display-list-object-roots))))

   (svg-id (string-append (the dom-id) "-svg-section"))

   (viewport-js-text
    (ecase (the image-format)
      (:svg
       (format nil "
if (document.getElementById('~a')) {
  panZoomSVG~a = svgPanZoom('#~a', {
    zoomEnabled: true,
    controlIconsEnabled: true,
    preventMouseEventsDefault: false,
    fit: true,
    minZoom: 0.01,
    maxZoom: 100,
    center: true
  });
};" (the svg-id) (the dom-id) (the svg-id)))
      ((:png :jpeg :x3dom :a-frame) ""))))
   
  :objects 
  ((view-object :type 'web-drawing
                :page-width (the width)
                :page-length (the height)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
                :pass-down (projection-vector))))


;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1))))
   
  :computed-slots
  ((use-svgpanzoom? t)
   (body (with-lhtml-string ()
          (:h1 "Test Page with Viewport")
          (:p "This page demonstrates the new viewport-html-div component:")
          (str (the view-1 div))
          (:p "End of test page."))))
          
  :objects 
  ((box-1 :type 'box :display-controls (list :color :blue :line-thickness 2)
	  :length 20 :width (* +phi+ (the-child length)) :height (* +phi+ (the-child width)))
   (view-1 :type 'viewport-html-div
           :width 500
           :height 400
	   :display-list-objects (the objects))))


(with-all-servers
    (server)
    (publish-gwl-app "/test-view" 'test-viewport-page
		     :server server))
