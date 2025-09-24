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

;; Define viewport-html-div for 3D visualization in a page section


(define-object viewport-html-div (base-html-div)
  :input-slots
  ((containing-page (the parent))
   (display-list-objects nil)
   (display-list-object-roots nil)
   (width "100%")
   (height "100%")
   (page-width-pt (* 8.5 72) :settable)
   (page-length-pt (* 11 72) :settable)
   (display-controls-hash nil)
   (image-format-default :svg)
   (vector-graphics-onclick? nil)
   (projection-key :trimetric)
   (projection-vector (getf *standard-views* (the projection-key)))
   (background-color
    (lookup-color (getf *colors-default* :background) :format :decimal))
   (foreground-color
    (lookup-color (getf *colors-default* :foreground) :format :decimal))
   (image-format (the image-format-default) :settable)

   ;; layout/resize policy lives here
   (page-size-policy :aspect)
   (page-size-base-length (the page-length-pt))
   (aspect-epsilon 0.02)
   (px-to-pt 0.75)

   ;; parent no longer owns SVG pan/zoom — that lives in renderer-svg
   ;; X3DOM viewpoint persistence
   (x3dom-position nil :settable)
   (x3dom-orientation nil :settable)
   (x3dom-field-of-view nil :settable)
   (x3dom-center-of-rotation nil :settable)
   
      (js-to-eval (the renderer js-text)))

  :functions
  ((resize-by-aspect!
    (&key ratio)
    (let* ((len (the page-size-base-length))
           (wid (* len (or ratio 1.0))))
      (the (set-slot! :page-length-pt len))
      (the (set-slot! :page-width-pt wid))
      (the view-object (set-slot! :page-length len))
      (the view-object (set-slot! :page-width wid))))

   (resize-by-pixels!
    (&key wpx hpx)
    (let* ((wid (* (the px-to-pt) (or wpx 1)))
           (len (* (the px-to-pt) (or hpx 1))))
      (the view-object (set-slot! :page-length len))
      (the view-object (set-slot! :page-width wid))
      (the (set-slot! :page-length-pt len))
      (the (set-slot! :page-width-pt  wid)))))
   
   (sync-x3dom-viewpoint-quietly!
    (&key position orientation field-of-view center-of-rotation)
    (when position (the (set-slot! :x3dom-position position)))
    (when orientation (the (set-slot! :x3dom-orientation orientation)))
    (when field-of-view (the (set-slot! :x3dom-field-of-view field-of-view)))
    (when center-of-rotation (the (set-slot! :x3dom-center-of-rotation center-of-rotation)))
    "synced")

  :computed-slots
  ((div-class (format nil "~a ~a overflow-hidden relative"
                      (if (equalp (the width) "100%") "w-full" "")
                      (if (equalp (the height) "100%") "h-full" "")))
   (div-style (format nil "width: ~a; height: ~a;" (the width) (the height)))

   (inner-html
    (with-lhtml-string ()
      (str (the renderer content))
      (:script (str (the renderer resize-script)))
      (:script (str (the js-to-eval)))))

   ;; purely format-agnostic; renderers consume it
   (no-graphics? (and (null (the display-list-objects))
                      (null (the display-list-object-roots)))))

  :objects
  (;; Stays here; renderers will pull from it
   (view-object :type 'web-drawing
                :page-width (the page-width-pt)
                :page-length (the page-length-pt)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
                :pass-down (width height projection-vector))

   ;; Single child; dynamic :type based on image-format
   (renderer
     :type (ecase (the image-format)
             (:svg   'viewport-renderer-svg)
             (:x3dom 'viewport-renderer-x3dom)
             ((:png :jpeg :a-frame) 'viewport-renderer-base)) ;; placeholders
     :pass-down (containing-page dom-id
                 page-width-pt page-length-pt projection-vector
                 background-color foreground-color
                 view-object display-list-objects display-list-object-roots
                 x3dom-position x3dom-orientation 
                 x3dom-field-of-view x3dom-center-of-rotation))))



;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1)))
   (use-tailwind? t))
   
  :computed-slots
  ((use-svgpanzoom? t)
   (use-x3dom? t)

   (body
    (with-lhtml-string ()
      (str (the development-links))
      #+nil
      (:div :class "h-[70vh] w-full grid grid-cols-[280px_1fr] grid-rows-[auto_1fr] border"
	    (:div :class "col-span-2 p-2 border-b bg-gray-50" "Test Page with Viewport")


	    (:div :class "overflow-auto border-r p-2" 
		  "Tree / Inspector placeholder"
		  (:br) (:br)
		  ;; Add a Reset button for testing (this WILL trigger DOM update)
		  (:button 
		   :onclick (the view-svg (gdl-ajax-call 
					   :function-key :reset-svg-state!
					   :arguments nil))
		   :class "px-3 py-1 bg-blue-500 text-white rounded text-sm"
		   "Reset SVG View"))

	    (:div :class "overflow-hidden p-0"
		  (str (the view-svg div))))

      (:div :class "h-[70vh] w-full mt-6 border"
	    (:div :class "h-full w-full overflow-hidden"
		  (str (the view-x3dom div))))
      (:p :class "mt-4 text-sm text-gray-600" "End of test page.")
      
      ;; DEBUG: Show current server-side SVG state
      #+nil
      (:div :class "mt-4 p-2 bg-yellow-50 border rounded text-xs"
	    (:strong "Debug - Current SVG State on Server:")
	    (:pre (str (format nil "Pan: ~a, ~a | Zoom: ~a" 
			       (the view-svg renderer svg-pan-x)
			       (the view-svg renderer svg-pan-y) 
			       (the view-svg renderer svg-zoom))))))))
          
  :objects 
  ((box-1 :type 'box
	  :display-controls (list :color :blue :line-thickness 2)
	  :length 20
	  :width (* +phi+ (the-child length))
	  :height (* +phi+ (the-child width)))

   #+nil
   (view-svg :type 'viewport-html-div
             :image-format :svg
	     :display-list-objects (the objects))

   (view-x3dom :type 'viewport-html-div
               :image-format :x3dom
               :display-list-objects (the objects))))

(with-all-servers
    (server)
    (publish-gwl-app "/test-view" 'test-viewport-page
		     :server server))
