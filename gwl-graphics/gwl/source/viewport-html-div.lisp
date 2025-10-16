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

(define-object viewport-html-div (base-html-div)
  :input-slots
  ((containing-page (the parent))
   (display-list-objects nil)
   (display-list-object-roots nil)
   (width "100%")
   (height "100%")
   (html-width (the width) :settable)
   (html-height (the height) :settable)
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

   (debounce-ms 500) ;; maybe tune this per-viewport based on some
		     ;; criteria

   (js-to-eval (the renderer js-to-eval))

   ;;(js-to-eval :parse)
   
   )

  :computed-slots
  (

   (div-class "absolute inset-0 overflow-hidden z-0")
   
   #+nil
   (div-class (format nil "~a ~a overflow-hidden relative resize"
                      (if (equalp (the width) "100%") "w-full" "")
		      (if (equalp (the height) "100%") "h-full" "")))
   
   #+nil
   (div-class (format nil "~a ~a overflow-auto relative resize"
                      (if (equalp (the width) "100%") "w-full" "")
                      (if (equalp (the height) "100%") "h-full" "")))
   
   ;;(div-style (format nil "width: ~a; height: ~a;" (the html-width) (the html-height)))

   (inner-html
    (with-lhtml-string ()
      ;; MacOS-style dropdown menu system
      (:nav :id (format nil "~a-menu" (the dom-id))
            :class "absolute top-2 left-2 z-20 select-none"
            (:ul :class "flex bg-white/90 backdrop-blur rounded shadow-sm border border-gray-200"
                 (:li :class "relative group"
                      (:a :href "#"
                          :class "block px-3 py-2 text-sm font-medium text-gray-700 hover:bg-gray-100 rounded-l"
                          "File")
                      (:ul :class "absolute top-full left-0 mt-0 w-48 bg-white border border-gray-200 rounded-md shadow-lg opacity-0 invisible group-hover:opacity-100 group-hover:visible transition-all duration-200 z-30"
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "New"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Open"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Save"))))
                 (:li :class "relative group"
                      (:a :href "#"
                          :class "block px-3 py-2 text-sm font-medium text-gray-700 hover:bg-gray-100"
                          "View")
                      (:ul :class "absolute top-full left-0 mt-0 w-48 bg-white border border-gray-200 rounded-md shadow-lg opacity-0 invisible group-hover:opacity-100 group-hover:visible transition-all duration-200 z-30"
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Graphics Format"))
                           (:li (:hr :class "my-1 border-gray-200"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Trimetric"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Top"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Front"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Left"))))
                 (:li :class "relative group"
                      (:a :href "#"
                          :class "block px-3 py-2 text-sm font-medium text-gray-700 hover:bg-gray-100 rounded-r"
                          "Mode")
                      (:ul :class "absolute top-full left-0 mt-0 w-48 bg-white border border-gray-200 rounded-md shadow-lg opacity-0 invisible group-hover:opacity-100 group-hover:visible transition-all duration-200 z-30"
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Inspect"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Add Leaves"))
                           (:li (:a :href "#" :class "block px-4 py-2 text-sm text-gray-700 hover:bg-gray-100" "Set Self"))))))
      (str (the renderer content))
      ;;
      ;; Each renderer needs ot attach its click handlers to this if
      ;; desired (svg does it now):
      ;;
      (:button
       :id (format nil "~a-reset-size" (the dom-id))
       :type "button"
       :aria-label "Reset container size"
       :title "Reset container size"
       :class "absolute bottom-2 right-1 z-10 rounded-md border border-gray-300 bg-white/80
            px-2 py-1 text-xs leading-none shadow hover:bg-white backdrop-blur
            pointer-events-auto select-none"
       "↺")

      (:script (str (the renderer js-text)))

      ))

   (no-graphics? (and (null (the display-list-objects))
                      (null (the display-list-object-roots)))))

  :objects
  ((view-object :type 'web-drawing
                :page-width (the page-width-pt)
                :page-length (the page-length-pt)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
		:svg-class "block w-full h-full"
                :pass-down (projection-vector))

   (renderer
    :type (ecase (the image-format)
            (:svg   'viewport-renderer-svg)
            (:x3dom 'viewport-renderer-x3dom)
            ((:png :jpeg :a-frame) 'viewport-renderer-base)) ;; placeholders
    :containing-viewport self
    :pass-down (containing-page debounce-ms))))


;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1))))

  :computed-slots
  (

   (additional-header-content
    (string-append
     (with-lhtml-string () (:script (str (the viewport-renderers-js-baseline))))
     (call-next-method)))

   (body
    (with-lhtml-string ()

      (:div :class "flex h-dvh flex-col"
	    (:header :class "fixed top-2 left-2 z-10 bg-white/80 backdrop-blur px-2 py-1 rounded"
		     (str (the development-links))
		     (str (the selected-graphics-format form-control)))
	    (:main :class "relative flex-1 min-h-0"
		   (str (the viewport-area div)))))))
  :objects 
  ((selected-graphics-format :type 'menu-form-control
			     ;;:default :svg
			     :default :x3dom
			     :ajax-submit-on-change? t
			     :choice-plist '(:svg "Wireframe"
					     :x3dom "Shaded"))

   (box-1 :type 'test-b-spline-surface
	  :display-controls (list :color :blue :line-thickness 2)
	  :length 20
	  :width (* +phi+ (the-child length))
	  :height (* +phi+ (the-child width)))

   (viewport-area :type 'base-html-div
		  :div-class "absolute inset-0"
		  :js-to-eval (ecase (the selected-graphics-format value)
				(:svg (the view-svg js-to-eval))
				(:x3dom (the view-x3dom js-to-eval)))
		  :inner-html (ecase (the selected-graphics-format value)
				(:svg (the view-svg inner-html))
				(:x3dom (the view-x3dom inner-html))))
   
   (view-svg :type 'viewport-html-div
	     :dom-id (the viewport-area dom-id)
             :image-format :svg
	     :display-list-objects (the objects))

   (view-x3dom :type 'viewport-html-div
	       :dom-id (the viewport-area dom-id)
               :image-format :x3dom
               :display-list-objects (the objects))))

(with-all-servers
    (server)
    (publish-gwl-app "/test-view" 'test-viewport-page
		     :server server))
