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
  ((display-list-objects nil) 
   (display-list-object-roots nil)
   (width "100%")
   (height "100%")
   (display-controls-hash nil)
   (image-format-default :svg)
   (vector-graphics-onclick? nil)
   (projection-key :trimetric)
   (projection-vector (getf *standard-views* (the projection-key)))
   (background-color (lookup-color (getf *colors-default* :background) :format :decimal))
   (foreground-color (lookup-color (getf *colors-default* :foreground) :format :decimal))

   ;; FLAG drive this with a UI form-control
   (image-format (the image-format-default))
   ;; Raster later; when true, we'll also gdlAjax call to server with size. 
   (sync-size-with-server? nil)
   )
   
  :computed-slots
  (

   (div-class (format nil "~a ~a overflow-hidden relative"
		      (if (equalp (the width) "100%") "w-full" "")
		      (if (equalp (the height) "100%") "h-full" "")))
   
   (div-style (format nil "width: ~a; height: ~a;" (the width) (the height)))

   (inner-html (with-lhtml-string ()
                 (str (ecase (the image-format)
                        (:svg (the svg-content))
                        (:png (the png-content))
                        (:jpeg (the jpeg-content))
                        (:x3dom (the x3dom-content))
                        (:a-frame (the a-frame-content))))
                 (:script (str (the viewport-js-text)))
		 ;;(:script (str (the viewport-resize-script)))
		 ))
   
   (svg-content (if (the no-graphics?)
                    (with-lhtml-string ()
                      ((:div :id "empty-viewport" :class "empty-viewport")
                       (:p "No graphics objects specified")))
                    (with-error-handling ()
                      (with-lhtml-string ()
                        (str (with-output-to-string (ss)
                               (with-format (svg ss
						 :id (the svg-id)
						 ;;:preserve-aspect-ratio
						 ;;"xMidYMid meet"
                                                 :background-color (the background-color)
                                                 :foreground-color (the foreground-color))
                                 (write-the view-object cad-output))))))))

   (png-content  "<p>PNG graphics not implemented yet</p>")
   (jpeg-content "<p>JPEG graphics not implemented yet</p>")
   
   (x3dom-content (if (the no-graphics?)
                      (with-lhtml-string ()
                        ((:div :id "empty-viewport" :class "empty-viewport")
                         (:p "No graphics objects specified")))
                      (with-error-handling ()
                        (with-lhtml-string ()
			  ;; FLAG -- why need this span? 
                          ((:span :id (string-append (the x3dom-id) "-span"))
                           ((:|X3D| :id (the x3dom-id) 
                             :style "background: #d3d3d3"
                             :width "100%" :height "100%")
                            (:|Scene|
                              ((:|NavigationInfo| :|id| "navi" :|transitionTime| "0.0"))
			      (str (with-output-to-string (ss)
				     (with-format (x3d ss) 
                                       (write-the view-object cad-output)))))))))))

   (a-frame-content "<p>A-Frame graphics not implemented yet</p>")
   

   (no-graphics? (and (null (the display-list-objects))
                      (null (the display-list-object-roots))))

   (svg-id (string-append (the dom-id) "-svg-section"))
   (svg-ps-object-sym (read-from-string (format nil "pan-zoom-S-V-G~a" (the dom-id))))
   (x3dom-id (string-append (the dom-id) "-x3dom-section"))

   (viewport-js-text
    (ecase (the image-format)
      (:x3dom
       (ps:ps*
	`(let* ((fname ,(format nil "x3draw~a" (the dom-id)))
		(elem-id ,(the x3dom-id))
		;; guard so we only ever bind the DOMContentLoaded listener once per viewport
		(bound-key ,(format nil "__gwl_x3_bound_~a" (the dom-id))))
	   ;; window[fname] = function () { ... }  (unchanged body)
	   (setf (ps:aref window fname)
		 (lambda ()
		   (ps:chain console (log ,(format nil "running x3draw for ~a" (the dom-id))))
		   (when (ps:@ window "x3dom")
		     (ps:chain x3dom (reload)))
		   (let ((el (ps:chain document (get-element-by-id elem-id))))
		     (when (and el (ps:@ el "runtime"))
                       (ps:chain (ps:@ el "runtime") (reset-view))
                       (ps:chain (ps:@ el "runtime") (fit-all))
                       ;; keep your existing registration for cleanup
                       (when (ps:getprop window "GWL_CLEAN")
			 (ps:chain (ps:getprop window "GWL_CLEAN") (reg-x3d elem-id)))))
		   (ps:chain console (log "Done running x3draw"))))
	   ;; Idempotent binding:
	   ;; - If still loading: add listener ONCE (per viewport) and mark it bound.
	   ;; - If already loaded: call immediately.
	   (if (string= (ps:@ document "readyState") "loading")
               (when (not (ps:getprop window bound-key))
		 (ps:chain document
			   (add-event-listener "DOMContentLoaded"
                                               (ps:aref window fname)
                                               (ps:create :once t)))
		 (setf (ps:getprop window bound-key) t))
               (let ((f (ps:aref window fname)))
		 (when f (f)))))))

      (:svg
       (ps:ps*
	`(let* ((elem-id ,(the svg-id))
		(varname ,(format nil "panZoomSVG~a" (the dom-id)))
		(selector ,(format nil "#~a" (the svg-id)))
		(fn (ps:aref window "svgPanZoom")))
	   (when (ps:chain document (get-element-by-id elem-id))
	     ;; If an old instance exists, destroy it first (idempotent init).
	     (let ((old-inst (ps:aref window varname)))
               (when (and old-inst (ps:getprop old-inst "destroy"))
		 ((ps:getprop old-inst "destroy"))))
	     ;; Recreate and store on window to preserve current behavior.
	     (setf (ps:aref window varname)
		   (fn selector
                       (ps:create
			"zoomEnabled" t
			"controlIconsEnabled" t
			"preventMouseEventsDefault" false
			"fit" t
			"minZoom" 0.01
			"maxZoom" 100
			"center" t)))
	     (when (ps:getprop window "GWL_CLEAN")
	       (ps:chain (ps:getprop window "GWL_CLEAN") (reg-svg varname)))))))
   
      ((:png :jpeg :a-frame) "")))

   
   (viewport-resize-script
    (ps:ps*
     `(let* ((host-id ,(the dom-id))
	     (host (ps:chain document (get-element-by-id host-id))))
	(when host
	  (ps:var debounce
		  (lambda (fn wait)
		    (ps:var tmr)
		    (lambda ()
		      (ps:var self this)
		      (ps:var args arguments)
		      (ps:chain window (clear-timeout tmr))
		      (setf tmr (ps:chain window
					  (set-timeout
					   (lambda()
					     (ps:chain fn (apply self args)))
					   wait))))))

	  (ps:var ro
		  (new (ps:aref window "ResizeObserver")
		       (debounce
			(lambda (entries)
			  (declare (ignore entries))
			  ;; SVG: idempotent pan-zoom resize if present
			  (let ((inst (ps:aref window ,(format nil "panZoomSVG~a"
							       (the dom-id)))))
			    (when (and inst (ps:getprop inst "resize"))
			      ((ps:getprop inst "resize"))))
			  ;; X3D: call our draw hook (does reset/fit)
			  (let ((fx (ps:aref window ,(format nil "x3draw~a"
							     (the dom-id)))))
			    (when fx (fx)))))
		       250))
	  (ps:chain ro (observe host))

	  (if (string= (ps:@ document "readyState") "loading")
	      (ps:chain document
			(add-event-listener
			 "DOMContentLoaded"
			 (lambda()
			   (let ((fx (ps:aref window
					      ,(format nil "x3draw~a"
						       (the dom-id)))))
			     (when fx (fx))))
			 (ps:create "once" t)))
	      (let ((fx (ps:aref window ,(format nil "x3draw~a" (the dom-id)))))
		(when fx (fx)))))))))


  :objects 
  ((view-object :type 'web-drawing
                ;;:page-width (the width)
                ;;:page-length (the height)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
                :pass-down (projection-vector))))


;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1)))
   (use-tailwind? t)
   ;; (tailwind-css-href "/static/css/tailwind.css") ;; point to our local build
   )
   
  :computed-slots
  ((use-svgpanzoom? t)
   (use-x3dom? t) ;; Enable x3dom support

   (body
    (with-lhtml-string ()
      (str (the development-links))
      (:div :class "h-[70vh] w-full grid grid-cols-[280px_1fr] grid-rows-[auto_1fr] border"
	    (:div :class "col-span-2 p-2 border-b bg-gray-50" "Test Page with Viewport")
	    (:div :class "overflow-auto border-r p-2" "Tree / Inspector placeholder")
	    (:div :class "overflow-hidden p-0"
		  ;; SVG viewport fills this grid cell
		  (str (the view-svg div))))
      (:div :class "h-[70vh] w-full mt-6 border"
	    (:div :class "h-full w-full overflow-hidden"
		  ;; X3D viewport fills this flex item
		  (str (the view-x3dom div))))
      (:p :class "mt-4 text-sm text-gray-600" "End of test page.")))
	    

   #+nil
   (body (with-lhtml-string ()
	   (str (the development-links))
           (:h1 "Test Page with Viewport")
           (:p "This page demonstrates the new viewport-html-div component:")
          
           (:h2 "SVG Format")
           (str (the view-svg div))
          
           (:h2 "X3DOM Format")
           (str (the view-x3dom div))
          
           (:p "End of test page."))))
          
  :objects 
  ((box-1 :type 'box :display-controls (list :color :blue :line-thickness 2)
	  :length 20 :width (* +phi+ (the-child length)) :height (* +phi+ (the-child width)))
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
