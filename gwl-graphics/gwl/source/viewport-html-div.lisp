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

   ;; FLAG drive this with a UI form-control
   (image-format (the image-format-default))
   ;; Raster later; when true, we'll also gdlAjax call to server with
   ;;size.  (sync-size-with-server? nil)

   ;; page-size policy: :aspect (send ratio), :pixels (send w/h px),
   ;; :none (no server)
   (page-size-policy :aspect)
   (page-size-base-length (the page-length-pt)) ;; points, default US
						;; Letter length
   (aspect-epsilon 0.02)
   (px-to-pt 0.75)                  ;; 72/96 if you ever use :pixels
   ;; (js-to-eval :parse)
   (js-to-eval (the js-text)))

  :functions
  ((resize-by-aspect!
    ;;
    ;; FLAG -- get rid of possibly redundant bashings below - make
    ;;   proper deps look at not always "snapping" the :page-length-pt
    ;;   back to the default necessarily
    ;;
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
   
  :computed-slots
  (

   (div-class (format nil "~a ~a overflow-hidden relative"
		      (if (equalp (the width) "100%") "w-full" "")
		      (if (equalp (the height) "100%") "h-full" "")))

   ;;
   ;; FLAG -- Question using non-Tailwind directives here, I think
   ;;         we're already committed to Tailwind.
   ;;
   (div-style (format nil "width: ~a; height: ~a;"
		      (the width) (the height)))

   (inner-html (with-lhtml-string ()
                 (str (ecase (the image-format)
                        (:svg (the svg-content))
                        (:png (the png-content))
                        (:jpeg (the jpeg-content))
                        (:x3dom (the x3dom-content))
                        (:a-frame (the a-frame-content))))
		 (:script (str (the resize-script)))
                 (:script (str (the js-text)))))

   
   (svg-content
    (if (the no-graphics?)
        (with-lhtml-string ()
          ((:div :id "empty-viewport" :class "empty-viewport")
           (:p "No graphics objects specified")))
        (with-lhtml-string ()
          (str (with-output-to-string (ss)
                 (with-format
		     (svg ss
			  :id (the svg-id)
			  ;;:preserve-aspect-ratio
			  ;;"xMidYMid meet"
                          :background-color (the background-color)
                          :foreground-color (the foreground-color))
                   (write-the view-object cad-output)))))))

   (png-content  "<p>PNG graphics not implemented yet</p>")
   (jpeg-content "<p>JPEG graphics not implemented yet</p>")
   
   (x3dom-content
    (if (the no-graphics?)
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
   
   (svg-ps-object-sym
    (read-from-string (format nil "pan-zoom-S-V-G~a" (the dom-id))))
   (x3dom-id (string-append (the dom-id) "-x3dom-section"))

   (svg-state-key (format nil "panZoomState~a" (the dom-id)))
   
   (js-text
    (ecase (the image-format)
      (:x3dom
       (ps:ps*
	`(let* ((fname ,(format nil "x3draw~a" (the dom-id)))
		(elem-id ,(the x3dom-id))
		;; guard so we only ever bind the DOMContentLoaded
		;; listener once per viewport
		(bound-key ,(format nil "__gwl_x3_bound_~a" (the dom-id))))
	   ;; window[fname] = function () { ... }  (unchanged body)
	   (setf (ps:aref window fname)
		 (lambda ()
		   (ps:chain console
			     (log ,(format nil "running x3draw for ~a"
					   (the dom-id))))
		   (when (ps:@ window "x3dom")
		     (ps:chain x3dom (reload)))
		   (let ((el (ps:chain document
				       (get-element-by-id elem-id))))
		     (when (and el (ps:@ el "runtime"))
                       (ps:chain (ps:@ el "runtime") (reset-view))
                       (ps:chain (ps:@ el "runtime") (fit-all))
                       ;; keep your existing registration for cleanup
                       (when (ps:getprop window "GWL_CLEAN")
			 (ps:chain (ps:getprop window "GWL_CLEAN")
				   (reg-x3d elem-id)))))
		   (ps:chain console (log "Done running x3draw"))))
	   ;; Idempotent binding: - If still loading: add listener
	   ;; ONCE (per viewport) and mark it bound.  - If already
	   ;; loaded: call immediately.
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
	(when (the containing-page use-svgpanzoom?)
	  `(let* ((elem-id ,(the svg-id))
		  (varname ,(format nil "panZoomSVG~a" (the dom-id)))
		  (selector ,(format nil "#~a" (the svg-id)))
		  (fn (ps:aref window "svgPanZoom"))
		  (state-key ,(the svg-state-key))
		  (stored-state (ps:aref window state-key)))
	     
	     (when (ps:chain document (get-element-by-id elem-id))
	       ;; If an old instance exists, destroy it first
	       (let ((old-inst (ps:aref window varname)))
		 (when (and old-inst (ps:getprop old-inst "destroy"))
		   ((ps:getprop old-inst "destroy"))))
	       
	       ;; Create new instance with appropriate initial settings
	       (let* ((should-fit (not stored-state))
		      (should-center (not stored-state))
		      (options (ps:create
				"zoomEnabled" t
				"controlIconsEnabled" t
				"preventMouseEventsDefault" false
				"fit" should-fit
				"minZoom" 0.01
				"maxZoom" 100
				"center" should-center))
		      (instance (fn selector options)))
		 
		 ;; Store instance globally
		 (setf (ps:aref window varname) instance)
		 
		 ;; Restore previous state if available
		 (when stored-state
		   (ps:chain
		    console
		    (log
		     ,(format nil
			      "Restoring SVG pan/zoom state for ~a"
			      (the dom-id)) stored-state))
		   ;; Apply stored zoom and pan using correct API
		   (when (ps:getprop stored-state "zoom")
		     ((ps:getprop instance "zoom")
		      (ps:getprop stored-state "zoom") t))  ; true =
							    ; absolute
							    ; zoom
		   (when (ps:getprop stored-state "pan")
		     (let ((pan (ps:getprop stored-state "pan")))
		       ((ps:getprop instance "pan") pan)))
		   
		   ;; Clean up stored state
		   (delete (ps:aref window state-key)))
		 
		 ;; Register for cleanup
		 (when (ps:getprop window "GWL_CLEAN")
		   (ps:chain (ps:getprop window "GWL_CLEAN")
			     (reg-svg varname)))))))))
   
      #+nil
      (:svg
       (ps:ps*
	(when (the containing-page use-svgpanzoom?)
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
		 (ps:chain (ps:getprop window "GWL_CLEAN")
			   (reg-svg varname))))))))
   
      ((:png :jpeg :a-frame) "")))


   (resize-script
    (ps:ps*
     `(let* ((host-id ,(the dom-id))
             (host (ps:chain document (get-element-by-id host-id)))
             (policy ,(format nil "~(~a~)" (the page-size-policy)))
             (fmt    ,(format nil "~(~a~)" (the image-format)))
             (eps    ,(the aspect-epsilon))
             (iid    (ps:or (ps:aref window "gdliid") ""))
             (rp     ,(format nil "~S" (the root-path)))
             (rprp   ,(format nil "~S" (the containing-page root-path)))
	     (svg-varname ,(format nil "panZoomSVG~a" (the dom-id)))
	     (state-key ,(the svg-state-key)))
	
	(when host
          (ps:var last-ratio nil)

          (ps:var debounce
                  (lambda (fn wait)
                    (ps:var tmr)
                    (lambda ()
                      (ps:var self this) (ps:var args arguments)
                      (ps:chain window (clear-timeout tmr))
                      (setf tmr (ps:chain
				 window
				 (set-timeout
                                  (lambda ()
				    (ps:chain fn (apply self args)))
                                  wait))))))

          (ps:var
	   do-resize
           (lambda ()
             ;; Capture SVG pan/zoom state before server call
             (when (string= fmt "svg")
	       (let ((pz-instance (ps:aref window svg-varname)))
		 (when (and pz-instance 
                            (ps:getprop pz-instance "getPan")
                            (ps:getprop pz-instance "getZoom"))
		   (let ((current-state
			   (ps:create
			    "pan" ((ps:getprop pz-instance "getPan"))
			    "zoom" ((ps:getprop pz-instance "getZoom")))))
		     (ps:chain
		      console
		      (log
		       ,(format nil "Capturing SVG state for ~a"
				(the dom-id)) current-state))
		     (setf (ps:aref window state-key) current-state)))))
		    
             ;; Original local refits (pz.resize() call)
             (let ((pz (ps:aref window svg-varname)))
               (when (and pz (ps:getprop pz "resize")) 
		 ((ps:getprop pz "resize"))))
             (let ((fx (ps:aref window
				,(format nil "x3draw~a" (the dom-id)))))
               (when fx (fx)))

             ;; Server policy calls (these trigger regeneration)
             (cond
               ((and (string= policy "aspect") (string= fmt "svg"))
                (ps:var bb (ps:chain host (get-bounding-client-rect)))
                (when (ps:> (ps:@ bb "height") 0)
		  (ps:var r (/ (ps:@ bb "width") (ps:@ bb "height")))
		  (when (or (not last-ratio)
			    (ps:> (ps:abs (- r last-ratio)) eps))
                    (setf last-ratio r)
                    (ps:var call (ps:aref window "GWL_CALL_KV"))
                    (when call
                      (call iid rp ":resize-by-aspect!"
			    (array (array ":ratio" r)) rprp)))))
               ((and (string= policy "pixels")
                     (or (string= fmt "png") (string= fmt "jpeg")))
                (ps:var bb (ps:chain host (get-bounding-client-rect)))
                (ps:var call (ps:aref window "GWL_CALL_KV"))
                (when (and call (ps:> (ps:@ bb "width") 0)
			   (ps:> (ps:@ bb "height") 0))
		  (call iid rp ":resize-by-pixels!"
                        (array (array ":wpx" (ps:@ bb "width"))
                               (array ":hpx" (ps:@ bb "height")))
                        rprp))))))

          (ps:var ro-ctor (ps:aref window "ResizeObserver"))
          (ps:var rc-construct
                  (ps:and (ps:aref window "Reflect")
			  (ps:@ (ps:aref window "Reflect") "construct")))
          (if (and ro-ctor rc-construct)
              (let ((observer
                      (ps:chain
		       (ps:aref window "Reflect")
		       (construct ro-ctor
				  (array (debounce do-resize 200))))))
		(ps:chain observer (observe host)))
              (ps:chain
	       window
	       (add-event-listener"resize" (debounce do-resize 200))))))))

   #+nil
   (resize-script
    (ps:ps*
     `(let* ((host-id ,(the dom-id))
             (host (ps:chain document (get-element-by-id host-id)))
             (policy ,(format nil "~(~a~)" (the page-size-policy)))
             (fmt    ,(format nil "~(~a~)" (the image-format)))
             (eps    ,(the aspect-epsilon))
             ;; respondent IID is already injected by base-ajax-sheet
             (iid    (ps:or (ps:aref window "gdliid") ""))
             ;; bashee RP: this viewport-html-div
             (rp     ,(format nil "~S" (the root-path)))
             ;; respondent RP: typically the parent sheet-section/page
             (rprp   ,(format nil "~S" (the containing-page root-path))))
	(when host
          (ps:var last-ratio nil)

          (ps:var debounce
                  (lambda (fn wait)
                    (ps:var tmr)
                    (lambda ()
                      (ps:var self this) (ps:var args arguments)
                      (ps:chain window (clear-timeout tmr))
                      (setf tmr (ps:chain window (set-timeout
                                                  (lambda () (ps:chain fn (apply self args)))
                                                  wait))))))

          (ps:var do-resize
                  (lambda ()
                    ;; local refits
                    (let ((pz (ps:aref window ,(format nil "panZoomSVG~a" (the dom-id)))))
                      (when (and pz (ps:getprop pz "resize")) ((ps:getprop pz "resize"))))
                    (let ((fx (ps:aref window ,(format nil "x3draw~a" (the dom-id)))))
                      (when fx (fx)))

                    ;; server policy
                    (cond
                      ((and (string= policy "aspect") (string= fmt "svg"))
                       (ps:var bb (ps:chain host (get-bounding-client-rect)))
                       (when (ps:> (ps:@ bb "height") 0)
			 (ps:var r (/ (ps:@ bb "width") (ps:@ bb "height")))
			 (when (or (not last-ratio) (ps:> (ps:abs (- r last-ratio)) eps))
                           (setf last-ratio r)
                           (ps:var call (ps:aref window "GWL_CALL_KV"))
                           (when call
                             ;; NOTE: pass rprp as the 5th argument
                             (call iid rp ":resize-by-aspect!" (array (array ":ratio" r)) rprp)))))
                      ((and (string= policy "pixels")
                            (or (string= fmt "png") (string= fmt "jpeg")))
                       (ps:var bb (ps:chain host (get-bounding-client-rect)))
                       (ps:var call (ps:aref window "GWL_CALL_KV"))
                       (when (and call (ps:> (ps:@ bb "width") 0) (ps:> (ps:@ bb "height") 0))
			 ;; NOTE: pass rprp as the 5th argument
			 (call iid rp ":resize-by-pixels!"
                               (array (array ":wpx" (ps:@ bb "width"))
                                      (array ":hpx" (ps:@ bb "height")))
                               rprp))))))

          (ps:var ro-ctor (ps:aref window "ResizeObserver"))
          (ps:var rc-construct
                  (ps:and (ps:aref window "Reflect") (ps:@ (ps:aref window "Reflect") "construct")))
          (if (and ro-ctor rc-construct)
              (let ((observer
                      (ps:chain (ps:aref window "Reflect")
				(construct ro-ctor (array (debounce do-resize 200))))))
		(ps:chain observer (observe host)))
              (ps:chain window
			(add-event-listener
			 "resize"
			 (debounce do-resize 200)))))))))

  :objects 
  ((view-object :type 'web-drawing
                :page-width (the page-width-pt)
                :page-length (the page-length-pt)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
                :pass-down (width height projection-vector))))


;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1)))
   (use-tailwind? t)
   ;; (tailwind-css-href "/static/css/tailwind.css") ;; point to our
   ;; local build
   )
  
  :computed-slots
  ((use-svgpanzoom? t)
   (use-x3dom? t) ;; Enable x3dom support

   (body
    (with-lhtml-string ()
      (str (the development-links))
      (:div
       :class
       "h-[70vh] w-full grid grid-cols-[280px_1fr] grid-rows-[auto_1fr] border"
       (:div :class
	     "col-span-2 p-2 border-b bg-gray-50" "Test Page with Viewport")
       (:div :class
	     "overflow-auto border-r p-2" "Tree / Inspector placeholder")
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
  ((box-1 :type 'box
	  :display-controls (list :color :blue :line-thickness 2)
	  :length 20
	  :width (* +phi+ (the-child length))
	  :height (* +phi+ (the-child width)))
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
