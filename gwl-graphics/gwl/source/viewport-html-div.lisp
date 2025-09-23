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

   ;; page-size policy: :aspect (send ratio), :pixels (send w/h px), :none (no server)
   (page-size-policy :aspect)
   (page-size-base-length (the page-length-pt)) ;; points, default US Letter length
   (aspect-epsilon 0.02)
   (px-to-pt 0.75)                  ;; 72/96 if you ever use :pixels
   
   ;; SERVER-SIDE SVG STATE STORAGE
   (svg-pan-x nil :settable)   ; Pan X coordinate (or nil for default/fit)
   (svg-pan-y nil :settable)   ; Pan Y coordinate (or nil for default/fit) 
   (svg-zoom nil :settable)    ; Zoom level (or nil for default/fit)
   (svg-state-sync-debounce-ms 500) ; How long to wait before syncing state to server
   
   (js-to-eval (the js-text)))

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
      (the (set-slot! :page-width-pt  wid))))

   ;; NEW: Quiet server-side function to update SVG state - no DOM updates
   (sync-svg-state-quietly!
    (&key pan-x pan-y zoom)
    (when pan-x (the (set-slot! :svg-pan-x pan-x)))
    (when pan-y (the (set-slot! :svg-pan-y pan-y))) 
    (when zoom (the (set-slot! :svg-zoom zoom)))
    ;; Return simple confirmation - gdlAjax will be quiet so no DOM updates
    "synced")

   ;; Regular function for updating SVG state with DOM updates
   (update-svg-state!
    (&key pan-x pan-y zoom)
    (when pan-x (the (set-slot! :svg-pan-x pan-x)))
    (when pan-y (the (set-slot! :svg-pan-y pan-y))) 
    (when zoom (the (set-slot! :svg-zoom zoom)))
    (list :pan-x (the svg-pan-x) :pan-y (the svg-pan-y) :zoom (the svg-zoom)))

   ;; Reset SVG state to default (fit/center) - WITH DOM update
   (reset-svg-state!
    ()
    (the (set-slot! :svg-pan-x nil))
    (the (set-slot! :svg-pan-y nil))
    (the (set-slot! :svg-zoom nil))
    "reset"))
   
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
		 (:script (str (the resize-script)))
                 (:script (str (the js-text)))))
   
   (svg-content
    (if (the no-graphics?)
        (with-lhtml-string ()
          ((:div :id "empty-viewport" :class "empty-viewport")
           (:p "No graphics objects specified")))
        (with-lhtml-string ()
          (str (with-output-to-string (ss)
                 (with-format (svg ss
					       :id (the svg-id)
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
   (svg-varname (format nil "panZoomSVG~a" (the dom-id)))

   ;; Server-side state as JavaScript object for injection
   (svg-state-js-object
    (if (and (the svg-pan-x) (the svg-pan-y) (the svg-zoom))
        `(ps:create "pan" (ps:create "x" ,(the svg-pan-x) "y" ,(the svg-pan-y)) 
                    "zoom" ,(the svg-zoom))
        'null))

   (js-text
    (ecase (the image-format)
      (:x3dom
       (ps:ps*
	`(let* ((fname ,(format nil "x3draw~a" (the dom-id)))
		(elem-id ,(the x3dom-id))
		(bound-key ,(format nil "__gwl_x3_bound_~a" (the dom-id))))
	   (setf (ps:aref window fname)
		 (lambda ()
		   (ps:chain console (log ,(format nil "running x3draw for ~a" (the dom-id))))
		   (when (ps:@ window "x3dom")
		     (ps:chain x3dom (reload)))
		   (let ((el (ps:chain document (get-element-by-id elem-id))))
		     (when (and el (ps:@ el "runtime"))
                       (ps:chain (ps:@ el "runtime") (reset-view))
                       (ps:chain (ps:@ el "runtime") (fit-all))
                       (when (ps:getprop window "GWL_CLEAN")
			 (ps:chain (ps:getprop window "GWL_CLEAN") (reg-x3d elem-id)))))
		   (ps:chain console (log "Done running x3draw"))))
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
		  (varname ,(the svg-varname))
		  (viewport-id ,(the dom-id))
		  (selector ,(format nil "#~a" (the svg-id)))
		  (fn (ps:aref window "svgPanZoom"))
		  (server-state ,(the svg-state-js-object))
		  (debounce-ms ,(the svg-state-sync-debounce-ms))
		  (iid (ps:or (ps:aref window "gdliid") ""))
		  (rp ,(format nil "~S" (the root-path)))
		  (rprp ,(format nil "~S" (the containing-page root-path))))

	     (when (ps:chain document (get-element-by-id elem-id))
               (let ((old-inst (ps:aref window varname)))
		 (when (and old-inst (ps:getprop old-inst "destroy"))
		   ((ps:getprop old-inst "destroy"))))

               (let* ((has-server-state (not (= server-state null)))
                      (should-fit (not has-server-state))
                      (should-center (not has-server-state))
                      (options (ps:create
				"zoomEnabled" t
				"controlIconsEnabled" t
				"preventMouseEventsDefault" false
				"fit" should-fit
				"minZoom" 0.01
				"maxZoom" 100
				"center" should-center))
                      (instance (fn selector options)))

		 (setf (ps:aref window varname) instance)


		 (when has-server-state
		   ;; 1) Hide before first paint to avoid default flash
		   (let ((el (ps:chain document (get-element-by-id elem-id))))
		     (when el (setf (ps:@ el "style" "visibility") "hidden"
				    (ps:@ el "style" "opacity") 0
				    (ps:@ el "style" "transition") "opacity .12s ease-out")))


		   ;; 2) Apply saved zoom/pan synchronously
		   (let ((zoom-val (ps:getprop server-state "zoom"))
			 (pan-val  (ps:getprop server-state "pan")))
		     (when (and zoom-val pan-val)
		       ((ps:getprop instance "zoom") zoom-val t)
		       ((ps:getprop instance "pan")  pan-val)))

		   ;; 3) Reveal after layout commits (one RAF is usually enough;
		   ;;    two is ultra-safe across browsers)
		   (ps:var reveal
			   (lambda ()
			     (let ((el (ps:chain document (get-element-by-id elem-id))))
			       (when el
				 (setf (ps:@ el "style" "visibility") "visible"
				       (ps:@ el "style" "opacity") 1)
				 (ps:chain console (log "[SVG State] Initial state applied & revealed"))))))

		   (if (ps:aref window "requestAnimationFrame")
		       (ps:chain window
				 (request-animation-frame
				  (lambda ()
				    (ps:chain window (request-animation-frame reveal)))))
		       (ps:chain window (set-timeout reveal 0))))


		 (ps:var sync-timer nil)
		 (ps:chain window
			   (set-timeout
			    (lambda ()

			      (ps:var safe-quiet-sync-to-server
				      (lambda ()
					(when sync-timer (ps:chain window (clear-timeout sync-timer)))
					(setf sync-timer
					      (ps:chain window
							(set-timeout
							 (lambda ()
							   (ps:try
							    (let* ((gp  (ps:getprop (ps:aref window varname) "getPan"))
								   (gz  (ps:getprop (ps:aref window varname) "getZoom"))
								   ;; force correct `this` binding; both calls are optional-chained
								   (current-pan (if gp (ps:chain gp (call (ps:aref window varname))) null))
								   (current-zoom (if gz (ps:chain gz (call(ps:aref window varname))) null))
								   (call (ps:aref window "GWL_CALL_KV")))
							      (when (and current-pan current-zoom
									 (ps:=== (typeof (ps:getprop current-pan "x")) "number")
									 (ps:=== (typeof (ps:getprop current-pan "y")) "number"))
								(ps:chain console (log "[SVG State] Quiet sync to server:"
										       (ps:create :pan current-pan :zoom current-zoom)))
								(when call
								  (call iid rp ":sync-svg-state-quietly!"
									(array (array ":pan-x" (ps:getprop current-pan "x"))
									       (array ":pan-y" (ps:getprop current-pan "y"))
									       (array ":zoom" current-zoom))
									rprp
									t))))
							    (:catch (e)
							      (ps:chain console (warn "[SVG State] Error in quiet sync:" e)))))
							 debounce-ms)))))

			      (let ((onzoom (ps:getprop instance "setOnZoom"))
				    (onpan (ps:getprop instance "setOnPan")))
				(when onzoom (onzoom safe-quiet-sync-to-server))
				(when onpan (onpan safe-quiet-sync-to-server)))


			      )
			    
			    100))

		 (when (ps:getprop window "GWL_CLEAN")
		   (ps:chain (ps:getprop window "GWL_CLEAN") (reg-svg varname)))))))))
   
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
	     (svg-varname ,(the svg-varname)))
	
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
                    ;; NOTE: No manual state capture needed - quiet sync handles it automatically
                    
                    ;; Local refits
                    (let ((pz (ps:aref window svg-varname)))
                      (when (and pz (ps:getprop pz "resize")) 
			((ps:getprop pz "resize"))))
                    (let ((fx (ps:aref window ,(format nil "x3draw~a" (the dom-id)))))
                      (when fx (fx)))

                    ;; Server policy calls (these WILL trigger normal gdlAjax with DOM updates)
                    ;; The quiet sync will have already saved the current state before this triggers
                    (cond
                      ((and (string= policy "aspect") (string= fmt "svg"))
                       (ps:var bb (ps:chain host (get-bounding-client-rect)))
                       (when (ps:> (ps:@ bb "height") 0)
			 (ps:var r (/ (ps:@ bb "width") (ps:@ bb "height")))
			 (when (or (not last-ratio) (ps:> (ps:abs (- r last-ratio)) eps))
                           (setf last-ratio r)
                           (ps:var call (ps:aref window "GWL_CALL_KV"))
                           (when call
                             (call iid rp ":resize-by-aspect!" (array (array ":ratio" r)) rprp)))))
                      ((and (string= policy "pixels")
                            (or (string= fmt "png") (string= fmt "jpeg")))
                       (ps:var bb (ps:chain host (get-bounding-client-rect)))
                       (ps:var call (ps:aref window "GWL_CALL_KV"))
                       (when (and call (ps:> (ps:@ bb "width") 0) (ps:> (ps:@ bb "height") 0))
			 (call iid rp ":resize-by-pixels!"
                               (array (array ":wpx" (ps:@ bb "width"))
                                      (array ":hpx" (ps:@ bb "height")))
                               rprp))))))

          (ps:var ro-ctor (ps:aref window "ResizeObserver"))
          (ps:var rc-construct (ps:and (ps:aref window "Reflect") (ps:@ (ps:aref window "Reflect") "construct")))
          (if (and ro-ctor rc-construct)
              (let ((observer (ps:chain (ps:aref window "Reflect")
				(construct ro-ctor (array (debounce do-resize 200))))))
		(ps:chain observer (observe host)))
              (ps:chain window (add-event-listener "resize" (debounce do-resize 200)))))))))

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
   (use-tailwind? t))
   
  :computed-slots
  ((use-svgpanzoom? t)
   (use-x3dom? t)

   (body
    (with-lhtml-string ()
      (str (the development-links))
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
      (:div :class "mt-4 p-2 bg-yellow-50 border rounded text-xs"
	    (:strong "Debug - Current SVG State on Server:")
	    (:pre (str (format nil "Pan: ~a, ~a | Zoom: ~a" 
			       (the view-svg svg-pan-x)
			       (the view-svg svg-pan-y) 
			       (the view-svg svg-zoom))))))))
          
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
