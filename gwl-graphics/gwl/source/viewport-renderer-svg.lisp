;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(define-object viewport-renderer-svg (viewport-renderer-mixin)
  
  :computed-slots
  ((debounce-post-view-ms 300)
   
   (use-svgpanzoom? (the containing-page use-svgpanzoom?))
   (user-pan-fx nil :settable)
   (user-pan-fy nil :settable)
   (user-zoom-relative nil :settable)
   (svg-id (string-append (the dom-id) "-svg-section"))
   (svg-varname (format nil "panZoomSVG~a" (the dom-id)))
   
   (content
    (with-lhtml-string ()
      (if (and (null (the display-list-objects))
               (null (the display-list-object-roots)))
	  (htm ((:div :id "empty-viewport" :class "empty-viewport")
		(:p "No graphics objects specified")))
	  (str
           (with-output-to-string (ss)
             (with-format
		 (svg ss
		      :id (the svg-id)
		      :style (format
			      nil
			      "visibility: hidden; touch-action: none; background-color: ~a; foreground-color: ~a"
			      (lookup-color (the background-color) :format :hex)
			      (lookup-color (the foreground-color) :format :hex)))
	       (write-the view-object cad-output)))))))

   (renderer-specific-ps
    (when (the use-svgpanzoom?)
      `(let* ((varname ,(the svg-varname))
              (svg-id ,(the svg-id))
              (user-zoom-relative ,(the user-zoom-relative))
              (user-pan-fx ,(the user-pan-fx))
              (user-pan-fy ,(the user-pan-fy))
              (programmatic-zoom-real-zoom nil)
              (during-programmatic-pan nil)
	      (reset-callback nil)
	      (resize-callback nil)
	      (renderer-specific-cleanup
		(lambda()
		  (when (ps:aref window varname)
		    (mark-resize-begin)
		    (ps:chain (ps:aref window varname) (destroy))
		    (setf (ps:aref window varname) nil))))
	      (debounce-post-view-ms ,(the debounce-post-view-ms)))


	 ((ps:@ GDL register-cleanup)
	  dom-id (lambda()
		   (cleanup-viewport renderer-specific-cleanup)))
	 ;; TOUCH AND WHEEL (2026-09-29).  svg-pan-zoom's own touch
	 ;; handlers know one finger, and with preventMouseEventsDefault
	 ;; off its wheel handler let the event through to the browser:
	 ;; a pinch or a trackpad gesture zoomed the page and the drawing
	 ;; by turns.  Now the wheel is consumed (a trackpad pinch is a
	 ;; ctrl-wheel), the svg carries touch-action none, the library's
	 ;; touch listeners are halted, and pointer events from touch and
	 ;; pen do the work: one pointer drags the drawing, two pinch it
	 ;; about their midpoint.  The mouse keeps the library's handlers.
	 ;; Client-pixel deltas become the svg's user units through its
	 ;; screen CTM, the frame the viewport's CTM is expressed in, and
	 ;; touchstart's default is cancelled so a touch raises no
	 ;; synthesized mouse events or click of its own.
	 (ps:var custom-events-handler
		 (let ((pointers (ps:create))
		       (last-mid nil)
		       (last-dist nil)
		       (listeners nil))
		   (ps:create
		    halt-event-listeners (array "touchstart" "touchend" "touchmove"
						"touchleave" "touchcancel")
		    init
		    (lambda (options)
		      (let* ((svg (ps:@ options svg-element))
			     (instance (ps:@ options instance))
			     (touch? (lambda (evt) (not (eql (ps:@ evt pointer-type) "mouse"))))
			     (gesture
			       (lambda ()
				 (let* ((ids (ps:chain -object (keys pointers)))
					(count (ps:@ ids length)))
				   (cond ((>= count 2)
					  (let ((a (ps:getprop pointers (ps:aref ids 0)))
						(b (ps:getprop pointers (ps:aref ids 1))))
					    (setq last-mid (ps:create x (/ (+ (ps:@ a x) (ps:@ b x)) 2)
								      y (/ (+ (ps:@ a y) (ps:@ b y)) 2))
						  last-dist (ps:chain -math (hypot (- (ps:@ a x) (ps:@ b x))
										  (- (ps:@ a y) (ps:@ b y)))))))
					 ((eql count 1)
					  (let ((a (ps:getprop pointers (ps:aref ids 0))))
					    (setq last-mid (ps:create x (ps:@ a x) y (ps:@ a y))
						  last-dist nil)))
					 (t (setq last-mid nil last-dist nil))))))
			     (down (lambda (evt)
				     (when (touch? evt)
				       (setf (ps:getprop pointers (ps:@ evt pointer-id))
					     (ps:create x (ps:@ evt client-x) y (ps:@ evt client-y)))
				       (ps:try (ps:chain svg (set-pointer-capture (ps:@ evt pointer-id)))
					       (:catch (e) nil))
				       (gesture))))
			     (move (lambda (evt)
				     (when (and (touch? evt) (ps:getprop pointers (ps:@ evt pointer-id)))
				       (setf (ps:getprop pointers (ps:@ evt pointer-id))
					     (ps:create x (ps:@ evt client-x) y (ps:@ evt client-y)))
				       (let ((prev-mid last-mid)
					     (prev-dist last-dist)
					     (ctm (ps:chain svg (get-screen-c-t-m))))
					 (gesture)
					 (when (and prev-mid last-mid ctm)
					   (when (and prev-dist last-dist (> prev-dist 0))
					     (let ((pt (ps:chain svg (create-s-v-g-point))))
					       (setf (ps:@ pt x) (ps:@ last-mid x)
						     (ps:@ pt y) (ps:@ last-mid y))
					       (ps:chain instance
							 (zoom-at-point-by
							  (/ last-dist prev-dist)
							  (ps:chain pt (matrix-transform (ps:chain ctm (inverse))))))))
					   (ps:chain instance
						     (pan-by (ps:create
							      x (/ (- (ps:@ last-mid x) (ps:@ prev-mid x)) (ps:@ ctm a))
							      y (/ (- (ps:@ last-mid y) (ps:@ prev-mid y)) (ps:@ ctm d))))))))))
			     (up (lambda (evt)
				   (when (touch? evt)
				     (ps:delete (ps:getprop pointers (ps:@ evt pointer-id)))
				     (gesture))))
			     (touch (lambda (evt) (ps:chain evt (prevent-default)))))
			(setq listeners (array (array "pointerdown" down) (array "pointermove" move)
					       (array "pointerup" up) (array "pointercancel" up)
					       (array "touchstart" touch) (array "touchmove" touch)))
			(ps:chain listeners
				  (for-each (lambda (pair)
					      (ps:chain svg (add-event-listener
							     (ps:aref pair 0) (ps:aref pair 1)
							     (ps:create passive ps:false))))))))
		    destroy
		    (lambda (options)
		      (let ((svg (ps:@ options svg-element)))
			(when (and svg listeners)
			  (ps:chain listeners
				    (for-each (lambda (pair)
						(ps:chain svg (remove-event-listener
							       (ps:aref pair 0) (ps:aref pair 1)))))))
			(setq listeners nil))))))

	 (ps:var svg-options
                 (ps:create
                  zoom-enabled t
                  control-icons-enabled ,(if (the containing-viewport svgpanzoom-control-icons?) t 'ps:false)
                  prevent-mouse-events-default t
                  custom-events-handler custom-events-handler
                  min-zoom 0.01 max-zoom 100
                  fit null contain null center null
                  on-zoom
                  (lambda ()
                    (let* ((instance (ps:aref window varname))
                           (sizes (ps:chain instance (get-sizes)))
                           (real-zoom (ps:getprop sizes "realZoom")))
                      (if during-programmatic-pan
                          (setq programmatic-zoom-real-zoom real-zoom)
                          (progn
			    (setq user-zoom-relative
                                  (/ real-zoom programmatic-zoom-real-zoom))
                            (post-view-transform-debounced)))))
                  on-pan
                  (lambda ()
                    (let* ((instance (ps:aref window varname))
                           (sizes (ps:chain instance (get-sizes)))
                           (pan (ps:chain instance (get-pan)))
                           (real-zoom (ps:getprop sizes "realZoom"))
                           (w (ps:getprop sizes "width"))
                           (h (ps:getprop sizes "height"))
                           (cx (/ w 2)) (cy (/ h 2))
                           (fx (/ (- cx (ps:@ pan x)) real-zoom))
                           (fy (/ (- cy (ps:@ pan y)) real-zoom)))
                      (unless during-programmatic-pan
                        (setq user-pan-fx fx user-pan-fy fy)
                        (post-view-transform-debounced))))))

         ;; both guard for a missing svg element: cleanup runs after an
         ;; enclosing section has already replaced this one's DOM
         (ps:var mark-resize-begin
                 (lambda ()
                   (setq during-programmatic-pan t)
                   (let ((el (ps:chain document (get-element-by-id svg-id))))
                     (when el (setf (ps:@ el style visibility) "hidden")))))

         (ps:var mark-resize-end
                 (lambda ()
                   (setq during-programmatic-pan nil)
                   (let ((el (ps:chain document (get-element-by-id svg-id))))
                     (when el (setf (ps:@ el style visibility) "visible")))))

         (ps:var apply-user-transforms
                 (lambda (inst)
                   (let ((instance (or inst (ps:aref window varname))))
                     (when instance
                       (when user-zoom-relative
                         (ps:chain instance (zoom-by user-zoom-relative)))
                       (let* ((post-sizes (ps:chain instance (get-sizes)))
                              (post-w (ps:getprop post-sizes "width"))
                              (post-h (ps:getprop post-sizes "height"))
                              (post-cx (/ post-w 2))
                              (post-cy (/ post-h 2))
                              (post-real-zoom (ps:getprop post-sizes "realZoom")))
                         (when (and user-pan-fx user-pan-fy)
                           (let* ((target-pan-x (- post-cx (* user-pan-fx post-real-zoom)))
                                  (target-pan-y (- post-cy (* user-pan-fy post-real-zoom)))
                                  (target-pan (ps:create x target-pan-x y target-pan-y)))
                             (ps:chain instance (pan target-pan)))))))))

         (ps:var core-resize
                 (lambda ()
                   (mark-resize-begin)
                   (let ((instance (ps:aref window varname)))

		     (when instance
		       (request-animation-frame
			(lambda()
			  ;; NO ROOM YET (2026-10-02): a pane laid out at
			  ;; nothing (a page's tiles squeezing the stage, a
			  ;; phone's tab not showing it) has svg-pan-zoom fit
			  ;; to a zero size -- realZoom 0, an exception in
			  ;; zoomAtPoint, the drawing left hidden.  Wait: the
			  ;; resize observer calls again once there is room.
			  (when (eql (ps:aref window varname) instance)
			    (let* ((el (ps:chain document (get-element-by-id svg-id)))
				   (box (when el (ps:chain el (get-bounding-client-rect)))))
			      (when (and box (> (ps:@ box width) 0) (> (ps:@ box height) 0))
				(ps:chain instance (resize))
				(ps:chain instance (fit))
				(ps:chain instance (center))
				(let ((sizes (ps:chain instance (get-sizes))))
				  (setq programmatic-zoom-real-zoom (ps:getprop sizes "realZoom")))
				(apply-user-transforms instance)
				(mark-resize-end))))))))))

         (ps:var reset-view
                 (lambda ()
                   (let ((instance (ps:aref window varname)))
                     (setq user-zoom-relative nil)
                     (setq user-pan-fx nil)
                     (setq user-pan-fy nil)
                     (post-view-transform-debounced)
                     (core-resize))))

	 (ps:var setup-pan-zoom-handlers
                 (lambda (instance)
                   (setf (ps:@ instance reset) reset-view)))


	 (ps:var
	  post-view-transform
	  (lambda ()
	    (let ((args (ps:create
			 "user-zoom-relative" user-zoom-relative
			 "user-pan-fx"        user-pan-fx
			 "user-pan-fy"        user-pan-fy)))
	      (ps:chain console (log "[SVG] posting Lisp plist args:" args))
	      ((ps:aref window "GWL_CALL_KV")
	       iid rp rprp ":set-view-transform-quietly!" args t))))
	 
	 
	 (ps:var post-view-transform-debounced
		 (debounce-func post-view-transform debounce-post-view-ms))
	 
         (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
		   (push post-view-transform-debounced))

	 (ps:var do-resize (debounce-func core-resize debounce-resize-ms))
         (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id) (push do-resize))

	 (setq resize-callback do-resize)
	 ;; the ↺ button and the icons' own reset: the remembered pan and
	 ;; zoom forgotten, the drawing fitted and centered again
	 (setq reset-callback reset-view)
	    
         (ps:var core-initialize
                 (lambda ()

                   (let ((instance (ps:aref window varname))
                         (selector ,(format nil "#~a" (the svg-id))))
                     (if instance (core-resize)
			 ;; an empty pane draws no svg: nothing to pan or
			 ;; zoom, and svgPanZoom would throw on the missing
			 ;; element
			 (when (ps:chain document (query-selector selector))

			   (setq instance
				 (setf (ps:aref window varname)
                                       ((ps:aref window "svgPanZoom") selector svg-options)))
			   (core-resize)
			   (setup-pan-zoom-handlers instance)
			   (observe-resize resize-callback)
			   (observe-reset reset-callback))))))
	 
         (on-ready core-initialize)))))

  :functions
  (

   (set-view-transform-quietly!
    (&key user-zoom-relative user-pan-fx user-pan-fy)
    "Remember the pan and zoom the page posts; a nil component is forgotten,
so the page's reset (nils all round) clears the remembered transform."
    (if user-zoom-relative
	(the (set-slot! :user-zoom-relative user-zoom-relative))
	(the (restore-slot-default! :user-zoom-relative)))
    (if user-pan-fx
	(the (set-slot! :user-pan-fx user-pan-fx))
	(the (restore-slot-default! :user-pan-fx)))
    (if user-pan-fy
	(the (set-slot! :user-pan-fy user-pan-fy))
	(the (restore-slot-default! :user-pan-fy)))
    "synced.")))
   
		  
