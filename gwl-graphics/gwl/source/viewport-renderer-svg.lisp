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
			      "visibility: hidden; background-color: ~a; foreground-color: ~a"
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
	 (ps:var svg-options
                 (ps:create
                  zoom-enabled t
                  control-icons-enabled ,(if (the containing-viewport svgpanzoom-control-icons?) t 'ps:false)
                  prevent-mouse-events-default nil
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
                 (lambda ()
                   (let ((instance (ps:aref window varname)))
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
                           (ps:chain instance (pan target-pan))))))))

         (ps:var core-resize
                 (lambda ()
                   (mark-resize-begin)
                   (let ((instance (ps:aref window varname)))

		     (when instance
		       (request-animation-frame
			(lambda()
			  (ps:chain instance (resize))
			  (ps:chain instance (fit))
			  (ps:chain instance (center))
			  (let ((sizes (ps:chain instance (get-sizes))))
			    (setq programmatic-zoom-real-zoom (ps:getprop sizes "realZoom")))
			  (apply-user-transforms)
			  (mark-resize-end)))))))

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
	 (setq reset-callback core-resize)
	    
         (ps:var core-initialize
                 (lambda ()

                   (let ((instance (ps:aref window varname))
                         (selector ,(format nil "#~a" (the svg-id))))
                     (if instance (core-resize)
			 (progn
			   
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
   
		  
