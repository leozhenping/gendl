;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(define-object viewport-renderer-x3dom (viewport-renderer-mixin)
  :computed-slots
  (;; The remembered eye is the viewport's (x3d-pose, in the model's
   ;; z-up frame, which is x3dom's own here), so a switch to X_ITE and
   ;; back keeps it; these read it in the shapes the page posts.
   (x3dom-position (let ((p (getf (the containing-viewport x3d-pose) :position)))
                     (when p (destructuring-bind (x y z) p (list :x x :y y :z z)))))
   (x3dom-orientation (let ((o (getf (the containing-viewport x3d-pose) :orientation)))
                        (when o (destructuring-bind (x y z angle) o
                                  (list :axis (list :x x :y y :z z) :angle angle)))))
   (x3dom-field-of-view (getf (the containing-viewport x3d-pose) :field-of-view))
   (x3dom-center-of-rotation (let ((c (getf (the containing-viewport x3d-pose) :center-of-rotation)))
                               (when c (destructuring-bind (x y z) c (list :x x :y y :z z)))))
   ;; the projection the pose was captured under (stamped by the sync
   ;; function): a View > Top afterwards shows Top, not the old pose
   (x3dom-view-key (getf (the containing-viewport x3d-pose) :view-key))
   (x3dom-persisted? (and (or (the x3dom-position) (the x3dom-orientation))
                          (eql (the x3dom-view-key) (the containing-viewport projection-key))
                          t))

   (x3dom-id (string-append (the dom-id) "-x3dom-section")))

  :functions
  ((sync-x3dom-viewpoint-quietly!
    (&key position orientation field-of-view center-of-rotation)
    "Remember the viewpoint the page posts, on the viewport (x3d-pose), stamped
with the projection now showing; a nil component is forgotten."
    (flet ((xyz (plist) (when plist (destructuring-bind (&key x y z &allow-other-keys) plist
                                      (when (and (numberp x) (numberp y) (numberp z)) (list x y z))))))
      (let ((kept (the containing-viewport x3d-pose)))
        (the containing-viewport
             (set-slot! :x3d-pose
                        (list :position (xyz position)
                              :orientation (when orientation
                                             (destructuring-bind (&key axis angle &allow-other-keys) orientation
                                               (let ((axis (xyz axis))) (when (and axis (numberp angle)) (append axis (list angle))))))
                              ;; the page does not capture these yet: what another
                              ;; renderer (X_ITE) remembered of them is kept
                              :center-of-rotation (or (xyz center-of-rotation) (getf kept :center-of-rotation))
                              :field-of-view (if (numberp field-of-view) field-of-view (getf kept :field-of-view))
                              :view-key (the containing-viewport projection-key))))))

    ;;
    ;; FLAG - the page captures position and orientation only; FoV and
    ;; CoR are accepted here for the day it does.
    ;;
    "synced.")

   (reset-x3dom-viewpoint! ()
    (the containing-viewport (set-slot! :x3d-pose nil))
    "reset"))

  :computed-slots
  (
   (content
    (with-lhtml-string ()
      (if (and (null (the display-list-objects))
               (null (the display-list-object-roots)))
          (htm
           ((:div :id "empty-viewport" :class "empty-viewport")
            (:p "No graphics objects specified")))
          (htm
           ((:|x3d| :id (the x3dom-id) :|showDebug| "true"
              ;;:class "w-full h-full"
	      :width "100%" :height "100%"
	      )
            (:|Scene|
              (let* ((pos (let ((pos (the x3dom-position)))
			    (when pos
			      (destructuring-bind (&key x y z) pos
				(format nil "~a ~a ~a" x y z)))))

		     (ori (let ((ori (the x3dom-orientation)))
			    (when ori
			      (destructuring-bind (&key axis angle) ori
				  (destructuring-bind (&key x y z) axis
				    (format nil "~a ~a ~a ~a"
					    x y z angle)))))))

	
                (when (the x3dom-persisted?)
		  
                  (htm
                   ((:|Viewpoint|
                     :|id| "persistedVP"
                     :|bind| "true"
                     :|position| pos
                     :|orientation| ori
                     ;;:|fieldOfView| (or fov "0.785398")
                     ;;:|centerOfRotation| (or cor "0 0 0")
		     )))))
              (str (the x3d-lens-output))))))))

   (x3d-lens-output (with-output-to-string (ss)
                      (with-format (x3d ss) (write-the view-object cad-output))))


   (renderer-specific-ps
    `(let* ((x3dom-id ,(the x3dom-id))
	    
            (vp-position nil)
	    (vp-orientation nil)
            (vp-fov nil)
            (vp-cor nil)
	    (check-tmr nil)
	    (renderer-specific-cleanup
	      (lambda ()
		(let* ((el (ps:chain document (get-element-by-id x3dom-id)))
		       (myscene (when el (aref (ps:chain el (get-elements-by-tag-name "Scene")) 0)))
		       (handler (when myscene (ps:@ myscene gdl-viewpoint-handler))))
		  (when handler
		    (ps:chain myscene (remove-event-listener "viewpointChanged" handler))
		    (setf (ps:@ myscene gdl-viewpoint-handler) nil))
		  (when check-tmr
		    (ps:chain window (clear-timeout check-tmr)))
		  ;; THE OLD CONTEXT GOES (2026-10-01, gendl #5).  Every
		  ;; render brings a new <x3d>, so a new canvas and WebGL
		  ;; context; x3dom shuts the old scene down once the
		  ;; element leaves the page, but leaves its context to the
		  ;; collector, and Chrome drops the oldest past sixteen
		  ;; ("Too many active WebGL contexts").  Lose it here, at
		  ;; once.  The canvas is not kept as X_ITE's is: x3dom
		  ;; watches the whole document and shuts down any <x3d>
		  ;; that leaves it, even for a moment, so one could not be
		  ;; parked across gdlAjax's replacement of the section.
		  ;; Lost on the next turn, not now: x3dom's own shutdown
		  ;; runs from its observer once the element is gone, and
		  ;; throws if it finds the context already lost.
		  (let ((cv (when el (ps:chain el (query-selector "canvas")))))
		    (when cv
		      (ps:try
		       (let* ((gl (or (ps:chain cv (get-context "webgl2"))
				      (ps:chain cv (get-context "webgl"))
				      (ps:chain cv (get-context "experimental-webgl"))))
			      (ext (when gl (ps:chain gl (get-extension "WEBGL_lose_context")))))
			 (when ext
			   (ps:chain window
				     (set-timeout (lambda ()
						    (ps:try (ps:chain ext (lose-context))
							    (:catch (e) nil)))
						  0))))
		       (:catch (e) nil))))
		  ;; THE ELEMENT GOES TOO (2026-10-02).  A section patched
		  ;; by a Datastar stream is MORPHED, not replaced as
		  ;; gdlAjax replaces it: the <x3d> kept its id, so the
		  ;; morph kept the element and stripped the canvas x3dom
		  ;; had made inside it (the server never sent one), and
		  ;; x3dom, seeing its element still in the page, neither
		  ;; shut it down nor made it again -- a blank pane.  Taken
		  ;; out here, before the patch, the morph puts in a new
		  ;; one, x3dom's observer shuts the old scene down (before
		  ;; the context is lost, on the next turn), and
		  ;; initialize's reload makes the new.  Under gdlAjax the
		  ;; section's innerHTML goes anyway.
		  (when el (ps:chain el (remove)))))))

       ((ps:@ GDL register-cleanup) dom-id (lambda()
					     (cleanup-viewport renderer-specific-cleanup)))

       ;; x3dom asks whether WebGL 2 is to be had for every new <x3d>,
       ;; by making a context on a canvas of its own and dropping it,
       ;; which leaves one more context per render for the collector
       ;; (gendl #5).  Asked once per page here, and that context lost
       ;; at once.  Run when x3dom is there, which on a page that did
       ;; not load it in its head is after the first shaded pane asks.
       (ps:var tame-webgl2-probe
	       (lambda ()
		 (let ((utils (and (ps:@ window x3dom) (ps:getprop (ps:@ window x3dom) "Utils"))))
		   (when (and utils (ps:getprop utils "isWebGL2Enabled")
			      (not (ps:getprop (ps:getprop utils "isWebGL2Enabled") "gwlAskedOnce")))
		     (let* ((known nil)
			    (ask (lambda ()
				   (when (eql known nil)
				     (let* ((c (ps:chain document (create-element "canvas")))
					    (gl (ps:chain c (get-context "webgl2"))))
				       (setq known (if gl t ps:false))
				       (when gl
					 (let ((ext (ps:chain gl (get-extension "WEBGL_lose_context"))))
					   (when ext (ps:chain ext (lose-context)))))))
				   known)))
		       (setf (ps:getprop ask "gwlAskedOnce") t)
		       (setf (ps:getprop utils "isWebGL2Enabled") ask))))))

       (ps:var
	post-vp
        (lambda ()
	  (let ((args (ps:create
		       "position"           vp-position
		       "orientation"        vp-orientation
		       "field-of-view"      vp-fov
		       "center-of-rotation" vp-cor)))
	    ((ps:aref window "GWL_CALL_KV")
	     iid rp rprp ":sync-x3dom-viewpoint-quietly!" args t))))


       (ps:var post-vp-debounced (debounce-func post-vp 300))
       

       (ps:var hook-viewpoint-events
	       (lambda (x3d-el)

		 (let ((rt (ps:@ x3d-el runtime)))
                   (when rt
                     (let ((myscene (aref (ps:chain
					   x3d-el (get-elements-by-tag-name "Scene"))
					  0))
			   (handler (lambda (event)
				      (let ((position (ps:@ event position)))
					(when position
					  (setq vp-position
						(ps:create x (ps:@ position x)
							   y (ps:@ position y)
							   z (ps:@ position z)))))
				      (let ((orientation (ps:@ event orientation)))
					
					(when orientation
					  (setq vp-orientation
						(let ((axis (ps:aref orientation 0))
						      (angle (ps:aref orientation 1)))
						  (ps:create
						   axis
						   (ps:create x (ps:@ axis x)
							      y (ps:@ axis y)
							      z (ps:@ axis z))
						   angle angle)))))
				      ;; TODO: also capture field-of-view and
				      ;; center-of-rotation
				      (post-vp-debounced))))
		       (let ((existing (ps:@ myscene gdl-viewpoint-handler)))
			 (when existing
			   (ps:chain myscene (remove-event-listener
					      "viewpointChanged" existing))))
		       (ps:chain myscene (add-event-listener "viewpointChanged" handler))
		       (setf (ps:@ myscene gdl-viewpoint-handler) handler))))))
       
       ;; the ↺ button: forget the remembered viewpoint on the server,
       ;; NOT quietly, so the pane re-renders on the projection's eye
       ;; and fits the scene as it does when nothing is remembered
       (setq reset-callback
	     (lambda ()
	       ((ps:aref window "GWL_CALL_KV")
		iid rp rprp ":reset-x3dom-viewpoint!" (ps:create) ps:false)))

       (ps:var initialize
	       (lambda ()
                 (let ((el (ps:chain document (get-element-by-id x3dom-id))))
                   (when el

		     (tame-webgl2-probe)
		     (ps:chain x3dom (reload))
		     
                     (ps:defun check-runtime ()
		       (let ((rt (ps:@ el runtime)))

                         (if rt

			     (progn

			       (unless ,(the x3dom-persisted?)
				 (ps:chain rt (reset-view))
				 (ps:chain rt (fit-all))
				 )

			       ;; Always hook viewpoint events regardless of saved state
			       (hook-viewpoint-events el))
			     
                             (progn
			       (setq check-tmr
                                     (ps:chain window (set-timeout check-runtime 100)))
			       (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
                                         (push check-tmr))))))
                     (check-runtime)))
		 (observe-resize resize-callback)
		 (observe-reset reset-callback)

		 ))

       ;; x3dom from the page's head, or loaded now: a page that leaves
       ;; it out (use-x3dom? nil) pays for it only when a pane turns
       ;; shaded, and once
       (ps:var start
	       (lambda ()
		 (if (ps:@ window x3dom)
		     (initialize)
		     (ps:chain -promise
			       (all (array ((ps:@ GDL require-style) ,(x3dom-css-url (the local-assets?)))
					   ((ps:@ GDL require-script) ,(x3dom-script-url (the local-assets?)))))
			       (then (lambda () (initialize)))
			       (catch (lambda (e) (ps:chain console (error e))))))))

       (on-ready start)

       (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
		 (push post-vp-debounced))

       ))))
   






