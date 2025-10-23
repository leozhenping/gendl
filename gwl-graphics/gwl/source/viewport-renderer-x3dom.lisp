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

(define-object viewport-renderer-x3dom (viewport-renderer-mixin)
  :computed-slots
  ((x3dom-position nil :settable)
   (x3dom-orientation nil :settable)
   (x3dom-field-of-view nil :settable)
   (x3dom-center-of-rotation nil :settable)

   (x3dom-id (string-append (the dom-id) "-x3dom-section")))

  :functions
  ((sync-x3dom-viewpoint-quietly!
    (&key position orientation field-of-view center-of-rotation)
    "Decode JSON payload for X3DOM viewpoint sync."

    (print-variables position orientation field-of-view center-of-rotation)

    (if position
	(the (set-slot! :x3dom-position  position))
	(the (restore-slot-default! :x3dom-position)))

    (if orientation
	(the (set-slot! :x3dom-orientation orientation))
	(the (restore-slot-default! :x3dom-orientation)))

    (if field-of-view
	(the (set-slot! :x3dom-field-of-view field-of-view))
	(the (restore-slot-default! :x3dom-field-of-view)))

    (if center-of-rotation
	(the (set-slot! :x3dom-center-of-rotation center-of-rotation))
	(the (restore-slot-default! :x3dom-center-of-rotation)))

    
    ;;
    ;; FLAG - also do FoV and CoR
    ;;
    "synced.")

   (reset-x3dom-viewpoint! ()
    (the (set-slot! :x3dom-position nil))
    (the (set-slot! :x3dom-orientation nil))
    (the (set-slot! :x3dom-field-of-view nil))
    (the (set-slot! :x3dom-center-of-rotation nil))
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
					    x y z angle))))))
                     (fov (the x3dom-field-of-view))
                     (cor (the x3dom-center-of-rotation)))

	
                (when (or pos ori fov cor)

		  (print-variables pos ori)
		  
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
		       (rt (when el (ps:@ el runtime))))
		  (when rt
		    (let* ((vp (ps:chain el runtime (get-active-bindable "viewpoint")))
			   (handler (ps:@ vp gdl-viewpoint-handler)))
		      (when handler
			(setf (ps:@ vp onviewpoint-changed) nil)
			(when (ps:getprop vp "removeEventListener")
			  (ps:chain vp (remove-event-listener viewpoint-changed handler)))
			(setf (ps:@ vp gdl-viewpoint-handler) nil)))
		    (let* ((target (ps:or (ps:chain el (query-selector "canvas")) el))
			   (handler (ps:@ target gdl-interaction-handler)))
		      (when handler
			(ps:chain target (remove-event-listener "mouseup" handler))
			(ps:chain target (remove-event-listener "wheel" handler))
			(setf (ps:@ target gdl-interaction-handler) nil))))
		  (when check-tmr
		    (ps:chain window (clear-timeout check-tmr)))))))

       ((ps:@ GDL register-cleanup) dom-id (lambda()
					     (cleanup-viewport renderer-specific-cleanup)))

       (ps:var
	post-vp
        (lambda ()
	  (let ((args (ps:create
		       "position"           vp-position
		       "orientation"        vp-orientation
		       "field-of-view"      vp-fov
		       "center-of-rotation" vp-cor)))
	    (ps:chain console (log "[X3DOM] posting Lisp plist args:" args))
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
       
       (ps:var initialize
	       (lambda ()
                 (let ((el (ps:chain document (get-element-by-id x3dom-id))))
                   (when el

		     (ps:chain x3dom (reload))
		     
                     (ps:defun check-runtime ()
		       (let ((rt (ps:@ el runtime)))

                         (if rt

			     (progn

			       (unless (ps:or ,(not (null (the x3dom-orientation)))
					      ,(not (null (the x3dom-position))))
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

       (on-ready initialize)

       (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
		 (push post-vp-debounced))

       ))))
   






