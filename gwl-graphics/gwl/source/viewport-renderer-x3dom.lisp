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

    (print-variables position orientation field-of-view center-of-rotation)

    
    (flet ((spaces (s)
             (and s (cl-ppcre:regex-replace-all "," s " "))))
      (when position           (the (set-slot! :x3dom-position position)))
      (when orientation        (the (set-slot! :x3dom-orientation orientation)))
      (when field-of-view      (the (set-slot! :x3dom-field-of-view field-of-view)))
      (when center-of-rotation (the (set-slot! :x3dom-center-of-rotation
                                               (spaces center-of-rotation)))))
    "synced")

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
              (let* ((pos (the x3dom-position))
                     (ori (the x3dom-orientation))
                     (fov (the x3dom-field-of-view))
                     (cor (the x3dom-center-of-rotation)))
                (when (or pos ori fov cor)

		  (print-variables pos ori)
		  
                  (htm
                   ((:|Viewpoint|
                     :|id| "persistedVP"
                     :|bind| "true"
                     :|position| (or pos "0 0 10")
                     :|orientation| (or ori "0 0 1 0")
                     ;;:|fieldOfView| (or fov "0.785398")
                     ;;:|centerOfRotation| (or cor "0 0 0")

		     )))))
              (str (the x3d-lens-output))))))))

   (x3d-lens-output (with-output-to-string (ss)
                      (with-format (x3d ss) (write-the view-object cad-output))))


   (renderer-specific-ps
    
    `(let* ((x3dom-id ,(the x3dom-id))
            (vp-position ,(the x3dom-position))
            (vp-orientation ,(the x3dom-orientation))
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



       (ps:var post-vp
               (lambda ()


		 ,(when (the debug?)
			`(ps:chain console (log "At 1 in post-vp, pairs, vp-pos: " vp-position " vp-orient: " vp-orientation)))
		 
                 (when (and (ps:aref window "GWL_CALL_KV")
			    iid
			    rp)
                   (let ((pairs (array (array ":position" (ps:or vp-position ""))
                                       (array ":orientation" (ps:or vp-orientation ""))
                                       (array ":field-of-view" (ps:or vp-fov ""))
                                       (array ":center-of-rotation" (ps:or vp-cor "")))))
                     ((ps:aref window "GWL_CALL_KV")
                      iid rp rprp ":sync-x3dom-viewpoint-quietly!" pairs t)


		     ,(when (the debug?)
			`(ps:chain console (log "At 2 in post-vp, pairs: " pairs)))
		     

		     ))))


       (ps:var post-vp-debounced (debounce-func post-vp 300))
       

       (ps:var hook-viewpoint-events
               (lambda (x3d-el)

		 (let ((rt (ps:@ x3d-el runtime)))
                   (when rt
                     (let ((vp (ps:chain rt (get-active-bindable "viewpoint")))
			   (myscene (aref (ps:chain  x3d-el  (get-elements-by-tag-name "Scene"))
					  0))
			   (handler (lambda
					(event)
				      (setq vp-position (ps:@ event position))
				      (setq vp-orientation (ps:@ event orientation))
				      
				      ;; FLAG -- also do FoV and CoR
				      (post-vp-debounced)

				      ,(when (the debug?)
					 `(ps:chain console (log "At 1 in viewport handler: " vp-position)))
				      ,(when (the debug?)
					 `(ps:chain console (log "At 2 in viewport handler: " vp-orientation)))
				      )))

		       (let ((existing (ps:@ myscene gdl-viewpoint-handler)))
			 (when existing
			   (ps:chain myscene (remove-event-listener "viewpointChanged" handler))))
		       
		       (ps:chain myscene (add-event-listener "viewpointChanged" handler))
		       
		       (setf (ps:@ myscene gdl-viewpoint-handler) handler))))))
       
       (ps:var initialize
               (lambda ()
                 (let ((el (ps:chain document (get-element-by-id x3dom-id))))
                   (when el

		     ,(when (the debug?)
			`(ps:chain console (log "At 1 in x3dom initialize")))
		     
		     (ps:chain x3dom (reload))
		     
                     (ps:defun check-runtime ()
                       (let ((rt (ps:@ el runtime)))

                         (if rt

			     (progn
			       ,(when (the debug?)
				  `(ps:chain console (log "At 1.5 in x3dom initialize: "
							  vp-orientation vp-position)))

                               (unless (ps:or vp-orientation vp-position)


				 ,(when (the debug?)
				    `(ps:chain console (log "At 2 in x3dom initialize: "
							    vp-orientation vp-position)))
			       
				 ;; FLAG -- hide the view upstream from here
				 (ps:chain rt (reset-view))
				 (ps:chain rt (fit-all))
				 ;; FLAG -- reveal view now
				 (hook-viewpoint-events el)
				 ))
			     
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
   






