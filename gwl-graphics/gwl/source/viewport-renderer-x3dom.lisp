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
  ((debug? t)

   (x3dom-position nil :settable)
   (x3dom-orientation nil :settable)
   (x3dom-field-of-view nil :settable)
   (x3dom-center-of-rotation nil :settable)

   (has-persisted? (or (the x3dom-position) (the x3dom-orientation)
		       (the x3dom-field-of-view) (the x3dom-center-of-rotation))))


  :functions
  ((sync-x3dom-viewpoint-quietly!
    (&key position orientation field-of-view center-of-rotation)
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
  ((x3dom-id (string-append (the dom-id) "-x3dom-section"))

   (content
    (with-lhtml-string ()    
      (if (and (null (the display-list-objects))
               (null (the display-list-object-roots)))
	  (htm
           ((:div :id "empty-viewport" :class "empty-viewport")
            (:p "No graphics objects specified")))
          (htm
           ((:div :id (string-append (the x3dom-id) "-wrap") ;;:style "width:100%;height:100%;"
		  )
            ((:|X3D| :id (the x3dom-id) :|showDebug| "true" ;; enable debug for the time being..
	       :width "100%" :height "100%"
	       )
             (:|Scene|
               ;;((:|NavigationInfo| :|id| "navi" :|transitionTime| "0.0"))
               ;; Let's inject any user-imposed viewpoint here. Later,
               ;; we need to tidy this up and roll everything starting
               ;; with the :|X3D| and :|Scene| tags into the x3d
               ;; base-drawing lens (or specialize that to a
               ;; web-drawing lens, since presumably it will only ever
               ;; be used with the web-drawing subclass of
               ;; base-drawing).  For today, let us inject the
               ;; captured Viewpoint (if any) right here which ought
               ;; to work for proof-of-concept:
	       ;;
	       ;; Inject persisted viewpoint if we have any of the fields
	       #+nil
	       (let* ((pos (the x3dom-position))
		      (ori (the x3dom-orientation))
		      (fov (the x3dom-field-of-view))
		      (cor (the x3dom-center-of-rotation)))
		 (when (or pos ori fov cor)
		   (htm
		    ((:|Viewpoint|
		      :|id| "persistedVP"
		      :|bind| "true"
		      :|position| (or pos "0 0 10")
		      :|orientation| (or ori "0 0 1 0")
		      :|fieldOfView| (or fov "0.785398") ;; ~45°
		      :|centerOfRotation| (or cor "0 0 0"))))))

	       
	       (str (the x3d-lens-output)))))))))

   (x3d-lens-output  (with-output-to-string (ss)
		       (with-format (x3d ss) (write-the view-object cad-output))))



   (js-text
    (ps:ps*
     `(let* ((dom-id ,(the dom-id))
	     (x3d-id ,(the x3dom-id))
	     (iid ,(the containing-page instance-id))
	     (rp ,(format nil "~s" (the root-path)))
	     (rprp ,(format nil "~s" (the containing-page root-path)))
	     (debounce-ms ,(the debounce-ms))
	     (debounce-resize-ms ,(the debounce-resize-ms))
	     (has-persisted? ,(the has-persisted?))
	     ;; local caches mirroring server slots
	     (vp-position nil)
	     (vp-orientation nil)
	     (vp-fov nil)
	     (vp-cor nil))


	(ps:var initialize
		(lambda ()
		  (let* ((el (ps:chain document (get-element-by-id x3d-id))))
		    (when el
		      (ps:chain
		       el
		       (add-event-listener
			"x3dload"
			(lambda()
			  (let ((rt (ps:@ el runtime)))
			    (when rt
			      (unless nil ;; has-persisted?
				(ps:chain rt (reset-view))
				(ps:chain rt (fit-all)))
			      (hook-viewpoint-events rt)
			      (let ((target
				      (ps:or
				       (ps:chain el (query-selector "canvas")) el))
				    (bump (debounce (lambda ()
						      (capture-from-matrix el)) 180)))
				(ps:chain target (add-event-listener "mouseup" bump))
				(ps:chain target (add-event-listener "wheel" bump)))
			      (attach-resize-observer)
			      (install-reset-size-ui))))))))))
		    
	(if (string= (ps:@ document "readyState") "loading")
            (ps:chain document (add-event-listener "DOMContentLoaded" initialize (ps:create :once t)))
            (initialize))
		    
	
	;; ---------------- utils -----------------------

	(ps:var debounce
		(lambda (fn wait)
		  (ps:var tmr)
		  (lambda ()
                    (ps:var self this) (ps:var args arguments)
                    (ps:chain window (clear-timeout tmr))
                    (setf tmr (ps:chain window
					(set-timeout
					 (lambda () (ps:chain fn (apply self args)))
					 wait))))))

	(ps:var post-vp
		(lambda ()
		  (when (and (ps:aref window "GWL_CALL_KV") iid rp)
                    (let ((pairs (array (array ":position"       (ps:or vp-position ""))
					(array ":orientation"    (ps:or vp-orientation ""))
					(array ":field-of-view"  (ps:or vp-fov ""))
					(array ":center-of-rotation" (ps:or vp-cor "")))))
                      ((ps:aref window "GWL_CALL_KV")
                       iid rp rprp ":sync-x3dom-viewpoint-quietly!" pairs t)))))


	(ps:var post-vp-debounced (debounce post-vp 300))

	;; Fallback capture using view matrix 
	(ps:var capture-from-matrix
		(lambda (x3d-el)
		  (ps:var rt (ps:@ x3d-el runtime))
		  (when rt
                    (ps:try
                     (progn
                       (ps:var v (ps:chain rt (get-world-to-camera-coordinates-matrix)))

                       ;; upper-left 3x3 transpose -> R
                       (ps:var r00 (ps:@ v _00)) (ps:var r01 (ps:@ v _01)) (ps:var r02 (ps:@ v _02))
                       (ps:var r10 (ps:@ v _10)) (ps:var r11 (ps:@ v _11)) (ps:var r12 (ps:@ v _12))
                       (ps:var r20 (ps:@ v _20)) (ps:var r21 (ps:@ v _21)) (ps:var r22 (ps:@ v _22))
                       (ps:var tx (ps:@ v _03)) (ps:var ty (ps:@ v _13)) (ps:var tz (ps:@ v _23))

                       (ps:var rt00 r00) (ps:var rt01 r10) (ps:var rt02 r20)
                       (ps:var rt10 r01) (ps:var rt11 r11) (ps:var rt12 r21)
                       (ps:var rt20 r02) (ps:var rt21 r12) (ps:var rt22 r22)

                       ;; p = -R * t
                       (ps:var px (- (+ (* rt00 tx) (* rt01 ty) (* rt02 tz))))
                       (ps:var py (- (+ (* rt10 tx) (* rt11 ty) (* rt12 tz))))
                       (ps:var pz (- (+ (* rt20 tx) (* rt21 ty) (* rt22 tz))))

                       (ps:var rot-mat (ps:new ((ps:@ x3dom fields "SFMatrix4f")
						rt00 rt01 rt02 0
						rt10 rt11 rt12 0
						rt20 rt21 rt22 0
						0 0 0 1)))
                       (ps:var q (ps:new ((ps:@ x3dom fields "Quaternion"))))
                       (ps:chain q (set-value rot-mat))
                       (ps:var aa (ps:chain q (to-axis-angle)))
                       (ps:var axis (ps:aref aa 0))
                       (ps:var ang  (ps:aref aa 1))

                       (ps:var pos-str (+ (ps:chain px (to-fixed 6)) " "
					  (ps:chain py (to-fixed 6)) " "
					  (ps:chain pz (to-fixed 6))))
                       (ps:var ori-str (+ (ps:chain (ps:@ axis x) (to-fixed 6)) " "
					  (ps:chain (ps:@ axis y) (to-fixed 6)) " "
					  (ps:chain (ps:@ axis z) (to-fixed 6)) " "
					  (ps:chain ang (to-fixed 6))))

                       (ps:var vp (ps:chain rt (get-active-bindable "viewpoint")))
                       (ps:var fov (and vp (ps:chain vp (get-attribute "fieldOfView"))))
                       (ps:var cor (ps:or (and vp (ps:chain vp (get-attribute "centerOfRotation")))
					  "0 0 0"))

                       (setf vp-position pos-str
                             vp-orientation ori-str
                             vp-fov fov
                             vp-cor cor)
                       (post-vp-debounced))
                     (:catch (e) nil)))))



	
     ;; Preferred capture via viewpointChanged (when available)
	(ps:var
	 hook-viewpoint-events
	 (lambda (x3d-el)
	   (ps:var rt (ps:@ x3d-el runtime))
	   (when rt (ps:var vp (ps:chain rt (get-active-bindable "viewpoint")))
		 (when vp
		   (ps:var
		    handler
		    (lambda (ev)
		      ;; ev.position / ev.orientation / ev.fieldOfView often present
		      (setf vp-position    (ps:or (and ev (ps:getprop ev "position"))
						  (ps:chain vp (get-attribute "position"))))
		      (setf vp-orientation (ps:or (and ev (ps:getprop ev "orientation"))
						  (ps:chain vp (get-attribute "orientation"))))
		      (setf vp-fov         (ps:or (and ev (ps:getprop ev "fieldOfView"))
						  (ps:chain vp (get-attribute "fieldOfView"))))
		      (setf vp-cor         (ps:or (ps:chain vp (get-attribute "centerOfRotation"))
						  "0 0 0"))
		      (post-vp-debounced)))
		   ;; both forms are seen in the wild; install defensively
		   (setf (ps:@ vp onviewpointChanged) handler)
		   (when (ps:getprop vp "addEventListener")
		     (ps:chain vp (add-event-listener "viewpointChanged" handler)))))))


	;; Container reset ↺ (same behavior as SVG: restore server defaults & POST)
	(ps:var install-reset-size-ui
		(lambda ()
		  (ps:var btn-id ,(string-append (the dom-id) "-reset-size"))
		  (ps:var btn (ps:chain document (get-element-by-id btn-id)))
		  (when btn
                    (ps:chain
		     btn
		     (add-event-listener
		      "click"
		      (lambda ()
			(ps:var el (ps:chain document (get-element-by-id dom-id)))
			(when el
			  (setf (ps:@ el style width)  ,(the containing-viewport width))
			  (setf (ps:@ el style height) ,(the containing-viewport height))
			  ;; immediate POST (same endpoint as SVG)
			  (when (and (ps:aref window "GWL_CALL_KV") iid rp)
			    (ps:var pairs (array (array ":width"  (ps:@ el style width))
						 (array ":height" (ps:@ el style height))))
			    ((ps:aref window "GWL_CALL_KV")
			     iid ,(format nil "(:renderer :view-x3dom)") rprp
			     ":sync-container-size-quietly!" pairs t)))))))))


	;; Resize observer to keep X3D happy when container changes size
	(ps:var attach-resize-observer
		(lambda ()
		  (when (ps:aref window "ResizeObserver")
                    (ps:var host (ps:chain document (get-element-by-id dom-id)))
                    (when host
                      (ps:var ro
			      (ps:new
			       ((ps:@ window "ResizeObserver")
				(debounce
				 (lambda ()
                                   ;; X3DOM adjusts automatically; we simply persist container size
                                   (let ((el (ps:chain document (get-element-by-id dom-id))))
				     (when (and el (ps:aref window "GWL_CALL_KV") iid rp)
				       (ps:var pairs (array (array ":width"  (ps:@ el style width))
                                                            (array ":height" (ps:@ el style height))))
				       ((ps:aref window "GWL_CALL_KV")
                                        iid ,(format nil "(:renderer :view-x3dom)") rprp
                                        ":sync-container-size-quietly!" pairs t))))
                                 debounce-resize-ms))))
                      (ps:chain ro (observe host))))))


	

	(ps:chain window (add-event-listener "DOMContentLoaded" initialize))
	
	;;(ps:chain window (add-event-listener "DOMContentLoaded" install-reset-size-ui))
	
	)))))


