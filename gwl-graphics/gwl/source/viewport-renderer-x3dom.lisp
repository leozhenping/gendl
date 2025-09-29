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
   (x3dom-center-of-rotation nil :settable))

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
           ((:span :id (string-append (the x3dom-id) "-span"))
            ((:|X3D| :id (the x3dom-id) :|showDebug| "true" ;; enable debug for the time being.. 
               :style "background: #d3d3d3" :width "100%" :height "100%")
             (:|Scene|
               ((:|NavigationInfo| :|id| "navi" :|transitionTime| "0.0"))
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
	       #+nil
	       ((:|Viewpoint| ...))
	       (str (the x3d-lens-output)))))))))

   (x3d-lens-output  (with-output-to-string (ss)
		       (with-format (x3d ss) (write-the view-object cad-output))))

   (js-text
    (ps:ps*
     `(let* ((fname ,(format nil "x3draw~a" (the dom-id)))
             (elem-id ,(the x3dom-id))
	     (span-id ,(string-append (the x3dom-id) "-span"))
             (handler-key ,(format nil "__gwl_x3d_resize_~a" (the dom-id)))
             (iid (ps:or (ps:aref window "gdliid") ""))
             (rp  ,(format nil "~S" (the root-path)))
             (rprp ,(format nil "~S" (the containing-page root-path))))



	(ps:var capture-view
        (lambda (x3d-el)
          (ps:var rt (ps:@ x3d-el runtime))
          (when rt
            (ps:try
             (progn
               (ps:var v (ps:chain rt (get-world-to-camera-coordinates-matrix)))

               ;; TEMP DEBUG: Log matrix
               (ps:chain console (log "[x3dom] Raw world-to-cam matrix:" v))

               ;; Extract translation t from view matrix (last column: _03, _13, _23)
               (ps:var tx (ps:@ v _03))
               (ps:var ty (ps:@ v _13))
               (ps:var tz (ps:@ v _23))

               ;; Extract upper 3x3 rotation R_view from view matrix
               (ps:var r00 (ps:@ v _00))
               (ps:var r01 (ps:@ v _01))
               (ps:var r02 (ps:@ v _02))
               (ps:var r10 (ps:@ v _10))
               (ps:var r11 (ps:@ v _11))
               (ps:var r12 (ps:@ v _12))
               (ps:var r20 (ps:@ v _20))
               (ps:var r21 (ps:@ v _21))
               (ps:var r22 (ps:@ v _22))

               ;; Transpose R_view to get camera rotation R (since R_view = R^{-1}, and orthogonal: R = R_view^T)
               (ps:var rt00 r00)
               (ps:var rt01 r10)
               (ps:var rt02 r20)
               (ps:var rt10 r01)
               (ps:var rt11 r11)
               (ps:var rt12 r21)
               (ps:var rt20 r02)
               (ps:var rt21 r12)
               (ps:var rt22 r22)

               ;; Position: p = -R * t
               (ps:var pos-x (- (+ (* rt00 tx) (* rt01 ty) (* rt02 tz))))
               (ps:var pos-y (- (+ (* rt10 tx) (* rt11 ty) (* rt12 tz))))
               (ps:var pos-z (- (+ (* rt20 tx) (* rt21 ty) (* rt22 tz))))

               ;; TEMP DEBUG: Log position
               (ps:chain console (log "[x3dom] Computed position:" pos-x pos-y pos-z))

               ;; Orientation: Build clean rotation matrix (R + identity translation) for quaternion
               (ps:var rot-mat (ps:new ((ps:@ x3dom fields "SFMatrix4f")
                                        rt00 rt01 rt02 0
                                        rt10 rt11 rt12 0
                                        rt20 rt21 rt22 0
                                        0 0 0 1)))
               (ps:var q (ps:new ((ps:@ x3dom fields "Quaternion"))))
               (ps:chain q (set-value rot-mat))
               (ps:var aa (ps:chain q (to-axis-angle)))
               (ps:var axis (ps:aref aa 0))
               (ps:var angle (ps:aref aa 1))

               ;; fieldOfView + centerOfRotation from the active viewpoint DOM node
               (ps:var vp (ps:chain rt (get-active-bindable "viewpoint")))
               (ps:var fov (and vp (ps:chain vp (get-attribute "fieldOfView"))))
               (ps:var cor (ps:or (and vp (ps:chain vp (get-attribute "centerOfRotation")))
                                  "0 0 0"))

               ;; TEMP DEBUG: Log active VP for comparison
               (when vp
                 (ps:chain console (log "[x3dom] Active VP attrs:" (ps:create
                                                                    "position" (ps:chain vp (get-attribute "position"))
                                                                    "orientation" (ps:chain vp (get-attribute "orientation"))
                                                                    "fieldOfView" fov
                                                                    "centerOfRotation" cor))))

               ;; Strings for VP attrs (6-decimal precision)
               (ps:var pos-str (+ (ps:chain pos-x (to-fixed 6)) " "
                                  (ps:chain pos-y (to-fixed 6)) " "
                                  (ps:chain pos-z (to-fixed 6))))
               (ps:var ori-str (+ (ps:chain (ps:@ axis x) (to-fixed 6)) " "
                                  (ps:chain (ps:@ axis y) (to-fixed 6)) " "
                                  (ps:chain (ps:@ axis z) (to-fixed 6)) " "
                                  (ps:chain angle (to-fixed 6))))

               ;; TEMP DEBUG: Log full data
               (ps:chain console (log "[x3dom] Captured viewpoint:" (ps:create "position" pos-str
                                                                               "orientation" ori-str
                                                                               "fieldOfView" fov
                                                                               "centerOfRotation" cor)))

               (ps:return (ps:create "position" pos-str
                                     "orientation" ori-str
                                     "fieldOfView" fov
                                     "centerOfRotation" cor)))
             (:catch (e)
               (ps:chain console (warn "[X3DOM] capture error:" e))
               (ps:return nil))))))
	



	
	(defun lose-ctx-by-id (id)
          (ps:var el (ps:chain document (get-element-by-id id)))
          (when el
            (ps:var canvas (ps:chain el (query-selector "canvas")))
            (when canvas
              (ps:try
               (progn
                 (ps:var gl ((ps:getprop canvas "getContext") "webgl"))
                 (when (not gl)
                   (setf gl ((ps:getprop canvas "getContext") "experimental-webgl")))
                 (when gl
                   (ps:var ext ((ps:getprop gl "getExtension") "WEBGL_lose_context"))
                   (when (and ext (ps:getprop ext "loseContext"))
                     ((ps:getprop ext "loseContext")))))
               (:catch (e) nil)))
            ;; No removal, as per softened approach
            ))
	
	
	(ps:var cleanup-func (lambda() (lose-ctx-by-id elem-id)))
	
        (setf (ps:aref window fname)
              (lambda ()
                (let ((el (ps:chain document (get-element-by-id elem-id)))
		      (debounce-ms 500))
                  (when (and el (ps:@ el "runtime"))
                    ;; Always start from model defaults (no restore attempt here)
                    (ps:chain (ps:@ el "runtime") (reset-view))
                    (ps:chain (ps:@ el "runtime") (fit-all))

		    (ps:var canvas (ps:chain el (query-selector "canvas")))
		    (when canvas
		      (ps:var target-el canvas)
		      (ps:chain console (log "[x3dom] Using canvas for events")))
		    (when (not canvas) (ps:var target-el el))
		    
		    (ps:chain console (log (+ fname  " just ran and did reset-view and fit-all")))


		    (ps:var capture-debounce null)
                    (ps:var capture-handler
                            (lambda (e)
                              (when capture-debounce (ps:chain window (clear-timeout capture-debounce)))
                              (setf capture-debounce
                                    (ps:chain window
                                              (set-timeout
                                               (lambda ()
                                                 (ps:var data (capture-view el))
                                                 (when data
                                                   (ps:chain console (log "[x3dom] Debounced capture after interaction:" data))))
                                               debounce-ms)))))

                    ;; De-dupe and add mouseup listener (end of drag/orbit/dblclick)
                    (let ((old-up-handler (ps:aref window ,(format nil "__gwl_x3d_mouseup_~a" (the dom-id)))))
                      (when old-up-handler (ps:chain target-el (remove-event-listener "mouseup" old-up-handler))))
                    (setf (ps:aref window ,(format nil "__gwl_x3d_mouseup_~a" (the dom-id))) capture-handler)
                    (ps:chain target-el (add-event-listener "mouseup" capture-handler))

                    ;; De-dupe and add wheel listener (zoom)
                    (let ((old-wheel-handler (ps:aref window ,(format nil "__gwl_x3d_wheel_~a" (the dom-id)))))
                      (when old-wheel-handler (ps:chain target-el (remove-event-listener "wheel" old-wheel-handler))))
                    (setf (ps:aref window ,(format nil "__gwl_x3d_wheel_~a" (the dom-id))) capture-handler)
                    (ps:chain target-el (add-event-listener "wheel" capture-handler))

                    ))))


        (when (ps:getprop window "GWL_CLEAN")
          ((ps:getprop (ps:getprop window "GWL_CLEAN") "regCleanup") elem-id cleanup-func))


	(ps:chain document
                  (add-event-listener "visibilitychange"
                                      (lambda ()
                                        (when (string= (ps:@ document "visibilityState") "visible")
					  (ps:chain console
						    (log "[x3dom] Visibility changed to visible - re-initing if possible"))
                                          (ps:var el (ps:chain document (get-element-by-id elem-id)))
					  (let ((init-fun (ps:aref window fname)))
					    (when (and init-fun el)
					      (ps:chain console (log "[x3dom] Element exists - calling init-fun"))
					      (init-fun)))))
                                      (ps:create :once false)))
	

        ;; run now or on DOM ready
        (if (string= (ps:@ document "readyState") "loading")
            (ps:chain document
                      (add-event-listener "DOMContentLoaded"
                                          (ps:aref window fname)
                                          (ps:create :once t)))
            (let ((f (ps:aref window fname)))
              (when f (f)))))

     `(let* ((host-id ,(the dom-id))
             (host (ps:chain document (get-element-by-id host-id))))
        (when host
          (ps:var debounce
                  (lambda (fn wait)
                    (ps:var tmr)
                    (lambda ()
                      (ps:chain window (clear-timeout tmr))
                      (setf tmr (ps:chain window
                                          (set-timeout (lambda () (fn)) wait))))))

	  ;;
	  ;; used to be in resize-script 
	  ;;
          (ps:var do-resize
                  (lambda ()
                    (let ((fx (ps:aref window ,(format nil "x3draw~a" (the dom-id)))))
                      (when fx (fx)))))
          (ps:var ro-ctor (ps:aref window "ResizeObserver"))
          (ps:var rc-construct (ps:and (ps:aref window "Reflect")
                                       (ps:@ (ps:aref window "Reflect") "construct")))
          (if (and ro-ctor rc-construct)
              (let ((observer (ps:chain (ps:aref window "Reflect")
                                        (construct ro-ctor
                                                   (array (debounce do-resize 200))))))
                (ps:chain observer (observe host)))
              (ps:chain window (add-event-listener "resize"
                                                   (debounce do-resize 200))))))))))
