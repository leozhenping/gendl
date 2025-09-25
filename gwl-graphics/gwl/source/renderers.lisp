(in-package :gwl)

(define-object viewport-renderer-base ()
  :documentation (:description
		  "Mixin + contract for renderer children.
Provides a consistent API the parent can call.")
  :input-slots
  (containing-viewport
   (containing-page (the containing-viewport containing-page))
   (debounce-ms 500) )

  :computed-slots
  (
   ;; Unmarshall data from containing viewport FLAG -- would be nice
   ;; to have a macro or define-object-macro for this pattern
   (dom-id (the containing-viewport dom-id))
   (page-width-pt (the containing-viewport page-width-pt))
   (page-length-pt (the containing-viewport page-length-pt))
   (projection-vector (the containing-viewport projection-vector))
   (background-color (the containing-viewport background-color))
   (foreground-color (the containing-viewport foreground-color))
   (view-object (the containing-viewport view-object))
   (display-list-objects (the containing-viewport display-list-objects))
   (display-list-object-roots (the containing-viewport display-list-object-roots))

   ;; Standard interface the containing-viewport will consume
   ;; to be overridden by format-specific subclasses
   (content "<!-- default empty renderer content -->")
   (js-text "")
   (resize-script "")))



(define-object viewport-renderer-svg (viewport-renderer-base)
  :computed-slots
  ((svg-pan-x nil :settable)
   (svg-pan-y nil :settable)
   (svg-zoom nil :settable)
   (use-svgpanzoom?
    (the containing-page use-svgpanzoom?)))

  :functions
  ((sync-svg-state-quietly!
    (&key pan-x pan-y zoom)
    (when pan-x (the (set-slot! :svg-pan-x pan-x)))
    (when pan-y (the (set-slot! :svg-pan-y pan-y)))
    (when zoom  (the (set-slot! :svg-zoom zoom)))
    "synced")

   (update-svg-state!
    (&key pan-x pan-y zoom)
    (when pan-x (the (set-slot! :svg-pan-x pan-x)))
    (when pan-y (the (set-slot! :svg-pan-y pan-y)))
    (when zoom  (the (set-slot! :svg-zoom zoom)))
    (list :pan-x (the svg-pan-x) :pan-y (the svg-pan-y) :zoom (the svg-zoom)))

   (reset-svg-state! ()
    (the (set-slot! :svg-pan-x nil))
    (the (set-slot! :svg-pan-y nil))
    (the (set-slot! :svg-zoom nil))
    "reset"))

  :computed-slots
  ((svg-id (string-append (the dom-id) "-svg-section"))
   (svg-varname (format nil "panZoomSVG~a" (the dom-id)))

   (svg-state-js-object
    (if (and (the svg-pan-x) (the svg-pan-y) (the svg-zoom))
        `(ps:create "pan" (ps:create "x" ,(the svg-pan-x) "y" ,(the svg-pan-y))
                    "zoom" ,(the svg-zoom))
        'null))

   (content
    (if (and (null (the display-list-objects))
             (null (the display-list-object-roots)))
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

   (js-text
    (if (not (the use-svgpanzoom?))
        ""
        (ps:ps*
         `(let* ((elem-id ,(the svg-id))
                 (varname ,(the svg-varname))
                 (selector ,(format nil "#~a" (the svg-id)))
                 (fn (ps:aref window "svgPanZoom"))
                 (server-state ,(the svg-state-js-object))
                 (debounce-ms ,(the debounce-ms))
                 (iid (ps:or (ps:aref window "gdliid") ""))
                 (rp  ,(format nil "~S" (the root-path)))
                 (rprp ,(format nil "~S" (the containing-page root-path)))

		 (cleanup-func (lambda()
				(let ((inst (ps:aref window varname)))
				  (when (and inst (ps:getprop inst "destroy"))
				    (ps:chain inst (destroy))))
				(setf (ps:aref window varname) null))))
	    
            (when (ps:chain document (get-element-by-id elem-id))
              (let ((old-inst (ps:aref window varname)))
                (when (and old-inst (ps:getprop old-inst "destroy"))
                  ((ps:getprop old-inst "destroy")))
                (setf (ps:aref window varname) null))

              (ps:var svg-el (ps:chain document (get-element-by-id elem-id)))
              (ps:var has-server-state (not (= server-state null)))
              (when svg-el (setf (ps:@ svg-el "style" "visibility") "hidden"))

              (let* ((options (ps:create
                               "zoomEnabled" t
                               "controlIconsEnabled" t
                               "preventMouseEventsDefault" false
                               "minZoom" 0.01
                               "maxZoom" 100
                               "fit" (not has-server-state)
                               "center" (not has-server-state)))
                     (instance (fn selector options)))
                (setf (ps:aref window varname) instance)
                (ps:var is-restoring has-server-state)
		
                (when has-server-state
                  (ps:var zoom-val (ps:getprop server-state "zoom"))
                  (ps:var pan-val (ps:getprop server-state "pan"))
                  (when (and zoom-val pan-val)
                    ((ps:getprop instance "zoom") zoom-val t)
                    ((ps:getprop instance "pan") pan-val)))

                (ps:var sync-timer nil)
                (ps:var safe-quiet-sync-to-server
                  (lambda ()
                    (unless is-restoring
                      (when sync-timer (ps:chain window (clear-timeout sync-timer)))
                      (setf sync-timer
                            (ps:chain window
                                      (set-timeout
                                       (lambda ()
					 (ps:try
                                          (let* ((inst (ps:aref window varname))
						 (gp (and inst (ps:getprop inst "getPan")))
						 (gz (and inst (ps:getprop inst "getZoom")))
						 (current-pan  (and gp (ps:chain gp (call inst))))
						 (current-zoom (and gz (ps:chain gz (call inst))))
						 (call (ps:aref window "GWL_CALL_KV")))
                                            (when (and call
						       current-pan current-zoom
                                                       (ps:numberp (ps:getprop current-pan "x"))
                                                       (ps:numberp (ps:getprop current-pan "y")))
                                              (call iid rp ":sync-svg-state-quietly!"
                                                    (array (array ":pan-x"
                                                                  (ps:getprop current-pan "x"))
                                                           (array ":pan-y"
                                                                  (ps:getprop current-pan "y"))
                                                           (array ":zoom" current-zoom))
                                                    rprp
                                                    t)))
                                          (:catch (e)
                                            (ps:chain console (warn "[SVG State] Error in quiet sync:" e)))))
                                       debounce-ms))))))

                (let ((onzoom (ps:getprop instance "setOnZoom"))
                      (onpan  (ps:getprop instance "setOnPan")))
                  (when onzoom (onzoom safe-quiet-sync-to-server))
                  (when onpan  (onpan  safe-quiet-sync-to-server)))

                (setf is-restoring false)
                (ps:chain window
                          (request-animation-frame
                           (lambda ()
                             (ps:chain window
                                       (request-animation-frame
                                        (lambda ()
                                          (when svg-el
                                            (setf (ps:@ svg-el "style" "visibility") ""))))))))

                (when (ps:getprop window "GWL_CLEAN")
                  ((ps:getprop (ps:getprop window "GWL_CLEAN") "regCleanup")
		   elem-id cleanup-func))))))))

   ;; Resize hook for SVG flavor; containing-viewport still decides *when* to call policy.
   (resize-script
    (ps:ps*
     `(let* ((host-id ,(the dom-id))
             (host (ps:chain document (get-element-by-id host-id)))
             (policy "aspect")
             (eps ,(the containing-viewport aspect-epsilon))
             (iid (ps:or (ps:aref window "gdliid") ""))
             (rp  ,(format nil "~S" (the containing-viewport root-path)))
             (rprp ,(format nil "~S" (the containing-page root-path)))
             (svg-varname ,(the svg-varname)))
        (when host
          (ps:var last-ratio nil)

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

          (ps:var do-resize
                  (lambda ()
                    (let ((pz (ps:aref window svg-varname)))
                      (when (and pz (ps:getprop pz "resize"))
                        ((ps:getprop pz "resize"))))
                    (ps:var bb (ps:chain host (get-bounding-client-rect)))
                    (when (ps:> (ps:@ bb "height") 0)
                      (ps:var r (/ (ps:@ bb "width") (ps:@ bb "height")))
                      (when (or (not last-ratio)
                                (ps:> (ps:abs (- r last-ratio)) eps))
                        (setf last-ratio r)
                        (ps:var call (ps:aref window "GWL_CALL_KV"))
                        (when call
                          (call iid rp ":resize-by-aspect!"
                                (array (array ":ratio" r)) rprp))))))

          (ps:var ro-ctor (ps:aref window "ResizeObserver"))
          (ps:var rc-construct
                  (ps:and (ps:aref window "Reflect")
                          (ps:@ (ps:aref window "Reflect") "construct")))
          (if (and ro-ctor rc-construct)
              (let ((observer (ps:chain (ps:aref window "Reflect")
                                        (construct ro-ctor
                                                   (array (debounce do-resize 200))))))
                (ps:chain observer (observe host)))
              (ps:chain window (add-event-listener "resize"
                                                   (debounce do-resize 200))))))))))



(define-object viewport-renderer-x3dom (viewport-renderer-base)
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
             (handler-key ,(format nil "__gwl_x3d_dblclick_~a" (the dom-id)))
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
               (ps:return null))))))
	



	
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
              (when f (f)))))))

   (resize-script
    (ps:ps*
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



