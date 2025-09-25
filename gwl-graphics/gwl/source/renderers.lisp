(in-package :gwl)

(define-object viewport-renderer-base ()
  :documentation (:description
		  "Mixin + contract for renderer children.
Provides a consistent API the parent can call.")
  :input-slots
  (;; Parent context
   (containing-viewport (the parent))
   (dom-id (the containing-viewport dom-id))

   ;; Dimensions/colors/projection coming from containing-viewport
   (page-width-pt (the containing-viewport page-width-pt))
   (page-length-pt (the containing-viewport page-length-pt))
   (projection-vector (the containing-viewport projection-vector))
   (background-color (the containing-viewport background-color))
   (foreground-color (the containing-viewport foreground-color))

   ;; Drawing payload from containing-viewport
   (view-object (the containing-viewport view-object))
   (display-list-objects (the containing-viewport display-list-objects))
   (display-list-object-roots (the containing-viewport display-list-object-roots)))

  ;; Standard interface the containing-viewport will consume
  :computed-slots
  ((content "<!-- default empty renderer content -->")
   (js-text "")
   (resize-script "")

   (force-validation-for nil)
   ))




(define-object viewport-renderer-svg (viewport-renderer-base)
  :input-slots
  (;; server-side state + behavior knobs (were in containing-viewport before)
   (svg-pan-x nil :settable)
   (svg-pan-y nil :settable)
   (svg-zoom nil :settable)
   (svg-state-sync-debounce-ms 500)
   (use-svgpanzoom?
    (defaulting (the containing-viewport containing-page use-svgpanzoom?))))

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
                 (debounce-ms ,(the svg-state-sync-debounce-ms))
                 (iid (ps:or (ps:aref window "gdliid") ""))
                 (rp  ,(format nil "~S" (the root-path)))
                 (rprp ,(format nil "~S" (the containing-viewport containing-page root-path)))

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
             (rprp ,(format nil "~S" (the containing-viewport containing-page root-path)))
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
  :input-slots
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
    (if (and (null (the display-list-objects))
             (null (the display-list-object-roots)))
        (with-lhtml-string ()
          ((:div :id "empty-viewport" :class "empty-viewport")
           (:p "No graphics objects specified")))
        (with-error-handling ()
          (with-lhtml-string ()
            ((:span :id (string-append (the x3dom-id) "-span"))
             ((:|X3D| :id (the x3dom-id) :|showDebug| "true"
                      :style "background: #d3d3d3" :width "100%" :height "100%")
              (:|Scene|
               ((:|NavigationInfo| :|id| "navi" :|transitionTime| "0.0"))
               ;; NOTE: no saved Viewpoint injected here (we're just studying posts)
               (str (with-output-to-string (ss)
                      (with-format (x3d ss) (write-the view-object cad-output)))))))))))

   (js-text
    (ps:ps*
     `(let* ((fname ,(format nil "x3draw~a" (the dom-id)))
             (elem-id ,(the x3dom-id))
	     (span-id ,(string-append (the x3dom-id) "-span"))
             (handler-key ,(format nil "__gwl_x3d_dblclick_~a" (the dom-id)))
             (iid (ps:or (ps:aref window "gdliid") ""))
             (rp  ,(format nil "~S" (the root-path)))
             (rprp ,(format nil "~S" (the containing-viewport containing-page root-path))))


	        ;; Capture current camera pose -> viewpoint attrs (no restore on reload)
        (ps:var capture-view
                (lambda (x3d-el)
                  (ps:var rt (and x3d-el (ps:@ x3d-el "runtime")))
                  (when rt
                    (ps:try
                     (progn
                       (ps:var cam-to-world (ps:chain rt (get-camera-to-world-coordinates-matrix)))

                       ;; TEMP DEBUG: Log matrix
                       (ps:chain console (log "[x3dom] Raw cam-to-world matrix:" cam-to-world))

                       ;; Relative offset from matrix translation (row-major last column) - navigation delta in VP local space
                       (ps:var offset (ps:create
                                       "x" (ps:@ cam-to-world "_03")
                                       "y" (ps:@ cam-to-world "_13")
                                       "z" (ps:@ cam-to-world "_23")))

                       ;; TEMP DEBUG: Log offset
                       (ps:chain console (log "[x3dom] Relative offset from matrix:" offset))

                       ;; Base from active Viewpoint (world base pos and ori)
                       (ps:var vp (ps:chain rt (get-active-bindable "viewpoint")))
                       (ps:var vp-pos-str (ps:or (and vp (ps:chain vp (get-attribute "position"))) "0 0 0"))
                       (ps:var vp-pos-parts (ps:chain vp-pos-str (split " ")))
                       (ps:var vp-pos (ps:create
                                       "x" (parse-float (ps:aref vp-pos-parts 0))
                                       "y" (parse-float (ps:aref vp-pos-parts 1))
                                       "z" (parse-float (ps:aref vp-pos-parts 2))))
                       (ps:var vp-ori-str (ps:or (and vp (ps:chain vp (get-attribute "orientation"))) "0 0 1 0"))
                       (ps:var vp-ori-parts (ps:chain vp-ori-str (split " ")))
                       (ps:var vp-axis (ps:create
                                        "x" (parse-float (ps:aref vp-ori-parts 0))
                                        "y" (parse-float (ps:aref vp-ori-parts 1))
                                        "z" (parse-float (ps:aref vp-ori-parts 2))))
                       (ps:var vp-angle (parse-float (ps:aref vp-ori-parts 3)))

                       ;; TEMP DEBUG: Log base
                       (ps:chain console (log "[x3dom] Base Viewpoint position:" vp-pos " ori:" vp-ori-str))

                       ;; Compose: rotate offset by VP ori quaternion, then add to VP pos for full world pos
                       (ps:var q-vp (ps:new (ps:@ (ps:aref window "x3dom") "fields" "Quaternion") vp-axis vp-angle))
                       (ps:chain q-vp (normalize))
                       (ps:var qv (ps:new (ps:@ (ps:aref window "x3dom") "fields" "Quaternion")
                                          (ps:@ offset "x") (ps:@ offset "y") (ps:@ offset "z") 0))
                       (ps:var qinv (ps:chain q-vp (copy) (conjugate)))
                       (ps:var qv-rot (ps:chain q-vp (mult qv) (mult qinv)))
                       (ps:var rotated-offset (ps:create
                                               "x" (ps:@ qv-rot "x")
                                               "y" (ps:@ qv-rot "y")
                                               "z" (ps:@ qv-rot "z")))

                       ;; Full absolute pos = base + rotated offset
                       (ps:var pos (ps:create
                                    "x" (+ (ps:@ vp-pos "x") (ps:@ rotated-offset "x"))
                                    "y" (+ (ps:@ vp-pos "y") (ps:@ rotated-offset "y"))
                                    "z" (+ (ps:@ vp-pos "z") (ps:@ rotated-offset "z"))))

                       ;; TEMP DEBUG: Log full pos
                       (ps:chain console (log "[x3dom] Full absolute position:" pos))

                       ;; Full orientation: VP q * relative q
                       (ps:var q-rel (ps:new (ps:@ (ps:aref window "x3dom") "fields" "Quaternion")))
                       (ps:chain q-rel (set-value cam-to-world))
                       (ps:var full-q (ps:chain q-vp (mult q-rel)))
                       (ps:var full-aa (ps:chain full-q (to-axis-angle)))
                       (ps:var full-axis (ps:aref full-aa 0))
                       (ps:var full-angle (ps:aref full-aa 1))
                       (setf full-angle (- full-angle))	;; Negate if needed for inverse (test restore)

                       ;; FOV from projection, fallback to VP
                       (ps:var proj (ps:chain rt projectionMatrix))
                       (ps:var p11 (ps:@ proj "_11"))
                       (ps:var half-fov-y (when p11 (ps:chain Math (atan (/ 1 p11)))))
                       (ps:var fov-rad (when half-fov-y (ps:* 2 half-fov-y)))
                       (ps:var fov-deg (when fov-rad (* (/ fov-rad Math.PI) 180)))
                       (ps:var fov-str (ps:chain fov-deg (to-fixed 6)))
                       (when (or (isnan fov-deg) (not p11))
                         (setf fov-str (ps:or (and vp (ps:chain vp (get-attribute "fieldOfView")))
                                              "0.7853981633974483")))
                       (ps:var fov fov-str)

                       ;; TEMP DEBUG: Log proj
                       (ps:chain console (log "[x3dom] Projection _11:" p11 " -> FOV:" fov))

                       ;; CoR from VP
                       (ps:var cor (ps:or (and vp (ps:chain vp (get-attribute "centerOfRotation")))
                                          "0 0 0"))
                       (setf cor (ps:chain cor (split ",") (join " ")))

                       ;; Strings
                       (ps:var pos-str (+ (ps:chain (ps:@ pos "x") (to-fixed 6)) " "
                                          (ps:chain (ps:@ pos "y") (to-fixed 6)) " "
                                          (ps:chain (ps:@ pos "z") (to-fixed 6))))
                       (ps:var ori-str (+ (ps:chain (ps:@ full-axis "x") (to-fixed 6)) " "
                                          (ps:chain (ps:@ full-axis "y") (to-fixed 6)) " "
                                          (ps:chain (ps:@ full-axis "z") (to-fixed 6)) " "
                                          (ps:chain full-angle (to-fixed 6))))

                       ;; TEMP DEBUG: Log full data
                       (ps:chain console (log "[x3dom] Captured viewpoint:" (ps:create "position" pos-str "orientation" ori-str "fieldOfView" fov "centerOfRotation" cor)))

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



