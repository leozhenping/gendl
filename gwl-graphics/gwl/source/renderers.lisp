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
                 (rprp ,(format nil "~S" (the containing-viewport containing-page root-path))))


	    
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
                  (ps:chain (ps:getprop window "GWL_CLEAN") (reg-svg varname)))))))))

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
             ((:|X3D| :id (the x3dom-id)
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
                       (ps:var m (ps:chain rt (get-camera-to-world-coordinates-matrix)))
                       ;; translation is _30,_31,_32 (column-major)
                       (ps:var pos (ps:create
                                    "x" (ps:@ m "_30")
                                    "y" (ps:@ m "_31")
                                    "z" (ps:@ m "_32")))
                       ;; quaternion -> axis-angle, then negate angle (camera->viewpoint)
                       (ps:var q (ps:new (ps:@ (ps:aref window "x3dom") "fields" "Quaternion")))
                       (ps:chain q (set-value m))
                       (ps:var aa (ps:chain q (to-axis-angle)))
                       (ps:var axis (ps:aref aa 0))
                       (ps:var angle (ps:aref aa 1))
                       (setf angle (- angle))
                       ;; read active Viewpoint fov/cor (string)
                       (ps:var vp (ps:chain rt (get-active-bindable "viewpoint")))
                       (ps:var fov (ps:or (and vp (ps:chain vp (get-attribute "fieldOfView")))
                                          "0.78539816339"))
                       (ps:var cor (ps:or (and vp (ps:chain vp (get-attribute "centerOfRotation")))
                                          "0 0 0"))
                       ;; commas -> spaces for CoR
                       (setf cor (ps:chain cor (split ",") (join " ")))
                       ;; stringify
                       (ps:var pos-str (+ (ps:@ pos "x") " " (ps:@ pos "y") " " (ps:@ pos "z")))
                       (ps:var ori-str (+ (ps:@ axis "x") " " (ps:@ axis "y") " " (ps:@ axis "z") " " angle))
                       (ps:return (ps:create "position" pos-str
                                             "orientation" ori-str
                                             "fieldOfView" fov
                                             "centerOfRotation" cor)))
                     (:catch (e)
                       (ps:chain console (warn "[X3DOM] capture error:" e))
                       (ps:return null))))))

        (setf (ps:aref window fname)
              (lambda ()
                (let ((el (ps:chain document (get-element-by-id elem-id))))
                  (when (and el (ps:@ el "runtime"))
                    ;; Always start from model defaults (no restore attempt here)
                    (ps:chain (ps:@ el "runtime") (reset-view))
                    (ps:chain (ps:@ el "runtime") (fit-all))

                    ;; de-dupe dblclick
                    (let ((old (ps:aref window handler-key)))
                      (when old (ps:chain el (remove-event-listener "dblclick" old))))
                    (let ((handler
                           (lambda (e)
                             (ps:var data (capture-view el))
                             (when data
                               (ps:chain console (log "[x3dom] captured:" data))
                               (ps:var call (ps:aref window "GWL_CALL_KV"))
                               (when call
                                 (call iid rp ":sync-x3dom-viewpoint-quietly!"
                                       (array (array ":position" (ps:@ data "position"))
                                              (array ":orientation" (ps:@ data "orientation"))
                                              (array ":field-of-view" (ps:@ data "fieldOfView"))
                                              (array ":center-of-rotation" (ps:@ data "centerOfRotation")))
                                       rprp
                                       t)))))))

                      (setf (ps:aref window handler-key) handler)
                      (ps:chain el (add-event-listener "dblclick" handler)))

                    (when (ps:getprop window "GWL_CLEAN")
                      (ps:chain (ps:getprop window "GWL_CLEAN") (reg-x3d elem-id))))))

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



