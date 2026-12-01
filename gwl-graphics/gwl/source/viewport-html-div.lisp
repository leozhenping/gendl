;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(define-object viewport-html-div (base-html-div)
  :input-slots
  ((containing-page (the parent))
   (display-list-objects nil)
   (display-list-object-roots nil)
   (width "100%")
   (height "100%")
   (html-width (the width) :settable)
   (html-height (the height) :settable)
   (page-width-pt (* 8.5 72) :settable)
   (page-length-pt (* 11 72) :settable)
   (display-controls-hash nil)
   (image-format-default :svg)
   (vector-graphics-onclick? nil)
   (projection-key :trimetric)
   (projection-vector (getf *standard-views* (the projection-key)))
   (zoom-factor-renderer 1)
   ("Boolean. Whether the svg renderer shows svg-pan-zoom's own control icons
(zoom in, reset, zoom out) at the pane's lower right; the ↺ button stands to
their left then.  Defaults to t."
    svgpanzoom-control-icons? t)
   (background-color
    (lookup-color (getf *colors-default* :background) :format :decimal))
   (foreground-color
    (lookup-color (getf *colors-default* :foreground) :format :decimal))
   (image-format (the image-format-default) :settable)

   ("Plist or nil. The eye the user has navigated to in a 3D renderer, kept
here and not on the renderer child, whose type follows image-format: a
switch between x3dom and X_ITE makes a new child and keeps this.  In the
z-up model frame: :position (x y z), :orientation (x y z angle),
:center-of-rotation (x y z), :field-of-view (radians), each nil when not
known, and :view-key, the projection it was taken under (it is not shown
under another).  Each 3D renderer reads it in its own frame and posts to it
from its page.  Nil: no remembered eye."
    x3d-pose nil :settable)

   ("Keyword, :draw, :remove or :dashed. Hidden-line treatment for the vector
renderers (svg): :draw is the plain wireframe, :remove shows only the visible
edges, :dashed adds the hidden ones dashed.  Handed to the view-object; see
base-view.  Defaults to :draw."
    hidden-lines :draw :settable)

   (debounce-ms 500) ;; maybe tune this per-viewport based on some
		     ;; criteria

   ("String of HTML or nil. Rendered inside the viewport div ahead of the
renderer's content -- a pane label, a small toolbar.  Position it yourself
(the div is relative-positioned and the renderer fills it). Defaults to nil."
    header-html nil)

   ("String of HTML or nil. Rendered in place of the renderer when there is
nothing to display (no display-list-objects and no display-list-object-roots).
Defaults to nil, which leaves the renderer's own empty-viewport notice."
    empty-message-html nil)

   ("Keyword, :vr or :ar. For the X_ITE renderer: the WebXR session the pane's
headset button starts. :vr (the default) seats the viewer in the scene with the
model on a table ahead; :ar asks for a passthrough session and stands the model
on the floor of the room the viewer is in."
    xr-session-mode :vr)

   (js-to-eval (the renderer js-to-eval))

   ;;(js-to-eval :parse)
   
   )

  :computed-slots
  (

   (div-class "absolute inset-0 overflow-hidden z-0")


   (inner-html
    (with-lhtml-string ()
      ;; MacOS-style dropdown menu system
      #+nil
      (:nav :id "menu" :class "hoverable"
            (:ul
                 (:li
                      (:a :href "#"
                          "File")
                      (:ul
                           (:li (:a :href "#" "New"))
                           (:li (:a :href "#" "Open"))
                           (:li (:a :href "#" "Save"))))
                 (:li
                      (:ul
                           (:li (:a :href "#" "Graphics Format"))
                           (:li (:hr))
                           (:li (:a :href "#" "Trimetric"))
                           (:li (:a :href "#" "Top"))
                           (:li (:a :href "#" "Front"))
                           (:li (:a :href "#" "Left"))))
                 (:li
                      (:a :href "#"
                          "Mode")
                      (:ul
                           (:li (:a :href "#" "Inspect"))
                           (:li (:a :href "#" "Add Leaves"))
                           (:li (:a :href "#" "Set Self"))))))
      (when (the header-html) (str (the header-html)))
      (if (and (the no-graphics?) (the empty-message-html))
          (str (the empty-message-html))
          (htm
           (str (the renderer content))
           ;;
           ;; Each renderer needs ot attach its click handlers to this if
           ;; desired (svg does it now):
           ;;
           ;; The ↺ button resets the pane: its size, and the renderer's
           ;; view (viewport-renderer-mixin wires it).  It stands clear of
           ;; the svg-pan-zoom icons when those are shown.
           (:button
            :id (format nil "~a-reset-size" (the dom-id))
            :type "button"
            :aria-label "Reset view"
            :title "Reset view: the pane's size, and its pan, zoom and camera, back to the defaults"
            :class "absolute bottom-2 right-1 z-10 rounded-md border border-gray-300 bg-white/80
            px-2 py-1 text-xs leading-none shadow hover:bg-white backdrop-blur
            pointer-events-auto select-none"
            :style (when (and (eql (the image-format) :svg) (the svgpanzoom-control-icons?))
                     "right: 4.75rem")
            "↺")

           (:script (str (the renderer js-text)))))))

   (no-graphics? (and (null (the display-list-objects))
                      (null (the display-list-object-roots)))))

  :objects
  ((view-object :type 'web-drawing
                :page-width (the page-width-pt)
                :page-length (the page-length-pt)
                :objects (the display-list-objects)
                :object-roots (the display-list-object-roots)
		:svg-class "block w-full h-full"
                :view (the projection-key)
                :view-vectors (append (list (the projection-key) (the projection-vector))
                                      (mapcan #'(lambda(key val)
                                                  (unless (eql key (the projection-key))
                                                    (list key val)))
                                              (plist-keys *standard-views*)
                                              (plist-values *standard-views*)))
                :pass-down (projection-vector zoom-factor-renderer hidden-lines))

   (renderer
    :type (ecase (the image-format)
            (:svg   'viewport-renderer-svg)
            (:x3dom 'viewport-renderer-x3dom)
            (:x-ite 'viewport-renderer-x-ite)
            ((:png :jpeg :a-frame) 'viewport-renderer-base)) ;; placeholders
    :containing-viewport self
    :pass-down (containing-page debounce-ms))))


;; Switch to gwl-user package for test code
(in-package :gwl-user)

;; Test page using the new viewport-html-div
(define-object test-viewport-page (base-html-page)
  :input-slots 
  ((title "Test Viewport Page")
   (objects (list (the box-1))))

  :computed-slots
  (
   (body-class (string-append
		"h-dvh overflow-hidden "
		(call-next-method)))

   (additional-header-content
    (string-append
     ;; (with-lhtml-string () (:link :rel "stylesheet" :href "/static/menu.css"))
     (with-lhtml-string () (:script (str (the viewport-renderers-js-baseline))))
     (call-next-method)))

   (body
    (with-lhtml-string ()

      (:div :class "flex h-dvh flex-col"
	    (:header :class "fixed top-2 left-2 z-10 bg-white/80 backdrop-blur px-2 py-1 rounded"
		     (str (the development-links))
		     (str (the selected-graphics-format form-control)))
	    (:main :class "relative flex-1 min-h-0"
		   (str (the viewport-area div)))))))
  :objects 
  ((selected-graphics-format :type 'menu-form-control
			     ;;:default :svg
			     :default :x3dom
			     :ajax-submit-on-change? t
			     :choice-plist '(:svg "Wireframe"
					     :x3dom "Shaded"))

   (box-1 :type 'test-b-spline-surface
	  :display-controls (list :color :blue :line-thickness 2)
	  :length 20
	  :width (* +phi+ (the-child length))
	  :height (* +phi+ (the-child width)))

   (viewport-area :type 'base-html-div
		  :div-class "absolute inset-0"
		  :js-to-eval (ecase (the selected-graphics-format value)
				(:svg (the view-svg js-to-eval))
				(:x3dom (the view-x3dom js-to-eval)))
		  :inner-html (ecase (the selected-graphics-format value)
				(:svg (the view-svg inner-html))
				(:x3dom (the view-x3dom inner-html))))
   
   (view-svg :type 'viewport-html-div
	     :dom-id (the viewport-area dom-id)
             :image-format :svg
	     :display-list-objects (the objects))

   (view-x3dom :type 'viewport-html-div
	       :dom-id (the viewport-area dom-id)
               :image-format :x3dom
               :display-list-objects (the objects))))

(with-all-servers
    (server)
    ;; a developer's address (*developer-portals*)
    (publish-developer-app "/test-view" 'test-viewport-page
                           :server server))
