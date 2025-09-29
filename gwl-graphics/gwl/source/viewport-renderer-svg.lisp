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


(define-object viewport-renderer-svg (viewport-renderer-mixin)

  :input-slots
  ((svg-debug? nil :settable))

  
  :computed-slots
  (

   ;; For future use:
   ;;(svg-center-x nil :settable)
   ;;(svg-center-y nil :settable)
   ;;(svg-zoom nil :settable)

   
   (use-svgpanzoom? (the containing-page use-svgpanzoom?)))

  :functions
  (
   ;; For future use
   #+nil
   (sync-svg-state-quietly!
    (&key center-x center-y zoom)
    (when center-x (the (set-slot! :svg-center-x center-x)))
    (when center-y (the (set-slot! :svg-center-y center-y)))
    (when zoom (the (set-slot! :svg-zoom zoom)))
    "synced"))

  :computed-slots
  ((svg-id (string-append (the dom-id) "-svg-section"))
   (svg-varname (format nil "panZoomSVG~a" (the dom-id)))

   (content
    (with-lhtml-string ()
      (if (and (null (the display-list-objects))
               (null (the display-list-object-roots)))
          (htm
           ((:div :id "empty-viewport" :class "empty-viewport")
            (:p "No graphics objects specified")))
          (htm
           (str
            (with-output-to-string (ss)
              (with-format
                  (svg ss
                       :id (the svg-id)
                       :style (format nil "visibility: visible; background-color: ~a; foreground-color: ~a"
                                      (the background-color) (the foreground-color)))
                    (write-the view-object cad-output))))))))

   (js-text
    (if (not (the use-svgpanzoom?))
        ""
        (ps:ps*
         `(let* ((varname ,(the svg-varname))
		 (svg-id ,(the svg-id))
                 (debounce-default-ms ,(the debounce-ms))
                 (debounce-init-ms debounce-default-ms)
                 (debounce-resize-ms 8)
                 (last-centered-pan null)
                 (during-programmatic-pan false)
                 (init-pan null)
                 (init-zoom null))

            ;; svgPanZoom options
            (ps:var svg-options
                    (ps:create
                     zoom-enabled t
                     control-icons-enabled t
                     prevent-mouse-events-default false
                     min-zoom 0.01 max-zoom 100
                     fit t contain t center t
                     on-pan
                     (lambda ()
                       (ps:var inst (ps:aref window varname))
                       (when inst
                         (when (not during-programmatic-pan)
                           (let* ((location (ps:chain inst (get-pan)))
                                  (sizes (ps:chain inst (get-sizes)))
                                  (real-zoom (ps:getprop sizes "realZoom")))

                             ,(when (the svg-debug?)
                                `(ps:chain console
                                           (log "user panned to location: " location)))

                             ;; Persist to server
                             #+nil
                             (ps:chain window
                                       (GWL_CALL_KV
                                        ,gdliid
                                        ,(format nil "(:%rp% ~a)" (the %bashee-rp%))
                                        null
                                        ":sync-svg-state-quietly!"
                                        (ps:array
                                         (ps:array ":center-x" (ps:getprop location "x"))
                                         (ps:array ":center-y" (ps:getprop location "y"))
                                         (ps:array ":zoom" real-zoom))
                                        t))))))))

            (ps:var
             core-resize
             (lambda (entries)
               (let ((instance (ps:aref window varname)))
                 ,(when (the svg-debug?)
                    `(ps:chain
                      console
                      (log "[svg] Resizing existing instance with entries:" entries)))
                 (when instance
                   (let ((sizes (ps:chain instance (get-sizes)))
                         (old-pan (ps:chain instance (get-pan)))
                         (zoom (ps:chain instance (get-zoom))))
                     (ps:var old-real-zoom (ps:getprop sizes "realZoom"))

                     ,(when (the svg-debug?)
                        `(ps:chain console
                                   (log "[svg] Before resize/fit/center: "
                                        "sizes: " sizes
                                        "pan: " old-pan
                                        "last-centered-pan: " last-centered-pan
                                        "init-pan: " init-pan
                                        "zoom: " zoom
                                        "real-zoom: " old-real-zoom
                                        "init-zoom: " init-zoom)))


		     (setf (ps:chain document (get-element-by-id svg-id) style visibility) "visible")
		     
                     (setq during-programmatic-pan t)

                     ;; Perform resize, fit, and center
                     (ps:chain instance (resize))
                     (ps:chain instance (fit))
                     (ps:chain instance (center))

                     (setq during-programmatic-pan nil)

                     (let ((new-sizes (ps:chain instance (get-sizes)))
                           (new-pan (ps:chain instance (get-pan)))
                           (new-zoom (ps:chain instance (get-zoom))))
                       (ps:var new-real-zoom (ps:getprop new-sizes "realZoom"))

                       ;; Compute normalized pan offset
                       (let ((offset-x (- (ps:getprop old-pan "x")
                                          (ps:getprop last-centered-pan "x")))
                             (offset-y (- (ps:getprop old-pan "y")
                                          (ps:getprop last-centered-pan "y")))
                             (zoom-ratio (/ new-real-zoom old-real-zoom)))

                         ;; Adjust offset for new zoom level
                         (ps:var adjusted-offset-x (* offset-x zoom-ratio))
                         (ps:var adjusted-offset-y (* offset-y zoom-ratio))

                         ;; Apply normalized pan
                         (when (or (> (ps:chain Math (abs adjusted-offset-x)) 0.001)
                                   (> (ps:chain Math (abs adjusted-offset-y)) 0.001))
                           (setq during-programmatic-pan t)
                           (ps:chain instance
                                     (pan
                                      (ps:create
                                       x (+ (ps:getprop new-pan "x")
                                            adjusted-offset-x)
                                       y (+ (ps:getprop new-pan "y")
                                            adjusted-offset-y))))
                           (setq during-programmatic-pan nil)

                           ;; Persist to server
                           #+nil
                           (ps:chain window
                                     (GWL_CALL_KV
                                      ,gdliid
                                      ,(format nil "(:%rp% ~a)" (the %bashee-rp%))
                                      null
                                      ":sync-svg-state-quietly!"
                                      (ps:array
                                       (ps:array ":center-x" (ps:getprop (ps:chain instance (get-pan)) "x"))
                                       (ps:array ":center-y" (ps:getprop (ps:chain instance (get-pan)) "y"))
                                       (ps:array ":zoom" new-real-zoom))
                                      t))))

                       (setf last-centered-pan (ps:create x (ps:getprop new-pan "x")
                                                          y (ps:getprop new-pan "y")))


                       ;; FLAG set svg-id visibility to visible
                       (setf (ps:chain document (get-element-by-id svg-id) style visibility) "visible")

                       ,(when (the svg-debug?)
                          `(ps:chain
                            console
                            (log "[svg] After resize/fit/center: "
                                 "sizes: " new-sizes
                                 "pan: " new-pan
                                 "last-centered-pan: " last-centered-pan
                                 "init-pan: " init-pan
                                 "zoom: " new-zoom
                                 "real-zoom: " new-real-zoom
                                 "init-zoom: " init-zoom
                                 "offset-x: " offset-x
                                 "offset-y: " offset-y
                                 "adjusted-offset-x: " adjusted-offset-x
                                 "adjusted-offset-y: " adjusted-offset-y)))))))))

            (ps:var core-initialize
                    (lambda (params)
                      (ps:var instance (ps:aref window varname))
                      (ps:var elem-id (ps:or (when params (ps:@ params elem-id)) svg-id))
                      (ps:var fn (ps:aref window "svgPanZoom"))
                      (ps:var selector ,(format nil "#~a" (the svg-id)))
                      ,(when (the svg-debug?)
			 `(when instance
                            (ps:chain console
                                      (log "[svg] Reinitializing existing instance."))))
                      (unless instance
			,(when (the svg-debug?)
                           `(ps:chain console
                                      (log "[svg] Initializing new instance")))
			(setq instance
                              (setf (ps:aref window varname)
                                    (fn selector svg-options)))
			(setq init-pan (ps:chain instance (get-pan))
                              init-zoom (ps:getprop (ps:chain instance (get-sizes))
                                                    "realZoom"))

			(setf last-centered-pan (ps:create x (ps:getprop init-pan "x")
                                                           y (ps:getprop init-pan "y")))

			;; Apply stored state if available
			#+nil
			(when (and ,(the svg-center-x) ,(the svg-center-y) ,(the svg-zoom))
			  (let ((zoom-ratio (/ ,(the svg-zoom) init-zoom)))
                            (ps:chain instance
                                      (zoom ,(the svg-zoom)))
                            (let ((adjusted-offset-x (* (- ,(the svg-center-x) (ps:getprop init-pan "x")) zoom-ratio))
				  (adjusted-offset-y (* (- ,(the svg-center-y) (ps:getprop init-pan "y")) zoom-ratio)))
                              (setq during-programmatic-pan t)
                              (ps:chain instance
					(pan
					 (ps:create
					  x (+ (ps:getprop init-pan "x") adjusted-offset-x)
					  y (+ (ps:getprop init-pan "y") adjusted-offset-y))))
                              (setq during-programmatic-pan nil))))

			(setup-pan-zoom-handlers instance))))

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

            (ps:var do-resize (debounce core-resize debounce-resize-ms))
            (ps:var initialize (debounce core-initialize debounce-init-ms))

            (ps:var setup-pan-zoom-handlers
                    (lambda (instance)
                      (ps:var container-el
                              (ps:chain document (get-element-by-id ,(the dom-id))))
                      (when (and container-el
				 (ps:aref window "ResizeObserver")
				 (not (ps:@ instance __gwl-resize-observer-set)))
			(ps:var observer (ps:new ((ps:@ window "ResizeObserver")
						  (lambda (entries)
                                                    (do-resize entries)))))
			(ps:chain observer (observe container-el))
			(setf (ps:@ instance __gwl-resize-observer-set) t))))

            ;; Run on DOM ready
            (ps:chain window (add-event-listener
                              "DOMContentLoaded" initialize))))))))
