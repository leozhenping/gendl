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
  ((svg-debug? t :settable))

  :computed-slots
  ((use-svgpanzoom? (the containing-page use-svgpanzoom?)))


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
		 (dom-id ,(the dom-id))
		 (svg-id ,(the svg-id))
                 (debounce-default-ms ,(the debounce-ms))
                 (debounce-init-ms debounce-default-ms)
                 (debounce-resize-ms 27)
                 (during-programmatic-pan nil)
		 (init-pan nil)
		 (base-pan nil)
		 (base-pan-at-last-pan nil)
		 (user-pan nil)
		 (init-real-zoom nil)
		 (user-zoom-real-zoom nil)
		 (user-zoom-relative nil)
		 (programmatic-zoom-real-zoom nil)
		 (user-pan-real-zoom nil)
		 (programmatic-pan-real-zoom nil)
		 (programmatic-pan-pan nil))

	    
	    (ps:var svg-options
                    (ps:create
                     zoom-enabled t
                     control-icons-enabled t
                     prevent-mouse-events-default nil
                     min-zoom 0.01 max-zoom 100
                     fit null
		     contain null
		     center null
		     on-zoom
		     (lambda ()
		       (let* ((instance (ps:aref window varname))
			      (sizes (ps:chain instance (get-sizes)))
			      (real-zoom (ps:getprop sizes "realZoom")))
			 (if during-programmatic-pan
			     (setq programmatic-zoom-real-zoom real-zoom)
			     (progn
			       (setq user-zoom-real-zoom real-zoom
				     user-zoom-relative (/ real-zoom
							   programmatic-zoom-real-zoom))
			       ,(when (the svg-debug?)
				  `(ps:chain console (log "user-zoom-real-zoom: " user-zoom-real-zoom
							  " user-zoom-relative: " user-zoom-relative)))))))

		     on-pan
		     (lambda ()
		       (let* ((instance (ps:aref window varname))
			      (sizes-at-pan (ps:chain instance (get-sizes)))
			      (real-zoom-at-pan (ps:getprop sizes-at-pan "realZoom")))
			 (if during-programmatic-pan
			     (setq programmatic-pan-real-zoom real-zoom-at-pan
				   programmatic-pan-pan (ps:chain instance (get-pan)))
			     (setq user-pan (ps:chain instance (get-pan))
				   user-pan-real-zoom real-zoom-at-pan
				   ))))))


	    (ps:var
             core-resize
	     (lambda (entries)
	       (declare (ignore entries))
	       
	       (ps:var instance (ps:aref window varname))
	       (unless instance (ps:return))
	       

	       ;; Snapshot BEFORE we touch anything
	       
	       (ps:var pre-sizes (ps:chain instance (get-sizes)))
	       (ps:var pre-real-zoom (ps:getprop pre-sizes "realZoom")) 
	       (ps:var pre-pan (ps:chain instance (get-pan)))

	       (setq during-programmatic-pan t)
	       
	       (setf (ps:chain
		      document
		      (get-element-by-id svg-id) style visibility) "hidden")

	       (ps:chain instance (resize))
	       (ps:chain instance (fit))
	       (ps:chain instance (center))


	       (when user-zoom-relative
		 (ps:chain instance (zoom-by user-zoom-relative))
		 ,(when (the svg-debug?)
		    `(ps:chain console
			       (log "[svg] Zoomed by user-zoom-relative: "
				    user-zoom-relative))))
	       
	       (when user-pan
		 (let* ((pre-w (ps:getprop pre-sizes "width"))
			(pre-h (ps:getprop pre-sizes "height"))
			(pre-cx (/ pre-w 2))
			(pre-cy (/ pre-h 2))
			;; convert screen center -> svg coords at pre state
			(fx (/ (- pre-cx (ps:@ pre-pan x)) pre-real-zoom))
			(fy (/ (- pre-cy (ps:@ pre-pan y)) pre-real-zoom)))

		   (let* ((post-sizes (ps:chain instance (get-sizes)))
			  (post-w (ps:getprop post-sizes "width"))
			  (post-h (ps:getprop post-sizes "height"))
			  (post-cx (/ post-w 2))
			  (post-cy (/ post-h 2))
			  (post-real-zoom (ps:getprop post-sizes "realZoom"))
			  (target-pan-x (- post-cx (* fx post-real-zoom)))
			  (target-pan-y (- post-cy (* fy post-real-zoom))))
		     (ps:chain instance
			       (pan (ps:create x target-pan-x y target-pan-y)))

		     ;;(setq user-pan nil user-zoom-relative nil)

		     ,(when (the svg-debug?)
			`(ps:chain console
				   (log "[svg] Restored focal point at center."
					" fx:" fx " fy:" fy
					" postRealZoom:" post-real-zoom
					" pan=(" target-pan-x "," target-pan-y ")"))))))

	       (setq during-programmatic-pan nil)
	       
	       (setf (ps:chain
		      document
		      (get-element-by-id svg-id) style visibility) "visible")))

            (ps:var core-initialize
                    (lambda (params)
		      (let ((instance (ps:aref window varname))
			    (elem-id (ps:or (when params (ps:@ params elem-id)) svg-id))
			    (fn (ps:aref window "svgPanZoom"))
			    (selector ,(format nil "#~a" (the svg-id))))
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
			  (ps:chain instance (fit))
			  (ps:chain instance (center))
			   
			  (setq init-pan (ps:chain instance (get-pan))
				programmatic-pan-pan init-pan
				init-real-zoom (ps:getprop (ps:chain instance (get-sizes))
							   "realZoom")
				programmatic-pan-real-zoom init-real-zoom
				programmatic-zoom-real-zoom init-real-zoom
				base-pan init-pan)

			   
			  (setq has-user-interacted nil)

			  (let ((original-reset (ps:@ instance reset)))
			    (setf (ps:@ instance reset)
				  (lambda ()
				    ,(when (the svg-debug?)
				       `(ps:chain console
						  (log "[svg] Reset called, clearning has-user-interacted")))
				    (setq has-user-interacted nil)
				    (ps:chain original-reset (apply instance)))))

			   
			  (setup-pan-zoom-handlers instance)))))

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

	    (ps:var do-resize (debounce  core-resize debounce-resize-ms))
            (ps:var initialize (debounce core-initialize debounce-init-ms))

            (ps:var setup-pan-zoom-handlers
                    (lambda (instance)
                      (ps:var container-el
                              (ps:chain document (get-element-by-id dom-id)))
                      (when (and container-el
				 (ps:aref window "ResizeObserver")
				 (not (ps:@ instance __gwl-resize-observer-set)))
			(ps:var observer (ps:new ((ps:@ window "ResizeObserver")
						  (lambda (entries)
                                                    (do-resize entries)))))
			(ps:chain observer (observe container-el))
			(setf (ps:@ instance __gwl-resize-observer-set) t))))

            (ps:chain window (add-event-listener
                              "DOMContentLoaded" initialize))))))))
