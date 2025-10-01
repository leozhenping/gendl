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
  
  :computed-slots
  ((svg-debug? t)

   (use-svgpanzoom? (the containing-page use-svgpanzoom?))

   ;; For future use
   (user-panned? nil :settable)

   (user-zoom-relative nil :settable)

   (programmatic-zoom-real-zoom nil :settable)

   (svg-id (string-append (the dom-id) "-svg-section"))

   (svg-varname (format nil "panZoomSVG~a" (the dom-id)))
   
   (content
    (with-lhtml-string ()
      (if (and (null (the display-list-objects))
               (null (the display-list-object-roots)))
       (htm ((:div :id "empty-viewport" :class "empty-viewport")
             (:p "No graphics objects specified")))
       (str
        (with-output-to-string (ss)
          (with-format
	      (svg ss
		   :id (the svg-id)
		   :style (format
			   nil
			   "visibility: visible; background-color: ~a; foreground-color: ~a"
			   (lookup-color (the background-color) :format :hex)
			   (lookup-color (the foreground-color) :format :hex)))
	    (write-the view-object cad-output)))))))
   
   (js-text
    (if
     (not (the use-svgpanzoom?)) ""
     (ps:ps*
      `(let* ((varname ,(the svg-varname))
	      (dom-id ,(the dom-id))
	      (svg-id ,(the svg-id))
	      (debounce-init-ms ,(the debounce-ms))
	      (debounce-resize-ms ,(the debounce-resize-ms))

	      ;; Defaults from server at js-text emit time
	      (iid ,(the containing-viewport instance-id))
	      (rp  ,(format nil "~s" (the root-path)))
	      (rprp  ,(format nil "~s" (the containing-page root-path)))
	      (user-panned? ,(the user-panned?))
	      (user-zoom-relative ,(the user-zoom-relative))
	      (programmatic-zoom-real-zoom ,(the programmatic-zoom-real-zoom))
	      (container-width ,(the containing-viewport width))
	      (container-height ,(the containing-viewport height))
	      
	      (during-programmatic-pan nil))

	 (ps:var svg-options
                 (ps:create
                  zoom-enabled t
                  control-icons-enabled t
                  prevent-mouse-events-default nil
                  min-zoom 0.01 max-zoom 100
                  fit null contain null center null
		  on-zoom
		  (lambda ()
		    (let* ((instance (ps:aref window varname))
			   (sizes (ps:chain instance (get-sizes)))
			   (real-zoom (ps:getprop sizes "realZoom")))
		      (if during-programmatic-pan
			  (setq programmatic-zoom-real-zoom real-zoom)
			  (setq user-zoom-relative
				(/ real-zoom programmatic-zoom-real-zoom)))))
		  on-pan (lambda ()
			   (unless during-programmatic-pan (setq user-panned? t)))))
	 
	 (ps:var
	  mark-resize-begin
	  (lambda() (setq during-programmatic-pan t)
	    (setf (ps:chain
		   document (get-element-by-id svg-id) style visibility) "hidden")))
	 
	 (ps:var
	  mark-resize-end
	  (lambda() (setq during-programmatic-pan nil)
	    (setf (ps:chain
		   document (get-element-by-id svg-id) style visibility) "visible")))
	 
	 (ps:var
          core-resize
	  (lambda (entries)
	    (declare (ignore entries))
	    (let ((instance (ps:aref window varname)))
	      (if
	       (null instance) (ps:return)
	       (let ((pre-sizes (ps:chain instance (get-sizes)))
		     (pre-pan (ps:chain instance (get-pan))))
		 (ps:var pre-real-zoom (ps:getprop pre-sizes "realZoom"))
		 (mark-resize-begin)
		 (ps:chain instance (resize))
		 (ps:chain instance (fit))
		 (ps:chain instance (center))
		 (when user-zoom-relative
		   (ps:chain instance (zoom-by user-zoom-relative)))
		 (when user-panned?
		   (let* ((pre-w (ps:getprop pre-sizes "width"))
			  (pre-h (ps:getprop pre-sizes "height"))
			  (pre-cx (/ pre-w 2)) (pre-cy (/ pre-h 2))
			  (fx (/ (- pre-cx (ps:@ pre-pan x)) pre-real-zoom))
			  (fy (/ (- pre-cy (ps:@ pre-pan y)) pre-real-zoom))
			  (post-sizes (ps:chain instance (get-sizes)))
			  (post-w (ps:getprop post-sizes "width"))
			  (post-h (ps:getprop post-sizes "height"))
			  (post-cx (/ post-w 2)) (post-cy (/ post-h 2))
			  (post-real-zoom (ps:getprop post-sizes "realZoom"))
			  (target-pan-x (- post-cx (* fx post-real-zoom)))
			  (target-pan-y (- post-cy (* fy post-real-zoom)))
			  (target-pan (ps:create x target-pan-x y target-pan-y)))
		     (ps:chain instance (pan target-pan))))
		 (mark-resize-end))))))

	 (ps:var resize-fit-center
		 (lambda ()
		   (let ((instance (ps:aref window varname)))
		     (ps:chain instance (resize))
		     (ps:chain instance (fit))
		     (ps:chain instance (center)))))
	 
         (ps:var core-initialize
                 (lambda ()
		   (let ((instance (ps:aref window varname))
			 (selector ,(format nil "#~a" (the svg-id))))
		     (unless instance
		       (setq instance
			     (setf (ps:aref window varname)
                                   ((ps:aref window "svgPanZoom") selector svg-options)))
		       (setup-pan-zoom-handlers instance))
		     (resize-fit-center))))
	 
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
		   ;; Go ahead and replace the library's built-in reset func
		   (setf (ps:@ instance reset) resize-fit-center)
		   (when (ps:aref window "ResizeObserver")
                     (let ((container-el
			     (ps:chain document (get-element-by-id dom-id)))
			   (observer
			     (ps:new ((ps:@ window "ResizeObserver")
				      (lambda (entries)
					(do-resize entries)
					(post-container-size-debounced))))))
		       (ps:chain observer (observe container-el))))))

	 (ps:var post-container-size
		 (lambda ()
		   (when (and (ps:aref window "GWL_CALL_KV") iid rp)
		     (ps:var el (ps:chain document (get-element-by-id dom-id)))
		     (when el
		       (ps:var w (ps:@ el style width))
		       (ps:var h (ps:@ el style height))
		       (ps:var pairs (array (array ":width"  (or w ""))	;; always strings
					    (array ":height" (or h ""))))
		       ((ps:aref window "GWL_CALL_KV") iid rp rprp
			":sync-container-size-quietly!" pairs t)))))

	 ;; Larger debounce than the render resize, tune as desired
	 (ps:var debounce-container-ms (+ debounce-init-ms 300))

	 (ps:var post-container-size-debounced
		 (debounce post-container-size debounce-container-ms))
	 
	 
	 (ps:chain window (add-event-listener "DOMContentLoaded" core-initialize))))))))
