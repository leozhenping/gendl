;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(define-object viewport-renderer-mixin ()
  :documentation (:description
		  "Mixin + contract for renderer children.
Provides a consistent API the parent can call.")
  :input-slots
  (;; Required to be passed in or overridden
   containing-viewport
   (containing-page (the containing-viewport containing-page))
   (debounce-ms 200)
   (debounce-resize-ms 80) ;; smoother resizes maybe?
   ;; to be suitable as a bashee for gdlAjax
   (force-validation-for nil)
   (debug? t)

   ("Boolean. Whether the libraries a renderer loads on demand come from
this server's /static/ tree or from their public addresses.  Follows the
page's local-assets?, t when the page has none."
    local-assets? (handler-case (the containing-page local-assets?) (error () t))))


  :computed-slots
  (
   ;; Unmarshall data from containing viewport NOTE -- would be nice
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
   
   (js-to-eval (ps:ps (eval-codes) ))

   (post-container-size-rp (the root-path))

   (js-text
    (let ((renderer self))
      (ps:ps*
       `(let* ((dom-id ,(the dom-id))
               (iid ,(the containing-page instance-id))
               (rp ,(format nil "~s" (the post-container-size-rp)))
               (rprp ,(format nil "~s" (the containing-page root-path)))
               (debounce-ms ,(the debounce-ms))
               (debounce-resize-ms ,(the debounce-resize-ms))
	       (containing-viewport-width ,(the containing-viewport width))
	       (containing-viewport-height ,(the containing-viewport height))
	       (debounce-func (ps:@ GDL debounce))

	       (reset-callback nil)
	       (resize-callback nil)
	       
	       (observe-resize
		 (lambda(callback)
		   ((ps:@ GDL attach-resize-observer)
		    dom-id debounce-resize-ms
		    (lambda(entries)
		      (when callback (callback))
		      (post-container-size-debounced dom-id iid rp rprp)))))

	       ;; The ↺ button: the container back to its default size,
	       ;; then the renderer's own reset (the callback: svg forgets
	       ;; its pan and zoom and refits; x3dom and X_ITE forget the
	       ;; remembered viewpoint and re-render on the projection's
	       ;; eye).  The inner lambda takes NO parameter: until
	       ;; 2026-09-29 it declared one named like the outer, and the
	       ;; button called it with none, so no renderer ever saw its
	       ;; reset.
	       (observe-reset
		 (lambda(callback)
		   ((ps:@ GDL install-reset-size-u-i)
		    dom-id
		    containing-viewport-width
		    containing-viewport-height
		    (lambda ()
		      (post-container-size-debounced dom-id iid rp rprp)
		      (when callback (callback))))))
	       
	       
	       (on-ready (lambda(fn)
			   (if (string= (ps:@ document ready-state) "loading")
			       (ps:chain document (add-event-listener "DOMContentLoaded"
								      fn (ps:create "once" t)))
			       (fn)))))

	  ;; Ensure cancelables map exists
	  (unless (ps:@ window gdl-cancelables)
	    (setf (ps:@ window gdl-cancelables) (ps:create)))

	  ;; Initialize keyed array for this dom-id (gdlAjax handles cleanup automatically)
	  (setf (ps:getprop (ps:@ window gdl-cancelables) dom-id) (array))

	  ;; Cleanup function
	  (ps:var
	   cleanup-viewport
	   (lambda (renderer-specific-cleanup)

	     
	     
             (let ((cancelables (ps:getprop (ps:@ window gdl-cancelables) dom-id)))


	       (when cancelables
		 (ps:chain cancelables (for-each
					(lambda (item)
					  (if (ps:eql (ps:typeof item) "function")
                                              (when (ps:@ item cancel) (ps:chain item (cancel)))
                                              (when (ps:eql  (ps:typeof item) "number")
						(ps:chain window (clear-timeout item)))))))
		 (ps:delete (ps:getprop (ps:@ window gdl-cancelables) dom-id)))
	       

	       )
             ;; Renderer-specific cleanup hook
             (when renderer-specific-cleanup (renderer-specific-cleanup))))


	  ;; Post container size to server (immediate)
	  (ps:var post-container-size
		  (lambda (dom-id iid rp rprp)
		    (when (and (ps:aref window "GWL_CALL_KV") iid rp)
                      (let ((el (ps:chain document (get-element-by-id dom-id))))
			(when el
			  (let* 
			      ((w (ps:@ el style width))
			       (h (ps:@ el style height))
			       (pairs (when (and w h)
					(array (array ":width"  w) ;; always strings
					       (array ":height" h)))))
			    (when pairs
			      ((ps:aref window "GWL_CALL_KV") iid rp rprp
			       ":sync-container-size-quietly!" pairs t))))))))

	  
	  (ps:var post-container-size-debounced
		  (debounce-func post-container-size (+ debounce-ms 300)))
	  
	  (ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
		    (push post-container-size-debounced))

	  

	  (ps:lisp (theo ,renderer renderer-specific-ps))))))


   (renderer-specific-ps nil))



  :functions
  ((nil-if-empty (item) (etypecase item
			  (string (when (plusp (length item)) item))
			  (number item)
			  (null nil)))

   (sync-container-size-quietly!
    (&key width height)
    ;; Nil means clear it i.e. restore to default. 
    (let ((w (the (nil-if-empty width)))
	  (h (the (nil-if-empty height))))
      (if w (the containing-viewport (set-slot! :html-width w))
	  (the containing-viewport (restore-slot-default! :html-width)))
      (if h (the containing-viewport (set-slot! :html-height h))
	  (the containing-viewport (restore-slot-default! :html-height))))
    "synced.")))



(defparameter *viewport-renderers-js-baseline*
  (ps:ps*
   `(progn
      
      (ps:var GDL (or (ps:@ window "GDL") (ps:create)))
      (setf (ps:@ window "GDL") GDL)


      (unless (ps:@ window gdl-cleanup-function)
        (setf (ps:@ window gdl-cleanup-function) (ps:create)))
      (setf (ps:@ GDL register-cleanup)
            (lambda (dom-id fn)
              (setf (ps:getprop (ps:@ window gdl-cleanup-function) dom-id) fn)))

      (setf (ps:@ GDL debounce)
              (lambda (fn wait)
		(let* ((tmr null)
                       (debounced
			 (lambda ()
                           (ps:var self this) (ps:var args arguments)
                           (when tmr (ps:chain window (clear-timeout tmr)))
                           (setf tmr
				 (ps:chain window
                                           (set-timeout
                                            (lambda () (ps:chain fn (apply self args)))
                                            wait))))))
		  (setf (ps:@ debounced cancel)
			(lambda ()
			  (when tmr (ps:chain window (clear-timeout tmr)))
			  (setf tmr null)))
		  debounced)))


      ;; A script or a stylesheet loaded once per page, when first asked
      ;; for: a 3D browser the first time a pane turns shaded, on a page
      ;; that did not load it in its head.  Every caller gets the same
      ;; promise; a load that fails is forgotten, so the next ask tries
      ;; again.
      (unless (ps:@ GDL loading) (setf (ps:@ GDL loading) (ps:create)))
      (setf (ps:@ GDL require)
            (lambda (url make)
              (or (ps:getprop (ps:@ GDL loading) url)
                  (setf (ps:getprop (ps:@ GDL loading) url)
                        (ps:new (-promise
                                 (lambda (resolve reject)
                                   (let ((el (make url)))
                                     (setf (ps:@ el onload) (lambda () (resolve url)))
                                     (setf (ps:@ el onerror)
                                           (lambda ()
                                             (ps:delete (ps:getprop (ps:@ GDL loading) url))
                                             (reject (ps:new (-error (+ "could not load " url))))))
                                     (ps:chain document head (append-child el))))))))))
      (setf (ps:@ GDL require-script)
            (lambda (url)
              ((ps:@ GDL require) url
               (lambda (url)
                 (let ((el (ps:chain document (create-element "script"))))
                   (setf (ps:@ el src) url)
                   el)))))
      (setf (ps:@ GDL require-style)
            (lambda (url)
              ((ps:@ GDL require) url
               (lambda (url)
                 (let ((el (ps:chain document (create-element "link"))))
                   (setf (ps:@ el rel) "stylesheet")
                   (setf (ps:@ el href) url)
                   el)))))

      ;; Wire the ↺ button: restore server defaults and POST once
      (setf (ps:@ GDL install-reset-size-u-i)
            (lambda (dom-id default-w default-h post-fn)
	      (let* ((btn-id (+ dom-id "-reset-size"))
                     (btn (ps:chain document (get-element-by-id btn-id))))
                (when btn
                  (when (ps:@ btn gdl-click-handler)
                    (ps:chain btn (remove-event-listener "click" (ps:@ btn gdl-click-handler)))
                    (setf (ps:@ btn gdl-click-handler) nil))
                  (let ((handler
                          (lambda ()
                            (let ((el (ps:chain document (get-element-by-id dom-id))))
                              (when el
				(setf (ps:@ el style width)  default-w)
				(setf (ps:@ el style height) default-h)
				(when post-fn
                                  (ps:chain post-fn (call null))))))))
                    (ps:chain btn (add-event-listener "click" handler))
                    (setf (ps:@ btn gdl-click-handler) handler))))))

      ;; Attach a ResizeObserver that calls `onResize` (debounced outside)
      ;; Manages previous observer instance on host element.
      (setf (ps:@ GDL attach-resize-observer)
            (lambda (dom-id debounce-ms on-resize)
              (when (ps:aref window "ResizeObserver")
                (let ((host (ps:chain document (get-element-by-id dom-id))))
                  (when (ps:and host (ps:@ host gdl-resize-observer))
                    (ps:chain host gdl-resize-observer (disconnect))
                    (setf (ps:@ host gdl-resize-observer) nil))
                  (let ((ro (ps:new
			     ((ps:aref window "ResizeObserver")
			      ((ps:@ GDL debounce)
			       (lambda (entries)
				 (ps:chain on-resize (call null entries)))
			       debounce-ms)))))
                    (ps:chain ro (observe host))
                    (setf (ps:@ host gdl-resize-observer) ro)))))))))
    

