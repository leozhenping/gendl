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

(define-object viewport-renderer-mixin ()
  :documentation (:description
		  "Mixin + contract for renderer children.
Provides a consistent API the parent can call.")
  :input-slots
  (;; Required to be passed in or overridden
   containing-viewport
   (containing-page (the containing-viewport containing-page))
   (debounce-ms 200)
   (debounce-resize-ms 8) ;; smoother resizes maybe?
   ;; to be suitable as a bashee for gdlAjax
   (force-validation-for nil)
   (debug? nil))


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
   (js-to-eval "")

   (post-container-size-rp (format nil "~s" (the root-path)) :settable)
   
   (js-text
    (ps:ps*
     `(let* ((dom-id ,(the dom-id))
             (iid ,(the containing-page instance-id))
             (rp ,(the post-container-size-rp))
             (rprp ,(format nil "~s" (the containing-page root-path)))
             (debounce-ms ,(the debounce-ms))
             (debounce-resize-ms ,(the debounce-resize-ms))
	     (reset-callback nil)
	     (resize-callback nil))

	;; Debounce with cancel()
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

	;; Ensure cancelables map exists
	(unless (ps:@ window gdl-cancelables)
	  (setf (ps:@ window gdl-cancelables) (ps:create)))

	;; Initialize keyed array for this dom-id
	(setf (ps:getprop (ps:@ window gdl-cancelables) dom-id) (array))

	;; Cleanup function
	(ps:var
	 cleanup-viewport
	 (lambda ()
           (let ((cancelables (ps:getprop (ps:@ window gdl-cancelables) dom-id)))
             (when cancelables
               (ps:chain cancelables (for-each
                                      (lambda (item)
					(if (ps:=== (ps:typeof item) "function")
                                            (when (ps:@ item cancel) (ps:chain item (cancel)))
                                            (when (ps:=== (ps:typeof item) "number")
                                              (ps:chain window (clear-timeout item)))))))
               (ps:delete (ps:getprop (ps:@ window gdl-cancelables) dom-id))))
           ;; Renderer-specific cleanup hook
           (,(the renderer-specific-cleanup))))

	;; Register cleanup (kebab -> JS camelCase)
	((ps:@ GDL register-cleanup) dom-id cleanup-viewport)

	;; Debounced POSTer for container size
	(ps:var post-container-size-debounced
		((ps:@ GDL make-post-container-debounced) (+ debounce-ms 300)))
	(ps:chain (ps:getprop (ps:@ window gdl-cancelables) dom-id)
		  (push post-container-size-debounced))

	;; ↺ button wiring
	((ps:@ GDL install-reset-size-u-i)
	 dom-id
	 ,(the containing-viewport width)
	 ,(the containing-viewport height)
	 (lambda ()
           ((ps:@ GDL post-container-size) dom-id iid rp rprp)
	   (when reset-callback (reset-callback))))

	;; ResizeObserver (call the lambda; no strings, no .apply-of-a-string)
	((ps:@ GDL attach-resize-observer)
	 dom-id
	 debounce-resize-ms
	 (lambda (entries)
	   (when resize-callback (resize-callback))
	   #+nil
           ,(when (the resize-callback)
              `(ps:chain ,(the resize-callback) (call nil entries)))
           (ps:chain post-container-size-debounced (call null dom-id iid rp rprp))))

	,(the renderer-specific-js))))


   (renderer-specific-js nil)
   (renderer-specific-cleanup nil)

   (reset-callback nil)
   (resize-callback nil))


  :functions
  ((nil-if-empty (item) (etypecase item
			  (string (when (plusp (length item)) item))
			  (number item)))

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
  (ps:ps
    (progn
        ;; Global cleanup registry (per-viewport)
      (unless (ps:@ window "gdlCleanupFunctions")
        (setf (ps:@ window "gdlCleanupFunctions") (ps:create)))
      (ps:var GDL (or (ps:@ window "GDL") (ps:create)))
      (setf (ps:@ window "GDL") GDL)

        ;; Debounce helper (no leading edge)
        (setf (ps:@ GDL debounce)
              (lambda (fn wait)
                (let (tmr)
                  (lambda ()
		    (let ((self this)
			  (args arguments))
                      (ps:chain window (clear-timeout tmr))
                      (setf tmr (ps:chain window
					  (set-timeout
					   (lambda () (ps:chain fn (apply self args)))
					   wait))))))))

        ;; Register a cleanup function for a given domId
        (setf (ps:@ GDL register-cleanup)
              (lambda (dom-id fn)
                (setf (ps:@ (ps:@ window "gdlCleanupFunctions") dom-id) fn)))

        ;; Post container size to server (immediate)
        (setf (ps:@ GDL post-container-size)
              (lambda (dom-id iid rp rprp)
                (when (and (ps:aref window "GWL_CALL_KV") iid rp)
                  (let ((el (ps:chain document (get-element-by-id dom-id))))
                    (when el
		      (let* 
			  ((w (ps:@ el style width))
			   (h (ps:@ el style height))
			   (pairs (array (array ":width"  (or w ""))  ;; always strings
                                         (array ":height" (or h "")))))
			((ps:aref window "GWL_CALL_KV") iid rp rprp
			 ":sync-container-size-quietly!" pairs t)))))))

        (setf (ps:@ GDL make-post-container-debounced)
              (lambda (wait)
                ((ps:@ GDL debounce)
                 (lambda (dom-id iid rp rprp)
                   ((ps:@ GDL post-container-size) dom-id iid rp rprp))
                 wait)))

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
				 (lambda (entries) (ps:chain on-resize (call null entries)))
				 debounce-ms)))))
                      (ps:chain ro (observe host))
                      (setf (ps:@ host gdl-resize-observer) ro)))))))))
    

