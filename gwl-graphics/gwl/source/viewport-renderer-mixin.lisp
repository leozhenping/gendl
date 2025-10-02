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
   (js-text ""))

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
