;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defmacro w-c-w-s ((&rest args) &rest body) `(with-cl-who-string ,args ,@body))

(defun prepend-url-depth (string depth)
  (string-append (format nil "~v@{~A~:*~}" depth "../") string))



(define-object base-ajax-sheet (base-html-sheet)
  :documentation (:description "(Note: this documentation will be moved
to the specific docs for the html-format/base-ajax-sheet lens, when 
we have lens documentation working properly)

Produces a standard main-sheet for html-format which includes the
standard GDL Javascript to enable code produced with gdl-ajax-call to
work, and optionally to include the standard JQuery library.

If you want to define your own main-sheet, then there is no use for
base-ajax-sheet, you can just use base-html-sheet. But then you have
to include any needed Javascript yourself, e.g. for gdl-ajax-call
support or jQuery.

The html-format lens for base-ajax-sheet also defines a user hook function,
main-sheet-body, which produces a \"No Body has been defined\" message by default, 
but which you can fill in your own specific lens to do something useful for the body."

			       
		  :examples "

```lisp
 (in-package :gdl-user)

 (gwl:define-package :ajax-test (:export #:assembly))

 (in-package :ajax-test)

 (define-object assembly (base-ajax-sheet)

   :objects
   ((inputs-section :type 'inputs-section)

    (outputs-section :type 'outputs-section
                     :box (the viewport box)
                     :color (the inputs-section color))
   
    (viewport :type 'viewport
              :box-color (the inputs-section color))))

 (define-lens (html-format assembly)()
   :output-functions
   ((main-sheet-body
     ()
     (with-cl-who ()
       (:table 
        (:tr
         (:td (str (the inputs-section main-div)))
         (:td (str (the outputs-section main-div)))
         (:td (str (the viewport main-div)))))))))

 (define-object inputs-section (sheet-section)

   :computed-slots ((color (the menu-control value)))
  
   :objects
   ((menu-control :type 'menu-form-control
                  :choice-list (list :red :green :blue)
                  :default :red
                  :onchange (the (gdl-ajax-call 
                                  :form-controls (list (the-child)))))
   
    (little-grid :type 'grid-form-control
                 :form-control-types '(text-form-control 
                                       text-form-control 
                                       button-form-control)
                 :form-control-attributes '((:ajax-submit-on-change? t)
                                            (:ajax-submit-on-change? t))
                 :form-control-inputs 
                 (mapcar #'(lambda(row)
                             (list nil nil 
                                   (list :onclick 
                                         (the (gdl-ajax-call 
                                               :function-key :do-something!
                                               :arguments 
                                               (list (the-object row index)))))))
                         (list-elements (the-child rows)))
                 :default '((:color :number :press-me)
                            (:red 42 \"OK\")
                            (:blue 50 \"OK\"))))
   
   :computed-slots 
   ((inner-html (with-cl-who-string ()
                 (str (the little-grid form-control-string))
                 (str (the menu-control html-string)))))
   
   :functions
   ((do-something! (index)
      (format t \"Processing row ~a...~%\" index))))




 (define-object outputs-section (sheet-section)
   
   :input-slots (color box)
  
   :computed-slots 
   ((inner-html (with-cl-who-string ()
                 (:p \"The box volume is: \" (fmt \"~a\" (the box volume)))
                 (:p \"The box color is: \" 
                     ((:span :style (format nil \"color: ~a\" (the color)))
                      (str (the color))))))))



 (define-object viewport (base-ajax-graphics-sheet)
  
   :input-slots (box-color)

   :computed-slots ((length 300)
                    (width 300)
                    (display-list-objects (list (the box)))
                    (projection-vector (getf *standard-views* 
                                             (the view-selector value)))
                    (inner-html
                     (with-cl-who-string ()
                       (str (the view-selector html-string))
                       (str (the reset-zoom-button form-control-string))
                       (str (the raster-graphics)))))
  
   :objects ((box :type 'box 
                  :length 20 :width 25 :height 30
                  :display-controls (list :color (the box-color)))))
   
 (publish-gwl-app \"/ajax-test\" \"ajax-test:assembly\")
```

")

  :input-slots ((local-assets? t)

		(proxy-prepend "") 

		(url-depth 0)


		("String of HTML. The main body of the page. 
This can be specified as input or overridden in subclass, otherwise it defaults
to the content produced by the :output-function of the same name 
in the applicable lens for  html-format."
                 main-sheet-body (with-output-to-string (*stream*)
                                   (with-format (html-format *stream*)
				     (write-the main-sheet-body))))
                
                ("String or nil. Names the value of class attribute for the body tag. Default is nil."
                 body-class nil)

		("String or nil. Names the value of class attribute for the head tag. Default is nil."
                 head-class nil)

		("String or nil. Names the value of class attribute for the html tag. Default is nil."
                 html-class nil)

                ("String of Javascript or nil. This Javascript will go into the :onload event of the body.
Default is nil."
		 body-onload nil)

		("String of Javascript or nil. This Javascript will go into the :onpageshow event of the body.
Default is nil."
		 body-onpageshow nil)

		("String of Javascript or nil. This Javascript will go into the :onresize event of the body.
Default is nil."
		 body-onresize nil)
                
                ("String or nil. Contains the string for the doctype at the top of the document. 
Default is the standard doctype for HTML5 and later."

                 doctype-string "<!DOCTYPE HTML>")

		(use-ajax? t ) ;; of course because this is base-ajax-sheet. But we can override if needed.

		(use-tailwind? nil)
		(tailwind-css-ref "/static/gwl/style/gwl-graphics-style.css")
		
                ("Boolean. Include jquery javascript libraries in the page header? 
Default nil."  
                 use-jquery? nil :settable)
                
		(use-svgpanzoom? nil)
		(use-x3dom? nil)
		(use-fontawesome? nil)
		(use-anyresize? nil)

		
		(include-default-favicon? t)

                
                ("String. The title of the web page. Defaults to \"GendL Application -\"
.followed by the strings-for-display."
                 title (format nil "GendL Application - ~a" (the strings-for-display)))
                
                ("String of valid HTML. Additional tag content to go into the page header,
if you use the default main-sheet message and just fill in your own main-sheet-body, as 
is the intended use of the base-ajax-sheet primitive."
                 additional-header-content nil :settable)

                ;; FLAG JB-100203 added an input slot to the base-ajax-sheet in order for the end user
                ;; to supply an additional set of javascript JUST BEFORE THE BODY
                ;; this is enable the user to add jquery code '$(document).ready(function () { /// };'
                ;; and execute parts of this. This is complementary of the ui-specific-layout-js, which can
                ;; only be an external js file. This is inline javascript
                ("valid javascript. This javascript is added to the head of the page, just before the body."

                 additional-header-js-content nil :settable)


                ("Absolute URI in the browser.
This is additional JavaScript that needs to be loaded in order to initiate the layout of a user 
interface. Defaults to nil."
                 ui-specific-layout-js nil :settable)


                
                
                ;;(respondent (the bashee) :defaulting) 
		(respondent (the bashee))
                
                )

  
  :trickle-down-slots (respondent)
  
  
  :computed-slots (

                   
                   
                   ("String of HTML. Provides the developer control links for current sheet."
		    development-links
		    (with-cl-who-string () (write-the development-links))))

  :hidden-objects
  ((standard-javascript-section
    :type 'sheet-section
    :js-to-eval :parse
    :inner-html
    (with-cl-who-string (:indent t)
      (when (the use-jquery?)
	(htm 
	 ((:script :src (format nil "~a/static/3rdpty/jquery/js/jquery.min.js"
				(the proxy-prepend))))
	 ((:script :src (format nil "~a/static/3rdpty/jquery/js/jquery-ui.min.js"
				(the proxy-prepend))))
	 ((:script :src (format nil "~a/static/3rdpty/jquery/js/jquery.layout.min.js"
				(the proxy-prepend))))
	 ((:script :src (format nil "~a/static/3rdpty/jquery/js/superfish.min.js"
				(the proxy-prepend))))
	 ((:script :src (format nil "~a/static/3rdpty/jquery/js/jquery.bgiframe.js"
				(the proxy-prepend))))))
      
      (when (the use-x3dom?)
	(htm ((:script :src (if (the local-assets?)
				(format nil "~a/static/3rdpty/x3dom/x3dom.js"
					(the proxy-prepend))
				"https://www.x3dom.org/download/1.7.2/x3dom.js")
		       :id "x3dom_script"))
	     #+nil
	     ((:link :href (if (the local-assets?)
			       (format nil "~a/static/3rdpty/x3dom/x3dom.css"
				       (the proxy-prepend))
			       "https://www.x3dom.org/download/1.7.2/x3dom.css")
		     :rel "stylesheet"))))


      (when (the use-svgpanzoom?)
	(htm ((:script
	       :id "svg-panzoom"
	       :src (if (the local-assets?)
			(format nil "~a/static/3rdpty/svgpanzoom/svg-pan-zoom.min.js"
				(the proxy-prepend))
			"https://cdn.jsdelivr.net/npm/svg-pan-zoom@3.5.0/dist/svg-pan-zoom.min.js")))))
      

      (when (the use-fontawesome?)
	(htm ((:link :id "fontawesome-css"
		     :rel "stylesheet"
		     :href (if (the local-assets?)
			       (format nil "~a/static/3rdpty/fa/css/all.min.css"
				       (the proxy-prepend))
			       "https://use.fontawesome.com/releases/v5.3.1/css/all.css")
		     :integrity (unless (the local-assets?)
				  "sha384-mzrmE5qonljUremFsqc01SB46JvROS7bZs3IO2EmfFsd15uHvIt+Y8vEf7N7fWAU")
		     :crossorigin "anonymous"))))

      (when (the use-anyresize?)
	(htm ((:script
	       :id "anyresize-script"
	       :src (if (the local-assets?)
			(format nil
				"~a/static/3rdpty/resize/any-resize-event.js"
				(the proxy-prepend))
			"https://is.gd/sAeEPt")))))

      (when (the use-ajax?)
	(htm
	 ((:script) (fmt "~%var gdliid = '~a';" (the instance-id)))

	 ((:script :src
		   ;;"/static/gwl/js/gdlajax1595.js"
		   (if (the local-assets?)
		       (format nil "~a/static/gwl/js/gdlajax~a.js"
			       (the proxy-prepend) 1595)
		       (format nil "https://genworks.com/static/gwl/js/gdlajax~a.js"
			       1595))))))
      
      (when (the ui-specific-layout-js)
	(htm
	 ((:script :type "text/javascript"
		   :src (the ui-specific-layout-js))))))))
  

  :functions ((prepend-url-depth
	       (string)
	       (prepend-url-depth string (the url-depth)))

	      (back-link 
	       (&key (display-string "&lt;-Back"))
	       (w-c-w-s 
                   () 
                   ((:a :href (the return-object url)) (str display-string))))
              
	      (update-root! ()
			    (when (search "sessions" (the url))
			      (unpublish-instance-urls
			       (the instance-id) (the url)))

			    (the root update!)
			    
			    (the url)
			    
			    )

	      ;; Does nothing since 2026-11-20: the list it emptied is gone.
	      ;; Kept so that a page whose own body calls it still renders.
	      (reset-html-sections! 
	       ()
	       nil
	       )
              
	      (self-link 
	       (&key (display-string (the strings-for-display))
		     (display-color nil)
		     (target nil)
		     (title nil)
		     class id
		     on-click
		     on-mouse-over on-mouse-out
		     local-anchor)
	       (with-cl-who-string () 
                 (write-the (self-link 
			     :display-string display-string
			     :display-color display-color
			     :target target 
			     :title title
			     :class class
			     :id id
			     :on-click on-click
			     :on-mouse-over on-mouse-over
			     :on-mouse-out on-mouse-out
			     :local-anchor local-anchor))))
              
	      (set-self () 
                        (if *break-on-set-self?*
			    (progn (set-self self)
                                   (let ((*package* (symbol-package (the type)))) (break)))
			    (progn
			      (set-self self))))

	      ("Void. This is a hook function which applications can use to restore automatically 
from a saved snapshot file."
	       custom-snap-restore!
	       ())))

(in-package :gwl)

(define-lens (html-format base-ajax-sheet)()
  
  :output-functions
  ((main-sheet
    ()
    (with-cl-who ()
      (str (the doctype-string))
      ((:html :lang "en" :class (the html-class))
       ((:head :class (the head-class))
	(:title (str (the title)))
        (:meta :charset "UTF-8")
        (when (the include-default-favicon?)
          (htm (:link :rel "icon" :type "image/x-icon"
		      :href (format nil "~a/static/gwl/images/favicon.ico"
				    (the proxy-prepend)))))
        (when (the additional-header-content) (str (the additional-header-content)))
        (str (the standard-javascript-section main-div))
        (when (the additional-header-js-content)
          (str (the additional-header-js-content))))
       
       ((:body :class (the body-class)
	       :onpageshow (the body-onpageshow)
               :onload (the body-onload)
	       :onresize (the body-onresize))

        (str (the main-sheet-body))
        
        #+nil
        ((:div :id (the dom-id))
         (str (the main-sheet-body))
         )
        ))))

   
   (development-links 
    ()
    (with-cl-who ()
      (:p (write-the update-full-link)
          " | "
          (write-the break-link)
          
          )))
   
   (self-link
    (&key (display-string (the strings-for-display))
          (display-color nil)
          (target nil)
          (title nil)
          class id
          on-click
          on-mouse-over on-mouse-out
          local-anchor)
    (with-cl-who ()
      ((:a :href (if local-anchor (format nil "~a#~a" (the url) local-anchor) (the :url))
           :target target 
           :onmouseover on-mouse-over 
           :onmouseout on-mouse-out
           :title title
           :class class
           :onclick on-click
           :id id)
       (if display-color
           (htm ((:font :color display-color) (str display-string)))
           (htm (str display-string))))))
   
   
   (break-link
    (&key (display-string "SetSelf"))
    (with-cl-who ()
      ((:span :style "color: blue; cursor: pointer;" :onclick (the (gdl-ajax-call :function-key :set-self)))
       (str display-string))))
   

   (update-full-link 
    ()
    (with-cl-who ()
      ((:span :style "color: blue; cursor: pointer;"
              :onclick (string-append
			(the (gdl-sjax-call :function-key :update-root!))
			;;
			;; FLAG -- is below really not needed? 
			;;
                        " location.reload(true);"
                        ))
       "Update!")))


   
   (main-sheet-body
    ()
    (with-html-output (*stream*)
      "No Body has been defined."))))







;;; Define the new base-html-page class that extends base-ajax-sheet with modern naming
;; and additional functionality

;;
;; Where the two X3D browsers come from: the page's head when it loads
;; one eagerly (use-x3dom?, use-x-ite?), and a viewport renderer that
;; loads it the first time a pane needs it (GDL.requireScript, in
;; *viewport-renderers-js-baseline*) on a page that did not.
;;
(defun x3dom-script-url (local-assets?)
  (if local-assets? "/static/3rdpty/x3dom/x3dom.js" "https://www.x3dom.org/download/1.8.3/x3dom.js"))

(defun x3dom-css-url (local-assets?)
  (if local-assets? "/static/3rdpty/x3dom/x3dom.css" "https://www.x3dom.org/download/1.8.3/x3dom.css"))

(defun x-ite-script-url (local-assets?)
  (if local-assets? "/static/3rdpty/x_ite/x_ite.min.js" *x-ite-url*))

(define-object base-html-page (base-ajax-sheet)
  :input-slots
  ((doctype-string (call-next-method))
   (head-class (call-next-method))
   (title (call-next-method))
   ("String of HTML. If you override, consider string-appending yours to (call-next-method)."
    additional-header-content
    (with-lhtml-string ()
      (:meta :name "viewport" :content "width=device-width, initial-scale=1, shrink-to-fit=no")))

   (local-assets? t)
   ("Boolean. When true, x3dom (834 KB) is loaded in the head.  A
viewport-html-div pane rendering :x3dom loads it itself the first time it
is needed when the page did not, so a page whose panes may never be
shaded can say nil and spare the weight.  Defaults to t."
    use-x3dom? t)
   ("Boolean. When true, the X_ITE X3D browser script (*x-ite-url*) and its
GWL helper are loaded in the head, so viewport-html-div can render with
:image-format :x-ite -- the second X3D renderer, and the one with WebXR.
Without it a pane rendering :x-ite loads both the first time it is needed.
Defaults to nil."
    use-x-ite? nil)
   (use-svgpanzoom? t)
   (use-tailwind? t)
   (use-fontawesome? nil)
   (use-anyresize? nil)
   (use-ajax? t)
   
   ("String of HTML. The main body of the page. 
This can be specified as input or overridden in subclass, otherwise it defaults
to the content produced by the :output-function of the same name 
in the applicable lens for html-format."
    body "Empty Page Body")

   (body-attributes (list :class (the body-class)
                          :onpageshow (the body-onpageshow)
                          :onload (the body-onload)
                          :onresize (the body-onresize)))
   #+nil
   (body-class (string-append
		"h-dvh overflow-hidden "
		;;"min-h-dvh overflow-hidden"
		(call-next-method)))
   
   (body-onpageshow (call-next-method))
   (body-onload (call-next-method))
   (body-onresize (call-next-method))
   (html-class (call-next-method))
   (lang "en")
   (charset "UTF-8")
   (favicon-type "image/x-icon")
   (favicon-path "/static/gwl/images/favicon.ico"))

  :computed-slots
  ((main-sheet (with-lhtml-string ()
                 (str (the doctype-string))
                 ((:html :lang (the lang) :class (the html-class))
                  ((:head :class (the head-class))
                   (:title (str (the title)))
                   (:meta :charset (the charset))
                   (:link :rel "icon" :type (the favicon-type)
			  :href (the favicon-path))
		   (cond
		     ((and (the use-tailwind?) (the tailwind-css-ref))
		      (htm (:link :rel "stylesheet" :href (the tailwind-css-ref))))
		     ((the use-tailwind?)
		      (htm (:script :src "https://cdn.tailwindcss.com"))))
		   
                   (str (the additional-header-content))
                   (when (the use-x3dom?)
	             (htm (:script :src (x3dom-script-url (the local-assets?))
		                    :id "x3dom_script")
			  (:link :rel "stylesheet" :href (x3dom-css-url (the local-assets?)))))
                   (when (the use-x-ite?)
                     (htm (:script :src (x-ite-script-url (the local-assets?))
                                   :id "x-ite_script")
                          (:script (str (gwl-x-ite-helper/script)))))
                   (when (the use-svgpanzoom?)
	             (htm ((:script
	                    :id "svg-panzoom"
	                    :src (if (the local-assets?)
			             "/static/3rdpty/svgpanzoom/svg-pan-zoom.min.js"
			             "https://cdn.jsdelivr.net/npm/svg-pan-zoom@3.6.1/dist/svg-pan-zoom.min.js")))))
                   (when (the use-fontawesome?)
	             (htm ((:link :id "fontawesome-css"
		                  :rel "stylesheet"
		                  :href (if (the local-assets?)
			                    "/static/3rdpty/fa/css/all.min.css"
			                    "https://use.fontawesome.com/releases/v5.3.1/css/all.css")
		                  :integrity (unless (the local-assets?)
				               "sha384-mzrmE5qonljUremFsqc01SB46JvROS7bZs3IO2EmfFsd15uHvIt+Y8vEf7N7fWAU")
		                  :crossorigin "anonymous"))))
                   (when (the use-anyresize?)
	             (htm ((:script :id "anyresize-script"
		                    :src (if (the local-assets?)
				             "/static/3rdpty/resize/any-resize-event.js"
				             "https://is.gd/sAeEPt")))))
                   (when (the use-ajax?)
	             (htm
	              ((:script) (fmt "~%var gdliid = '~a';" (the instance-id)))
	              ((:script :src (if (the local-assets?)
			                 "/static/gwl/js/gdlajax1599.js"
			                 "https://genworks.com/static/gwl/js/gdlajax1599.js")))
		      (:script (str (gwl-ajax-helper/script)))
		      

		      ))

		   (when (or (the use-x3dom?) (the use-svgpanzoom?))
		     (htm
		      (:script (str (gwl-clean-helper/script)))))


		   )

                  ((:body :class (the body-class)
	                  :onpageshow (the body-onpageshow)
                          :onload (the body-onload)
	                  :onresize (the body-onresize))
                   
                   (str (the body))))))

   (viewport-renderers-js-baseline *viewport-renderers-js-baseline*)

   )

  :functions
  ((write-html-sheet
    ()
    ;; The sheet itself is a cached computed-slot -- deliberately, it is
    ;; the whole page -- so anything that varies per REQUEST cannot be
    ;; written into it.  For a shared instance the cache typically dates
    ;; from the publish-time warm crawl, which has no request at all.
    ;;
    ;; gdlBackend is exactly such a value: the Cyclops backend chain this
    ;; particular request arrived under.  Emitting it lets gdlAjax calls
    ;; carry the chain, which is how a shared instance establishes proxy
    ;; affinity -- a minted session gets the same thing from its redirect,
    ;; and a shared instance has no redirect to carry it.
    ;;
    ;; So it rides in here, spliced into the head of the cached sheet on
    ;; the way out.  No chain (a direct, unproxied hit) means no search
    ;; and no splice: byte-identical to writing the sheet straight out.
    (with-format (html-format *html-stream*)
      (let* ((sheet (the main-sheet))
             (chain (and (the use-ajax?) (safe-cyclops-backend-chain)))
             (position (and chain (search "</head>" sheet :test #'char-equal))))
        (if position
            (progn
              (write-string sheet *html-stream* :end position)
              (format *html-stream* "<script>var gdlBackend = '~a';</script>" chain)
              (write-string sheet *html-stream* :start position))
            (write-string sheet *html-stream*)))))



   (register-session-local-published-url!
     (url)
     (with-session-registries
       (pushnew url
                (gethash (instance-key (the instance-id)) *url-hash-table*)
                :test #'string-equal))
     url)

    (session-local-directory-url
     (mount-name destination)
     (unless (and destination (probe-file destination))
       (error "Session-local asset directory for ~a is not available: ~s"
              mount-name destination))
     (let* ((segment (string-right-trim "/" (string-left-trim "/" mount-name)))
            (prefix (format nil "/sessions/~a/~a/" (the instance-id) segment))
            (destination-name (namestring (probe-file destination))))
       (gwl:with-all-servers (server)
         (let ((key (list server prefix destination-name)))
           ;; looked up, published and noted in one step, under the
           ;; registries' lock
           (with-session-registries
             (unless (gethash key *session-local-published-directories*)
               (publish-directory :prefix prefix
                                  :server server
                                  :destination destination-name)
               (setf (gethash key *session-local-published-directories*) t)))))
       (the (register-session-local-published-url! prefix))))

    (session-local-file-url
     (mount-name file)
     (unless (and file (probe-file file))
       (error "Session-local asset file for ~a is not available: ~s"
              mount-name file))
     (let* ((segment (string-left-trim "/" mount-name))
            (url (format nil "/sessions/~a/~a"
                         (the instance-id)
                         segment))
            (file-name (namestring (probe-file file))))
       (gwl:with-all-servers (server)
         (let ((key (list server url file-name)))
           (with-session-registries
             (unless (gethash key *session-local-published-files*)
               (publish-file :path url
                             :server server
                             :file file-name)
               (setf (gethash key *session-local-published-files*) t)))))
       (the (register-session-local-published-url! url))))


   ))


;;; Modern naming and additional utility classes for Gendl 1595

;; Create base-html-div as a replacement for sheet-section
(define-object base-html-div (sheet-section)
  :computed-slots ((div (the main-div))))

#+nil
;; Create viewport-html-div for 3D visualization in a page section
(define-object viewport-html-div (base-html-div)
  :input-slots ((display-list-objects nil) (display-list-object-roots nil))
  :objects ((view-object :type 'web-drawing
                         :objects (the display-list-objects)
                         :object-roots (the display-list-object-roots))))

;; Utility functions for file/directory publishing
(defun publish-relative-file (&key home relative (path (string-append "/" relative)))
  (let ((file (probe-file (merge-pathnames relative home))))
    (if file (setq file (namestring file))
        (error "Trying to publish ~a but it cannot be found.~%" file))
    (publish-file :path path :file file) path))

(defun publish-relative-directory
    (&key home relative
       (prefix (string-append "/" (subseq relative 0 (1- (length relative))))))
  (let ((relative-namestring (namestring relative)))
    (unless (eql (aref relative-namestring (1- (length relative-namestring))) #\/)
      (error "Relative name must end with a slash (\"/\"), but ~a does not"
	     relative-namestring)))
  (let ((destination (probe-file (merge-pathnames relative home))))
    (if destination (setq destination (namestring destination)) 
        (error "Trying to publish ~a but it cannot be found.~%" destination))

    (print-variables destination prefix)
    
    (publish-directory :prefix prefix :destination destination) prefix))

;; Define with-form-string macro
(defmacro with-form-string
    ((&key id name enctype target requestor on-submit local-anchor indent class) &body body)
  (let ((fixed-prefix (gensym)))
    `(let ((,fixed-prefix (let ((prefix (the fixed-url-prefix)))
			    (and prefix (string-append "/" prefix)))))
       (with-lhtml-string (:indent ,indent)
         (:form :method :post
                :id ,(or id `(format nil "~a-form" (the root-path-string)))
                :name ,(or name `(format nil "~a-form" (the root-path-string)))
                :action (string-append (or ,fixed-prefix "")
                                 (format nil "/answer?iid=~a~a"
                                         (the instance-id)
                                         ,(if local-anchor
                                                 `(if ,local-anchor (format nil "#~a" ,local-anchor) "")
                                                 "")))
                :enctype ,enctype :target ,target :class ,class
                ;; On a page that takes no forms (the root sheet's
                ;; respond-to-forms? nil) the form itself is never sent:
                ;; its fields go by gdlAjax as they change, and Enter in
                ;; one of them only ends the edit.
                :onsubmit (or ,on-submit
                              (unless (handler-case (the root respond-to-forms?)
                                        ;; a root that is no sheet: forms as ever
                                        (error () t))
                                "if (document.activeElement) document.activeElement.blur(); return false;"))
                (:input :type :hidden :name :|requestor|
		 :value ,(if (null requestor) `(the url-encoded-root-path)
                             `(the-object ,requestor url-encoded-root-path)))
                (:input :type :hidden :name :|iid| :value (the instance-id))
                ,@body)))))

;; Export the new symbols
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(base-html-page base-html-div viewport-html-div with-lhtml-string with-form-string
            publish-relative-file publish-relative-directory) :gwl))

(unless (fboundp 'gwl-clean-helper/script)
  (defun gwl-clean-helper/script ()
    "Stub, full version defined in gwl-graphics/gwl/source/viewport-javascript-support.lisp."
    ""))

(unless (fboundp 'gwl-x-ite-helper/script)
  (defun gwl-x-ite-helper/script ()
    "Stub, full version defined in gwl-graphics/gwl/source/viewport-renderer-x-ite.lisp."
    ""))



