;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :common-lisp-user)


(defpackage :gendl-boot (:export #:system-description #:system-home))

(eval-when (:compile-toplevel :load-toplevel :execute)
  #-(or allegro lispworks sbcl ccl abcl clisp clasp egcl ecl dotcl)   (error "

D'oh! GenDL is not yet supported on ~a. If you would like to try porting it, start with this file,
gdl/base/common/genworks.lisp. 
Also, PortableAllegroserve is needed for the web framework. 
If you are interested in this effort we would love to hear from you at open-source@genworks.com.

" (lisp-implementation-type))

  
  ;;
  ;; Copied here from ./genworks.lisp for bootstrapping purposes. 
  ;;
  (defun gendl-boot:system-description (system-designator &optional (errorp t))
    (let (description (home (gendl-boot:system-home system-designator errorp)))
      (when home 
	;; description.sexp since 2026-10-07; description.isc read for compatibility
	(let ((description-file (or (probe-file (merge-pathnames "description.sexp" home))
				    (probe-file (merge-pathnames "description.isc" home)))))
	  (when description-file
	    (setq description
		  (with-open-file (in description-file) (read in))))))
      (or description (format nil "~a Subsystem" system-designator))))


  (defun gendl-boot:system-home (system-designator &optional (errorp t))
    (if (find-package :asdf)
	(funcall (read-from-string "asdf:system-source-directory") system-designator)
	(when errorp (error "~&glisp:system-home was called, but cannot function because asdf is not loaded.~%")))))



(defpackage :gendl
  ;;
  ;; FLAG -- intention is to change this to :base eventually ---
  ;; "gendl" is name of overall system.
  ;;
  (:nicknames :gdl :genworks :base)
  (:documentation #.(gendl-boot:system-description :base))
  (:use :common-lisp)
  (:shadow #:the)
  (:export #:%bottom-margin%
           #:%left-margin%
           #:%paper-height%
           #:%paper-width%
           #:%projection-vector%
           #:%view-plane-inverse%
           #:%view-plane-normal%
           #:*%format%*
           #:*allowed-part-documentation-keywords*
	   #:*bias-to-double-float?*
           #:*color-table*
           #:*color-table-decimal*
           #:*colors-default*
           #:*compile-circular-reference-detection?*
           #:circular-reference
           #:circular-reference-chain
           #:circular-reference-complete?
           #:*slot-reentry-limit*
           #:*compile-dependency-tracking?*
           #:*compile-documentation-database?*
           #:*compile-for-dgdl?*
           #:*compile-source-code-database?*
           #:*compile-structural-thread-safety?*
           #:*compile-with-dependency-recording?*
           #:*current-version*
           #:*curve-chords*
           #:*display-controls*
           #:*dummy-version*
           #:*ensure-lists-when-bashing?*
           #:*error-on-reserved-words?*
           #:*force-restore-slot-default?*
	   #:*override-non-settables?*
           #:non-settable-slot
           #:non-settable-slot-warning
           #:non-settable-object
           #:non-settable-slot-name
           #:non-settable-value
           #:*non-settable-set-hook*
           #:*identity-messages*
           #:*non-settable-sets*
           #:non-settable-sets
           #:clear-non-settable-sets
           #:%note-non-settable-set%
           #:set-inside-computation-warning
           #:set-inside-computation-operation
           #:set-inside-computation-object
           #:set-inside-computation-slot
           #:set-inside-computation-computing-object
           #:set-inside-computation-computing-slot
           #:*set-inside-computation-warnings*
           #:*set-inside-computation-hook*
           #:*sets-inside-computations*
           #:sets-inside-computations
           #:clear-sets-inside-computations
           #:*gdl-init-functions*
	   #:*gendl-version*
	   #:*gendl-patch-level*
           #:*ghostscript-path*
           #:*gs-path*
	   #:*sort-children?*
           #:*load-documentation-database?*
           #:*load-source-code-database?*
           #:*out-of-bounds-sequence-reference-action*
           #:*paper-size-plist*
           #:*paper-size-table*
           #:*patch-fasls*
           #:*patches-root-dir-default*
           #:*recompile-gdl?*
           #:*remember-previous-slot-values?*
           #:*report-gdl-redefinitions?*
           #:*reserved-word-protected-packages*
           #:*retain-object-identity-on-type-change?*
           #:*rgb-cube-colors*
           #:*run-with-circular-reference-detection?*
           #:*run-with-dependency-recording?*
           #:*run-with-dependency-tracking?*
           #:*run-with-structural-thread-safety?*
           #:*skin*
           #:*stream*
           #:*ui-server*
           #:*undeclared-parameters-enabled?*
	   #:*with-format-external-format*
	   #:*with-format-element-type*
           #:*zero-epsilon*
           #:+kappa+
           #:+phi+
           #:2pi
	   #:add-godparent
           #:alist2plist
           #:always
           #:append-elements
           #:assembly-leaf-mixin
           #:assembly-node-mixin
           #:base-format
           #:base-rule-object
           #:base-spec-sheet
           #:binary-search
           #:cl
           #:cl-dir
           #:cl-lite
           #:clean
           #:clean-dir
           #:copy-files-to
           #:cyclic-nth
           #:decode-for-http
           #:defaulting
           ;;#:defcompanion
           #:define-color-set
           #:define-colored-icon
           #:define-format
           #:define-icon
           #:define-lens
           #:define-object
           #:define-object-amendment
           #:define-object-documentation
	   #:define-object-macro-toplevel
           #:define-package
           #:define-skin
           #:define-view
           #:definition-source
           #:definition-source-string
           #:definition-tree
           ;;#:defpart
           ;;#:defwriter
           #:distribute
           #:distribute-dir
           #:div
	   #:dumplisp
	   #:dump-image
           #:encode-for-http
           #:ensure-list
           #:evaluate
           #:evaluate-object
	   #:evaluate-if-handled
           #:expandit
           #:find-messages-used-by
           #:find-messages-which-use
           #:flatten
           #:format-slot
           #:fround-to-nearest
	   #:gdl-app
           #:gdl-class
           #:gdl-format-class
           #:gdl-format-symbol
           #:gdl-object-symbol
           #:gdl-object-symbol
           #:gdl-remote
           #:gdl-skin-class
           #:get-version
           #:gendl-development-system
           #:gendl-runtime-system
           #:half
           #:ignore-errors-with-backtrace
           #:*gdl-message-categories*
           #:class-child-specs
           #:class-computed-slot-specs
           #:class-format-specs
           #:class-input-specs
           #:class-method-specs
           #:class-source-location
           #:clean-docstring-text
           #:collect-class-messages
           #:extract-docstring-type-sentence
           #:gdl-classes-in-precedence
           #:index-filter
           #:introspect-object-class
           #:parse-docstring-sections
	   #:inverted-readtable
           #:iso-8601-date
           #:local-timezone
	   #:universal-time-from-iso-8601
	   #:universal-time-to-plist
	   #:keywordize-plist
           #:lastcar
           #:least
           ;;#:let-streams
           #:list-elements
           #:list-hash
           #:list-of-numbers
	   #:*allow-nil-list-of-numbers?*
           #:list-of-n-numbers
           #:lookup-color
	   #:load-glime
	   #:load-quicklisp
	   #:load-hotpatches
	   #:*quicklisp-home*
           #:make-canonical-part
           #:make-keyword
	   #:ensure-keyword
	   #:make-gdl-app
           #:make-gdl-app-platform-info
           #:supported-make-gdl-app-platforms
           #:current-make-gdl-app-platform
           #:discover-runtime-foreign-libraries
           #:initialize-runtime-native-libraries
           #:build-asdf-bundle
           #:make-keyword-sensitive
           #:make-object
           #:make-part
           #:make-self
           #:mapsend
           #:maptree
           #:match-regexp*
           #:max-of-elements
           #:merge-common-keys
           #:message-popup
           #:min-max-search
           #:min-of-elements
           #:most
           #:near-to?
           #:near-zero?
           #:never
           #:null-object
           #:null-part
           #:number-format
           #:number-round
	   #:one-line
           #:peruse-file
           #:pi/2
           #:plist-keys
           #:plist-values
           #:print-hash
           #:print-messages
           #:print-variables
           #:with-trace
           #:quantification
           #:query-collect
	   #:query-license-server
           #:read-safe-string
           #:read-snapshot
           #:readable-expression
           ;;#:record-source-file
	   #:register-init-function
           #:remote-object
           #:remove-plist-key
	   #:remove-plist-entry
           #:remove-plist-keys
           #:replace-substring
           #:restore-ui-object
	   #:reset-glm
           #:retitle-emacs
           #:retrieve
           #:rgb-cube-colors
           #:round-to-nearest
           #:safe-float
           #:safe-sort
           #:self
           #:send
           #:series
           #:set-format-slot
           #:set-self
           #:split
           #:standard-query
	   #:start-gendl!
           #:start-gdl!
           #:status-message
           #:string-append
           #:sum-elements
           #:tak
           #:the
           #:the-child
           #:the-element
           #:the-object
	   #:theo
	   #:thec
	   #:le
           #:to-double-float
           #:to-single-float
           #:traverse-tree
           #:twice
           #:undefine-object
           #:update
           #:update-gdl
	   #:update-gendl
           #:vanilla-mixin
           #:vanilla-mixin*
           #:vanilla-remote
           #:version-sequence
           #:with-error-handling
           #:with-format
	   #:with-writer
           #:with-format-slots
           #:with-oracle
           #:with-version
           #:write-env
           #:write-objects
           #:write-plist
           #:write-the
           #:write-the-object
           #:xml-reader
           #:^2
	   #:room-report
	   #:*newspace*
	   #:*oldspace*
	   #:*onclick-function*
	   #:*already-loaded-systems*
	   #:*loaded-hotpatches*
	   #:*packages-to-lock*
	   #:*patch-url-base*
	   #:*warn-on-invalid-toplevel-inputs?
	   #:*invalid-aggregate-behavior*
	   ;; the kernel switch (base/macros/source/kernel.lisp)
	   #:*kernel*
	   #:register-kernel
	   #:call-next-message
	   ))


#-(or allegro lispworks sbcl ccl abcl ecl clasp clisp egcl dotcl) (error "Need package for mop:validate-superclass for currently running lisp.~%")
(defpackage :com.genworks.lisp
  (:documentation #.(gendl-boot:system-description :glisp))
  (:use :common-lisp)
  (:shadow #:intern)
  (:nicknames :glisp)
  (:import-from #+(or allegro abcl) :mop #+lispworks :hcl #+sbcl :sb-mop  #+ccl :ccl #+(or ecl clasp clisp) :clos
                #+egcl :egcl-mop #+dotcl :dotcl-mop
		#:validate-superclass)
  (:export 
   ;;
   ;; Some implemented in gendl/base/source/genworks.lisp, the rest 
   ;; in gendl/glisp/source/genworks.lisp.
   ;;
   ;; FLAG -- alphabetize all these here in this package export list.
   ;;
   #:*external-text-format*
   #:*text-element-type*
   #:*gdl-home*
   #:*gendl-home*
   #:*gdl-program-home*
   #:*gendl-program-home*
   #:*genworks-source-home*
   #:*gendl-source-home*
   #:*gdl-source-home*
   #:basic-command-line-arguments
   #:begin-redefinitions-ok
   #:class-precedence-list
   #:generic-function-methods
   #:compact-hash-table
   #:current-directory
   #:define-constant
   #:direct-superclasses
   #:direct-superclass-names
   #:display-startup-banner
   #:end-redefinitions-ok
   #:ensure-string
   #:eql-specializer
   #:executable-homedir-pathname
   #:featurep
   #:finalize-class-tree
   #:find-feature-version
   #:gl-class-name
   #:gl-method-specializers
   #:hex-string-to-integer
   #:intern
   #:load-swank
   #:make-sans-value-equalp-hash-table
   #:make-sans-value-hash-table
   #:make-weak-hash-table
   #:make-versioned-features
   #:set-default-character-width
   #:set-default-float-format
   #:with-default-float-format
   #:set-default-package
   #:set-defpackage-behavior
   #:set-local-compiler-tweaks
   #:set-features
   #:set-settings
   #:set-window-titles
   #:sexpr-from-file
   #:source-pathname
   #:find-definition-pathname
   #:system-description
   #:system-home
   #:set-genworks-source-home-if-known
   #:upcase
   #:validate-superclass
   #:with-definition-unit
   #:without-package-variance-warnings
   #:w-o-interrupts
   #:with-lock-held
   #:make-lock
   #:with-uninterrupted-cleanup
   #:without-interrupts
   #:*interrupts-deferred?*
   #:iterating
   #:*iteration-arms*
   #:*iteration-style*
   #:both-iteration-styles
   #:iteration-styles-differ
   #:iteration-styles-untested
   #:cas-svref
   #:cas-car
   #:cas-cdr
   #:atomic-exchange-car
   #:atomic-push-car
   #:make-recursive-lock
   #:with-recursive-lock-held
   #:current-thread
   #:thread-yield
   #:xref-off
   #:xref-on
	     
   #:*fasl-extension*
   #:concatenate-fasls
   #:directory-list
   #:file-directory-p
   #:run-command
   #:temporary-folder
   #:*temporary-folder-function*
   #:*utf-16-ef*
   #:temporary-file
   #:unique-name

   #:find-gs-path
   #:get-pid
   #:run-gs
   #:set-gs-path
   #:run-program	     
   #:run-shell-command	     

   #:*enable-utf8?*
   #:*base64-encode-func*
   #:*base64-decode-func*
   #:class-slots
   #:gc-full
   #:get-backtrace
   #:initialize-multiprocessing
   #:local-port
   #:match-regexp
   #:patches-dir
   #:process-run-function
   #:remote-host
   #:local-host
   #:replace-regexp
   #:room-report
   #:slot-definition-name
   #:snap-folder
   #:socket-bytes-written
   #:split-regexp
   #:with-heuristic-case-mode
   #:with-timeout-sym
   #:with-timeout
   #:call-with-deadline
   #:with-deadline
   #:without-redefinition-warnings


   #:close-old-areas
   #:open-old-areas
   #:get-mem-info
   #:gc-scavenge


   #:copy-directory
   #:copy-file
   #:delete-directory-and-files
   #:dump-memory
   #:implementation-identifier
   #:next-datestamp

   #:autoloaded-packages
   #:package-documentation
   #:function-documentation
   #:variable-documentation

   #:parse-xml

   #:rsync

   #:setuid
   #:getuid
   #:setgid

   #:send-letter
   #:http-request
   #:http-backend
   #:*http-backend*
   #:copy-file

   #:increment-object-counter

   ))

(defpackage :geom-base
  (:use :common-lisp :gdl)
  (:shadowing-import-from :gdl #:the)
  (:documentation #.(gendl-boot:system-description :geom-base))
  (:export #:keyed-transform*vector
	   #:with-translated-state
	   #:svg
	   #:*sample-drawing-format*
	   #:*svg-translation*
	   #:make-vector
	   #:make-point
	   #:apply-make-point
	   #:merge-display-controls
	   #:*nominal-x-vector*
	   #:*nominal-y-vector*
	   #:*nominal-z-vector*
	   #:*nominal-x-vector-r*
	   #:*nominal-y-vector-r*
	   #:*nominal-z-vector-r*
	   #:*trimetric-normal-vector*
	   #:*trimetric-normal-vector-left*
	   #:*trimetric-normal-vector-right-rear*
	   #:*trimetric-normal-vector-left-rear*
	   #:*left-handed-transform?*
	   #:+lh-identity-matrix+
	   #:+nominal-origin+
	   #:*standard-views*
	   #:point-expression   
	   #:+postnet-bits+   
	   #:*hash-transforms?*
	   #:*unit-length-epsilon*
	   #:*angle-epsilon*
	   #:get-x
	   #:get-y
	   #:get-z
	   #:get-w
	   #:get-u
	   #:get-v
	   #:determinant
	   #:subtract-vectors
	   #:add-vectors
	   #:3d-distance
	   #:scalar*vector
	   #:matrix*vector
	   #:transpose-matrix
	   #:multiply-matrices
	   #:dot-vectors
	   #:alignment
	   #:make-transform
	   #:angle-between-vectors-d
	   #:angle-between-vectors
	   #:unitize-vector
	   #:orthogonal-component
	   #:same-direction-vectors?
	   #:parallel-vectors?
	   #:reverse-vector
	   #:cross-vectors
	   #:length-vector
	   #:zero-vector?
	   #:degree
	   #:radians-to-degrees
	   #:radians-to-grads
	   #:translate-along-vector
	   #:array-to-list
	   #:coincident-point?
	   #:projected-vector
	   #:rotate-point-d
	   #:rotate-point
	   #:rotate-vector
	   #:rotate-vector-d
	   #:inter-circle-sphere
	   #:inter-line-sphere
	   #:inter-line-plane
	   #:inter-line-line
	   #:translate
	   #:create-obliqueness
	   #:proj-point-on-line
	   #:pythagorize
	   #:roll
	   #:rotation
	   #:transform-and-translate-point
	   #:transform-numeric-point
	   #:quaternion-to-rotation
	   #:quaternion-to-matrix
	   #:matrix-to-quaternion
	   #:matrix-to-rotation
	   #:normalize-quaternion
	   #:degrees-to-radians
	   #:acosd
	   #:asind
	   #:atand
	   #:midpoint
	   #:between?
	   #:curve-parameter-<
	   #:roughly-aligned-vectors?
	   #:distance-to-line
	   #:equi-space-points
	   #:sort-points-along-vector
	   #:bounding-box-from-points
	   #:flatten-lines
	   #:flatten-curves
	   #:point-on-plane? 
	   #:point-on-vector?

	   #:arc
	   #:base-object
	   #:base-coordinate-system
	   #:base-geometry-object
	   #:bezier-curve
	   #:box
	   #:bbox
	   #:c-cylinder
	   #:circle
	   #:cone
	   #:cylinder
	   #:ellipse
	   #:global-filleted-polygon-projection
	   #:global-filleted-polyline
	   #:global-polygon-projection
	   #:ifs-output-mixin
	   #:global-polyline
	   #:graph
	   #:l-line
	   #:null-geometric-object
	   #:outline-specialization-mixin
	   #:point
	   #:route-pipe
	   #:sphere
	   #:spherical-cap
	   #:torus
	   #:cut-cylinder	 ;;do later
	   #:filleted-polyline	 ;; do later
	   #:line		 ;;do later
	   #:point 
	   #:polyline		  ;; do later
	   #:polygon-projection	  ;;do later
           
	   #:points-display
           
	   #:note
	   #:text-block
	   #:text-lines
	   #:typeset-block
	   #:typeset-blocks
	   #:base-drawing
	   #:base-view
	   #:document
	   #:horizontal-dimension
	   #:parallel-dimension
	   #:vertical-dimension
	   #:label
	   #:linear-dimension
	   #:leader-line
           
	   #:dxf
	   #:obj
	   #:pdf-multipage
	   #:pdf
	   #:pdf-raw
	   #:png
	   #:jpeg
	   #:vrml
	   #:x3d
	   #:scad
	   #:usd
	   #:write-usd
	   #:usd-string
	   #:usdz-octets
	   #:write-usdz
	   #:pack-usdz
	   #:verify-usdz-octets
	   #:*usd-default-color*
	   #:*usd-default-meters-per-unit*
	   #:*usd-default-representation*
	   #:*usd-default-sections*
	   #:*usd-default-min-sections*
	   #:*usd-default-max-triangles*
	   #:*usd-dedup-min-triangles*
	   #:usd-jacobi-eigensolve-3x3
	   #:usd-rotation-matrix-to-quat
	   #:unpack-usdz
	   #:read-usdz-root-layer
	   #:parse-usd-string
	   #:parse-usd-file
	   #:usd-parse-usdz
	   #:usd-node-mesh-solid
	   #:usd-compose-xforms
	   #:parse-sysml-v2-subset
	   #:sysml-v2-evaluate-requirements
	   #:write-mesh-stl
	   #:stl-octets
	   #:read-stl
	   #:stl-check
	   #:stl-report-text
	   #:*stl-sections*
	   #:*stl-build-volume*
	   #:*stl-min-wall*
	   #:mesh-solid
	   #:meshed-object
	   #:stl-file-mesh
	   #:boolean-mesh
	   #:united-mesh
	   #:subtracted-mesh
	   #:intersected-mesh
	   #:mesh-boolean
	   #:mesh-boolean-available?
	   #:mesh-boolean-error
	   #:*mesh-boolean-engine*
	   #:*mesh-boolean-max-triangles*
	   #:vector-graphics
             
           
	   #:pie-chart
           

	   #:fillet
	   #:constrained-fillet
	   #:constrained-line
	   #:constrained-arc

	   #:*gs-text-alpha-bits*
	   #:*gs-graphics-alpha-bits*


	   ;;
	   ;; Implemented in gdl/geom-base/annotations/source/
	   ;;

	   #:angular-dimension 
	   #:sample-drawing 
	   #:generate-sample-drawing 
	   #:center-line 
	   #:*break-leaders?*
	   #:print-document
	   
	   ;;
	   ;; Implemented in gdl/geom-base/text/source/
	   ;;
	   #:general-note 
	   #:text-line

	   ;;
	   ;;
	   ;; FLAG -- consider exporting these if requested. 
	   ;;
	   ;;#:3d-vector-to-array
	   ;;#:array-to-3d-vector


	   ;;
	   ;; types and predicates
	   ;;
	   #:3d-point?
	   #:3d-vector?
	   #:3d-point
	   #:3d-vector
	   #:3d-point-p
	   #:3d-vector-p

	   #:flush-center
	   #:distance-to-plane
	   
	   ))


(defpackage :gdl-toplevel (:use))
(defpackage :gdl-rule (:size 25) (:use) 
            (:export #:%not-handled% #:write-env #:write-of #:%unbound%))
(defpackage :gdl-slots (:size 10000) (:use) (:export))
(defpackage :gdl-inputs (:size 10000) (:use) (:export))
(defpackage :gdl-trickle-downs (:use) (:export))
(defpackage :gdl-acc (:size 10000) (:use) (:export))
(defpackage :gdl-format (:use) (:export))
(defpackage :gdl-output (:use) (:export))


(defpackage :surf
  (:shadowing-import-from :gdl #:the)
  (:use :common-lisp :gdl :geom-base)
  (:documentation #.(gendl-boot:system-description :surf))
  (:shadow #:step)
  (:export #:make-geometry-kernel 
           #:*geometry-kernel* 
           #:no-file-translator
           #:no-file-translator-format
           #:no-file-translator-kernel
           #:no-file-translator-operation
           #:no-file-translator-assembly?
           #:*finalize-lofted-surfaces?*
           #:*chain-beziers-for-display?*
           #:*display-shaded-edges?*
           #:curve 
           #:iso-curve
           #:trimmed-curve
           #:b-spline-curve 
	   #:circular-curve
	   #:circular-surface
           #:arc-curve
           #:elliptical-curve
           #:linear-curve
           #:fitted-curve
           #:planar-offset-curve
           ;;#:fillet
           #:projected-curve
           #:approximated-curve
	   #:degree-elevated-curve
           #:silhouette-curves
           #:hidden-line-curves
           #:dropped-curve
           #:surface 
           #:b-spline-surface
           #:extended-surface
           #:offset-surface
           #:offset-solid
           #:shelled-solid
           #:manifold-solid
	   #:normally-projected-curve
           #:fitted-surface
           #:coons-surface
           #:surface-knot-reduction
           #:joined-surfaces
           #:compatible-surfaces
           #:compatible-curves
           #:extended-curve
           #:lofted-surface
           #:ruled-surface
           #:test-fitted-surface
           #:spherical-surface
           #:revolved-surface
           #:revolved-surfaces
           #:planar-surface
           #:rectangular-surface
           #:trimmed-surface
           #:approximated-subsurface
           #:basic-surface
           
           #:split-surface
           
           #:brep
           #:edge
           #:face
           #:iges-reader
           #:native-reader
           #:brep-reader
           #:step-reader
           #:composed-curve
           #:subdivided-curve
           #:composed-curves
           #:decomposed-curve
           #:decomposed-curves
           #:planar-section-curve
           #:planar-section-curves
           #:global-filleted-polyline-curves
           #:global-filleted-polyline-curve
           #:planar-contour-surface
           #:transformed-curve
           #:boxed-curve
           #:boxed-surface
           #:transformed-surface
           #:transformed-solid
           #:stitched-solid
           
           #:extruded-solid
           #:blended-solid
           
           #:get-3d-point-of
           #:get-parameter-of
           
           #:get-other-parameter-of
           #:get-uv-point-of
           #:get-point-on-surface
           #:get-point-on-curve
           #:get-point-on-other-curve
           
           #:%get-point-on-surface
           #:%get-point-on-curve
           
           
           #:iges #:native #:stl 
           
           
           #:step
           
           
           #:box-solid
	   #:torus-solid
           #:cone-solid
           #:cylinder-solid
           #:separated-solid
           #:subtracted-solid
           #:merged-solid
           #:validated-solid
           #:united-solid
           #:intersected-solid
           #:swept-solid
           #:brep-intersect
           #:brep-intersect?
           #:regioned-solid
           
           #:merged-brep
           
           #:general-sweep
           #:normal-sweep
           
           #:edge-blend-surface
           
           
           #:with-pinned-values
           #:pin-value-to-range
           
           #:fitted-conic
           
           #:*3d-approximation-tolerance-default*
           #:*reverse-projected-curve?*
           #:*precise-properties-relative-accuracy*
           #:*boolean-operation-tolerance-default*
           #:*approximation-tolerance-factor*
           #:*brep-tolerance-default*
           #:*angle-tolerance-radians-default*
           #:*display-tolerance*
           #:*3d-tolerance-default*
           #:*brep-wireframe-tessellation?*
           #:*curve-tessellation?*
           #:*crease-angle-default*
           #:*output-units-default*
           #:*isos-default*
           #:*brep-isos-default*
           #:*brep-vrml-timeout*
           #:*nurbs-to-beziers-timeout*
           #:*boolean-allow-multiple-regions?*
           #:*boolean-error-on-invalid-brep?*
           
           #:iwbrep-sew-and-orient
           
           #:test-b-spline-surface
           #:normalized-curve
           #:surf-grid-points
           #:closed-boolean-operation
           #:closed-boolean-separate-operation
           #:global-brep-brep-solve
	   
	   #:non-rational-curve
	   #:spiral-curve
           
           #:get-faces-from-edge
           
           #:*tess-min-number-of-segments*
           #:*tess-max-3d-edge-factor*
           #:*tess-min-parametric-ratio*
           #:*tess-max-chord-height*
           #:*tess-max-angle-degrees*
           #:*tess-min-3d-edge*
           #:*tess-min-edge-ratio-uv*
           #:*tess-max-aspect-ratio*
           #:usd-brep-export-available?
           #:brep-extract-usd-data
           #:usd-brep-import-available?
           #:brep-import-usd-data
           #:read-usd
           #:read-usdz
           #:usd-read-breps
           #:sysml-v2-usd-demo))

(defmacro gdl:define-package (name &rest body)
  `(defpackage ,name 
     (:use :common-lisp :gdl :geom-base :surf)
     (:shadowing-import-from :gdl #:the)
     (:shadowing-import-from :gdl #:dumplisp)
     (:shadowing-import-from :surf #:step)
     ,@body))


(gdl:define-package :gdl-user)


;;
;; FLAG -- stop using all these library packages in here!
;;
(eval-when (:compile-toplevel :load-toplevel :execute)
  (gdl:define-package :gwl
      ;;
      ;; FLAG moved this to a (use-package ...) in
      ;; gdl/gwl/source/genworks.lisp (until we can clean them
      ;; entirely)
      ;; 
      ;;(:use :net.aserve :net.aserve.client :net.uri :net.html.generator :cl-who)
      (:documentation #.(gendl-boot:system-description :gwl))
    (:shadow #:define-package)
    (:export
     #:define-package
     #:remote-object

     #:*http-port*
     #:*https-port*
     #:*http-server*
     #:*http-host*
     #:*https-host*
     #:*https-server*
     #:*https?*
     #:*start-http?*
     #:*start-https?*
     #:*aserve-listeners*
     #:*aserve-start-args*
     #:*req*
     #:*ent*
     #:*html-referrer*
     #:*instance-hash-table*
     #:*session-registries-lock*
     #:with-session-registries
     #:instance-key
     #:reserve-new-instance-id
     #:release-instance-id
     #:register-instance!
     #:*instance-finalizers*
     #:*max-node-depth*
     #:*developing?*
     #:*make-door-types*
     #:*developer-portals*
     #:*developing-allowed-hosts*
     #:*developing-allowed-origins*
     #:*request-new-symbols-limit*
     #:developer-portal-open?
     #:developer-portal-function
     #:publish-developer-app
     #:*mime-file-types*
     #:*max-id-value*
     #:*ajax-callable-default*
     #:*ajax-max-body-bytes*
     #:*server*
     #:*query-plist*
     #:*field-plist*
     #:*ssl-server*
     #:*adsense-code*
     #:*break-on-set-self?*
     #:*jump-to-toplevel-on-set-self?*
     #:*process-cookies?*
     #:*static-home*
     #:*privkey-pem-path*
     #:*fullchain-pem-path*
     #:announce-server-port
     #:encode-root-path
     #:base-html-sheet
     #:skeleton-ui-element
     #:sheet-section
     #:session-control-mixin
     #:start-session-reaper
     #:*reap-expired-sessions?*
     #:base-html-graphics-sheet
     #:color-palette
     #:crawl
     #:mirror-site
     #:*mirror-user-agent*
     #:html-submit-button
     #:html-button
     #:html-checkbox
     #:html-radio-button
     #:html-select-choices
     #:html-file
     #:html-multi-line-text
     #:html-string
     #:html-password
     #:html-title
     #:html-anchor
     #:html-cell
     #:html-row
     #:html-table
     #:html-static-text
     #:untagify
     #:make-new-session-id
     #:html-format
     #:html-format
     ;;#:define-package
     #:my
     #:my-child
     #:from-my
     #:my-object
     #:defpage
     #:root-path-to-query-arg
     #:root-path-reference
     #:query-arg-to-root-path
     #:gwl-make-part
     #:gwl-make-object
     #:replace-substring
     #:custom-base-html-sheet-mixin
     #:fix-lhtml
     #:start-log-maker
     #:clear-log-buffer
     #:*log-report-buffer*
     #:pdf-output-sheet
     #:graphics-preferences
     #:application-mixin
     #:node-mixin
     #:gwl-rule-object
     #:*js-incremental-search*
   
     #:html-form
   
     #:form-mixin
     #:clear-all-instances
     #:clear-instance
   
     #:with-html-form

     #:prepend-url-depth
     
     #:publish-shared
     #:publish-virtual-hosts
     #:virtual-host-instance
     #:warm-shared-instances!

     ;; reader-controls.lisp (2026-09-21)
     #:reader-controls-mixin
     #:reader-controls-script
     #:reader-controls-css
     #:remembered-switches-script
     #:*virtual-host-registry*
     #:*virtual-path-registry*
     #:*publishers*
     #:*publish-dgdl?*
     #:enable-dgdl!
     #:publish-uris
     #:with-all-servers
     #:web-drawing
     ;; utilities.lisp (2026-10-06)
     #:request-body-text
   
     #:infinite
   
     #:base64-decode-safe
     #:base64-encode-safe
     #:base64-decode-list
     #:base64-encode-list
   
     #:start-gwl
     ;; app-server.lisp (2026-12-12)
     #:run-app-server
     #:stop-app-server
     ;;
     ;; FLAG -- test this in 1575 build
     ;;
     ;;#:update-gdl
     ;;#:*patch-fasls*
   
   
     ;;
     ;;
     ;;

     #:base-form-control
     #:button-form-control
     #:checkbox-form-control
     #:radio-form-control
     #:menu-form-control
     #:text-form-control
     #:number-form-control
     #:password-form-control
     #:file-form-control
     #:hidden-form-control
     #:object-form-control
     #:grid-form-control
     #:email-form-control
   
     #:encode-for-ajax
     #:decode-from-ajax
     #:form-element-processor
   
     #:*clicked-x*
     #:*clicked-y*
   
     ;;
     ;; Ajax stuff
     ;;

     #:base-ajax-sheet
     #:base-ajax-graphics-sheet

     #:*standard-ajax-javascript*
     #:*ajax-timeout*
     #:*bypass-security-check?*
   
     #:with-cl-who
     #:with-cl-who-string
     #:with-htm
     #:publish-gwl-app
     #:publish-string-content

     #:*markdown-extensions*
     #:render-markdown
     #:wmd
     #:renew-wserver
     )))


(defpackage :gwl-graphics 
  (:use :common-lisp)
  (:documentation #.(gendl-boot:system-description :gwl-graphics)))


(gdl:define-package :enterprise (:export #:gdl-app #:make-gdl-app #:*newspace* #:*oldspace*))

(gdl:define-package :glm (:export #:assembly))

(gdl:define-package :navarupa
  (:documentation "Navarupa: nine closed parametric faceted triangle mesh-solid forms (not exact B-rep solids) for furniture, architecture, STL/OpenUSD output, and Manifold CSG.")
  (:export #:wedge
           #:pyramid
           #:hemisphere
           #:half-cylinder
           #:quarter-cylinder
           #:capsule
           #:tube
           #:arch
           #:rounded-box
           #:*navarupa-shapes*))

;;
;; Some predefinitions in GWL needed by Gendl init
;;
(in-package :gwl)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *http-port* (let ((value (uiop:getenv "HTTP_PORT"))) (if value (parse-integer value)  9080)))
  (defvar *https-port* (let ((value (uiop:getenv "HTTPS_PORT"))) (if value (parse-integer value)  9443)))
(defvar *http-host* nil
  "Host/address for the HTTP server to bind on.
   nil    = 0.0.0.0 (IPv4 wildcard, safe on all systems)
   \"::\"  = dual-stack IPv4+IPv6 wildcard (Linux with bindv6only=0)
   Set to \"::\" in Docker/modern Linux environments for full IPv6 support.")

(defvar *https-host* nil
  "Host/address for the HTTPS server to bind on. Same semantics as *http-host*.")

  (defvar *aserve-listeners* 25)
  (defvar *aserve-start-args* nil)
  (defvar *publishers* nil)
  (defvar *http-server* nil)
  (defvar *https-server* nil)
  (defvar *https?* nil))


(defmacro with-all-servers ((server) &rest body)
  (let ((server-symbol (gensym)))
    `(dolist (,server-symbol (list '*http-server* '*https-server*))
       (unless (symbol-value ,server-symbol)
         (setf (symbol-value ,server-symbol)
               (make-instance (read-from-string "net.aserve:wserver")
                              :enable-compression (and (member :zlib-deflate *features*) t))))
       (let ((,server (symbol-value ,server-symbol))) ,@body))))

#+nil
(defmacro with-all-servers ((server) &rest body)
  (let ((server-var (gensym)))
    `(dolist (,server-var (list *http-server* *https-server*))
       (when ,server-var
         (let ((,server ,server-var)) ,@body)))))

(defun publish-uris ()
  (format t "~&Publishing standard endpoints...~%")
  (with-all-servers (server) (dolist (publisher (reverse *publishers*)) (funcall publisher server))))









