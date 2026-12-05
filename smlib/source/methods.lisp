;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;(defparameter *do-n_enurbs?* t)
;;(defparameter *free-foreign-objects?* t)


(defparameter *do-n_enurbs?* t)
(defparameter *free-foreign-objects?* t)


(defmacro handle-nlib-return (function return)
  `(if (zerop flag) (progn (add-stacks ,return stacks)
                           ,return)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to complete nlib routine ~a.~% The Nlib error was: `(~a) ~a.'~%"
                 ',function error-type (error-string error-type)))))

;;;
;;
;; Curve constructors
;;
;;;

(defmethod curve-reverse ((geometry-kernel geometry-kernel) curve)
  (let ((reversed-curve (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_currev c reversed-curve stacks))))
      (if (zerop flag)
          (progn (add-stacks reversed-curve stacks) 
                 reversed-curve)
        (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make reversed curve with routine u_currev.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type)))))))

;;
;; NLib is handed counts and arrays and believes them.  A knot vector
;; whose length is not control points + degree + 1, or a net whose rows
;; differ in length, sends it reading past an array: a memory fault on
;; SBCL, the end of the process on CCL.  So the counts are checked here,
;; before any native call, and the error names what does not fit.
;;
(defun check-b-spline-counts (what direction points degree knots)
  "Signal an error unless POINTS control points, DEGREE and KNOTS knots can
make a B-spline: a degree of 1 or more, more control points than the degree,
and knots = control points + degree + 1.  WHAT names the object and
DIRECTION the parametric direction, for the message."
  (unless (and (integerp degree) (plusp degree))
    (error "Cannot make a ~a: its ~adegree is ~s, and must be a positive integer."
           what direction degree))
  (unless (> points degree)
    (error "Cannot make a ~a: ~a control point~:p ~:[are~;is~] too few for ~adegree ~a, which needs at least ~a."
           what points (= points 1) direction degree (1+ degree)))
  (unless (= knots (+ points degree 1))
    (error "Cannot make a ~a: its ~aknot vector has ~a knot~:p, and ~a control point~:p of degree ~a need~:[~;s~] ~a (control points + degree + 1)."
           what direction knots points degree (= points 1) (+ points degree 1))))

(defmethod make-b-spline-curve ((geometry-kernel geometry-kernel) control-points
                                weights degree knot-vector)

  (unless (= (length weights) (length control-points))
    (error "Cannot make a b-spline-curve: ~a weight~:p for ~a control point~:p."
           (length weights) (length control-points)))
  (check-b-spline-counts "b-spline-curve" "" (length control-points) degree (length knot-vector))

  ;;
  ;; FLAG -- apparently NLib wants the control points pre-multiplied by the weights. 
  ;;
  (setq control-points (mapcar #'(lambda(point weight)
				   (if (= weight 1) point (scalar*vector weight point)))
			       control-points weights))

  (let ((length (length control-points)) 
        (stacks (make-nlib-stacks)))
    (let ((curve (make-nurbs-curve))
          (cpoints (make-arraycpoint control-points weights stacks))
          (n (1- length))
          (p degree)
          (m (1- (length knot-vector)))
          (u (make-arrayreal (mapcar #'to-double-float knot-vector) stacks)))
      (let ((flag (u_makcu2 curve cpoints n p u m stacks)))
        (if (zerop flag) 
            (progn (add-stacks curve stacks) 
                   curve)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make b-spline-curve with routine u_makcu2.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))


(defmethod make-elliptical-curve ((geometry-kernel geometry-kernel) 
                                  center orientation minor-axis-length major-axis-length start-angle end-angle)
  (let ((c (make-point3d center))
        (rminor (coerce (half minor-axis-length) 'double-float))
        (rmajor (coerce (half major-axis-length) 'double-float))
        (sa (coerce (radians-to-degrees start-angle) 'double-float))
        (ea (coerce (radians-to-degrees end-angle) 'double-float))
        (flag 2) ;;quintic
        (curve (make-nurbs-curve))
        (stacks (make-nlib-stacks))
        ;;
        ;; FLAG -- compute x and y directly from orientation
        ;;
        (ref-box (make-object 'base-object :orientation orientation)))
    
    (let ((x (make-point3d (the-object ref-box (face-normal-vector :right))))
          (y (make-point3d (the-object ref-box (face-normal-vector :rear)))))
      
      (let ((flag (LISP_N_conell c x y rmajor rminor sa ea flag curve stacks)))
        
        
        (if (zerop flag)
            (progn (add-stacks curve stacks) 
                   curve)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make ellipse-curve with routine lisp_n_conell.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))


(defmethod make-arc-curve ((geometry-kernel geometry-kernel) 
                           center orientation radius start-angle end-angle)
  (let ((c (make-point3d center))
        (r (coerce radius 'double-float))
        (sa (coerce (radians-to-degrees start-angle) 'double-float))
        (ea (coerce (radians-to-degrees end-angle) 'double-float))
        (flag 2) ;;quintic
        (curve (make-nurbs-curve))
        (stacks (make-nlib-stacks))
        ;;
        ;; FLAG -- compute x and y directly from orientation
        ;;
        (ref-box (make-object 'base-object :orientation orientation)))
    (let ((x (make-point3d (the-object ref-box (face-normal-vector :right))))
          (y (make-point3d (the-object ref-box (face-normal-vector :rear)))))
      (let ((flag (lisp_n_concir c x y r sa ea flag curve stacks)))
        (if (zerop flag)
            (progn (add-stacks curve stacks) 
                   curve)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make arc-curve with routine lisp_n_concir.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))

(defmethod make-conic-curve ((geometry-kernel geometry-kernel)
			     p0 t0 p2 t2 p)
  
  (let ((p0 (make-point3d p0))
	(t0 (make-point3d t0))
	(p2 (make-point3d p2))
	(t2 (make-point3d t2))
	(p (make-point3d p))
	(curve (make-nurbs-curve))
	(stacks (make-nlib-stacks)))
    
    (let ((flag (lisp_n_conarc p0 t0 p2 t2 p curve stacks)))
      (handle-nlib-return "lisp_n_conarc" curve))))
	  


(defmethod make-linear-curve ((geometry-kernel geometry-kernel) start end)
  (let ((p (make-point3d start))
        (v (make-point3d (subtract-vectors end start)))
        (cur (make-nurbs-curve)) (stacks (make-nlib-stacks)))
    (let ((flag (lisp_n_curlin p v cur stacks)))
      (if (zerop flag)
          (progn (add-stacks cur stacks) 
                 cur)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make linear curve with routine lisp_n_curliln.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defun total-chord-length (points)
  (let ((current (first points))
        (rest (rest points))
        (total 0))
    (dolist (next rest total)
      (setq total (+ total (3d-distance current next)))
      (setq current next))))



(defun remove-knots-from-curve (curve tolerance)
  
  (let ((new-curve (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_toocrr c tolerance new-curve stacks))))
      (if (zerop flag)
          (progn (add-stacks new-curve stacks) new-curve)
        (let ((error-type (e_errtyp)))
              (free-stacks stacks)
              (error "Failed to remove knots from nlib curve with toocrr.~% The Nlib error was: `(~a) ~a.'~%"
                     error-type (error-string error-type)))))))


(defmethod interpolate-conic ((geometry-kernel geometry-kernel)
                              &key 
                              points 
                              (parameterization :uniform)
                              (tangency :akima) 
                              (smooth-corners? t))
  
  (let ((curve (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let* (;;(pstacks (make-nlib-stacks))
           ;;(point-array (make-arraypoint3d points pstacks (length points)))
           (point-array (make-arraypoint3d points stacks (length points)))
           )
      (let ((flag (n_fitcon point-array 
                            (1- (length points))
                            (ecase parameterization
                              (:uniform 1)
                              (:chordlength 2)
                              (:centripetal 3))
                            (ecase tangency 
                              (:akima 2)
                              (:bessel 1))
                            (if smooth-corners? 2 1)
                            curve
                            stacks)))
        (if (zerop flag)
            (progn
              (add-stacks curve stacks)
              ;;(add-stacks curve pstacks)
              curve)
          (error "Failed to make fitted conic with n_fitcon.~% The Nlib error was: `(~a) ~a.'~%"
                 flag (error-string flag)))))))


(defmethod interpolate-curve ((geometry-kernel geometry-kernel) points degree parameterization 
                              &key vectors vector-type interpolant?
                              (tolerance  *3d-approximation-tolerance-default*)
                              (knot-multiplicity :single)
                              (closed? (coincident-point? (first points) (lastcar points)))
			      )
                                                                                                    
  (let* ((length (length points))
         (curve (make-nurbs-curve))
         (stacks (make-nlib-stacks))
         (pstacks (make-nlib-stacks))
         (vstacks (when (and vectors (not (eql vector-type :first-last))) (make-nlib-stacks))))
    (let ((point-array (make-arraypoint3d points pstacks length))
          (vector-array (when vstacks  (make-arraypoint3d vectors vstacks length)))
          (total-chord-length (when (and vectors (eql vector-type :first-last)) (total-chord-length points))))
      (let ((start-vector (when (and vectors (eql vector-type :first-last)) 
                            (make-point3d (scalar*vector total-chord-length (unitize-vector (first vectors))))))
            (end-vector (when (and vectors (eql vector-type :first-last)) 
                          (make-point3d (scalar*vector total-chord-length (unitize-vector (second vectors))))))
            (tolerance (to-double-float tolerance)))
        (let ((flag (cond ((null interpolant?)
                           (format t "Calling fitcae...~%")
                           (n_fitcae point-array 
                                     (1- length) 
                                     (if closed? 1 0) 
                                     (if closed? 2 1)
                                     degree
                                     tolerance
                                     (ecase knot-multiplicity (:single 1) (:multiple 2))
                                     curve 
                                     stacks))
                          ((null vectors) 
                           (if closed?
                               (progn
                                 (when *debug?* (format t "Fitting closed curve with n_fitgcc.~%"))
                                 (unless (coincident-point? (first points) (lastcar points))
                                   (error "First and last point must be coincident for a closed curve fit."))
                                 (n_fitgcc point-array (1- (length points)) 
                                           degree (uffi:make-null-pointer 'x-vector) 0 
                                           (get-parameterization-flag parameterization) curve stacks))
                             (n_fitgci point-array 
                                       (1- (length points)) 
                                       ;;(1- (length points))
                                       degree 
                                       (get-parameterization-flag parameterization) curve stacks)))

                          (vectors 
                           (ecase vector-type
                             (:tangents (n_fitcfd point-array vector-array (1- (length points)) degree 
                                                  1 (get-parameterization-flag parameterization) curve stacks))
                             (:normals (n_fitptn point-array vector-array (1- (length points)) degree curve stacks))
                           
                             (:first-last
                                (lisp_n_fitgcd point-array (1- (length points)) degree start-vector end-vector 
                                               (get-parameterization-flag parameterization)  curve stacks)))))))
          (if (zerop flag)
              (progn (add-stacks curve stacks)
                     (add-stacks curve pstacks)
                     (when vstacks  (add-stacks curve vstacks))
                     
                     (when (and (null interpolant?) tolerance)
                       (when *debug?* (format t "Trying knot reduction...~%"))
                       (setq curve (remove-knots-from-curve curve (to-double-float tolerance))))
                     
                     curve)
            (let ((error-type (e_errtyp)))
              (free-stacks stacks)
              (free-stacks pstacks)
              (when vstacks (free-stacks vstacks))
              (error "Failed to create nlib interpolated curve with NLib curve fitting routine.~% The Nlib error was: `(~a) ~a.'~%"
                     error-type (error-string error-type)))))))))


(defmethod decomposed-curves ((geometry-kernel geometry-kernel) native-curve)
  (uffi:with-foreign-objects ((decomposed-curves '(* (* nurbs-curve)))
                              (index :long))
    (let* ((stacks (make-nlib-stacks)) (flag (uffi:with-cast-pointer (c native-curve 'nurbs-curve) (n_tooccp c decomposed-curves index stacks))))
      (when (not (zerop flag))
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to decompose curve with routine n_tooccp.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type))))
      (let (result) 
        ;;
        ;; FLAG -- make sure this doesn't cause problem
        ;;
        (let ((curve-list 
               (dotimes (n (1+ (uffi:deref-pointer index :long)) (nreverse result))
                 (push (uffi:deref-array (uffi:deref-pointer decomposed-curves '(* nurbs-array))
                                         'nurbs-array n) result))))
          (add-stacks curve-list stacks) curve-list)))))


(defmethod gprcap ((geometry-kernel geometry-kernel) curve &key (tolerance *3d-approximation-tolerance-default*))
  (let ((stacks (make-nlib-stacks))
        (new-curve (make-nurbs-curve)))
    (let ((flag (n_gprcap curve (to-double-float tolerance) new-curve stacks)))
      (if (zerop flag) 
          ;; the stacks holds the new curve's data and goes when the curve
          ;; does, as for every other curve made here.  Until 2026-12-05
          ;; nothing ever released it.
          (progn (add-stacks new-curve stacks) new-curve)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to reparameterize curves with routine n_gprcap.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))



;;
;; FLAG -- either do add-stacks to keep track of this stacks, or free the stacks immediately
;; after constructing the returned list. Currently the stacks are not being managed. 
;;
(defmethod return-compatible-curves ((geometry-kernel geometry-kernel) 
                                     curves &key (length (length curves)))
  (multiple-value-bind (array stacks)
      (make-curve-sequence curves length)
    (let ((flag (uffi:with-cast-pointer (a array '(* nurbs-curve)) 
                  (n_toocco a (1- length) stacks))))
      (if (zerop flag) 
          
          (let (result)
            (dotimes (n length )
              (push (tag-pointer (uffi:deref-array array 'nurbs-array n) 'nurbs-curve) 
                    result))
            
            (let ((result (nreverse result)))
              (add-stacks result stacks)
              result))
        
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make curves compatible with routine n_toocco.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type)))))))

(defmethod approximated-compatible-curves ((geometry-kernel geometry-kernel) 
                                           curves &key (length (length curves)) (tolerance))
  (let  ((tool (to-double-float tolerance)))                                           
  (multiple-value-bind (array stacks)
      (make-curve-sequence curves length)
    (let ((flag (uffi:with-cast-pointer (curves-list array '(* nurbs-curve)) 
                  (n_tooacc curves-list (1- length) tool  stacks))))
      (if (zerop flag) 
          (let (result)
            (dotimes (n length )
              (push (tag-pointer (uffi:deref-array array 'nurbs-array n) 'nurbs-curve) 
                    result))
            (let ((result (nreverse result)))
              (add-stacks result stacks)
              result))
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make curves compatible with routine n_tooacc.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))

(defmethod skin-with-spine ((geometry-kernel geometry-kernel) 
                            &key profile-curves  
                                 synchronized?
                                 spine-curve
                                 spine-parameters
                                 align-profiles?
                                 spine-z-axis
                                 subdivision-level
                                 derivative-selection
                                 skinning-degree
                                 u-or-v)
  (let ((length (length profile-curves)))
    (multiple-value-bind (profiles-array profiles-stacks)
        (make-curve-sequence profile-curves length)
      (let ((synchronized? (if synchronized? 1 0))
            ;; in the profiles' stacks, which goes with the new surface or is
            ;; freed when the call fails.  Until 2026-12-05 the parameters
            ;; were given a stacks of their own that nothing released.
            (spine-parameters (make-arrayreal (mapcar #'to-double-float spine-parameters)
                                              profiles-stacks))
            (align-profiles? (if align-profiles? 1 0))
            (spine-z-axis (make-point3d spine-z-axis))
            (subdivision-level subdivision-level) ;; FLAG -- maybe need to normalize this.
            (derivative-selection (ecase derivative-selection
                                    (:no-derivatives 1)
                                    (:end-derivatives 2)
                                    (:all-derivatives 3)))
            (skinning-degree skinning-degree) ;; FLAG -- maybe should validate this
            (u-or-v (ecase u-or-v (:u 1) (:v 2)))
            (new-surface (make-nurbs-surface))
            (new-stacks (make-nlib-stacks)))
        
        
        
        (let ((flag  
               (uffi:with-cast-pointer (profiles profiles-array '(* nurbs-curve))
                 (lisp_n_ascssk profiles 
                                (1- length)
                                synchronized?
                                spine-curve
                                spine-parameters
                                align-profiles?
                                spine-z-axis
                                subdivision-level
                                derivative-selection
                                skinning-degree
                                u-or-v
                                new-surface
                                profiles-stacks
                                new-stacks))))
                                   
      (if (zerop flag)
          (let ((result 
                 ;;(tag-pointer new-surface 'nurbs-surface)
                 new-surface
                 ))
            (add-stacks result new-stacks)
            (add-stacks result profiles-stacks)
            result)
        (let ((error-type (e_errtyp)))
          (free-stacks new-stacks)
          (free-stacks profiles-stacks)
          (error "Failed to make skinned-surface with routine n_ascssk.~% 
The Nlib error was: `(~a) ~a.'~%"
                 error-type (if (zerop error-type) "Dummy Error"
                              (error-string error-type))))))))))




(defvar *debug-rational?* nil)

(defparameter *debug-curve* nil)
(defparameter *maximum-error* nil)

(defmethod reduce-curve-degree ((geometry-kernel geometry-kernel) native-curve tolerance)
  (uffi:with-foreign-objects ((rfl :short)
                              (mtol :double))
    (let* ((reduced-curve (make-nurbs-curve))
           ;; The one stacks of the call, which the new curve's data goes in
           ;; and which goes with that curve or is freed.  The kernel entry
           ;; takes two, one for each curve, and uses the given curve's only
           ;; when the two curves are one and the degree is reduced in place
           ;; (N_CrvReduceDegreeOnce in usd-brep's NL_CrvTool.cpp).  Here they
           ;; never are one, and the entry is handed the new curve's stacks
           ;; for both, as the kernel's own caller of it does
           ;; (SmBSplineCurve::DegreeReduction).  Until 2026-12-05 the first
           ;; was whatever the given curve owned: a list, where a pointer is
           ;; wanted, when it owned more than one stacks, so that the call
           ;; signaled a type error; and when it owned none, a new stacks
           ;; that nothing ever freed.
           (stacks (make-nlib-stacks))
           (flag (uffi:with-cast-pointer (n native-curve 'nurbs-curve)
                   (n_toocdr n (to-double-float tolerance) rfl reduced-curve mtol stacks stacks))))
      (if (zerop flag)
          (if (not (zerop (uffi:deref-pointer rfl :short)))
              (progn (add-stacks reduced-curve stacks)
                     (setq *maximum-error* (uffi:deref-pointer mtol :double))
                     reduced-curve)
            (progn 
              (free-stacks stacks)
              nil))
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to reduce curve with routine n_toocdr.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))



(defmethod nurbs-to-beziers ((geometry-kernel geometry-kernel) native-curve tolerance nonrational-degree 
                             parameterization maintain-end-tangents? container rational? &key control-points-only?)
  
  (flet ((nonrational-beziers (nonrational-curve)
           (uffi:with-foreign-objects ((beziers '(* (* nurbs-curve)))
                                       (index :long))
             (let* ((stacks (make-nlib-stacks))
                    (flag (uffi:with-cast-pointer (c nonrational-curve 'nurbs-curve) 
                            (n_toocdc c beziers index stacks))))
               (when (not (zerop flag))
                 (let ((error-type (e_errtyp)))
                   (free-stacks stacks)
                   (error "Failed to decompose curve with routine n_toocdc.~% The Nlib error was: `(~a) ~a.'~%"
                          error-type (error-string error-type))))
               
               (if control-points-only?
                   (let (result) 
                     (dotimes (n (1+ (uffi:deref-pointer index :long)))
                       (push (uffi:deref-array (uffi:deref-pointer beziers '(* nurbs-array)) 'nurbs-array n) 
                             result))
                     (setq result (mapcar #'(lambda(bezier) (get-curve-control-points geometry-kernel bezier))
                                          result))
                     (free-stacks stacks)
                     
                     (reverse result)
                     )
                 
                 (let (result) 
                   (add-stacks container stacks)
                   (dotimes (n (1+ (uffi:deref-pointer index :long)) (nreverse result))
                     (push (uffi:deref-array (uffi:deref-pointer beziers '(* nurbs-array)) 'nurbs-array n) 
                           result))))))))

    (let ((degree (the-object container degree)))
      
      (when (and (not rational?) (> degree 3))
        (let ((reduce-tolerance (the-object container measure))
              (reduced-curve native-curve)
              fail)
          (when *debug-rational?* (format t "~&Attempting to reduce a non-rational curve from degree ~a to 3" 
                                          (the-object container degree)))
          (loop (unless (and (not fail) (> degree 3)) (return))
            (if (setq reduced-curve (smlib::reduce-curve-degree geometry-kernel reduced-curve reduce-tolerance))
                (decf degree)
              (setq fail t)))
          (unless fail
            (when (and *debug-rational?* (not fail)) (format t "~&We have reduced a non-rational curve from degree ~a to 3
with a maximum error of ~a...~%~%" (the-object container degree) *maximum-error*))
            ;; Each reduced curve owns the stacks its data is in
            ;; (reduce-curve-degree, add-stacks) and that stacks is freed
            ;; when the curve is garbage; the Beziers are made in a stacks of
            ;; their own.  So there is nothing to release here.  Until
            ;; 2026-12-05 this called clean-stacks, a function that no longer
            ;; existed, and every non-rational curve of degree above 3 that
            ;; could be reduced to a cubic signaled an undefined function.
            (return-from nurbs-to-beziers (nonrational-beziers reduced-curve)))))

      
      (if (or rational? (/= degree 3))
          (progn
            (when (and *debug-rational?* rational?) (format t "~&We have a Rational curve -- approximating with non-rational
with tolerance of ~a...~%~%" tolerance))
            (when (and *debug-rational?* (/= degree 3)) (format t "~&We have a Non-Rational curve degree not equal to 3 -- approximating
with tolerance of ~a...~%~%" tolerance))
            
            
            (let ((nonrational-curve-stacks (make-nlib-stacks))
                  (nonrational-curve (make-nurbs-curve)))
              (let ((flag (uffi:with-cast-pointer (c native-curve 'nurbs-curve)
                            (n_appgca c (to-double-float tolerance) nonrational-degree (get-parameterization-flag parameterization)
                                      (if maintain-end-tangents? 1 0) nonrational-curve nonrational-curve-stacks))))
                
                (if (zerop flag) (prog1 (nonrational-beziers nonrational-curve) (free-stacks nonrational-curve-stacks))
                  (let ((error-type (e_errtyp)))
                    (setq *debug-curve* container)
                    (free-stacks nonrational-curve-stacks)
                    (warn "Failed to approximate curve with with routine n_appgca.~% The Nlib error was: `(~a) ~a.'~%"
                           error-type (error-string error-type)))))))
        (nonrational-beziers native-curve)))))


(defmethod rational-to-nonrational ((geometry-kernel geometry-kernel)
				    curve &key (tolerance (div (the-object curve total-length) 1000))
				    (maintain-end-tangents? t)
				    (nonrational-degree 3)
				    (parameterization :inherited))
				
  (let ((nonrational-curve-stacks (make-nlib-stacks))
	(nonrational-curve (make-nurbs-curve)))
    (let ((flag (uffi:with-cast-pointer (curve (kernel-native-curve geometry-kernel curve) 'nurbs-curve)
		  (n_appgca curve (to-double-float tolerance) nonrational-degree 
			    (get-parameterization-flag parameterization)
			    (if maintain-end-tangents? 1 0) nonrational-curve nonrational-curve-stacks))))
      (if (zerop flag) 
          ;; the stacks holds the new curve's data and goes when the curve
          ;; does, as for every other curve made here.  Until 2026-12-05
          ;; nothing ever released it.
	  (progn (add-stacks nonrational-curve nonrational-curve-stacks)
                 nonrational-curve)
	  (let ((error-type (e_errtyp)))
	    (free-stacks nonrational-curve-stacks)
	    (warn "Failed to approximate curve with with routine n_appgca.~% The Nlib error was: `(~a) ~a.'~%"
		  error-type (error-string error-type)))))))

(defmethod make-spiral ((geometry-kernel geometry-kernel) height rad0 rad1 pitch rorl tol)
  (let ((stacks (make-nlib-stacks))
	(curve-out (make-nurbs-curve))
        ;; two numbers the routine reads and writes during the call: both
        ;; are freed when it is done.  Until 2026-12-05 neither ever was.
        (points-nr (uffi:allocate-foreign-object 'index))
        (tol-ptr (uffi:allocate-foreign-object 'c-real)))
    (unwind-protect
         (progn
           (setf (uffi:deref-pointer tol-ptr 'c-real) (to-double-float tol))
           (setf (uffi:deref-pointer points-nr 'index) 0)
           (let ((flag (n_appcspiral (to-double-float height) (to-double-float rad0) (to-double-float rad1)
                                     (to-double-float pitch)
                                     rorl points-nr tol-ptr curve-out stacks)))
             (if (zerop flag)
                 (progn (add-stacks curve-out stacks) 
                        curve-out)
                 (let ((error-type (e_errtyp)))
                   (free-stacks stacks)
                   (error "Failed to make spiral with routne N_CrvApproxSpiral. ~% The Nlib error was: `(~a) ~a.'~%"
                          error-type (error-string error-type))))))
      (uffi:free-foreign-object points-nr)
      (uffi:free-foreign-object tol-ptr))))


;;;
;;
;; Curve accessors
;;
;;;

(defmethod get-curve-b-spline-data ((geometry-kernel geometry-kernel) curve)
  (multiple-value-bind (control-points weights)
      (get-curve-control-points geometry-kernel curve)
    (when (eql (first weights) (- most-positive-double-float))
      (setq weights (make-list (length weights) :initial-element 1.0))
      ;;
      ;; FLAG -- try putting this back to nil.
      ;;
      ;;(setq weights nil)
      )
    (let (
          (degree (uffi:with-foreign-object (degree :short)
                    (uffi:with-cast-pointer (c curve 'nurbs-curve) (u_curdeg c degree))
                    (uffi:deref-pointer degree :short)))

          (knots (uffi:with-foreign-objects ((index :long) (knots '(* c-real)))
                   
                   (uffi:with-cast-pointer (c curve 'nurbs-curve) (u_curknt c index knots))
                   
                   (let ((index (uffi:deref-pointer index :long)))
                     (let (result)
                       (dotimes (n (1+ index) (nreverse result))
                         (push (uffi:deref-array (uffi:deref-pointer knots '(* double-array)) 
                                                 'double-array n)
                               result)))))))
      
      (values control-points weights 
              knots 
              degree
              ))))

(defmethod max-second-deriv ((geometry-kernel geometry-kernel) native-curve)
  (uffi:with-foreign-object (max :double)
    (uffi:with-cast-pointer (c native-curve 'nurbs-curve)
      (n_curbsd c max))
    (uffi:deref-pointer max :double)))

(defmethod curve-extent ((geometry-kernel geometry-kernel) native-curve)
  (uffi:with-foreign-object (extent :double)
    (uffi:with-cast-pointer (c native-curve 'nurbs-curve)
      (n_curext c extent))
    (uffi:deref-pointer extent :double)))

(defmethod is-curve-rational ((geometry-kernel geometry-kernel) native-curve)
  (not (zerop (uffi:with-cast-pointer (c native-curve 'nurbs-curve) (u_iscurr c)))))

(defmethod is-surface-rational ((geometry-kernel geometry-kernel) native-surface)
  (not (zerop (uffi:with-cast-pointer (s native-surface 'nurbs-surface) (u_issurr s)))))


(defmethod get-curve-control-points ((geometry-kernel geometry-kernel) native-curve)
  (when (foreign-pointer? native-curve) (setq native-curve (tagged-pointer-address native-curve)))
  (uffi:with-cast-pointer (curve native-curve 'nurbs-curve)
    (let* ((pol (uffi:get-slot-value curve 'nurbs-curve 'pol))
           (index (uffi:get-slot-value pol 'cpolygon 'n))
           (pw (uffi:get-slot-value pol 'cpolygon 'pw)))
      (let (result)
        (dotimes (n (1+ index))
          (let ((cpoint (uffi:with-cast-pointer (p pw 'cpoint) (uffi:deref-array p 'cpoint-array n))))
            (push (nlib-cpoint-to-gdl cpoint) result)))
        (setq result (nreverse result))
        (values
         (mapcar #'(lambda(point) (subseq point 0 3)) result)
         (mapcar #'(lambda (point) (aref point 3)) result))))))


(defmethod get-point-at-arc-length ((geometry-kernel geometry-kernel) curve percentage &key (tolerance *zero-epsilon*))
  (let ((point (make-point3d)))
    (uffi:with-foreign-objects ((length :double) (parameter :double))
      (setf (uffi:deref-pointer length :double) -1.0)

      (setq percentage (to-double-float percentage))

      (when (minusp percentage) (setq percentage 0.0d0))
      (when (>= percentage 1.0d0) (setq percentage 0.999d0))
      
      (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve)
                    (n_gprpal c percentage 
                              (to-double-float tolerance)
                              (to-double-float tolerance) 2 length parameter point))))
        (if (zerop flag) (values (nlib-point-to-gdl point) (uffi:deref-pointer parameter :double))
          (let ((error-type (e_errtyp)))
            (error "Failed to get point on curve at arc-length with routine u_gprpal.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))

;;
;; FLAG -- for gdl1577 add global tolerance control here.
;;
(defmethod %get-point-on-curve ((geometry-kernel geometry-kernel) curve parameter)
  (let ((point (make-point3d)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) 
                  ;;(n_curevn c (number-round (coerce parameter 'double-float) 8) 1 point)
                  (n_curevn c (coerce parameter 'double-float) 1 point)
                  )))
      (if (zerop flag) (nlib-point-to-gdl point)
        (let ((error-type (e_errtyp)))
          (error "Failed to get point on curve with routine u_curevn.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod get-curve-tangent ((geometry-kernel geometry-kernel) curve parameter)
  (let ((point (make-point3d))
        (vector (make-point3d)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_curtan c (coerce parameter 'double-float) 1 point vector))))
      (if (zerop flag) (values (nlib-point-to-gdl vector) (nlib-point-to-gdl point))
        (let ((error-type (e_errtyp)))
          (error "Failed to get curve tangent with routine n_curtan.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

(defmethod get-curve-curvature ((geometry-kernel geometry-kernel) curve parameter)
  (uffi:with-foreign-objects ((kappa 'c-real)
                              (point 'point) 
                              (vector 'point)
                              (center 'point)
                              (normal 'point))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_curcrv c (coerce parameter 'double-float) 1 kappa point vector 0 center normal))))
      (if (zerop flag)
          (let ((has-curvature? (not (zerop (uffi:deref-pointer kappa 'c-real)))))
            (let ((flag2 (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_curcrv  c (coerce parameter 'double-float) 1 kappa point vector (if has-curvature? 1 0) center normal))))
              (if (zerop flag2) (values (nlib-point-to-gdl vector) (nlib-point-to-gdl point)
                                        (when has-curvature? (/ (uffi:deref-pointer kappa 'c-real)))
                                        (when has-curvature? (nlib-point-to-gdl  center))
                                        (when has-curvature? (nlib-point-to-gdl normal))
                                        (when has-curvature? (subtract-vectors (nlib-point-to-gdl  center) (nlib-point-to-gdl point))))
                (let ((error-type (e_errtyp)))
                  (error "Failed to get curve curvature info with routine n_curcrv.~% The Nlib error was: `(~a) ~a.'~%"
                         error-type (error-string error-type))))))
        (let ((error-type (e_errtyp)))
                (error "Failed to get curve curvature info with routine n_curcrv.~% The Nlib error was: `(~a) ~a.'~%"
                       error-type (error-string error-type)))))))



(defmethod get-curve-total-length ((geometry-kernel geometry-kernel) curve u1 u2 tolerance tolerance-type)
  (uffi:with-foreign-object (length 'c-real)
    (let ((u1 (to-double-float u1)) (u2 (to-double-float u2))
          (tolerance (to-double-float tolerance)) 
          (tolerance-type (ecase tolerance-type (:absolute 1) (:relative 2))))
      
      (let ((flag (uffi:with-cast-pointer (c (kernel-native-curve geometry-kernel curve) 'nurbs-curve) 
                    (n_gprcle c u1  u2 tolerance tolerance-type length))))
        (if (zerop flag) (uffi:deref-pointer length 'c-real)
          (let ((error-type (e_errtyp)))
            (error "Failed to get curve length with routine n_gprcle.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))




(defmethod get-curve-first-derivative ((geometry-kernel geometry-kernel) curve)
  (let ((derivative (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_symcnd c 1 derivative stacks))))
      (if (zerop flag) (progn (add-stacks derivative stacks) derivative)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make first derivative curve with routine n_symcrd.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

#+nil
(defmethod get-curve-first-derivative ((geometry-kernel geometry-kernel) curve)
  (let ((derivative (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_symcrd c derivative stacks))))
      (if (zerop flag) (progn (add-stacks derivative stacks) derivative)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make first derivative curve with routine n_symcrd.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

(defmethod get-curve-second-derivative ((geometry-kernel geometry-kernel) curve)
  (let ((derivative (make-nurbs-curve))
        (stacks (make-nlib-stacks)))
    (let ((flag (uffi:with-cast-pointer (c curve 'nurbs-curve) (n_symcr2 c derivative stacks))))
      (if (zerop flag) (progn (add-stacks derivative stacks) derivative)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make second derivative curve with routine n_symcrd.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod get-curve-parameter-bounds ((geometry-kernel geometry-kernel) curve)
  (uffi:with-foreign-objects ((umin 'parameter) (umax 'parameter))
    (uffi:with-cast-pointer (c curve 'nurbs-curve) (u_curpar c umin umax))
    (values (uffi:deref-pointer umin 'parameter) (uffi:deref-pointer umax 'parameter))))





;;;
;;
;; Surface constructors
;;
;;;


(defmethod make-b-spline-surface ((geometry-kernel geometry-kernel) control-points
                                  weights u-degree u-knot-vector v-degree v-knot-vector)

  ;; Each inner list is a row along u; the outer list runs along v.
  (let ((u-count (length (first control-points))))
    (unless (every #'(lambda (row) (= (length row) u-count)) control-points)
      (error "Cannot make a b-spline-surface: the rows of its control net differ in length (~{~a~^, ~})."
             (mapcar #'length control-points)))
    (unless (and (= (length weights) (length control-points))
                 (every #'(lambda (row) (= (length row) u-count)) weights))
      (error "Cannot make a b-spline-surface: its weights are not the shape of its control net, ~a row~:p of ~a."
             (length control-points) u-count))
    (check-b-spline-counts "b-spline-surface" "u " u-count u-degree (length u-knot-vector))
    (check-b-spline-counts "b-spline-surface" "v " (length control-points) v-degree (length v-knot-vector)))

  ;;
  ;; FLAG -- apparently NLib wants the control points pre-multiplied by the weights. 
  ;;
  (setq control-points (mapcar #'(lambda (point-list weight-list)
				   (mapcar #'(lambda (point weight)
					       (if (= weight 1) point (scalar*vector weight point)))
					   point-list weight-list))
			       control-points weights))

  (let ((u-length (length (first control-points)))
        (v-length (length control-points))
        (stacks (make-nlib-stacks)))
    (let ((surface (make-nurbs-surface))
          (cpoints (make-array2dcpoint control-points weights stacks u-length v-length))
          (n (1- u-length))
          (m (1- v-length))
          (p u-degree)  
          (q v-degree)
          (u (make-arrayreal (mapcar #'to-double-float u-knot-vector) stacks))
          (v (make-arrayreal (mapcar #'to-double-float v-knot-vector) stacks))
          (r (1- (length u-knot-vector))) 
          (s (1- (length v-knot-vector))))
      (let ((flag (uffi:with-cast-pointer (cpts cpoints 'cpoint-array)
                    (u_maksu2 surface cpts n m p q u v r s stacks))))
        (if (zerop flag) (progn (add-stacks surface stacks) 
                                surface)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make b-spline-surface with routine u_maksu3.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))





(defmethod make-extended-surface ((geometry-kernel geometry-kernel) 
                                  &key surface curve direction which-end 
                                       continuity deformation-param)
  
  (let ((new-surface (make-nurbs-surface))
        (stacks (make-nlib-stacks))
        (direction (ecase direction (:u 1) (:v 2)))
        (which-end (ecase which-end (:start 1) (:end 2)))
        (deformation-param (when deformation-param (to-double-float deformation-param))))
    
    (let ((flag (if deformation-param
                    (n_surmbc surface curve direction which-end 
                              deformation-param
                              continuity  new-surface stacks stacks)
                  (n_surxsc surface curve direction which-end 
                            continuity  new-surface stacks stacks))))
      (handle-nlib-return (if deformation-param "n_surmbc" "n_surxsc") new-surface))))



(defmethod interpolate-surface ((geometry-kernel geometry-kernel)  points u-degree v-degree parameterization)
  (let ((surface (make-nurbs-surface))
        (u-length (length (first points)))
        (v-length (length points))
        (stacks (make-nlib-stacks)))
    
    (let ((point-array (make-array2dpoint3d points stacks)))
      
      (let ((flag (uffi:with-cast-pointer (p-array point-array 'point-array)
                    (n_fitgsi p-array
                            (1- u-length) 
                            (1- v-length) 
                            u-degree 
                            v-degree 
                            (get-parameterization-flag parameterization)
                            surface stacks))))
        (if (zerop flag)
            (progn (add-stacks surface stacks) 
                   surface)
          (progn
            (let ((error-type (e_errtyp)))
              (free-stacks stacks)
              (error "Failed to create nlib interpolated surface with routine n_fitgsi.~% Nlib error was: `(~a) ~a.'~%"
                     error-type (error-string error-type)))))))))



(defmethod approximate-surface ((geometry-kernel geometry-kernel)  points normals
                                &key (u-start 1) (v-start 1) (u-required 3) (v-required 3)
                                     (tolerance *3d-approximation-tolerance-default*))
  (let ((surface (make-nurbs-surface))
        (u-length (length (first points)))
        (v-length (length points))
        (stacks (make-nlib-stacks)))
    
    (when (and normals (not (= (length normals) (length points))))
      (error "You must have as many normals as points."))
    
    (let ((point-array (make-array2dpoint3d points stacks))
          (vector-array (when normals
                          (make-array2dpoint3d normals stacks))))
      
      (let ((flag (if vector-array 
                      (uffi:with-cast-pointer (p-array point-array 'point-array)
                        (uffi:with-cast-pointer (v-array vector-array 'point-array)
                          (n_fit-points-normals p-array v-array 
                                                (1- u-length) 
                                                (1- v-length) 
                                                1
                                                surface
                                                stacks)))
                    (uffi:with-cast-pointer (p-array point-array 'point-array)
                      (n_fitsae p-array (1- u-length) (1- v-length)
                                u-start v-start u-required v-required (to-double-float tolerance)
                                1 ;;2 single or multiple knots
                                0 ;;1 no/yes use knot vector obtained from knot removal
                                surface
                                stacks)))))
        (if (zerop flag)
            (progn (add-stacks surface stacks) 
                   surface)
          (progn
            (let ((error-type (e_errtyp)))
              (free-stacks stacks)
              (error "Failed to create nlib interpolated surface with routine n_fit-points-normals or n_fitsae.
 Nlib error was: `(~a) ~a.'~%"
                     error-type (error-string error-type)))))))))



(defmethod make-spherical-surface ((geometry-kernel geometry-kernel) center radius start-sweep end-sweep profile-angle profile-degree revolution-degree)
  (let ((c (make-point3d center))
        (r (coerce radius 'double-float))
        (as (coerce start-sweep 'double-float))
        (ae (coerce end-sweep 'double-float))
        (al (coerce profile-angle 'double-float))
        (ctp (truncate profile-degree))
        (rtp (truncate revolution-degree))
        (sur (make-nurbs-surface))
        (stacks (make-nlib-stacks)))
    (let ((flag (lisp_n_cmssph c r as ae al ctp rtp sur stacks)))
      (if (zerop flag)
          (progn (add-stacks sur stacks) 
                 sur)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make spherical surface with routine lisp_n_cmssph.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))



(defmethod make-planar-surface ((geometry-kernel geometry-kernel) p00 p01 p10 p11)
  (let ((p00 (make-point3d p00))
        (p01 (make-point3d p01))
        (p10 (make-point3d p10))
        (p11 (make-point3d p11))
        (sur (make-nurbs-surface))
        (stacks (make-nlib-stacks)))
    (let ((flag (lisp_n_cmsbil p00 p10 p01 p11 sur stacks)))
      (if (zerop flag)
          (progn (add-stacks sur stacks) 
                 sur)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make planar surface with routine lisp_n_cmsbil.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod make-revolved-surface ((geometry-kernel geometry-kernel) &key curve axis-point axis-vector  (arc 360.0) (flag 5))
  (let ((curve-in curve)
        (stacks (make-nlib-stacks))
        (surf (make-nurbs-surface))
        (axis-point (make-point3d axis-point))
        (axis-vector (make-point3d axis-vector)))
    (let ((flag (lisp_n_cmsrev curve-in axis-point axis-vector (to-double-float arc) flag surf stacks)))
      (if (zerop flag)
          (progn (add-stacks surf stacks) 
                 surf)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make revolved surface with routine lisp_n_cmsrev.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))
      

(defmethod make-ruled-surface ((geometry-kernel geometry-kernel) &key curve-1 curve-2 (direction :u))
  (let ((curve-1 (kernel-native-curve geometry-kernel curve-1))
        (curve-2 (kernel-native-curve geometry-kernel curve-2))
        (stacks (make-nlib-stacks))
        (surf (make-nurbs-surface))
        (direction (ecase direction (:u 1) (:v 2))))
    (let ((flag (n_cmsrul curve-1 curve-2 direction surf stacks)))
      (if (zerop flag)
          (progn (add-stacks surf stacks) surf)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make ruled surface with routine c_smsrul.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod make-offset-surface ((geometry-kernel geometry-kernel)
                                &key
                                surface offset-distance u-degree v-degree
                                parameterization
                                tolerance)
  (let ((new-surface (make-nurbs-surface))
        (stacks (make-nlib-stacks))
        (offset-distance (to-double-float offset-distance))
        (parameterization (get-parameterization-flag parameterization))
        (tolerance (to-double-float tolerance)))
    (let ((flag (n_apposs surface offset-distance
                          u-degree v-degree
                          parameterization (* 10 tolerance)
                          tolerance new-surface stacks)))
      (if (zerop flag)
          (progn (add-stacks new-surface stacks) new-surface)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make offset surface with routine n_apposs.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type)))))))



(defmethod split-surface-at-param ((geometry-kernel geometry-kernel) 
                                   &key native-surface u-or-v parameter)
  
  (let ((new-surface-left (make-nurbs-surface))
        (new-surface-right (make-nurbs-surface))
        (stacks (make-nlib-stacks)))
    (let ((flag (n_toossp native-surface
                          (to-double-float parameter)
                          (ecase u-or-v (:u 1) (:v 2)) ;;FLAG use constant here
                          new-surface-left
                          new-surface-right
                          stacks)))
      (if (zerop flag)
          (progn (add-stacks new-surface-left stacks)
                 (add-stacks new-surface-right stacks)
                 (list new-surface-left new-surface-right))
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to complete nlib routine ~n_toossp.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type))))
      
      #+nil
      (handle-nlib-return "n_toossp" (list new-surface-left new-surface-right))
      
      )))

(defmethod make-coons-patch ((geometry-kernel geometry-kernel)
                             &key curve-left
                                  curve-right
                                  curve-bottom
                                  curve-top
                                  derivative-left
                                  derivative-right
                                  derivative-bottom
                                  derivative-top)
  (multiple-value-bind (array stacks)
      (make-curve-sequence (list curve-left curve-right curve-bottom curve-top
                                 derivative-left derivative-right derivative-bottom derivative-top))
    (let ((curve-left (tag-pointer (uffi:deref-array array 'nurbs-array 0) 'nurbs-curve))
          (curve-right (tag-pointer (uffi:deref-array array 'nurbs-array 1) 'nurbs-curve))
          (curve-bottom (tag-pointer (uffi:deref-array array 'nurbs-array 2) 'nurbs-curve))
          (curve-top (tag-pointer (uffi:deref-array array 'nurbs-array 3) 'nurbs-curve))
          (derivative-left (tag-pointer (uffi:deref-array array 'nurbs-array 4) 'nurbs-curve))
          (derivative-right (tag-pointer (uffi:deref-array array 'nurbs-array 5) 'nurbs-curve))
          (derivative-bottom (tag-pointer (uffi:deref-array array 'nurbs-array 6) 'nurbs-curve))
          (derivative-top (tag-pointer (uffi:deref-array array 'nurbs-array 7) 'nurbs-curve))
          (surface-stacks (make-nlib-stacks))
          (surface (make-nurbs-surface))
          )
      
      (let ((flag (n_ascbbc curve-left
                            curve-right
                            curve-bottom
                            curve-top
                            derivative-left
                            derivative-right
                            derivative-bottom
                            derivative-top
                            0 ;; pass this in as flag
                            surface
                            stacks
                            surface-stacks)))
        (if (zerop flag)
            (progn
              (add-stacks surface stacks)
              (add-stacks surface surface-stacks)
              surface)
          (let ((error-type (e_errtyp)))
            (error "Failed to make coons patch with routine n_ascbbc. The NLib error was: '(~a) ~a.'~%"
                   error-type (error-string error-type))))))))
#|

;;Test data for coons patch

 (setq c1 (make-object 'fitted-curve :points (list (make-point 0 0 0) (make-point 1 0 1) (make-point 2 0 0))))
 (setq c2 (make-object 'fitted-curve :points (list (make-point 0 1 -0.5) (make-point 1 1 -1) (make-point 2 1 -0.5))))
 (setq c3 (make-object 'fitted-curve :points (list (make-point 0 2 0) (make-point 1 2 1) (make-point 2 2 0))))
 (setq surf (make-object 'lofted-surface :curves (list c1 c2 c3)))

|#



(defmethod make-approximated-subsurface ((geometry-kernel geometry-kernel)
                                         ;; NOTE -- these are GDL types
                                         &key surface
                                              curve-top
                                              curve-bottom
                                              curve-left
                                              curve-right
                                              curve-top-uv
                                              curve-bottom-uv
                                              curve-left-uv
                                              curve-right-uv)
  (multiple-value-bind (top-bottom-curves top-bottom-curve-stacks)
      (make-curve-sequence (list curve-top curve-bottom))
    (multiple-value-bind (left-right-curves left-right-curve-stacks)
        (make-curve-sequence (list curve-left curve-right))
      (multiple-value-bind (top-bottom-uv-curves top-bottom-uv-curve-stacks)
          (make-curve-sequence (list curve-top-uv curve-bottom-uv))
        (multiple-value-bind (left-right-uv-curves left-right-uv-curve-stacks)
            (make-curve-sequence (list curve-left-uv curve-right-uv))
          (let ((new-surface (make-nurbs-surface))
                (stacks (make-nlib-stacks)))
            (let ((flag (n_appsbs top-bottom-curves
                                  left-right-curves
                                  top-bottom-uv-curves
                                  left-right-uv-curves
                                  (kernel-native-surface geometry-kernel surface)
                                  new-surface
                                  (uffi:make-null-pointer 'void-function)
                                  (uffi:make-null-pointer 'void-function)
                                  stacks)))
              ;; The five stacks belong to the NEW surface and go when it is
              ;; garbage.  Until 2026-12-05 they were given to SURFACE, the
              ;; object the new one is cut from: every subsurface made of
              ;; it added five that stayed for as long as it lived, and
              ;; were freed under the subsurfaces when it went.
              (if (zerop flag)
                  (progn (add-stacks new-surface stacks)
                         ;;
                         ;; FLAG -- probably can free all these next ones immediately
                         ;; 
                         (add-stacks new-surface top-bottom-curve-stacks)
                         (add-stacks new-surface left-right-curve-stacks)
                         (add-stacks new-surface top-bottom-uv-curve-stacks)
                         (add-stacks new-surface left-right-uv-curve-stacks)
                         new-surface)
                  
                (let ((error-type (e_errtyp)))
                  (dolist (stacks (list stacks top-bottom-curve-stacks left-right-curve-stacks
                                        top-bottom-uv-curve-stacks left-right-uv-curve-stacks))
                    (free-stacks stacks))
                  (error "Failed to make subsurface with routine n_appsbs.~% The Nlib error was: `(~a) ~a.'~%"
                         error-type (error-string error-type)))))))))))
  


;;;
;;
;; Surface accessors
;;
;;;

(defmethod bounding-box ((geometry-kernel geometry-kernel) surface)
  
  
  (uffi:with-foreign-objects ((box 'minmaxbox))
    (let ((flag (uffi:with-cast-pointer (surf surface 'nurbs-surface) (n_surbox surf box))))
      (if (zerop flag)
          (let ((xl (uffi:get-slot-value box 'minmaxbox 'xl))
                (xr (uffi:get-slot-value box 'minmaxbox 'xr))
                (yb (uffi:get-slot-value box 'minmaxbox 'yb))
                (yt (uffi:get-slot-value box 'minmaxbox 'yt))
                (zn (uffi:get-slot-value box 'minmaxbox 'zn))
                (zf (uffi:get-slot-value box 'minmaxbox 'zf)))
            (list (make-point xl yb zn) (make-point xr yt zf)))
        (let ((error-type (e_errtyp)))
          (error "Failed to get bounding box from surface with routine n_surbox.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod get-surface-b-spline-data ((geometry-kernel geometry-kernel) surface)
  (multiple-value-bind (control-points weights)
      (get-surface-control-points geometry-kernel surface)
    (when (eql (first (first weights)) (- most-positive-double-float))
      (setq weights (make-list (length weights) 
                               :initial-element (make-list (length (first weights)) :initial-element 1.0))))
    (uffi:with-foreign-objects ((p :short) (q :short))
      (uffi:with-cast-pointer (surf surface 'nurbs-surface) (u_surdeg surf p q))
      (let ((p (uffi:deref-pointer p :short))
            (q (uffi:deref-pointer q :short)))
        (uffi:with-foreign-objects ((r :long) 
                                    (s :long)
                                    (u-knots '(* c-real))
                                    (v-knots '(* c-real)))
          (uffi:with-cast-pointer (surf surface 'nurbs-surface) (u_surknt surf r s u-knots v-knots))
          (let ((r (uffi:deref-pointer r :long))
                (s (uffi:deref-pointer s :long)))
            (let ((u-knots (let (result)
                             (dotimes (n (1+ r) (nreverse result))
                               (push (uffi:deref-array (uffi:deref-pointer u-knots '(* double-array))
                                                       'double-array n) 
                                     result))))
                  (v-knots (let (result)
                             (dotimes (n (1+ s) (nreverse result))
                               (push (uffi:deref-array (uffi:deref-pointer v-knots '(* double-array))
                                                       'double-array n) 
                                     result)))))
              (values control-points weights u-knots v-knots p q))))))))


(defmethod get-surface-control-points ((geometry-kernel geometry-kernel) native-surface)
  (when (foreign-pointer? native-surface) (setq native-surface (tagged-pointer-address native-surface)))
  (uffi:with-cast-pointer (surface native-surface 'nurbs-surface)
    (let* ((surface (if (foreign-pointer? surface) (tagged-pointer-address surface) surface))
           (cnet (uffi:get-slot-value surface 'nurbs-surface 'net))
           (m-len (1+ (uffi:get-slot-value cnet 'cnet 'm)))
           (n-len (1+ (uffi:get-slot-value cnet 'cnet 'n)))
           (pw (uffi:get-slot-value cnet 'cnet 'pw)))
      (let (outer)
        (dotimes (m m-len)
          (let (inner)
            (dotimes (n n-len)
              (let ((cpoint (uffi:deref-array (uffi:with-cast-pointer (p pw '(* cpoint)) 
						(uffi:deref-array p 'cpoint-array-2d n)) 'cpoint-array m)))
                (push (nlib-cpoint-to-gdl cpoint) inner)))
            (push (nreverse inner) outer)))
        (setq outer (nreverse outer))
        (values
         (mapcar #'(lambda (list) (mapcar #'(lambda(point) (subseq point 0 3)) list)) outer)
         (mapcar #'(lambda (list) (mapcar #'(lambda(point) (aref point 3)) list)) outer))))))


(defun evaluate-parameter-in-domain (iw-surface index parameter)
  (let* ((extent2d (iw-surface-get-natural-uv-domain iw-surface))
         (vector2d (iw-extent2d-evaluate extent2d parameter parameter))
         (vector2d (prog1 (iw-point2d-to-gdl vector2d) (delete-iwpoint2d vector2d))))
    (prog1 (svref vector2d index) (delete-iwextent2d extent2d))))
    

(defun get-iso-curve (surface parameter direction)
  (let ((curve (make-nurbs-curve)) (stacks (make-nlib-stacks)))
    
    (let ((flag (uffi:with-cast-pointer (s (kernel-native-surface *smlib-geometry-kernel* surface) 'nurbs-surface)
                  (n_tooscx s (coerce parameter 'double-float) (ecase direction (:u 1) (:v 2)) 
                            curve stacks))))
      (if (zerop flag) 
          (progn (add-stacks curve stacks) curve)
        (let ((error-type (e_errtyp)))
           (free-stacks stacks)
          (error "Failed to get isoparametric curve from surface with routine n_tooscx.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

(defmethod get-iso-curves ((geometry-kernel geometry-kernel) surface direction number)
  ;;
  ;; NOTE -- many-to-one stacks addition
  ;;
  ;;
  ;; FLAG -- look at reusing the curve and stacks by doing it on the fly in a format view.
  ;;

  (unless number
    (warn ":isos and/or :isos in display-controls for ~s (~s) is missing for direction ~s" surface 
          (the-object surface root-path) direction)
    (setq number (or (getf *isos-default* direction) 2)))
  
  (let ( (stacks (make-nlib-stacks))
        (nlib-surface (kernel-native-surface geometry-kernel surface))
        (iw-surface (kernel-native-surface-iw geometry-kernel surface)))
    (let ((direction (ecase direction (:u 1) (:v 2))))
      (let ((parameters (list-of-numbers 0 1 (/ (1- number))))
           
            (first? t)
            result)
        
        (declare (ignore first?))
        
        (dolist (parameter parameters)
          
          (setq parameter 
            (evaluate-parameter-in-domain iw-surface (- 1 (1- direction)) (to-double-float parameter)))
          
          (let ((curve (make-nurbs-curve))) 
            (push (let ((flag (uffi:with-cast-pointer 
                                  (s nlib-surface 'nurbs-surface) 
                                (n_tooscx s parameter direction curve stacks))))
		    
                    (if (zerop flag) 
                        (progn (add-stacks curve stacks) curve)
                      (let ((error-type (e_errtyp)))
                        (free-stacks stacks)
                        (error "Failed to get isoparametric curve from surface with routine n_tooscx.~% The Nlib error was: `(~a) ~a.'~%"
                               error-type (error-string error-type))))) result)))
        
        (setq result (nreverse result))

        (add-stacks result stacks)

        result

        ))))    


(defmethod %get-point-on-surface ((geometry-kernel geometry-kernel) surface u v)
  (let ((point (make-point3d)))
    (uffi:with-cast-pointer (s surface 'nurbs-surface) (n_surevn s (coerce u 'double-float) (coerce v 'double-float) 1 1 point))
    (nlib-point-to-gdl point)))


(defmethod get-surface-normal ((geometry-kernel geometry-kernel) surface u v)
  (let ((point (make-point3d))
        (vector (make-point3d))
        (su (make-point3d))
        (sv (make-point3d)))
    (uffi:with-cast-pointer (s surface 'nurbs-surface) (n_surnor s (coerce u 'double-float) (coerce v 'double-float) 1 1 point su sv vector))
    (values (nlib-point-to-gdl vector) (nlib-point-to-gdl point) (nlib-point-to-gdl su) (nlib-point-to-gdl sv))))

;;;
;;
;; Memory management
;;
;;;


(defun free-memory (stacks)
  (if (null-pointer-p stacks) ;;(null stacks)
      (when *debug?* (warn "Trying to free null stacks...~%"))
    (free-stacks stacks)))



(defun free-stacks (stacks)
  (when *debug?* (format t "~&Freeing Stacks ~a...~%" stacks))
  (when *do-n_enurbs?* (n_enurbs stacks))
  (when *free-foreign-objects?* (uffi:free-foreign-object (tagged-pointer-address stacks))))


(defmethod add-stacks (object stacks)
  "Register OBJECT as an owner of STACKS: its finalization releases the
stacks, which is freed when its last owner is gone (*stacks-owners*).
The stacks rides in the finalizer's own closure: the entry in the
weak *stacks-hash* (kept for get-stacks) is usually gone by the time
the finalizer runs -- 84% of the time on 2026-09-23 -- and the old
clean-stacks, which looked it up there, then leaked the pool."
  (when *debug?* (format t "~&Pushing to Stacks ...~%" stacks) (print-variables object stacks))
  (with-smlib-lock
    (let* ((current (gethash object *stacks-hash*))
           (current (if (listp current) current (list current)))
           (address (native-address stacks)))
      (unless (member address current :key #'native-address)
        (setf (gethash object *stacks-hash*) (if current (cons stacks current) stacks))
        (incf (gethash address *stacks-owners* 0))
        ;; On every Lisp but CMUCL (whose finalizers take no argument).
        ;; Until 2026-12-03 SBCL, CCL and EGCL registered nothing here
        ;; and never released a stacks.
        #-cmu
        (finalize* object #'(lambda (finalized) (declare (ignore finalized)) (release-stacks stacks)))
        #+cmu
        (finalize* object #'(lambda () (release-stacks stacks)))))))

(defun release-stacks (stacks)
  "Drop one owner of STACKS; free it with the last one."
  (with-smlib-lock
    (let* ((address (native-address stacks))
           (remaining (decf (gethash address *stacks-owners* 1))))
      (when *debug?* (print-variables stacks remaining))
      (when (<= remaining 0)
        (remhash address *stacks-owners*)
        (incf *stacks-freed*)
        (free-memory stacks)))))

(defun get-stacks (object)
  (gethash object *stacks-hash*))


;;;
;;
;; Allocations from Lisp side, normally use only for local ("let")
;; allocation.
;;
;;;
(defun make-point3d (&optional vector)
  (let ((point (tag-pointer (uffi:allocate-foreign-object 'point) 'point)))
    (when vector (a_getpoi (to-double-float (get-x vector)) (to-double-float (get-y vector)) (to-double-float (get-z vector)) point))
    #-lispworks
    (finalize* point #'(lambda(obj) 
                         (when  *debug?* (format t "Freeing nurbs point3d ~a~%" obj))
                         (uffi:free-foreign-object (tagged-pointer-address obj))))
    point))

(defun make-nurbs-curve ()
  (let ((curve (tag-pointer (uffi:allocate-foreign-object 'nurbs-curve) 'nurbs-curve)))
    #-lispworks
    (finalize* curve #'(lambda(obj) 
                         (when  *debug?* (format t "Freeing nurbs curve ~a~%" obj))
                         (uffi:free-foreign-object (tagged-pointer-address obj))))
    (u_inicur curve) curve))

(defun make-nurbs-surface ()
  (let ((surface (tag-pointer (uffi:allocate-foreign-object 'nurbs-surface) 'nurbs-surface)))
    #-lispworks
    (finalize* surface #'(lambda(obj) 
                           (when  *debug?* (format t "Freeing nurbs surface ~a~%" obj))
                           (when *free-foreign-objects?* (uffi:free-foreign-object (tagged-pointer-address obj)))))
    (u_inisur surface) surface))

;;
;; NOTE -- after these are made, should normally be added to
;; *stacks-hash*.
;;
(defun make-nlib-stacks ()
  (progn ;;bt:with-lock-held (*smlib-lock*)
    (let ((stacks (tag-pointer (uffi:allocate-foreign-object 'stacks) 'stacks)))
      (n_inurbs stacks) stacks)))
;;;
;;
;; Allocations from C side -- normally we want to pass pre-made stacks
;; into these.
;;
;;;

(defun make-arrayreal (real-list &optional (stacks (make-nlib-stacks)) (length (length real-list)))
  (let ((array (s_getr1d (if length (1- length) -1) stacks))
        (count -1))
    (mapc #'(lambda(real)
              (setf (uffi:deref-array array 'double-array (incf count)) (to-double-float real))) real-list)
    (values array stacks)))

(defun make-arraycpoint (cpoint-list weight-list &optional (stacks (make-nlib-stacks)) (length (length cpoint-list)))
  (let ((array (s_getc1d (if length (1- length) -1) stacks)) 
        (count -1))
    (mapc #'(lambda(cpoint weight)
              (incf count) 
              (uffi:with-cast-pointer (target (uffi:deref-array array 'cpoint-array count) 'cpoint)
                (a_setcpw (to-double-float weight) target)
                (a_setcpx (to-double-float (get-x cpoint)) target)
                (a_setcpy (to-double-float (get-y cpoint)) target)
                (a_setcpz (to-double-float (get-z cpoint)) target)))
          cpoint-list weight-list)
    
    (when (every #'(lambda(val)(near-to? val 1.0)) weight-list) (make-nonrational-cpoints array (length cpoint-list)))

    (values array stacks)))


(defun make-arraypoint3d (point-list &optional (stacks (make-nlib-stacks)) (length (length point-list)))
  (let ((array (s_getp1d (if length (1- length) -1) stacks)) (count -1))
    (mapc #'(lambda(point)
              (incf count)
              (uffi:with-cast-pointer (target (uffi:deref-array array 'point-array count) 'point)
                (a_getpoi (to-double-float (get-x point)) (to-double-float (get-y point)) (to-double-float (get-z point)) target)))
          point-list) (values array stacks)))
 
(defun make-array2dreal (list-of-lists &optional (stacks (make-nlib-stacks))

                                                 (u-length (1- (length (first list-of-lists))))
                                                 (v-length (1- (length list-of-lists))))
  (let* ((array (s_getr2d u-length v-length stacks)) 
         (u -1) 
         (v -1))
    (mapc #'(lambda(reals)
              (incf v)
              (setq u -1)
              (mapc #'(lambda(real) 
                        (incf u) 
                        (setf (uffi:deref-array (uffi:deref-array array 'double-array-2d u) 'double-array v) (to-double-float real)))
                    reals))
          list-of-lists) 
    (values array stacks)))


(defun make-array2dcpoint (cpoint-list-of-lists weight-list-of-lists &optional (stacks (make-nlib-stacks)) 
                                                                               (u-length (length (first cpoint-list-of-lists)))
                                                                               (v-length (length cpoint-list-of-lists)))
  (let ((array (s_getc2d (if u-length (1- u-length) -1) (if v-length (1- v-length) -1) stacks)) 
        (u-count -1) (v-count -1))
    (mapc #'(lambda(cpoint-list weight-list) 
              (incf v-count) (setq u-count -1)
              (mapc #'(lambda(cpoint weight)
                        (incf u-count)
                        (uffi:with-cast-pointer (target (uffi:deref-array (uffi:deref-array array 'cpoint-array-2d u-count) 'cpoint-array v-count) 'cpoint)
                          (a_setcpw (to-double-float weight) target) (a_setcpx (to-double-float (get-x cpoint)) target)
                          (a_setcpy (to-double-float (get-y cpoint)) target) (a_setcpz (to-double-float (get-z cpoint)) target)))
                    cpoint-list weight-list)) cpoint-list-of-lists weight-list-of-lists)

    ;;(make-nonrational-cpoints array)

    (values array stacks)))

 
(defun make-array2dpoint3d (point-list-of-lists &optional (stacks (make-nlib-stacks))
                                                          (u-length (length (first point-list-of-lists)))
                                                          (v-length (length point-list-of-lists)))
  (let ((array (s_getp2d u-length v-length stacks))
        (u-count -1) (v-count -1))
    (mapc #'(lambda(point-list)
              (incf v-count) (setq u-count -1)
              (mapc #'(lambda(point)
                        (incf u-count)
                        (uffi:with-cast-pointer (target (uffi:deref-array (uffi:deref-array array 'point-array-2d u-count) 'point-array v-count) 'point)
                          (a_getpoi (to-double-float (get-x point)) (to-double-float (get-y point)) (to-double-float (get-z point)) target)))
                    point-list)) point-list-of-lists)    
    (values array stacks)))


;;;
;;
;; Utilities
;;
;;;


(defun reload-smlib ()
  (uffi:load-foreign-library (library-path) :force-load t))

(defun nlib-point-to-gdl (point)
  (let ((point (if (foreign-pointer? point) (tagged-pointer-address point) point)))
    (let ((x (uffi:get-slot-value point 'point 'x))
          (y (uffi:get-slot-value point 'point 'y))
          (z (uffi:get-slot-value point 'point 'z)))
      (when (= (abs x) most-positive-double-float) (setq x 0))
      (when (= (abs y) most-positive-double-float) (setq y 0))
      (when (= (abs z) most-positive-double-float) (setq z 0))
      (make-vector x y z))))

(defun nlib-cpoint-to-gdl (cpoint)
  (let ((cpoint (if (foreign-pointer? cpoint) (tagged-pointer-address cpoint) cpoint)))
    (let ((x (uffi:get-slot-value cpoint 'cpoint 'x))
          (y (uffi:get-slot-value cpoint 'cpoint 'y))
          (z (uffi:get-slot-value cpoint 'cpoint 'z))
          (w (uffi:get-slot-value cpoint 'cpoint 'w)))
      
      (when (= (abs x) most-positive-double-float) (setq x 0))
      (when (= (abs y) most-positive-double-float) (setq y 0))
      (when (= (abs z) most-positive-double-float) (setq z 0))
      ;;(when (= (abs w) most-positive-double-float) (setq w 0))
      (when (= (abs w) most-positive-double-float) (setq w 1))
      
      ;;
      ;; FLAG -- we are now un-multiplying the control point by the
      ;; weight, because apparently NLib is returing pre-weighted
      ;; control points.
      ;;
      (let ((3d-point (make-vector x y z)))
	(when (/= w 1) 
	  (setq 3d-point (scalar*vector (/ 1 w) 3d-point)))
	(make-vector (get-x 3d-point) (get-y 3d-point) (get-z 3d-point) w)))))
               


;;
;; Fitting
;;


(defun fit-points (&key (m 3) (n 4) (u_degree 3) (v_degree 4))
  (let ((stacks (make-nlib-stacks)) (surface (make-nurbs-surface)))
    (let ((flag (fit_cloud stacks surface m n u_degree v_degree)))
      (if (zerop flag) (progn (add-stacks surface stacks)
                              surface)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to make fitted pointcloud surface with routine bug.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))
    



;;;;
;;
;; Enum lookups
;;
;;;;

(defun get-parameterization-flag (parameterization)
  (ecase parameterization (:uniform 1) (:chord-length 2) (:centripetal 3) (:inherited 4)))

(defun get-tangent-method (tangent-method)
  (ecase tangent-method (:bessel 1) (:akima 2)))

(defun error-string (code)
  (ecase code
    (1 "Curve definition error (e.g. n+p+1!=m)")
    (2 "Surface definition error")
    (3 "Degree limit error (p>MAXDEG)")
    (4 "Knot vector error (e.g. u[i]>u[i-1])")
    (5 "Weight error (negative or too small)")
    (6 "Parameter value error (e.g. u<U[0])")
    (7 "Index range error (e.g. i<0)")
    (8 "Derivative value error (e.g. C'(u)=0.0)")
    (9 "Insufficient storage")
    (10 "Math function error (e.g. domain error)")
    (11 "Numerical failure (e.g. zero division)")
    (12 "Convergence failure")
    (13 "Error in called routine")
    (14 "Input data is corrupt")
    (15 "Memory allocation error")
    (16 "System of equations error (e.g. singular)")
    (17 "Geometric operation failure")
    (18 "Cannot open file")
    (19 "Tolerance error")
    (20 "Derivative limit error (der > MAXDER)")
    (21 "Knot multiplicity error (kml > degree)")))


(defun fit-circle (points &key (tolerance 0.01))
  
  (let* ((length (length points))
         (curve (make-nurbs-curve))
         (stacks (make-nlib-stacks))
         (pstacks (make-nlib-stacks))
         (point-array (make-arraypoint3d points pstacks length)))
    (uffi:with-foreign-objects ((cut :short) (era 'c-real) (erm 'c-real))
      (let ((flag (n_fitbca point-array (1- length) (to-double-float tolerance) 3 1 2 curve cut era erm stacks)))
        (print-variables flag)
        curve))))


(defun make-point-sequence (points &optional (length (length points)))
  (let ((array (uffi:allocate-foreign-object `(* point) length))
        (count -1))
    (dolist (point (if (listp points) points (coerce points 'list)) array)
      (let ((member (uffi:deref-array array 'point-array (incf count))))
        (setf (uffi:get-slot-value member 'point 'x) (to-double-float (get-x point))
              (uffi:get-slot-value member 'point 'y) (to-double-float (get-y point))
              (uffi:get-slot-value member 'point 'z) (to-double-float (get-z point)))))))



(defun make-curve-sequence (curves &optional (length (length curves)))
  (let* ((stacks (make-nlib-stacks))
         (array (s_getcu1 (1- length) 1 stacks))
         (count -1))
    (dolist (curve (if (listp curves) curves (coerce curves 'list)) (values array stacks))
      (let* ((pointer (uffi:deref-array array 'nurbs-array (incf count)))
             (native (kernel-native-curve *smlib-geometry-kernel* curve)))
        (let ((n (if (typep native 'integer) (tag-pointer native 'nurbs-curve) native)))
          (uffi:with-cast-pointer (p pointer 'nurbs-curve)
            (when (foreign-pointer? n) (setq n (tagged-pointer-address n)))
            (setf (uffi:get-slot-value p 'nurbs-curve 'p) (uffi:get-slot-value n 'nurbs-curve 'p)
                  (uffi:get-slot-value p 'nurbs-curve 'pol) (uffi:get-slot-value n 'nurbs-curve 'pol)
                  (uffi:get-slot-value p 'nurbs-curve 'knt) (uffi:get-slot-value n 'nurbs-curve 'knt))))))))



(defun make-surface-sequence (surfaces &optional (length (length surfaces)))
  (let* ((stacks (make-nlib-stacks))
         (array (s_getsu1 (1- length) 1 stacks))
         (count -1))
    (dolist (surface (if (listp surfaces) surfaces (coerce surfaces 'list)) (values array stacks))
      (let* ((pointer (uffi:deref-array array 'surface-array (incf count)))
             (native (kernel-native-surface *smlib-geometry-kernel* surface)))
        (when (foreign-pointer? native) (setq native (tagged-pointer-address native)))
        (setf (uffi:get-slot-value pointer 'nurbs-surface 'net) (uffi:get-slot-value native 'nurbs-surface 'net)
              (uffi:get-slot-value pointer 'nurbs-surface 'p) (uffi:get-slot-value native 'nurbs-surface 'p)
              (uffi:get-slot-value pointer 'nurbs-surface 'q) (uffi:get-slot-value native 'nurbs-surface 'q)
              (uffi:get-slot-value pointer 'nurbs-surface 'knu) (uffi:get-slot-value native 'nurbs-surface 'knu)
              (uffi:get-slot-value pointer 'nurbs-surface 'knv) (uffi:get-slot-value native 'nurbs-surface 'knv))))))


(defmethod return-compatible-surfaces ((geometry-kernel geometry-kernel) surfaces &key (length (length surfaces)))
  (multiple-value-bind  (array stacks )
      (make-surface-sequence surfaces length)
    (let ((flag (n_toosco array (1- length) stacks)))
      (if (zerop flag) 
          
         ;; (let (result)
           ;; (dotimes (n length (nreverse result))
            ;;  (push (uffi:deref-array array 'surface-array n) result))
            
          (let (result)
            (dotimes (n length )
              (push (tag-pointer (uffi:deref-array array 'surface-array n) 'nurbs-surface) 
                    result))
            
            (let ((result (nreverse result)))
              (add-stacks result stacks)
              result))
        
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to make surfaces compatible with routine n_toosco.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type)))))))



  
(defmethod join-surfaces ((geometry-kernel geometry-kernel) surface1 surface2
                          &key (tolerance *3d-tolerance-default*) (direction :u))
  (let ((s1 (kernel-native-surface geometry-kernel surface1))
        (s2 (kernel-native-surface geometry-kernel surface2))
        (stacks (make-nlib-stacks))
        (surf (make-nurbs-surface))
        (direction (ecase direction (:u 1) (:v 2))))
    (let ((flag (n_toojts s1 s2 direction (to-double-float tolerance) surf stacks)))
      (if (zerop flag)
          (progn (add-stacks surf stacks) surf)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to join surfaces with routne n_toojts.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))



(defmethod interpolate-c11-surface ((geometry-kernel geometry-kernel)  points  &key (tangent-method :akima))
  (let ((surface (make-nurbs-surface))
        (u-length (length (first points)))
        (v-length (length points))
        (stacks (make-nlib-stacks)))

    (multiple-value-bind (point-array stacks)
        (make-array2dpoint3d points stacks)
      (let ((flag (uffi:with-cast-pointer (p-array point-array 'point-array)
                    (n_fitslb p-array
                            (1- u-length) 
                            (1- v-length) 
                            (get-tangent-method tangent-method) ;; 1 Bessel's method, 2 Akima's method
                            surface stacks))))
        (if (zerop flag)
            ;; the stacks holds the points and the new surface's data and goes
            ;; when the surface does, as in interpolate-surface.  Until
            ;; 2026-12-05 it was given no owner and never released; a note
            ;; here asked why freeing it caused problems, and with this
            ;; kernel it causes none that the leak test or 3,000 surfaces
            ;; made and dropped under glibc's heap checks could find.
            (progn (add-stacks surface stacks)
                   surface)
          (progn
            (let ((error-type (e_errtyp)))
              (free-stacks stacks)
              (error "Failed to create nlib C11 interpolated surface with routine n_fitslb.~% Nlib error was: `(~a) ~a.'~%"
                     error-type (error-string error-type)))))))))


(defun surface-swap-uv (native-surface)
  (let ((stacks (make-nlib-stacks)))
    (u_swapuv native-surface stacks)
    native-surface))


;;;-----------------
;;;-added-by-Teodor-
;;;-----------------

(defmethod tooccl ((geometry-kernel geometry-kernel) curve &key (tolerance *3d-approximation-tolerance-default*))
  (let ((stacks (make-nlib-stacks))
        (new-curve (make-nurbs-curve)))
    (let ((flag (n_tooccl curve (to-double-float tolerance) new-curve stacks)))
      (if (zerop flag) 
          ;; as in gprcap: the new curve owns the stacks its data is in
          (progn (add-stacks new-curve stacks) new-curve)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to reparameterize curves with routine n_tooccl.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

(defmethod curve-knot-scale ((geometry-kernel geometry-kernel) curve &key (u-min 0.0 )(u-max 1.0 ))
  
  (n_curkts curve (to-double-float u-min) (to-double-float u-max)) curve)
  
(defmethod surf-grid-points ((geometry-kernel geometry-kernel) surface 
                             &key  u-parameters  v-parameters (u-direction 1) (v-direction 2))
  (let((stacks (make-nlib-stacks))
       (u-length (length u-parameters))
       (v-length (length v-parameters)))
    (multiple-value-bind (u-parameter u-param-stacks) (make-arrayreal (mapcar #'to-double-float u-parameters))
      (multiple-value-bind (v-parameter v-param-stacks) (make-arrayreal (mapcar #'to-double-float v-parameters))
        (let((points (s_getp2d (1- u-length) (1- v-length) stacks)))
          (let ((flag (n_surevg surface u-parameter v-parameter (1- u-length) (1- v-length)
                                 u-direction  v-direction points)))
            (if (zerop flag) 
                (let (outer)
                  (dotimes (m u-length)
                    (let (inner)
                      (dotimes (n v-length)
                        (let ((point (uffi:deref-array 
                                      (uffi:with-cast-pointer (p points '(* point))
                                        (uffi:deref-array p 'point-array-2d n)) 
                                      'point-array m)))
                          (push (nlib-point-to-gdl point) inner)))
                      (push (nreverse inner) outer)))
                  (free-stacks stacks)
                  (free-stacks u-param-stacks)
                  (free-stacks v-param-stacks)
                  outer)
              (let ((error-type (e_errtyp)))
                (error "Failed to get grid-points on surface with routine n_surevg.~% The Nlib error was: `(~a) ~a.'~%"
                       error-type (error-string error-type))))))))))

(defmethod approximated-surface-with-quads ((geometry-kernel geometry-kernel) surface  &key  (tolerance 0.1) (tolerance-method 2))
  (let((stacks (make-nlib-stacks)))
    ;; (points (tag-pointer (uffi:allocate-foreign-object '(* point)) '(* point)))
    ;; (u-parameters (tag-pointer (uffi:allocate-foreign-object '(* c-real)) '(* c-real)))
    ;; (v-parameters (tag-pointer (uffi:allocate-foreign-object '(* c-real)) '(* c-real)))
    ;; (u-index (tag-pointer (uffi:allocate-foreign-object ' c-real) 'c-real))
    ;; (v-index (tag-pointer (uffi:allocate-foreign-object ' c-real) 'c-real)))
    (let((points (s_getp2p -1 -1 stacks))
         (u-parameters (s_getr1p  -1 stacks))
         (v-parameters (s_getr1p  -1 stacks))
         (u-index (s_getr1d  -1 stacks))
         (v-index (s_getr1d  -1 stacks)))
      (let ((flag (n_gprsla 
                   surface 
                   (to-double-float tolerance)
                   tolerance-method
                   1 points 
                   u-parameters
                   v-parameters 
                   u-index 
                   v-index 
                   stacks)))
        (if (zerop flag) 
;;;just for test I used u-index v-index to be 2
;;;(u_shwstk stacks)
            (let (outer)
              (dotimes (m 1)
                (let (inner)
                  (dotimes (n 1)
                    (let ((point (uffi:deref-array 
                                  (uffi:with-cast-pointer (p points '(* point))
                                    (uffi:deref-array p 'point-array-2d n)) 
                                  'point-array m)))
                      (push (nlib-point-to-gdl point) inner)))
                  (push (nreverse inner) outer)))
              (free-stacks stacks))
          (let ((error-type (e_errtyp)))
            (error "Failed to get quads elements on surface with routine n_gprsla.~% The Nlib error was: `(~a) ~a.'~%"
                   error-type (error-string error-type))))))))


(defmethod  reduce-surface-knot ((geometry-kernel geometry-kernel) surface 
                                 &key (tolerance) (direction)) 
                                      
  (let ((surface-in (kernel-native-surface geometry-kernel surface))
        (stacks (make-nlib-stacks))
        (surface-out (make-nurbs-surface))
        (direction-case (ecase direction (:u 1) (:v 2) (:uv 3))))
    (let ((flag (n_toosra surface-in (to-double-float tolerance) direction-case surface-out stacks)))
      (if (zerop flag)
          (progn (add-stacks surface-out stacks) surface-out)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks)
          (error "Failed to reduce surface knot  with routne n_toosra.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))


(defmethod make-extend-curve ((geometry-kernel geometry-kernel) curve
                           &key (distance) (distance-type) (extending-from)(continuity)) 
  (let ((curve-in (kernel-native-curve geometry-kernel curve))
        (stacks-in  (make-nlib-stacks))
        (stacks-out (make-nlib-stacks))
        (curve-out (make-nurbs-curve))
        (distance-case  (ecase distance-type (:absolute 1) (:relative 2)))
        (extending-case (ecase extending-from (:start 1) (:end 2)))
        (continuit-case (ecase continuity (:g1 2) (:g2 3) (:cmax 4))))
    (let ((flag (n_curxcd (tagged-pointer-address curve-in)
			  (to-double-float distance) distance-case extending-case continuit-case
			  (tagged-pointer-address curve-out)
			  stacks-in stacks-out)))
      ;; The routine takes the stacks of the curve it is handed only to
      ;; extend that curve in place; for a new curve everything goes in
      ;; stacks-out and stacks-in holds nothing.  It is freed either way.
      ;; Until 2026-12-05 it was left when the call succeeded.
      (if (zerop flag)
          (progn (free-stacks stacks-in)
                 (add-stacks curve-out stacks-out) curve-out)
        (let ((error-type (e_errtyp)))
          (free-stacks stacks-in)
          (free-stacks stacks-out)
          (error "Failed to extend curve with routine n_curxcd.~% The Nlib error was: `(~a) ~a.'~%"
                 error-type (error-string error-type)))))))

  
(defmethod surf-fit-nxm-bound ((geometry-kernel geometry-kernel) points curve-top curve-bottom curve-left curve-right 
                               v-parameters u-parameters
                              )
  (let ((surface (make-nurbs-surface))
        (u-length (length (first points)))
        (v-length (length points))
        (parameters-v  (if v-parameters 
                           (make-arrayreal (mapcar #'to-double-float v-parameters)) 
                         (uffi:make-null-pointer 'void-function)))      
        (parameters-u  (if u-parameters                            
                           (make-arrayreal (mapcar #'to-double-float u-parameters)) 
                         (uffi:make-null-pointer 'void-function)))

        (top-bottom-curves (make-curve-sequence (list curve-top curve-bottom)))
        (left-right-curves (make-curve-sequence (list curve-left curve-right)))
        (stacks (make-nlib-stacks)))
    (multiple-value-bind (point-array stacks)
        (make-array2dpoint3d points stacks)
      (let ((flag (uffi:with-cast-pointer (p-array point-array 'point-array)
                    (n_fitsib p-array
                              (1- u-length) 
                              (1- v-length) 
                              top-bottom-curves
                              left-right-curves
                              parameters-u 
                              parameters-v
                              surface
                              stacks))))
        (if (zerop flag)
            (progn  surface)
          (let ((error-type (e_errtyp)))
            (free-stacks stacks)
            (error "Failed to create nlib interpolated surface with routine n_fitsib.~% Nlib error was: `(~a) ~a.'~%"
                   error-type  (error-string error-type))))))))


(defun make-curve-sequence-with-stacks (curves stacks-in &optional (length (length curves)))
  (let* ((stacks stacks-in)
         (array (s_getcu1 (1- length) 1 stacks))
         (count -1))
    (dolist (curve (if (listp curves) curves (coerce curves 'list)) (values array stacks))
      (let* ((pointer (uffi:deref-array array 'nurbs-array (incf count)))
             (native (kernel-native-curve *smlib-geometry-kernel* curve)))
        (let ((n (if (typep native 'integer) (tag-pointer native 'nurbs-curve) native)))
          (uffi:with-cast-pointer (p pointer 'nurbs-curve)
            (when (foreign-pointer? n) (setq n (tagged-pointer-address n)))
            (setf (uffi:get-slot-value p 'nurbs-curve 'p) (uffi:get-slot-value n 'nurbs-curve 'p)
                  (uffi:get-slot-value p 'nurbs-curve 'pol) (uffi:get-slot-value n 'nurbs-curve 'pol)
                  (uffi:get-slot-value p 'nurbs-curve 'knt) (uffi:get-slot-value n 'nurbs-curve 'knt))))))))



(defmethod make-gordon-surface  ((geometry-kernel geometry-kernel) u-curves v-curves 
                                 u-parameters v-parameters u-degree v-degree 
                                 u-degree-tensor v-degree-tensor)
  
  (declare (ignore v-degree-tensor u-degree-tensor v-degree u-degree))
  
  (let (;;(surface (make-nurbs-surface))
        (stacks-curves (make-nlib-stacks))
        (stacks-parameters (make-nlib-stacks))
        ;;(stacks-surface (make-nlib-stacks))
        (u-length  (1- (length u-curves)))
        (v-length  (1- (length v-curves))))
    
    (format t "At 1~%")
    
    (let ((uv-curves (make-curve-sequence-with-stacks u-curves stacks-curves))
          (vu-curves (make-curve-sequence-with-stacks v-curves stacks-curves))
          (uv-parameters (make-array2dreal u-parameters stacks-parameters))
          (vu-parameters (make-array2dreal v-parameters stacks-parameters)))
          
      ;;(u (s_getr1d u-length  stacks-parameters ))
      ;;(v (s_getr1d v-length  stacks-parameters ))
          
      (uffi:with-foreign-objects  ((u '(* :double))
                                   (v '(* :double)))
        
        (format t "At 2~%")
      
        (let ((flag (n_asccpg  uv-curves vu-curves u-length v-length  uv-parameters 
                               vu-parameters 1 u v stacks-curves stacks-parameters))) 
        
          (if (zerop flag) 
                  
              (progn
                (format t "Success with asccpg~%")
                (print-variables u v)
                (break)
                    
                ;;
                ;; FLAG -- carry on with gordon surface and memory finalizations etc:
                ;;
                #+nil
                (let ((flag
                       (n_ascgor uv-curves v u-length vu-curves u v-length u-degree 
                                 v-degree u-degree-tensor v-degree-tensor 1 surface 
                                 stacks-curves stacks-surface)))
                      
                  "..."
                      
                  ))
          
            (let ((error-type (e_errtyp)))

              (error "Failed to reparameterize curves surface with routine n_asccpg .~% 
Nlib error was: `(~a) ~a.'~%"
                     error-type  (error-string error-type)))))))))
                  


(defmethod gordon-surf-with-direct-parameters  ((geometry-kernel geometry-kernel) 
                                                u-curves v-curves u-parameters 
                                                v-parameters u-degree v-degree 
                                                u-degree-tensor v-degree-tensor)
  (let ((surface (make-nurbs-surface))
        (stacks-curves (make-nlib-stacks))
        (stacks-parameters (make-nlib-stacks))
        (stacks-surface (make-nlib-stacks))
        (u-length  (1- (length u-curves)))
        (v-length  (1- (length v-curves))))
    
    (let ((uv-curves (make-curve-sequence-with-stacks u-curves stacks-curves))
          (vu-curves (make-curve-sequence-with-stacks v-curves stacks-curves))
          (uv-parameters (make-arrayreal (mapcar #'to-double-float u-parameters) 
                                         stacks-parameters))
          (vu-parameters (make-arrayreal (mapcar #'to-double-float v-parameters) 
                                         stacks-parameters)))
          
      (let ((flag (n_ascgor uv-curves uv-parameters u-length vu-curves 
                            vu-parameters v-length u-degree v-degree u-degree-tensor 
                            v-degree-tensor 1 surface stacks-curves stacks-surface)))
            (if (zerop flag)
                (progn  surface)
              (let ((error-type (e_errtyp)))
                (free-stacks stacks-curves)
                (free-stacks stacks-parameters)
                (free-stacks stacks-surface)
                (error "Failed to create nlib gordon surface with routine n_ascgor .~% Nlib error was: `(~a) ~a.'~%"
                       error-type  (error-string error-type))))))))

