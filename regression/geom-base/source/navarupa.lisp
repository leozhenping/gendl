;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Regression tests for the nine Navarupa parametric faceted triangle
;;; `mesh-solid' shapes in the `:navarupa' package (`geom-base/mesh/source/
;;; navarupa.lisp').  Self-judging cases return :ok or a diagnostic list.

(defun navarupa-test-condition-text (condition)
  "The message of CONDITION as one line, for comparing with the text a shape
is expected to signal.  With *print-pretty* true, as a top level's REPL has
it, Allegro's printer breaks a long message at the right margin: a newline
in place of a space.  A test that compares printed text owns its printer
settings, so the message is printed with the pretty printer off."
  (let ((*print-pretty* nil))
    (princ-to-string condition)))

(defun navarupa-test-solid-ok? (obj expected-vol &optional (tol 0.03d0))
  (let* ((chk (the-object obj check))
         (vol (the-object obj volume))
         (area (the-object obj surface-area)))
    (if (and (the-object obj closed?)
             (= (the-object obj shell-count) 1)
             (zerop (getf chk :open-edges))
             (zerop (getf chk :non-manifold-edges))
             (> vol 0d0)
             (> area 0d0)
             (or (null expected-vol)
                 (mesh-test-close? vol expected-vol tol)))
        :ok
        (list :wrong (the-object obj closed?) chk vol area))))

(define-object navarupa-test ()

  :computed-slots
  ((regression-test-data
    (let ((rot-45 #2A((0.7071067811865476d0 -0.7071067811865476d0 0d0)
                      (0.7071067811865476d0  0.7071067811865476d0 0d0)
                      (0d0 0d0 1d0)))
          (specs `((navarupa:wedge :width 10 :length 8 :height 6)
                   (navarupa:pyramid :width 10 :length 8 :height 9)
                   (navarupa:hemisphere :radius 5)
                   (navarupa:half-cylinder :radius 5 :height 12)
                   (navarupa:quarter-cylinder :radius 5 :height 12)
                   (navarupa:capsule :radius 3 :height 14)
                   (navarupa:tube :outer-radius 6 :inner-radius 4 :height 10)
                   (navarupa:arch :width 20 :depth 6 :height 18 :thickness 3)
                   (navarupa:rounded-box :width 12 :length 10 :height 8 :fillet-radius 1.5))))
      (list
       :exports
       (let ((exported? (and (= (length navarupa:*navarupa-shapes*) 9)
                             (every (lambda (sym)
                                      (eq (nth-value 1 (find-symbol (symbol-name sym) :navarupa))
                                          :external))
                                    navarupa:*navarupa-shapes*)))
             (clean-ns? (every (lambda (name)
                                 (and (null (eq (nth-value 1 (find-symbol name :geom-base)) :external))
                                      (null (eq (nth-value 1 (find-symbol name :gdl-user)) :external))))
                               ;; the names as this Lisp's reader spells them
                               (mapcar #'string
                                       '(#:wedge #:pyramid #:hemisphere #:half-cylinder
                                         #:quarter-cylinder #:capsule #:tube #:arch #:rounded-box)))))
         (if (and exported? clean-ns?) :ok (list :wrong exported? clean-ns?)))

       :wedge
       (navarupa-test-solid-ok? (make-object 'navarupa:wedge :width 10 :length 8 :height 6) 240d0 1d-9)

       :pyramid
       (navarupa-test-solid-ok? (make-object 'navarupa:pyramid :width 10 :length 8 :height 9) 240d0 1d-9)

       :hemisphere
       (navarupa-test-solid-ok? (make-object 'navarupa:hemisphere :radius 5)
                                (* (/ 2d0 3d0) *mesh-test-pi* 125d0) 0.03d0)

       :half-cylinder
       (navarupa-test-solid-ok? (make-object 'navarupa:half-cylinder :radius 5 :height 12)
                                (* 0.5d0 *mesh-test-pi* 25d0 12d0) 0.01d0)

       :quarter-cylinder
       (navarupa-test-solid-ok? (make-object 'navarupa:quarter-cylinder :radius 5 :height 12)
                                (* 0.25d0 *mesh-test-pi* 25d0 12d0) 0.01d0)

       :capsule
       (navarupa-test-solid-ok? (make-object 'navarupa:capsule :radius 3 :height 14)
                                (+ (* *mesh-test-pi* 9d0 8d0)
                                   (* (/ 4d0 3d0) *mesh-test-pi* 27d0))
                                0.03d0)

       :tube
       (navarupa-test-solid-ok? (make-object 'navarupa:tube :outer-radius 6 :inner-radius 4 :height 10)
                                (* *mesh-test-pi* (- 36d0 16d0) 10d0) 0.015d0)

       :arch
       (navarupa-test-solid-ok? (make-object 'navarupa:arch :width 20 :depth 6 :height 18 :thickness 3)
                                (+ (* 6d0 2d0 3d0 (- 18d0 10d0))
                                   (* 6d0 0.5d0 *mesh-test-pi* (- 100d0 49d0)))
                                0.01d0)

       :rounded-box
       (navarupa-test-solid-ok? (make-object 'navarupa:rounded-box :width 12 :length 10 :height 8 :fillet-radius 1.5)
                                (+ (* 9d0 7d0 5d0)
                                   (* 3d0 (+ (* 9d0 7d0) (* 7d0 5d0) (* 5d0 9d0)))
                                   (* *mesh-test-pi* 2.25d0 (+ 9d0 7d0 5d0))
                                   (* (/ 4d0 3d0) *mesh-test-pi* 3.375d0))
                                0.025d0)

       :bounding-boxes
       (let ((expected-bbs
              (list
               (list 'navarupa:wedge '(:width 10 :length 8 :height 6) '(-5d0 -4d0 -3d0) '(5d0 4d0 3d0))
               (list 'navarupa:pyramid '(:width 10 :length 8 :height 9) '(-5d0 -4d0 -4.5d0) '(5d0 4d0 4.5d0))
               (list 'navarupa:hemisphere '(:radius 5) '(-5d0 -5d0 0d0) '(5d0 5d0 5d0))
               (list 'navarupa:half-cylinder '(:radius 5 :height 12) '(-5d0 0d0 -6d0) '(5d0 5d0 6d0))
               (list 'navarupa:quarter-cylinder '(:radius 5 :height 12) '(0d0 0d0 -6d0) '(5d0 5d0 6d0))
               (list 'navarupa:capsule '(:radius 3 :height 14) '(-3d0 -3d0 -7d0) '(3d0 3d0 7d0))
               (list 'navarupa:tube '(:outer-radius 6 :inner-radius 4 :height 10) '(-6d0 -6d0 -5d0) '(6d0 6d0 5d0))
               (list 'navarupa:arch '(:width 20 :depth 6 :height 18 :thickness 3) '(-10d0 -3d0 -9d0) '(10d0 3d0 9d0))
               (list 'navarupa:rounded-box '(:width 12 :length 10 :height 8 :fillet-radius 1.5) '(-6d0 -5d0 -4d0) '(6d0 5d0 4d0))))
             (bad nil))
         (dolist (row expected-bbs)
           (destructuring-bind (cls args emin emax) row
             (let* ((obj (apply #'make-object cls args))
                    (bb (the-object obj bounding-box))
                    (pmin (first bb))
                    (pmax (second bb))
                    (got-min (list (get-x pmin) (get-y pmin) (get-z pmin)))
                    (got-max (list (get-x pmax) (get-y pmax) (get-z pmax))))
               (unless (and (every (lambda (a b) (<= (abs (- a b)) 1d-5)) got-min emin)
                            (every (lambda (a b) (<= (abs (- a b)) 1d-5)) got-max emax))
                 (push (list cls got-min got-max emin emax) bad)))))
         (if bad (nreverse bad) :ok))

       :orientation
       (let* ((w (make-object 'navarupa:wedge :width 10 :length 8 :height 6))
              (w-verts (coerce (the-object w vertices) 'list))
              (front-z (reduce #'max (loop for p in w-verts when (< (get-y p) -3.99d0) collect (get-z p))))
              (rear-z (reduce #'max (loop for p in w-verts when (> (get-y p) 3.99d0) collect (get-z p))))
              (a (make-object 'navarupa:arch :width 20 :depth 6 :height 18 :thickness 3))
              (a-verts (coerce (the-object a vertices) 'list))
              (crown-ok? (some (lambda (p) (and (< (abs (get-x p)) 0.5d0) (> (get-z p) 8.99d0))) a-verts))
              (open-base? (not (some (lambda (p) (and (< (abs (get-x p)) 6.99d0) (< (get-z p) -8.99d0))) a-verts))))
         (if (and (> front-z 2.99d0) (< rear-z -2.99d0) crown-ok? open-base?)
             :ok
             (list :wrong front-z rear-z crown-ok? open-base?)))

       :rounded-box-high-segments
       (let ((bad nil)
             (expected-vol (+ (* 9d0 7d0 5d0)
                              (* 3d0 (+ (* 9d0 7d0) (* 7d0 5d0) (* 5d0 9d0)))
                              (* *mesh-test-pi* 2.25d0 (+ 9d0 7d0 5d0))
                              (* (/ 4d0 3d0) *mesh-test-pi* 3.375d0))))
         ;; From 128 segments up a lattice index passes 255, where a key of
         ;; 8 bits per index welded unrelated points together.  The lattice
         ;; check shows the key is one to one over every surface point at
         ;; 128 and 256 segments, with a bit per key to keep it quick; the
         ;; vertex count, triangle count and volume at 128 show the mesh is
         ;; welded right.  closed? is asked at the default size only
         ;; (:rounded-box above): on a mesh this size it took CCL over 30 s.
         (dolist (seg '(128 256))
           (let* ((m-last (+ (* 2 seg) 1))
                  (stride (1+ m-last))
                  (expected-pts (+ (* 6 stride stride) (* -12 stride) 8))
                  (seen (make-array (* stride stride stride) :element-type 'bit :initial-element 0))
                  (count 0))
             (flet ((mark (ix iy iz)
                      (let ((key (navarupa::%rounded-box-weld-key ix iy iz stride)))
                        (when (and (< -1 key (length seen)) (zerop (sbit seen key)))
                          (setf (sbit seen key) 1)
                          (incf count)))))
               (dotimes (ix stride)
                 (dotimes (iy stride)
                   (if (or (zerop ix) (= ix m-last) (zerop iy) (= iy m-last))
                       (dotimes (iz stride) (mark ix iy iz))
                       (progn (mark ix iy 0) (mark ix iy m-last))))))
             (unless (= count expected-pts)
               (push (list :weld-collision seg count expected-pts) bad))))
         (let* ((rb128 (make-object 'navarupa:rounded-box :width 12 :length 10 :height 8 :fillet-radius 1.5 :segments 128))
                (pts128 (the-object rb128 vertices))
                (tris128 (the-object rb128 triangles))
                (stride128 258)
                (exp-pts128 (+ (* 6 stride128 stride128) (* -12 stride128) 8))
                (exp-tris128 (* 12 257 257))
                (vol128 (the-object rb128 volume)))
           (unless (and (= (length pts128) exp-pts128)
                        (= (length tris128) exp-tris128)
                        (mesh-test-close? vol128 expected-vol 0.002d0))
             (push (list :rb128 (length pts128) exp-pts128 (length tris128) exp-tris128 vol128)
                   bad)))
         (if bad (nreverse bad) :ok))

       :degenerate-inputs
       (let ((cases `((navarupa:wedge :width 0 :length 10 :height 10)
                      (navarupa:wedge :width 10 :length -2 :height 10)
                      (navarupa:pyramid :width 10 :length 10 :height 0)
                      (navarupa:hemisphere :radius 0)
                      (navarupa:hemisphere :radius 5 :u-segments 2)
                      (navarupa:hemisphere :radius 5 :v-segments 0)
                      (navarupa:half-cylinder :radius -1 :height 10)
                      (navarupa:half-cylinder :radius 5 :height 10 :segments 1)
                      (navarupa:half-cylinder :radius 5 :height 10 :segments 15/2)
                      (navarupa:quarter-cylinder :radius 5 :height 0)
                      (navarupa:quarter-cylinder :radius 5 :height 10 :segments 0)
                      (navarupa:capsule :radius 3 :height 4)
                      (navarupa:capsule :radius 3 :height 10 :u-segments 2)
                      (navarupa:capsule :radius 3 :height 10 :v-segments 0)
                      (navarupa:tube :outer-radius 4 :inner-radius 4 :height 10)
                      (navarupa:tube :outer-radius 4 :inner-radius 5 :height 10)
                      (navarupa:tube :outer-radius 6 :inner-radius 4 :height 10 :segments 2)
                      (navarupa:arch :width 10 :depth 4 :height 4 :thickness 2)
                      (navarupa:arch :width 10 :depth 4 :height 10 :thickness 5)
                      (navarupa:arch :width 10 :depth 4 :height 10 :thickness 2 :segments 1)
                      (navarupa:rounded-box :width 10 :length 10 :height 10 :fillet-radius 0)
                      (navarupa:rounded-box :width 10 :length 10 :height 10 :fillet-radius -1)
                      (navarupa:rounded-box :width 10 :length 10 :height 4 :fillet-radius 2)
                      (navarupa:rounded-box :width 10 :length 10 :height 10 :fillet-radius 1 :segments 0)))
             (not-signaled nil))
         (dolist (spec cases)
           (handler-case
               (let ((obj (apply #'make-object spec)))
                 (the-object obj vertices)
                 (push spec not-signaled))
             (error () nil)))
         (if not-signaled (nreverse not-signaled) :ok))

       :readmitted-inputs
       ;; Each of these closes a solid of positive volume, and the first six
       ;; did so at 81f8e6ee (the volumes are what it gave) before 42224ab7
       ;; refused them; the last four are the smallest counts that close a
       ;; solid, found by building each shape at every count below.
       (let ((cases '(((navarupa:rounded-box :segments 1) 928.478091d0)
                      ((navarupa:rounded-box :segments 2) 941.871252d0)
                      ((navarupa:half-cylinder :segments 2) 250d0)
                      ((navarupa:quarter-cylinder :segments 2) 176.776695d0)
                      ((navarupa:tube :segments 24.0) 621.165708d0)
                      ((navarupa:hemisphere :u-segments 24.0) 257.711929d0)
                      ((navarupa:quarter-cylinder :segments 1) 125d0)
                      ((navarupa:hemisphere :v-segments 1) 129.409523d0)
                      ((navarupa:capsule :v-segments 1) 1035.276180d0)
                      ((navarupa:arch :segments 2) 1152d0)))
             (bad nil))
         (dolist (case cases)
           (destructuring-bind (spec volume) case
             (let ((got (handler-case (let ((obj (apply #'make-object spec)))
                                        (list (the-object obj closed?) (the-object obj volume)))
                          (error (e) (list :error (navarupa-test-condition-text e))))))
               (unless (and (eq (first got) t) (mesh-test-close? (second got) volume 1d-8))
                 (push (list spec got volume) bad)))))
         (if bad (nreverse bad) :ok))

       :messages
       (let ((cases '(((navarupa:capsule :radius 3 :height 4)
                       "capsule: :height must be >= 2 * :radius = 6, got 4.")
                      ((navarupa:rounded-box :segments 0)
                       "rounded-box: :segments must be an integer >= 1, got 0.")
                      ((navarupa:rounded-box :fillet-radius 0)
                       "rounded-box: :fillet-radius must be a positive finite number (for a box with sharp edges use box), got 0.")
                      ((navarupa:arch :width 15 :height 5)
                       "arch: :height must be >= :width / 2 = 7.5, got 5.")))
             (bad nil))
         (dolist (case cases)
           (destructuring-bind (spec text) case
             (let ((got (handler-case (progn (the-object (apply #'make-object spec) vertices) :not-signaled)
                          (error (e) (navarupa-test-condition-text e)))))
               (unless (equal got text)
                 (push (list spec got) bad)))))
         (if bad (nreverse bad) :ok))

       :non-finite
       ;; An infinity or a NaN as a size or a count is refused with the
       ;; same message as any other bad value, not a floating-point trap,
       ;; and whether or not the Lisp traps on such a value: each is tried
       ;; with the traps as they are and with them masked, which is how a
       ;; processor that has no traps behaves.
       ;; Only where the Lisp offers both values; elsewhere :ok unasked.
       (let* ((inf #+sbcl sb-ext:double-float-positive-infinity
                   #+ccl (symbol-value (find-symbol "DOUBLE-FLOAT-POSITIVE-INFINITY" "CCL"))
                   #-(or sbcl ccl) nil)
              (nan (when inf
                     #+sbcl (sb-int:with-float-traps-masked (:invalid) (- inf inf))
                     #+ccl (let ((mode (ccl:get-fpu-mode)))
                             (unwind-protect (progn (ccl:set-fpu-mode :invalid nil) (- inf inf))
                               (apply #'ccl:set-fpu-mode mode)))
                     #-(or sbcl ccl) nil))
              (bad nil))
         ;; Each value goes with its name and the state of the traps, so
         ;; that a failure says which one was let through, and when.
         (flet ((quietly (function)
                  #+sbcl (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
                           (funcall function))
                  #+ccl (let ((mode (ccl:get-fpu-mode)))
                          (unwind-protect
                               (progn (ccl:set-fpu-mode :invalid nil :overflow nil :division-by-zero nil)
                                      (funcall function))
                            (apply #'ccl:set-fpu-mode mode)))
                  #-(or sbcl ccl) (funcall function)))
           (loop for (name value) in (list (list :infinity inf)
                                           (list :minus-infinity (and inf (- inf)))
                                           (list :nan nan))
                 when value
                   do (dolist (case '((navarupa:wedge :width "wedge: :width must be a positive finite number, got ")
                                      (navarupa:hemisphere :radius "hemisphere: :radius must be a positive finite number, got ")
                                      (navarupa:rounded-box :segments "rounded-box: :segments must be an integer >= 1, got ")))
                        (destructuring-bind (type input prefix) case
                          (dolist (traps '(:traps-as-they-are :traps-masked))
                            (let* ((try #'(lambda ()
                                            (handler-case (progn (the-object (make-object type input value) vertices)
                                                                 :not-signaled)
                                              (error (e) (navarupa-test-condition-text e)))))
                                   (got (if (eq traps :traps-masked) (quietly try) (funcall try))))
                              (unless (and (stringp got) (eql 0 (search prefix got)))
                                (push (list type input name traps got) bad))))))
                      ;; The question the shapes ask of every size, put
                      ;; directly: is this value a finite number?
                      (dolist (traps '(:traps-as-they-are :traps-masked))
                        (let* ((ask #'(lambda ()
                                        (handler-case (if (navarupa::%finite-real-p value) :finite :not-finite)
                                          (error (e) (navarupa-test-condition-text e)))))
                               (got (if (eq traps :traps-masked) (quietly ask) (funcall ask))))
                          (unless (eq got :not-finite)
                            (push (list 'navarupa::%finite-real-p name traps got) bad))))))
         (if bad (nreverse bad) :ok))

       :transform
       (let ((bad nil))
         (dolist (spec specs)
           (destructuring-bind (cls &rest args) spec
             (let* ((base (apply #'make-object cls args))
                    (moved (apply #'make-object cls
                                  :center (make-point 100 50 -25)
                                  :orientation rot-45
                                  args))
                    (bb (the-object moved bounding-box)))
               (unless (and (the-object moved closed?)
                            (mesh-test-close? (the-object moved volume) (the-object base volume) 1d-4)
                            (> (get-x (first bb)) 50d0))
                 (push (list cls (the-object moved closed?) (the-object moved volume) (first bb)) bad)))))
         (if bad (nreverse bad) :ok))

       :usd-and-stl
       (let ((bad nil))
         (dolist (obj (list (make-object 'navarupa:arch :width 20 :depth 6 :height 18 :thickness 3)
                            (make-object 'navarupa:rounded-box :width 12 :length 10 :height 8 :fillet-radius 1.5)))
           (let* ((usd (usd-string obj))
                  (stl (stl-octets (list obj)))
                  (report (stl-check (read-stl stl))))
             (unless (and (search "#usda 1.0" usd)
                          (> (length stl) 84)
                          (= (getf report :closed-shells) 1)
                          (zerop (getf report :open-edges))
                          (mesh-test-close? (getf report :volume) (the-object obj volume) 1d-5))
               (push (list (type-of obj) (length stl) report) bad))))
         (if bad (nreverse bad) :ok))

       :boolean-union
       (mesh-test-with-engine
         (let* ((arch1 (make-object 'navarupa:arch :width 20 :depth 6 :height 18 :thickness 3))
                (base1 (make-object 'navarupa:rounded-box :width 24 :length 10 :height 4 :fillet-radius 0.8
                                    :center (make-point 0 0 -10)))
                (u (make-object 'united-mesh :mesh arch1 :other-mesh base1)))
           (if (and (the-object u closed?)
                    (zerop (getf (the-object u check) :open-edges))
                    (> (the-object u volume) (the-object arch1 volume)))
               :ok
               (list :wrong (the-object u closed?) (the-object u volume)))))

       :boolean-difference
       (mesh-test-with-engine
         (let* ((tube1 (make-object 'navarupa:tube :outer-radius 4 :inner-radius 2 :height 12))
                (cap1 (make-object 'navarupa:capsule :radius 2.5 :height 14 :center (make-point 3 0 0)))
                (s (make-object 'subtracted-mesh :mesh tube1 :other-mesh cap1)))
           (if (and (the-object s closed?)
                    (zerop (getf (the-object s check) :open-edges))
                    (> (the-object s volume) 0d0)
                    (< (the-object s volume) (the-object tube1 volume)))
               :ok
               (list :wrong (the-object s closed?) (the-object s volume))))))))))

(register-test-definition 'navarupa-test)
