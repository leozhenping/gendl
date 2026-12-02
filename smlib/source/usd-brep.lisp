;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;
;; FFI bridge to kernel/usd-brep-export.cpp: extracts flat OpenUSD
;; omniSolid BrepArray topology and geometry arrays from a live SmBrep*.
;; Steps aside cleanly (returning NIL) on older SMLib libraries (such as
;; SMLib 8.11.0) that do not export the GendlUsdBrep_* symbols.

(in-package :smlib)

(uffi:def-foreign-type usd-brep-handle '(* :void))
(uffi:def-foreign-type usd-int32-array '(:array :int))
(uffi:def-foreign-type usd-uint32-array '(:array :unsigned-int))

(uffi:def-function ("GendlUsdBrep_Create" %gendl-usd-brep-create)
    ((brep iw-brep)
     (export-uv-curves :int)
     (world-to-local (* :double)))
  :returning usd-brep-handle)

(uffi:def-function ("GendlUsdBrep_Destroy" %gendl-usd-brep-destroy)
    ((handle usd-brep-handle))
  :returning :void)

(uffi:def-function ("GendlUsdBrep_HasUvCurves" %gendl-usd-brep-has-uv-curves)
    ((handle usd-brep-handle))
  :returning :int)

(uffi:def-function ("GendlUsdBrep_ArrayLength" %gendl-usd-brep-array-length)
    ((handle usd-brep-handle)
     (array-id :int))
  :returning :int)

(uffi:def-function ("GendlUsdBrep_CopyDouble" %gendl-usd-brep-copy-double)
    ((handle usd-brep-handle)
     (array-id :int)
     (out-buf (* :double))
     (max-count :int))
  :returning :int)

(uffi:def-function ("GendlUsdBrep_CopyUInt32" %gendl-usd-brep-copy-uint32)
    ((handle usd-brep-handle)
     (array-id :int)
     (out-buf (* :unsigned-int))
     (max-count :int))
  :returning :int)

(uffi:def-function ("GendlUsdBrep_CopyInt32" %gendl-usd-brep-copy-int32)
    ((handle usd-brep-handle)
     (array-id :int)
     (out-buf (* :int))
     (max-count :int))
  :returning :int)

(defun %usd-brep-symbol-present? ()
  "True when the loaded SMLib shared library exports GendlUsdBrep_Create."
  #+allegro (not (null (ignore-errors (ff:get-entry-point "GendlUsdBrep_Create"))))
  #+(or lispworks cmu) nil
  #-(or allegro lispworks cmu)
  (not (null (ignore-errors (cffi:foreign-symbol-pointer "GendlUsdBrep_Create")))))

(defmethod usd-brep-export-available? ((geometry-kernel geometry-kernel))
  (%usd-brep-symbol-present?))

(defun %usd-brep-read-doubles (handle array-id)
  (let ((n (%gendl-usd-brep-array-length handle array-id)))
    (if (<= n 0)
        (make-array 0 :element-type 'double-float)
        (let ((buf (uffi:allocate-foreign-object :double n)))
          (unwind-protect
               (let ((got (%gendl-usd-brep-copy-double handle array-id buf n)))
                 (when (< got 0)
                   (error "GendlUsdBrep_CopyDouble failed for array ~d" array-id))
                 (let ((vec (make-array got :element-type 'double-float)))
                   (dotimes (i got vec)
                     (setf (aref vec i) (coerce (uffi:deref-array buf 'double-array i) 'double-float)))))
            (uffi:free-foreign-object buf))))))

(defun %usd-brep-read-uint32s (handle array-id)
  (let ((n (%gendl-usd-brep-array-length handle array-id)))
    (if (<= n 0)
        (make-array 0 :element-type '(unsigned-byte 32))
        (let ((buf (uffi:allocate-foreign-object :unsigned-int n)))
          (unwind-protect
               (let ((got (%gendl-usd-brep-copy-uint32 handle array-id buf n)))
                 (when (< got 0)
                   (error "GendlUsdBrep_CopyUInt32 failed for array ~d" array-id))
                 (let ((vec (make-array got :element-type '(unsigned-byte 32))))
                   (dotimes (i got vec)
                     (setf (aref vec i) (uffi:deref-array buf 'usd-uint32-array i)))))
            (uffi:free-foreign-object buf))))))

(defun %usd-brep-read-int32s (handle array-id)
  (let ((n (%gendl-usd-brep-array-length handle array-id)))
    (if (<= n 0)
        (make-array 0 :element-type '(signed-byte 32))
        (let ((buf (uffi:allocate-foreign-object :int n)))
          (unwind-protect
               (let ((got (%gendl-usd-brep-copy-int32 handle array-id buf n)))
                 (when (< got 0)
                   (error "GendlUsdBrep_CopyInt32 failed for array ~d" array-id))
                 (let ((vec (make-array got :element-type '(signed-byte 32))))
                   (dotimes (i got vec)
                     (setf (aref vec i) (uffi:deref-array buf 'usd-int32-array i)))))
            (uffi:free-foreign-object buf))))))

(defmethod brep-extract-usd-data ((geometry-kernel geometry-kernel) brep
                                  &key (export-uv-curves? t) world-to-local)
  "Extract flat OpenUSD omniSolid BrepArray arrays from BREP (a surf:brep).
Returns a plist of topology and geometry arrays, or NIL when the loaded
SMLib library lacks the GendlUsdBrep_* extractor (e.g., SMLib 8.11.0).
WORLD-TO-LOCAL, when non-NIL, is a sequence of 12 numbers representing the
rigid frame [ox oy oz r0x r0y r0z r1x r1y r1z r2x r2y r2z] mapping world
coordinates into the owning Xform's local frame."
  (unless (%usd-brep-symbol-present?)
    (return-from brep-extract-usd-data nil))
  (let* ((native (the-object brep %native-brep%))
         (native-addr (when native (tagged-pointer-address native))))
    (when (or (null native-addr) (null-pointer-p native-addr))
      (return-from brep-extract-usd-data nil))
    (let ((xform-buf (when world-to-local
                       (let ((b (uffi:allocate-foreign-object :double 12)))
                         (dotimes (i 12 b)
                           (setf (uffi:deref-array b 'double-array i)
                                 (coerce (elt world-to-local i) 'double-float)))))))
      (unwind-protect
           (let ((handle (%gendl-usd-brep-create
                           native-addr
                           (if export-uv-curves? 1 0)
                           (or xform-buf (uffi:make-null-pointer :double)))))
             (when (null-pointer-p handle)
               (return-from brep-extract-usd-data nil))
             (unwind-protect
                  (list
                    :has-uv-curves? (not (zerop (%gendl-usd-brep-has-uv-curves handle)))
                    :brep-intersect-tol3d (%usd-brep-read-doubles handle 0)
                    :brep-extent (%usd-brep-read-doubles handle 1)
                    :brep-region-count (%usd-brep-read-uint32s handle 2)
                    :region-shell-count (%usd-brep-read-uint32s handle 3)
                    :region-type (%usd-brep-read-int32s handle 4)
                    :shell-faceuse-count (%usd-brep-read-uint32s handle 5)
                    :shell-wire-edge-count (%usd-brep-read-uint32s handle 6)
                    :shell-point-type (%usd-brep-read-int32s handle 7)
                    :shell-point-positions (%usd-brep-read-doubles handle 8)
                    :faceuse-face-index (%usd-brep-read-uint32s handle 9)
                    :faceuse-orientation-type (%usd-brep-read-int32s handle 10)
                    :face-loop-count (%usd-brep-read-uint32s handle 11)
                    :face-surface-type (%usd-brep-read-int32s handle 12)
                    :face-trim-type (%usd-brep-read-int32s handle 13)
                    :face-range (%usd-brep-read-doubles handle 14)
                    :loop-edgeuse-count (%usd-brep-read-uint32s handle 15)
                    :loop-vertex-index (%usd-brep-read-uint32s handle 16)
                    :edgeuse-edge-index (%usd-brep-read-uint32s handle 17)
                    :edgeuse-orientation-type (%usd-brep-read-int32s handle 18)
                    :edgeuse-next-radial-eu-index (%usd-brep-read-uint32s handle 19)
                    :edgeuse-this-radial-entry (%usd-brep-read-int32s handle 20)
                    :edge-curve-type (%usd-brep-read-int32s handle 21)
                    :edge-range (%usd-brep-read-doubles handle 22)
                    :edge-vertex-indices (%usd-brep-read-int32s handle 23)
                    :wire-edge-curve-type (%usd-brep-read-int32s handle 24)
                    :wire-edge-range (%usd-brep-read-doubles handle 25)
                    :wire-edge-vertex-indices (%usd-brep-read-int32s handle 26)
                    :vertex-point-type (%usd-brep-read-int32s handle 27)
                    :vertex-point-positions (%usd-brep-read-doubles handle 28)
                    :edge-nurb-cvs (%usd-brep-read-doubles handle 29)
                    :edge-nurb-weights (%usd-brep-read-doubles handle 30)
                    :edge-nurb-knots (%usd-brep-read-doubles handle 31)
                    :edge-nurb-order (%usd-brep-read-uint32s handle 32)
                    :edge-nurb-vertex-count (%usd-brep-read-uint32s handle 33)
                    :wire-edge-nurb-cvs (%usd-brep-read-doubles handle 34)
                    :wire-edge-nurb-weights (%usd-brep-read-doubles handle 35)
                    :wire-edge-nurb-knots (%usd-brep-read-doubles handle 36)
                    :wire-edge-nurb-order (%usd-brep-read-uint32s handle 37)
                    :wire-edge-nurb-vertex-count (%usd-brep-read-uint32s handle 38)
                    :uv-nurb-cvs (%usd-brep-read-doubles handle 39)
                    :uv-nurb-weights (%usd-brep-read-doubles handle 40)
                    :uv-nurb-knots (%usd-brep-read-doubles handle 41)
                    :uv-nurb-order (%usd-brep-read-uint32s handle 42)
                    :uv-nurb-vertex-count (%usd-brep-read-uint32s handle 43)
                    :surf-plane-origin (%usd-brep-read-doubles handle 44)
                    :surf-plane-axis (%usd-brep-read-doubles handle 45)
                    :surf-plane-ref-dir (%usd-brep-read-doubles handle 46)
                    :surf-cyl-origin (%usd-brep-read-doubles handle 47)
                    :surf-cyl-axis (%usd-brep-read-doubles handle 48)
                    :surf-cyl-ref-dir (%usd-brep-read-doubles handle 49)
                    :surf-cyl-radius (%usd-brep-read-doubles handle 50)
                    :surf-cone-origin (%usd-brep-read-doubles handle 51)
                    :surf-cone-axis (%usd-brep-read-doubles handle 52)
                    :surf-cone-ref-dir (%usd-brep-read-doubles handle 53)
                    :surf-cone-radius (%usd-brep-read-doubles handle 54)
                    :surf-cone-semi-angle (%usd-brep-read-doubles handle 55)
                    :surf-sph-center (%usd-brep-read-doubles handle 56)
                    :surf-sph-axis (%usd-brep-read-doubles handle 57)
                    :surf-sph-ref-dir (%usd-brep-read-doubles handle 58)
                    :surf-sph-radius (%usd-brep-read-doubles handle 59)
                    :surf-tor-origin (%usd-brep-read-doubles handle 60)
                    :surf-tor-axis (%usd-brep-read-doubles handle 61)
                    :surf-tor-ref-dir (%usd-brep-read-doubles handle 62)
                    :surf-tor-major-radius (%usd-brep-read-doubles handle 63)
                    :surf-tor-minor-radius (%usd-brep-read-doubles handle 64)
                    :surf-nurb-cvs (%usd-brep-read-doubles handle 65)
                    :surf-nurb-weights (%usd-brep-read-doubles handle 66)
                    :surf-nurb-u-knots (%usd-brep-read-doubles handle 67)
                    :surf-nurb-v-knots (%usd-brep-read-doubles handle 68)
                    :surf-nurb-u-order (%usd-brep-read-uint32s handle 69)
                    :surf-nurb-v-order (%usd-brep-read-uint32s handle 70)
                    :surf-nurb-u-vertex-count (%usd-brep-read-uint32s handle 71)
                    :surf-nurb-v-vertex-count (%usd-brep-read-uint32s handle 72))
               (%gendl-usd-brep-destroy handle)))
        (when xform-buf
          (uffi:free-foreign-object xform-buf))))))
