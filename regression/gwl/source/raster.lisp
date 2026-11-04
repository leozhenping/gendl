;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; gendl-raster, the in-process rasterizer behind render_png: the
;; Hershey glyphs decode, text lays out, the svg lens's output reads as
;; segments, texts and filled paths, and a sheet and an exact-size
;; canvas render with ink in them, in well under the time Ghostscript
;; took.  Counts are compared loosely by the suite; the T / NIL
;; answers exactly.
;;

(define-object raster-dim-part (base-object)
  :computed-slots ((width 10) (length 6) (height 4))
  :objects
  ((part :type 'box :width 10 :length 6 :height 4)
   (across :type 'horizontal-dimension
           :start-point (the part (vertex :top :left :rear))
           :end-point (the part (vertex :top :right :rear))
           :character-size 0.8
           :dim-value (the part width)
           :witness-line-length 1.5
           :witness-line-gap 0.3)
   (deep :type 'vertical-dimension
         :start-point (the part (vertex :top :right :front))
         :end-point (the part (vertex :top :right :rear))
         :character-size 0.8
         :dim-value (the part length)
         :witness-line-length 1.5
         :witness-line-gap 0.3
         :text-along-axis? t)))

(defun raster-ink (canvas)
  (count-if #'plusp canvas))

(define-object raster-render-test (base-object)

  :computed-slots
  ((box (make-object 'box :width 10 :length 6 :height 4))

   (three-view-svg (gendl-raster:drawing-svg :object-roots (list (the box)) :layout :orthographic-3view))

   (dimensioned-svg (gendl-raster:drawing-svg :object-roots (list (make-object 'raster-dim-part)) :projection :top))

   (regression-test-data
    (let* ((glyph-a (gendl-raster:hershey-glyph #\A))
           (text (gendl-raster:text-polylines "Ab" 10d0 20d0 10d0))
           (turned (gendl-raster:text-polylines "Ab" 10d0 20d0 10d0 :rotation -90d0))
           (start (get-internal-real-time))
           (three (multiple-value-list (gendl-raster:render-svg-coverage (the three-view-svg) :max-pixels 400)))
           (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second))
           (sized (multiple-value-list (gendl-raster:render-svg-coverage (the dimensioned-svg) :size (list 320 200) :fit t))))
      (multiple-value-bind (segments texts width height fills) (gendl-raster:svg-elements (the dimensioned-svg))
        (list
         ;; the font
         (list :glyphs (length gendl-raster:*hershey-simplex*))
         (list :glyph-a (first glyph-a) (second glyph-a) (length (third glyph-a)))
         (list :text-strokes (length text)
               :first-stroke-starts-above-baseline (< (cdr (first (first text))) 20d0)
               ;; turned by -90 the text runs upward: the stroke that
               ;; stood above the baseline now stands above the origin
               :turned-stroke-starts-above-origin (< (cdr (first (first turned))) 20d0))
         ;; the lens's output, read
         (list :sheet (round width) (round height))
         (list :dimensioned-segments (length segments)
               :fills (length fills)
               :texts (mapcar (lambda (tx) (list (first tx) (round (fifth tx)))) texts))
         (list :three-view-texts (mapcar #'first (gendl-raster:svg-texts (the three-view-svg))))
         ;; the pictures
         (list :three-view-canvas (second three) (third three)
               :inked? (plusp (raster-ink (first three))))
         (list :sized-canvas (second sized) (third sized)
               :inked? (plusp (raster-ink (first sized)))
               :margin-clear? (zerop (loop for x below 320 sum (aref (first sized) x))))
         (list :three-view-under-two-seconds? (< seconds 2))))))))

(register-test-definition 'raster-render-test)
