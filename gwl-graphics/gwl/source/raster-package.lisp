;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-user)

;;
;; gendl-raster: a drawing rasterized in process.  The svg lens writes
;; the drawing; raster-render.lisp reads the svg's paths and text and
;; draws them anti-aliased into a coverage canvas, which becomes a
;; grayscale PNG (zpng) or an RGBA layer.  Text is drawn with the
;; Hershey simplex stroke font (hershey-font.lisp).  No Ghostscript, no
;; subprocess, no file.  render_png takes this path when zpng is in the
;; image.
;;

(gwl:define-package :gendl-raster
    (:export #:*hershey-simplex*
             #:hershey-glyph
             #:text-polylines
             #:svg-segments
             #:svg-texts
             #:svg-elements
             #:fill-polygon
             #:render-svg-coverage
             #:coverage-gray
             #:coverage-rgba
             #:render-svg-rgba
             #:render-svg-png
             #:drawing-svg
             #:drawing-png
             #:raster-available?
             #:*raster-max-pixels*
             #:*curve-segments*))
