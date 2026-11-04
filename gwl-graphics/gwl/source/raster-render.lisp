;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gendl-raster)

;;
;; A drawing to pixels, in process.  The svg lens writes the projected
;; geometry as <path> polylines and cubic curves inside translated <g>
;; groups, and every label, dimension and title as a <text> with its
;; place, size and rotation; this reads both and draws them anti-aliased
;; (Xiaolin Wu's lines; the text through the Hershey simplex stroke
;; font) into a coverage canvas, which zpng writes as a grayscale PNG or
;; which becomes an RGBA layer.  Grown from the prompt lab's raster.lisp
;; (demos), which drew no text.
;;
;; Page coordinates are the svg's: x right, y down, the sheet's
;; viewBox giving its size.  The canvas scales the whole sheet to fit
;; *raster-max-pixels* on the longer side, or with :fit the drawing's
;; own extent inside a margin.
;;

(defparameter *raster-max-pixels* 1500
  "Integer. The longer side of a rendered sheet, in pixels (the Messages
API resizes anything over 1568).")

(defparameter *curve-segments* 16
  "How many straight pieces a cubic curve is drawn as.")

;;; zpng is in the Quicklisp tree the images are built from since
;;; 2026-09-27; an older image may carry salza2 and not zpng.  It is
;;; loaded on demand and named through symbol-call, so this file loads
;;; anywhere and only the render is withheld where it cannot run.

(defvar *raster-loaded?* nil)

(defun raster-available? ()
  "True when the PNG writer is loaded (loading it on the first call)."
  (or *raster-loaded?*
      (setf *raster-loaded?*
            (and (or (find-package :zpng)
                     (ignore-errors
                      (when (find-package :ql)
                        (uiop:symbol-call :ql :quickload :zpng :silent t))
                      (find-package :zpng)))
                 (find-package :flexi-streams)
                 t))))

;;; Reading the svg.

(defun svg-attribute (tag name)
  "The value of attribute NAME in the element text TAG, or nil."
  (let* ((key (format nil " ~a=\"" name))
         (start (search key tag)))
    (when start
      (let* ((from (+ start (length key)))
             (end (position #\" tag :start from)))
        (and end (subseq tag from end))))))

(defun svg-number (text start end)
  "TEXT from START below END as a double, or nil; digits, a sign, a
point and an exponent only, so the reader sees nothing else."
  (when (and (< start end)
             (loop for i from start below end always (find (char text i) "0123456789.-+eE")))
    (let ((n (ignore-errors
              (let ((*read-default-float-format* 'double-float)
                    (*read-eval* nil))
                (read-from-string text t nil :start start :end end)))))
      (and (realp n) (float n 1d0)))))

(defun svg-numbers (text)
  "Every number in TEXT in order; separators are anything but the
characters of a number (an e is part of a number only inside one)."
  (let ((numbers '()) (start nil))
    (flet ((flush (end)
             (when start
               (let ((n (svg-number text start end)))
                 (when n (push n numbers)))
               (setf start nil))))
      (loop for i from 0 below (length text)
            for c = (char text i)
            do (if (or (digit-char-p c) (find c ".-+eE"))
                   (if (and (find c "eE") (null start))
                       (flush i)
                       (unless start (setf start i)))
                   (flush i))
            finally (flush (length text))))
    (nreverse numbers)))

(defun svg-unescape (string)
  "STRING with the XML entities and numeric references replaced."
  (if (not (find #\& string))
      string
      (with-output-to-string (out)
        (let ((i 0) (n (length string)))
          (loop while (< i n)
                do (let ((c (char string i)))
                     (if (char/= c #\&)
                         (progn (write-char c out) (incf i))
                         (let ((semi (position #\; string :start i)))
                           (if (null semi)
                               (progn (write-char c out) (incf i))
                               (let ((ref (subseq string (1+ i) semi)))
                                 (write-char
                                  (cond ((string= ref "amp") #\&)
                                        ((string= ref "lt") #\<)
                                        ((string= ref "gt") #\>)
                                        ((string= ref "quot") #\")
                                        ((string= ref "apos") #\')
                                        ((and (> (length ref) 1) (char= (char ref 0) #\#))
                                         (or (ignore-errors
                                              (code-char (if (char-equal (char ref 1) #\x)
                                                             (parse-integer ref :start 2 :radix 16)
                                                             (parse-integer ref :start 1))))
                                             #\?))
                                        (t #\?))
                                  out)
                                 (setf i (1+ semi))))))))))))

(defun svg-path-polylines (d)
  "The polylines of a path's D attribute as lists of (x . y): M and L
with implicit line-to, C (cubic curves, flattened), Z, absolute and
relative."
  (let ((polylines '()) (current '()) (command #\M) (relative nil) (cx 0d0) (cy 0d0))
    (flet ((close-current ()
             (when (cdr current) (push (nreverse current) polylines))
             (setf current '()))
           (point (x y)
             (if relative (values (+ cx x) (+ cy y)) (values x y))))
      (labels ((add-point (x y)
                 (setf cx x cy y)
                 (push (cons x y) current))
               (take (numbers)
                 (case command
                   ((#\M #\L)
                    (loop for (x y) on numbers by #'cddr
                          when y do (multiple-value-bind (px py) (point x y) (add-point px py))))
                   (#\C
                    (loop for (x1 y1 x2 y2 x y) on numbers by (lambda (l) (nthcdr 6 l))
                          when y
                            do (multiple-value-bind (p1x p1y) (point x1 y1)
                                 (multiple-value-bind (p2x p2y) (point x2 y2)
                                   (multiple-value-bind (px py) (point x y)
                                     (let ((x0 cx) (y0 cy))
                                       (loop for k from 1 to *curve-segments*
                                             do (let* ((u (/ k (float *curve-segments* 1d0)))
                                                       (v (- 1 u))
                                                       (bx (+ (* v v v x0) (* 3 v v u p1x) (* 3 v u u p2x) (* u u u px)))
                                                       (by (+ (* v v v y0) (* 3 v v u p1y) (* 3 v u u p2y) (* u u u py))))
                                                  (push (cons bx by) current)))
                                       (setf cx px cy py))))))))))
        (loop with i = 0
              while (< i (length d))
              do (let ((c (char d i)))
                   (cond ((find c "MmLlCc")
                          (when (char-equal c #\M) (close-current))
                          (setf command (char-upcase c) relative (lower-case-p c))
                          (incf i))
                         ((find c "Zz")
                          (when current (push (first (last current)) current))
                          (close-current)
                          (incf i))
                         ((member c '(#\Space #\, #\Newline #\Tab #\Return))
                          (incf i))
                         (t
                          (let ((end (or (position-if (lambda (ch) (find ch "MmLlCcZz")) d :start i)
                                         (length d))))
                            (take (svg-numbers (subseq d i end)))
                            (setf i end))))))
        (close-current)))
    (nreverse polylines)))

(defun svg-filled-p (tag)
  "True when the path TAG is filled: a fill that is neither none nor transparent."
  (let ((fill (svg-attribute tag "fill")))
    (and fill (not (string-equal fill "none")) (not (string-equal fill "transparent")))))

(defun svg-elements (svg)
  "(values segments texts width height fills): every line segment of
the drawing SVG translated by the <g> groups it sits in, as (x0 y0 x1
y1 dashed?); every text as (string x y font-size rotation-degrees);
the sheet's width and height from the viewBox; every filled path's
polygons (an arrowhead) as lists of (x . y)."
  (let ((segments '()) (texts '()) (fills '()) (offsets (list (cons 0d0 0d0)))
        (width 612d0) (height 792d0))
    (loop with start = 0
          for open = (position #\< svg :start start)
          while open
          do (let* ((close (or (position #\> svg :start open) (length svg)))
                    (tag (subseq svg open (1+ close))))
               (cond
                 ((and (> (length tag) 4) (string= "<svg" tag :end2 4))
                  (let ((box (svg-numbers (or (svg-attribute tag "viewBox") ""))))
                    (when (= (length box) 4)
                      (setf width (third box) height (fourth box)))))
                 ((string= "<g>" tag) (push (first offsets) offsets))
                 ((and (> (length tag) 2) (string= "<g" tag :end2 2)
                       (member (char tag 2) '(#\Space #\Newline #\Tab #\Return)))
                  (let* ((transform (or (svg-attribute tag "transform") ""))
                         (numbers (and (search "translate" transform) (svg-numbers transform)))
                         (parent (first offsets)))
                    (push (cons (+ (car parent) (or (first numbers) 0d0))
                                (+ (cdr parent) (or (second numbers) 0d0)))
                          offsets)))
                 ((and (> (length tag) 3) (string= "</g" tag :end2 3))
                  (when (cdr offsets) (pop offsets)))
                 ((and (> (length tag) 5) (string= "<path" tag :end2 5))
                  (let ((d (svg-attribute tag "d"))
                        (dashed (and (svg-attribute tag "stroke-dasharray") t))
                        (dx (car (first offsets))) (dy (cdr (first offsets))))
                    (when d
                      (dolist (polyline (svg-path-polylines d))
                        (when (and (svg-filled-p tag) (cddr polyline))
                          (push (mapcar (lambda (p) (cons (+ dx (car p)) (+ dy (cdr p)))) polyline) fills))
                        (loop for (a b) on polyline
                              when b do (push (list (+ dx (car a)) (+ dy (cdr a))
                                                    (+ dx (car b)) (+ dy (cdr b)) dashed)
                                              segments))))))
                 ((and (> (length tag) 5) (string= "<text" tag :end2 5)
                       (member (char tag 5) '(#\Space #\Newline #\Tab #\Return #\>)))
                  (let* ((end (search "</text>" svg :start2 (1+ close)))
                         (content (svg-unescape (subseq svg (1+ close) (or end (1+ close)))))
                         (x (first (svg-numbers (or (svg-attribute tag "x") "0"))))
                         (y (first (svg-numbers (or (svg-attribute tag "y") "0"))))
                         (size (first (svg-numbers (or (svg-attribute tag "font-size") "10"))))
                         (transform (svg-attribute tag "transform"))
                         (rotation (let ((numbers (and transform (search "rotate" transform)
                                                       (svg-numbers transform))))
                                     (if numbers (first numbers) 0d0)))
                         (dx (car (first offsets))) (dy (cdr (first offsets))))
                    (when (and x y size (plusp (length content)))
                      (push (list content (+ dx x) (+ dy y) size rotation) texts))
                    (when end (setf close (+ end 6))))))
               (setf start (1+ close))))
    (values (nreverse segments) (nreverse texts) width height (nreverse fills))))

(defun svg-segments (svg)
  "The line segments of the drawing SVG; see svg-elements."
  (multiple-value-bind (segments texts width height) (svg-elements svg)
    (declare (ignore texts))
    (values segments width height)))

(defun fill-polygon (canvas width height points)
  "POINTS, a closed polygon of (x . y) in pixels, filled by the even-odd
rule at pixel centers (an arrowhead; its edges are drawn as lines too,
which smooths the rim)."
  (let ((ymin (max 0 (floor (reduce #'min points :key #'cdr))))
        (ymax (min (1- height) (ceiling (reduce #'max points :key #'cdr)))))
    (loop for y from ymin to ymax
          do (let ((cy (+ y 0.5d0)) (crossings '()))
               (loop for (a b) on points
                     for q = (or b (first points))
                     do (let ((y0 (cdr a)) (y1 (cdr q)))
                          (when (and (/= y0 y1) (<= (min y0 y1) cy) (< cy (max y0 y1)))
                            (push (+ (car a) (* (- cy y0) (/ (- (car q) (car a)) (- y1 y0)))) crossings))))
               (setf crossings (sort crossings #'<))
               (loop for (x0 x1) on crossings by #'cddr
                     when x1
                       do (loop for x from (max 0 (round x0)) below (min width (round x1))
                                do (plot-coverage canvas width height x y 1d0)))))))

(defun svg-texts (svg)
  "The texts of the drawing SVG; see svg-elements."
  (nth-value 1 (svg-elements svg)))

;;; The canvas: coverage per pixel, anti-aliased lines.

(defun make-coverage (width height)
  (make-array (* width height) :element-type 'double-float :initial-element 0d0))

(defun plot-coverage (canvas width height x y coverage)
  "Ink pixel (X, Y) by COVERAGE in [0, 1]; the heavier ink wins."
  (declare (type (simple-array double-float (*)) canvas) (type fixnum width height x y))
  (when (and (<= 0 x) (< x width) (<= 0 y) (< y height))
    (let ((i (+ x (* width y)))
          (c (min 1d0 (max 0d0 (float coverage 1d0)))))
      (when (> c (aref canvas i))
        (setf (aref canvas i) c)))))

(defun draw-line (canvas width height x0 y0 x1 y1 &key (weight 1d0))
  "An anti-aliased line (Xiaolin Wu), WEIGHT the ink strength in [0, 1]."
  (let ((steep (> (abs (- y1 y0)) (abs (- x1 x0)))))
    (when steep (rotatef x0 y0) (rotatef x1 y1))
    (when (> x0 x1) (rotatef x0 x1) (rotatef y0 y1))
    (let* ((dx (- x1 x0)) (dy (- y1 y0))
           (gradient (if (zerop dx) 1d0 (/ dy dx))))
      (flet ((put (x y c)
               (if steep
                   (plot-coverage canvas width height y x (* weight c))
                   (plot-coverage canvas width height x y (* weight c)))))
        (let* ((xend (round x0)) (yend (+ y0 (* gradient (- xend x0))))
               (xgap (- 1 (- (+ x0 0.5d0) (floor (+ x0 0.5d0)))))
               (xpxl1 xend) (ypxl1 (floor yend)))
          (put xpxl1 ypxl1 (* (- 1 (- yend ypxl1)) xgap))
          (put xpxl1 (1+ ypxl1) (* (- yend ypxl1) xgap))
          (let* ((intery (+ yend gradient))
                 (xend2 (round x1)) (yend2 (+ y1 (* gradient (- xend2 x1))))
                 (xgap2 (- (+ x1 0.5d0) (floor (+ x1 0.5d0))))
                 (xpxl2 xend2) (ypxl2 (floor yend2)))
            (put xpxl2 ypxl2 (* (- 1 (- yend2 ypxl2)) xgap2))
            (put xpxl2 (1+ ypxl2) (* (- yend2 ypxl2) xgap2))
            (loop for x from (1+ xpxl1) below xpxl2
                  do (let ((iy (floor intery)))
                       (put x iy (- 1 (- intery iy)))
                       (put x (1+ iy) (- intery iy)))
                     (incf intery gradient))))))))

(defun draw-dashed-line (canvas width height x0 y0 x1 y1 &key (dash 6d0) (weight 0.55d0))
  (let ((length (sqrt (+ (expt (- x1 x0) 2) (expt (- y1 y0) 2)))))
    (if (< length (* 2 dash))
        (draw-line canvas width height x0 y0 x1 y1 :weight weight)
        (let ((ux (/ (- x1 x0) length)) (uy (/ (- y1 y0) length)))
          (loop for s from 0d0 below length by (* 2 dash)
                do (let ((e (min length (+ s dash))))
                     (draw-line canvas width height
                                (+ x0 (* ux s)) (+ y0 (* uy s)) (+ x0 (* ux e)) (+ y0 (* uy e))
                                :weight weight)))))))

(defun draw-polyline (canvas width height points &key (weight 1d0))
  "POINTS, a list of (x . y), joined by anti-aliased lines."
  (loop for (a b) on points
        when b do (draw-line canvas width height (car a) (cdr a) (car b) (cdr b) :weight weight)))

(defun render-svg-coverage (svg &key (max-pixels *raster-max-pixels*) fit (line-weight 1.5d0) size)
  "(values canvas width height): the drawing SVG drawn into a coverage
canvas.  Without SIZE the canvas takes the sheet's shape, fitted to
MAX-PIXELS on its longer side, or with FIT (a margin in pixels, or t
for 6) the drawing's own extent filling the picture.  With SIZE (width
height) the canvas is exactly that, the sheet -- or with FIT the
drawing's extent -- scaled to fit inside a margin (FIT as a fraction
of the shorter side, 0.05 for t) and centered.  Lines LINE-WEIGHT
pixels wide (1 to 2); hidden lines dashed and lighter; filled paths
filled; text through the Hershey simplex font."
  (multiple-value-bind (segments texts width height fills) (svg-elements svg)
    (let ((left 0d0) (top 0d0) (margin 0))
      (when (and fit segments)
        ;; the drawing's extent: every segment's ends and every text's
        ;; strokes (a dimension's value sits beyond its line)
        (let ((xs (loop for s in segments collect (first s) collect (third s)))
              (ys (loop for s in segments collect (second s) collect (fourth s))))
          (dolist (text texts)
            (destructuring-bind (string x y size rotation) text
              (dolist (polyline (text-polylines string x y size :rotation rotation))
                (dolist (p polyline) (push (car p) xs) (push (cdr p) ys)))))
          (setq margin (if (realp fit) fit 6)
                left (reduce #'min xs)
                top (reduce #'min ys)
                width (- (reduce #'max xs) left)
                height (- (reduce #'max ys) top))))
      (let* ((pw (if size (first size) (max 1 (+ (* 2 margin) (round (* width (/ (- max-pixels (* 2 margin)) (max width height (if fit 1d-9 1d0)))))))))
             (ph (if size (second size) (max 1 (+ (* 2 margin) (round (* height (/ (- max-pixels (* 2 margin)) (max width height (if fit 1d-9 1d0)))))))))
             (scale (if size
                        (let ((m (* (if (and fit (realp fit) (< fit 1)) fit 0.05d0) (min pw ph))))
                          (setq margin m)
                          (min (/ (- pw (* 2 m)) (max width 1d-9))
                               (/ (- ph (* 2 m)) (max height 1d-9))))
                        (/ (- max-pixels (* 2 margin)) (max width height (if fit 1d-9 1d0)))))
             (ox (if size (/ (- pw (* scale width)) 2) margin))
             (oy (if size (/ (- ph (* scale height)) 2) margin))
             (canvas (make-coverage pw ph))
             (second-pass (max 0d0 (min 1d0 (- line-weight 1d0)))))
        (flet ((px (x) (+ ox (* (- x left) scale)))
               (py (y) (+ oy (* (- y top) scale))))
          (dolist (polygon fills)
            (fill-polygon canvas pw ph (mapcar (lambda (p) (cons (px (car p)) (py (cdr p)))) polygon)))
          (dolist (segment segments)
            (destructuring-bind (x0 y0 x1 y1 dashed) segment
              (if dashed
                  (draw-dashed-line canvas pw ph (px x0) (py y0) (px x1) (py y1))
                  (progn
                    (draw-line canvas pw ph (px x0) (py y0) (px x1) (py y1))
                    (when (plusp second-pass)
                      (draw-line canvas pw ph
                                 (+ (px x0) 0.5d0) (+ (py y0) 0.5d0) (+ (px x1) 0.5d0) (+ (py y1) 0.5d0)
                                 :weight second-pass))))))
          (dolist (text texts)
            (destructuring-bind (string x y size rotation) text
              (dolist (polyline (text-polylines string (px x) (py y) (* size scale) :rotation rotation))
                (draw-polyline canvas pw ph polyline)))))
        (values canvas pw ph)))))

(defun coverage-gray (canvas width height &optional (background 255))
  "CANVAS as one byte a pixel: BACKGROUND (white) with the ink taken out."
  (let ((out (make-array (* width height) :element-type '(unsigned-byte 8))))
    (dotimes (i (* width height) out)
      (setf (aref out i) (round (* background (- 1d0 (aref canvas i))))))))

(defun coverage-rgba (canvas width height &key (color '(0 0 0)))
  "CANVAS as an RGBA8 layer of COLOR (r g b bytes), straight alpha from
the coverage: transparent where nothing was drawn."
  (let ((out (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0))
        (r (first color)) (g (second color)) (b (third color)))
    (dotimes (i (* width height) out)
      (let ((a (round (* 255 (aref canvas i)))))
        (when (plusp a)
          (let ((o (* 4 i)))
            (setf (aref out o) r (aref out (+ o 1)) g (aref out (+ o 2)) b (aref out (+ o 3)) a)))))))

(defun render-svg-rgba (svg &rest options &key (color '(0 0 0)) &allow-other-keys)
  "(values rgba width height): the drawing SVG as an RGBA8 layer of
COLOR with the coverage as alpha; the other options as
render-svg-coverage takes them."
  (multiple-value-bind (canvas w h)
      (apply #'render-svg-coverage svg (loop for (k v) on options by #'cddr
                                             unless (eq k :color) collect k and collect v))
    (values (coverage-rgba canvas w h :color color) w h)))

(defun render-svg-png (svg &rest options &key &allow-other-keys)
  "The drawing SVG as the octets of a grayscale PNG (zpng); the options
as render-svg-coverage takes them."
  (unless (raster-available?)
    (error "No PNG writer is loaded (zpng)."))
  (multiple-value-bind (canvas w h) (apply #'render-svg-coverage svg options)
    (let* ((gray (coverage-gray canvas w h))
           ;; the class through (string :png), not "PNG": a modern-mode
           ;; image reads zpng's symbols in lower case
           (png (make-instance (find-symbol (string :png) :zpng) :color-type :grayscale :width w :height h))
           (data (uiop:symbol-call :zpng :data-array png)))
      (dotimes (y h)
        (dotimes (x w)
          (setf (aref data y x 0) (aref gray (+ x (* w y))))))
      (let ((out (uiop:symbol-call :flexi-streams :make-in-memory-output-stream)))
        (uiop:symbol-call :zpng :write-png-stream png out)
        (uiop:symbol-call :flexi-streams :get-output-stream-sequence out)))))

;;; The drawing system to a string: what render_png and others draw.

(defun drawing-svg (&key objects object-roots layout (projection :trimetric)
                         (hidden-lines :draw) width length (background-color :white))
  "The svg of OBJECTS and the leaves of OBJECT-ROOTS as the drawing
system draws them, in memory: a multi-view sheet when LAYOUT names a
preset (:orthographic-3view and the rest of get-preset-views-config)
or lists view specs, else a single view from PROJECTION."
  (let* ((objects (if (listp objects) objects (list objects)))
         (object-roots (if (listp object-roots) object-roots (list object-roots)))
         (drawing (if layout
                      (apply #'make-object 'gdl-user::multi-view-drawing
                             :display-objects objects
                             :display-object-roots object-roots
                             :views-config (if (keywordp layout)
                                               (gdl-user::get-preset-views-config layout)
                                               layout)
                             :hidden-lines hidden-lines
                             (append (when width (list :width width))
                                     (when length (list :length length))))
                      (apply #'make-object 'gdl-user::single-view-drawing
                             :display-objects objects
                             :display-object-roots object-roots
                             :projection-vector (if (keywordp projection)
                                                    (getf geom-base::*standard-views* projection)
                                                    projection)
                             :hidden-lines hidden-lines
                             (append (when width (list :width width))
                                     (when length (list :length length)))))))
    (with-output-to-string (s)
      (with-format (svg s :page-width (the-object drawing width)
                          :page-length (the-object drawing length)
                          :background-color background-color)
        (write-the-object drawing cad-output)))))

(defun drawing-png (&rest options &key (max-pixels *raster-max-pixels*) fit &allow-other-keys)
  "The octets of a grayscale PNG of the drawing drawing-svg makes from
OPTIONS (objects, object-roots, layout, projection, hidden-lines, width,
length), rendered in process."
  (render-svg-png (apply #'drawing-svg (loop for (k v) on options by #'cddr
                                             unless (member k '(:max-pixels :fit))
                                               collect k and collect v))
                  :max-pixels max-pixels :fit fit))
