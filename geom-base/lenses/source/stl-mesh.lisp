;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;
;; STL for 3D printing, from any object Gendl can mesh, on any kernel.
;;
;; The mesh is the one the hidden-line remover draws from (mesh-polygons,
;; drawing/source/hidden-line.lisp): boxes, cylinders and cones (partial,
;; hollow, capped as the object says), spheres, tori, the ifs-output-mixin
;; family (polygon projections, spherical caps, and any object that answers
;; polygons-for-ifs, a mesh of its own included), and breps and surfaces
;; by their tessellation where the kernel has one.  Each of an object's
;; leaves is meshed at *stl-sections* facets a turn, its polygons
;; triangulated, the vertices welded (shared edges share vertices), and
;; each closed shell turned to face outward -- a cavity inside a part's
;; outer shell (a hollow sphere's inside) inward.  The file is binary STL,
;; in millimeters: UNITS-SCALE says how many millimeters a model unit is
;; (1, the default, reads the model in millimeters).  ASCII on request.
;;
;; The check (stl-check) is what a slicer would complain of, kept cheap:
;; whether each shell is closed (every edge in exactly two triangles), how
;; many triangles had to be turned, how many were too thin to keep, the
;; size against a build volume, the walls of the primitives whose walls
;; are known exactly (a box's least side, a tube's radius less its inner
;; radius ...) against a least wall, and how many shells there are and
;; how many overlap -- parts that overlap are printed as one by a slicer,
;; but they are separate shells in the file: there is no boolean union on
;; the open kernel.  A true least wall of any mesh is not measured.
;;
;;   (write-mesh-stl objects file &key units-scale binary? sections)
;;   (stl-octets objects &key units-scale sections)     ; values octets report
;;   (read-stl file-or-octets)                          ; the triangles back
;;   (stl-check triangles &key ...)                     ; a report (a plist)
;;   (stl-report-text report)                           ; the report in words
;;

(defparameter *stl-sections* 96
  "Integer. Facets around a full circle when a cylinder, cone, sphere or
torus is meshed for STL: finer than the drawings' (*hidden-line-sections*),
for a print.  At 96 a circle's facets stray from it by about 0.05% of its
radius.")

(defparameter *stl-build-volume* '(220 220 250)
  "List of three numbers. The printer's build volume in millimeters (x y z),
which stl-check measures the model against; nil checks no size.")

(defparameter *stl-min-wall* 0.8
  "Number. The least wall, in millimeters, stl-check is content with: two
widths of a 0.4 mm nozzle.  Measured exactly for the primitives whose walls
are known; nil checks none.")

(defparameter *stl-weld-fraction* 1d-9
  "Number. Two vertices closer than this fraction of the model's size are one.")


;;
;; The mesh.
;;

(defun stl-leaves (objects)
  "The leaves of OBJECTS, each object's own leaves (an object without children
is its own leaf)."
  (mapcan #'(lambda (object) (copy-list (the-object object leaves))) objects))

(defun stl-leaf-triangles (leaf sections)
  "LEAF's faces as triangles (lists of three points), meshed at SECTIONS
facets a turn; nil for a leaf with no faces (a curve, a point)."
  (let ((*hidden-line-sections* sections))
    (mapcan #'triangulate-polygon (mesh-polygons leaf))))

(defun stl-weld (leaf-triangles)
  "LEAF-TRIANGLES, a list of (leaf . triangles), welded.  Values: a vector of
the distinct vertices; a list of (leaf-index a b c) per triangle kept; the
number of triangles dropped as degenerate (two corners one vertex); and the
number dropped as coinciding with another (an internal wall)."
  (let* ((points (loop for (nil . triangles) in leaf-triangles
                       nconc (loop for triangle in triangles append triangle)))
         (size (if points
                   (let ((lo (copy-seq (first points))) (hi (copy-seq (first points))))
                     (dolist (p points)
                       (dotimes (k 3)
                         (setf (aref lo k) (min (aref lo k) (aref p k))
                               (aref hi k) (max (aref hi k) (aref p k)))))
                     (max 1d-12 (3d-distance lo hi)))
                   1d0))
         (quantum (* size *stl-weld-fraction*))
         (table (make-hash-table :test #'equal))
         (vertices (make-array 0 :adjustable t :fill-pointer t))
         (kept nil)
         (degenerate 0))
    (flet ((index (point)
             (let ((key (list (round (get-x point) quantum) (round (get-y point) quantum)
                              (round (get-z point) quantum))))
               (or (gethash key table)
                   (setf (gethash key table) (vector-push-extend point vertices))))))
      (let ((leaf-index -1))
        (dolist (entry leaf-triangles)
          (incf leaf-index)
          (dolist (triangle (rest entry))
            (destructuring-bind (a b c) (mapcar #'index triangle)
              (if (or (= a b) (= b c) (= a c))
                  (incf degenerate)
                  (push (list leaf-index a b c) kept)))))))
    ;; Faces that coincide are a wall of no thickness inside the solid (a
    ;; hollow cylinder's two end faces meeting at its seam on a full turn,
    ;; two parts laid face to face): every copy goes, which closes what
    ;; they had split.
    (let ((seen (make-hash-table :test #'equal)))
      (dolist (triangle kept)
        (incf (gethash (sort (copy-list (rest triangle)) #'<) seen 0)))
      (let ((single (remove-if #'(lambda (triangle)
                                   (> (gethash (sort (copy-list (rest triangle)) #'<) seen) 1))
                               kept)))
        ;; single may share its tail with kept: count first, and copy
        (let ((dropped (- (length kept) (length single))))
          (values vertices (reverse single) degenerate dropped))))))

(defun stl-edge-key (a b) (if (< a b) (cons a b) (cons b a)))

(defun stl-edges (triangles)
  "Hash table from each edge (a cons of vertex indexes, the lower first) to
the list of (triangle-number . forward?) that use it, forward? when the
triangle runs the edge from its lower index to its higher."
  (let ((edges (make-hash-table :test #'equal)) (n -1))
    (dolist (triangle triangles edges)
      (incf n)
      (destructuring-bind (a b c) (rest triangle)
        (dolist (edge (list (cons a b) (cons b c) (cons c a)))
          (push (cons n (< (car edge) (cdr edge)))
                (gethash (stl-edge-key (car edge) (cdr edge)) edges)))))))

(defun stl-signed-volume (vertices triangle)
  "Six times the signed volume TRIANGLE (leaf a b c) spans with the origin."
  (destructuring-bind (a b c) (rest triangle)
    (let ((p (aref vertices a)) (q (aref vertices b)) (r (aref vertices c)))
      (dot-vectors p (cross-vectors q r)))))

(defun stl-flip (triangle)
  (destructuring-bind (leaf a b c) triangle (list leaf a c b)))

(defun stl-orient (vertices triangles)
  "TRIANGLES (a list) turned so that each shell runs one way and faces out --
a shell inside its part's outer shell, in.  Values: the triangles as a vector,
a vector of each triangle's shell number, the number of shells, the number of
triangles turned, and the number of edges where two triangles of a shell
could not be made to agree."
  (let* ((tris (coerce triangles 'simple-vector))
         (count (length tris))
         (edges (stl-edges triangles))
         (shell (make-array count :initial-element nil))
         (flipped (make-array count :initial-element nil))
         (neighbors (make-array count :initial-element nil))
         (shells 0)
         (conflicts 0))
    ;; a triangle's neighbors across its manifold edges
    (maphash #'(lambda (edge uses)
                 (declare (ignore edge))
                 (when (= (length uses) 2)
                   (destructuring-bind ((i . fi) (j . fj)) uses
                     ;; agreeing triangles run a shared edge opposite ways
                     (push (cons j (eq fi fj)) (aref neighbors i))
                     (push (cons i (eq fi fj)) (aref neighbors j)))))
             edges)
    ;; each shell walked from one triangle: a neighbor that runs the edge
    ;; the same way as one already settled is turned
    (dotimes (start count)
      (unless (aref shell start)
        (let ((queue (list start)))
          (setf (aref shell start) shells)
          (do () ((null queue))
            (let ((i (pop queue)))
              (dolist (neighbor (aref neighbors i))
                (destructuring-bind (j . same?) neighbor
                  ;; same? was computed on the triangles as given
                  (let ((disagree? (if (eq (aref flipped i) (aref flipped j)) same? (not same?))))
                    (cond ((null (aref shell j))
                           (setf (aref shell j) shells
                                 (aref flipped j) (if disagree? (not (aref flipped j)) (aref flipped j)))
                           (push j queue))
                          (disagree? (incf conflicts))))))))
          (incf shells))))
    (dotimes (i count)
      (when (aref flipped i) (setf (aref tris i) (stl-flip (aref tris i)))))
    ;; outward: each shell's volume; per leaf, the largest shell faces out
    ;; and a shell whose box lies inside it is a cavity and faces in
    (let ((volume (make-array shells :initial-element 0d0))
          (leaf-of (make-array shells :initial-element nil))
          (lo (make-array shells :initial-element nil))
          (hi (make-array shells :initial-element nil)))
      (dotimes (i count)
        (let ((s (aref shell i)) (tri (aref tris i)))
          (incf (aref volume s) (stl-signed-volume vertices tri))
          (setf (aref leaf-of s) (first tri))
          (dolist (v (rest tri))
            (let ((p (aref vertices v)))
              (setf (aref lo s) (if (aref lo s) (map 'vector #'min (aref lo s) p) (copy-seq p))
                    (aref hi s) (if (aref hi s) (map 'vector #'max (aref hi s) p) (copy-seq p)))))))
      (let ((outer (make-hash-table)))
        (dotimes (s shells)
          (let ((best (gethash (aref leaf-of s) outer)))
            (when (or (null best) (> (abs (aref volume s)) (abs (aref volume best))))
              (setf (gethash (aref leaf-of s) outer) s))))
        (let ((turn (make-array shells :initial-element nil)))
          (dotimes (s shells)
            (let* ((o (gethash (aref leaf-of s) outer))
                   (cavity? (and (/= s o)
                                 (every #'>= (aref lo s) (aref lo o))
                                 (every #'<= (aref hi s) (aref hi o)))))
              (setf (aref turn s) (if cavity? (plusp (aref volume s)) (minusp (aref volume s))))))
          (dotimes (i count)
            (when (aref turn (aref shell i))
              (setf (aref tris i) (stl-flip (aref tris i))
                    (aref flipped i) (not (aref flipped i))))))))
    (values tris shell shells (count t flipped) conflicts)))


;;
;; The check.
;;

(defun stl-known-wall (leaf)
  "The thinnest wall of LEAF in model units where its shape gives it exactly
(a box, cylinder, cone, sphere, torus or polygon projection), else nil."
  (flet ((slot (name) (ignore-errors (the-object leaf (evaluate name))))
         (least (&rest numbers) (let ((numbers (remove-if-not #'realp numbers)))
                                  (and numbers (reduce #'min numbers)))))
    (ignore-errors
     (typecase leaf
       (box (least (slot :width) (slot :length) (slot :height)))
       (cylinder                        ; a cone too
        (let ((r1 (slot :radius-1)) (r2 (slot :radius-2))
              (i1 (slot :inner-radius-1)) (i2 (slot :inner-radius-2)))
          (if (or i1 i2)
              (least (and r1 i1 (- r1 i1)) (and r2 i2 (- r2 i2)) (slot :length))
              (least (slot :length) (and r1 r2 (* 2 (max r1 r2)))))))
       (sphere (let ((r (slot :radius)) (i (slot :inner-radius)))
                 (if i (- r i) (* 2 r))))
       (torus (let ((m (slot :minor-radius)) (i (slot :inner-minor-radius)))
                (if i (- m i) (* 2 m))))
       (global-polygon-projection (slot :projection-depth))))))

(defun stl-reference (leaf)
  "LEAF's place in its tree and its type, for the report."
  (or (ignore-errors (format nil "~(~s~) (~(~a~))" (cons 'the (reverse (the-object leaf root-path)))
                             (the-object leaf type)))
      "a part"))

(defun stl-check (triangles &key (vertices nil) shells (units-scale 1) leaves
                                 (build-volume *stl-build-volume*) (min-wall *stl-min-wall*)
                                 (degenerate 0) (internal 0) (flipped 0) (turned 0) (conflicts 0) left-out)
  "What a slicer would want to know of a mesh, as a plist.  TRIANGLES is a
vector of (leaf a b c) into VERTICES (model units), or, with VERTICES nil, a
list of triangles as three points each in millimeters (a file read back).
SHELLS, the triangles' shell numbers, when the caller has them.  LEAVES, the
objects the leaf numbers name, for the walls.  The plist: :triangles :shells
:closed-shells :open-edges :non-manifold-edges :conflicts :flipped
:degenerate :volume (mm3) :size (mm) :fits :build-volume :thin (each a list
of the part and its wall in mm) :min-wall :overlapping :left-out."
  (multiple-value-bind (vertices triangles shells flipped conflicts degenerate internal)
      (if vertices
          (values vertices triangles shells flipped conflicts degenerate internal)
          ;; a file read back: weld its corners as the writer did, and
          ;; measure its triangles as they are written -- :flipped is then
          ;; how many would have to be turned to face out (0 for a good file)
          (multiple-value-bind (vs ts dropped coinciding) (stl-weld (list (cons nil triangles)))
            (multiple-value-bind (tris shell n turned disagreeing) (stl-orient vs ts)
              (declare (ignore tris n))
              (values vs (coerce ts 'simple-vector) shell turned disagreeing dropped coinciding))))
    (let* ((tri-list (coerce triangles 'list))
           (edges (stl-edges tri-list))
           (count (length tri-list))
           (shell-count (if (plusp count) (1+ (reduce #'max shells)) 0))
           (open-shell (make-array shell-count :initial-element nil))
           (open-edges 0) (non-manifold 0)
           (volume 0d0)
           (lo nil) (hi nil)
           (shell-lo (make-array shell-count :initial-element nil))
           ;; each shell's own signed volume: a cavity's is negative
           (shell-volume (make-array shell-count :initial-element 0d0))
           (shell-hi (make-array shell-count :initial-element nil))
           (scale units-scale))
      (maphash #'(lambda (edge uses)
                   (declare (ignore edge))
                   (let ((n (length uses)))
                     (cond ((= n 1) (incf open-edges)) ((> n 2) (incf non-manifold)))
                     (unless (= n 2)
                       (dolist (use uses) (setf (aref open-shell (aref shells (car use))) t)))))
               edges)
      (let ((i -1))
        (dolist (tri tri-list)
          (incf i)
          (incf volume (stl-signed-volume vertices tri))
          (let ((s (aref shells i)))
            (incf (aref shell-volume s) (stl-signed-volume vertices tri))
            (dolist (v (rest tri))
              (let ((p (aref vertices v)))
                (setq lo (if lo (map 'vector #'min lo p) (copy-seq p))
                      hi (if hi (map 'vector #'max hi p) (copy-seq p)))
                (setf (aref shell-lo s) (if (aref shell-lo s) (map 'vector #'min (aref shell-lo s) p) (copy-seq p))
                      (aref shell-hi s) (if (aref shell-hi s) (map 'vector #'max (aref shell-hi s) p) (copy-seq p))))))))
      (let* ((size (and lo (map 'list #'(lambda (a b) (* scale (- b a))) lo hi)))
             (fits (and size build-volume
                        ;; any turn of the part on the bed: its sides sorted against the volume's
                        (every #'<= (sort (copy-list size) #'<) (sort (copy-list build-volume) #'<))))
             (overlapping (let ((n 0))
                            (when (<= shell-count 400)
                              (dotimes (a shell-count)
                                (loop for b from (1+ a) below shell-count
                                      ;; a cavity lies inside its part by design
                                      when (and (plusp (aref shell-volume a)) (plusp (aref shell-volume b))
                                                (every #'<= (aref shell-lo a) (aref shell-hi b))
                                                (every #'<= (aref shell-lo b) (aref shell-hi a)))
                                        do (incf n))))
                            n))
             (thin (when (and min-wall leaves)
                     (loop for leaf in leaves
                           for wall = (stl-known-wall leaf)
                           when (and wall (< (* scale wall) min-wall))
                             collect (list (stl-reference leaf) (* scale wall))))))
        (list :triangles count
              :shells shell-count
              :closed-shells (count nil open-shell)
              :open-edges open-edges
              :non-manifold-edges non-manifold
              :conflicts conflicts
              :flipped flipped
              :turned turned
              :degenerate degenerate
              :internal internal
              :volume (* (expt scale 3) (/ volume 6))
              :size size
              :fits (and build-volume size (if fits t nil))
              :build-volume build-volume
              :thin thin
              :min-wall min-wall
              :overlapping overlapping
              :left-out left-out)))))

(defun stl-report-text (report)
  "REPORT (stl-check's plist) in a few sentences."
  (destructuring-bind (&key triangles shells closed-shells open-edges non-manifold-edges conflicts
                            flipped degenerate internal volume size fits build-volume thin min-wall overlapping
                            left-out &allow-other-keys)
      report
    (with-output-to-string (out)
      (format out "~:d triangle~:p in ~d shell~:p; ~:[~d of them not closed (~d open edge~:p~@[, ~d where more than two faces meet~])~;all closed~*~*~*~]."
              triangles shells (= closed-shells shells) (- shells closed-shells) open-edges
              (and (plusp non-manifold-edges) non-manifold-edges))
      (when (plusp flipped) (format out "  ~:d triangle~:p face inward and would want turning." flipped))
      (when (plusp conflicts) (format out "  ~d edge~:p where a shell could not be oriented one way." conflicts))
      (when (plusp degenerate) (format out "  ~:d sliver~:p dropped." degenerate))
      (when (and internal (plusp internal)) (format out "  ~:d face~:p inside the solid (coinciding faces) dropped." internal))
      (when size
        (format out "  ~{~,1f~^ x ~} mm, ~,1f cm3~@[; ~a~]."
                size (/ volume 1000)
                (and build-volume (if fits
                                      (format nil "fits a ~{~a~^ x ~} mm printer" build-volume)
                                      (format nil "LARGER than a ~{~a~^ x ~} mm printer" build-volume)))))
      (when thin
        (format out "  Thinner than ~a mm: ~{~a~^; ~}."
                min-wall (mapcar #'(lambda (entry) (format nil "~a (~,2f mm)" (first entry) (second entry))) thin)))
      (when (plusp overlapping)
        (format out "  ~d pair~:p of shells overlap: a slicer prints them as one, but they are separate in the file." overlapping))
      (when (and left-out (plusp left-out))
        (format out "  ~d part~:p with no faces left out." left-out)))))


;;
;; Writing.
;;

(defun float32-bits (number)
  "The IEEE 754 single-precision bits of NUMBER, as an integer."
  (let ((x (coerce number 'single-float)))
    (if (zerop x)
        (if (minusp (float-sign x)) #x80000000 0)
        (multiple-value-bind (significand exponent sign) (integer-decode-float x)
          (let ((sign-bit (if (minusp sign) #x80000000 0)))
            (if (< significand #x800000)
                ;; subnormal: the significand is the fraction as it stands
                (logior sign-bit significand)
                (logior sign-bit (ash (+ exponent 150) 23) (logand significand #x7fffff))))))))

(defun bits-float32 (bits)
  "The single float whose IEEE 754 bits are BITS."
  (let ((sign (if (logbitp 31 bits) -1 1))
        (exponent (ldb (byte 8 23) bits))
        (fraction (ldb (byte 23 0) bits)))
    (* sign (if (zerop exponent)
                (scale-float (coerce fraction 'single-float) -149)
                (scale-float (coerce (logior fraction #x800000) 'single-float) (- exponent 150))))))

(defun stl-put-u32 (octets index value)
  (dotimes (k 4) (setf (aref octets (+ index k)) (ldb (byte 8 (* 8 k)) value))))

(defun stl-get-u32 (octets index)
  (let ((value 0)) (dotimes (k 4 value) (setf value (logior value (ash (aref octets (+ index k)) (* 8 k)))))))

(defun stl-normal (p q r)
  (let ((n (cross-vectors (subtract-vectors q p) (subtract-vectors r p))))
    (if (zerop (length-vector n)) (make-vector 0 0 0) (unitize-vector n))))

(defun stl-mesh (objects &key (units-scale 1) (sections *stl-sections*))
  "OBJECTS' leaves meshed, welded and oriented.  Values: the vertices, the
triangles (a vector of (leaf a b c)), their shells, the leaves, and the
check's report."
  (let* ((leaves (stl-leaves objects))
         (meshed (mapcar #'(lambda (leaf) (cons leaf (stl-leaf-triangles leaf sections))) leaves))
         (left-out (count-if-not #'rest meshed))
         (meshed (remove-if-not #'rest meshed)))
    (multiple-value-bind (vertices triangles degenerate internal) (stl-weld meshed)
      (multiple-value-bind (tris shells shell-count flipped conflicts) (stl-orient vertices triangles)
        (declare (ignore shell-count))
        (values vertices tris shells (mapcar #'first meshed)
                (stl-check tris :vertices vertices :shells shells :units-scale units-scale
                                :leaves (mapcar #'first meshed) :degenerate degenerate :internal internal
                                ;; written as turned: nothing in the file faces in
                                :flipped 0 :turned flipped :conflicts conflicts :left-out left-out))))))

(defun stl-octets (objects &key (units-scale 1) (sections *stl-sections*))
  "OBJECTS as binary STL in millimeters (UNITS-SCALE millimeters a model unit).
Values: the octets, and the check's report (a plist; stl-report-text says it)."
  (multiple-value-bind (vertices tris shells leaves report) (stl-mesh objects :units-scale units-scale :sections sections)
    (declare (ignore shells leaves))
    (let* ((count (length tris))
           (octets (make-array (+ 84 (* 50 count)) :element-type '(unsigned-byte 8) :initial-element 0))
           (header (format nil "Gendl STL mesh, millimeters, ~d triangles" count)))
      (dotimes (k (min 80 (length header))) (setf (aref octets k) (char-code (char header k))))
      (stl-put-u32 octets 80 count)
      (dotimes (i count)
        (destructuring-bind (a b c) (rest (aref tris i))
          (let* ((p (scalar*vector units-scale (aref vertices a)))
                 (q (scalar*vector units-scale (aref vertices b)))
                 (r (scalar*vector units-scale (aref vertices c)))
                 (base (+ 84 (* 50 i)))
                 (k 0))
            (dolist (v (list (stl-normal p q r) p q r))
              (dotimes (axis 3)
                (stl-put-u32 octets (+ base (* 4 k)) (float32-bits (aref v axis)))
                (incf k))))))
      (values octets report))))

(defun stl-ascii-text (objects &key (units-scale 1) (sections *stl-sections*))
  "OBJECTS as ASCII STL in millimeters.  Values: the text and the report."
  (multiple-value-bind (vertices tris shells leaves report) (stl-mesh objects :units-scale units-scale :sections sections)
    (declare (ignore shells leaves))
    (values
     (with-output-to-string (out)
       (format out "solid gendl~%")
       (dotimes (i (length tris))
         (destructuring-bind (a b c) (rest (aref tris i))
           (let ((p (scalar*vector units-scale (aref vertices a)))
                 (q (scalar*vector units-scale (aref vertices b)))
                 (r (scalar*vector units-scale (aref vertices c))))
             (flet ((xyz (v) (list (coerce (aref v 0) 'single-float) (coerce (aref v 1) 'single-float)
                                   (coerce (aref v 2) 'single-float))))
               (format out " facet normal ~{~e~^ ~}~%  outer loop~%~{   vertex ~{~e~^ ~}~%~}  endloop~% endfacet~%"
                       (xyz (stl-normal p q r)) (mapcar #'xyz (list p q r)))))))
       (format out "endsolid gendl~%"))
     report)))

(defun write-mesh-stl (objects file &key (units-scale 1) (binary? t) (sections *stl-sections*))
  "Write OBJECTS (their leaves) to FILE as STL, binary unless BINARY? is nil,
in millimeters (UNITS-SCALE millimeters a model unit).  Values: FILE and the
check's report."
  (if binary?
      (multiple-value-bind (octets report) (stl-octets objects :units-scale units-scale :sections sections)
        (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :supersede :if-does-not-exist :create)
          (write-sequence octets out))
        (values file report))
      (multiple-value-bind (text report) (stl-ascii-text objects :units-scale units-scale :sections sections)
        (with-open-file (out file :direction :output :if-exists :supersede :if-does-not-exist :create
                                  :external-format :utf-8)
          (write-string text out))
        (values file report))))

(defun read-stl (source)
  "The triangles of a binary STL file or octet vector SOURCE, as a list of
three points each, in the file's units (millimeters for this writer's)."
  (let ((octets (if (typep source '(vector (unsigned-byte 8)))
                    source
                    (with-open-file (in source :element-type '(unsigned-byte 8))
                      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                        (read-sequence octets in)
                        octets)))))
    (let ((count (stl-get-u32 octets 80)))
      (unless (= (length octets) (+ 84 (* 50 count)))
        (error "Not a binary STL of ~d triangles: ~d bytes." count (length octets)))
      (loop for i below count
            for base = (+ 84 (* 50 i))
            collect (loop for corner from 1 to 3
                          collect (flet ((axis (k) (coerce (bits-float32 (stl-get-u32 octets (+ base (* 4 (+ (* 3 corner) k)))))
                                                           'double-float)))
                                    (make-point (axis 0) (axis 1) (axis 2))))))))
