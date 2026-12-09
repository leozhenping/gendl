;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; What the smlib system tells the kernel in numbers, and what it makes of
;; the numbers the kernel answers.  The kernel is SMLib from NVIDIA's
;; open-source usd-brep, and the numbers held here were printed by a
;; program compiled against that source's headers (2026-12-05).
;;
;;   :enum-numbers    every name of an enum of the smlib system
;;                    (smlib/source/iw-calls.lisp) has the number of the
;;                    kernel's name it stands for, and the system has no
;;                    such name that is not listed here.  Until then
;;                    twenty-one names were another operation's number:
;;                    one curve property, ten solver operations, all nine
;;                    kinds of continuity and one boolean operation.
;;   :other-numbers   the status the kernel answers for success and the
;;                    numbers of its attributes, which are not enums on the
;;                    Lisp side (and were right).
;;   :faces-split-at-creases  a brep asked of a surface is split into
;;                    faces where the surface is no smoother than the kind
;;                    of continuity named.  The default and what
;;                    brep-from-surface asks for is :c0, a crease: a
;;                    surface of two flat halves at a right angle is two
;;                    faces, and one that is smooth, or only as smooth as a
;;                    cubic with a double knot, is one.  Until then :c0
;;                    reached the kernel as its DISCONTINUOUS and the
;;                    creased surface came back as one face.
;;                    brep-from-surface takes the kind as its
;;                    continuity-type input: asked for :discontinuous, the
;;                    creased surface is one face again.
;;   :curve-split-by-continuity  the pieces of a subdivided-curve for each
;;                    of the nine kinds of continuity it offers, for a
;;                    cubic with a corner, a double knot and a single knot:
;;                    whole for :discontinuous, two pieces up to :g1_g2,
;;                    three for :c1 and :c1_g2, four for :c1_c2 and
;;                    :cinfinity.  subdivided-curve asks by the place of
;;                    the kind in its list, which is the kernel's number
;;                    only for the first five: until then :c1 answered two
;;                    pieces and :c1_c2 and :cinfinity three.  A place that
;;                    is none, and a name the kernel has not, are errors.
;;   :boolean-answers-read  the three kernel entries that answer a boolean
;;                    (a brep is valid, two breps intersect, a region is
;;                    void) answer the kernel's SmBoolean, an int that is
;;                    true when it is not zero.  A box is valid and has one
;;                    filled region, and two boxes intersect or do not; and
;;                    with each entry made to answer 2 in place of its
;;                    first call, the brep is valid, the boxes that are
;;                    apart intersect and the box has no filled region.
;;                    Until 2026-12-05's sixth round the first two were
;;                    compared with 1, and a 2 was an error.
;;   :failed-stl-write-signaled  a poly brep written as an STL file that
;;                    cannot be opened is an error, as is any status of the
;;                    kernel entry that is not success; a file that can be
;;                    written is written, as text and binary.  Until then
;;                    the entry's status was not looked at, and the kernel
;;                    answered success for a file it could not open: this
;;                    case needs a kernel library built from that round's
;;                    wrapper or later, which opens the file itself.
;;   :extent-evaluated  the kernel entry that answers a point of a box by
;;                    its place along each side takes the three places the
;;                    C function takes: of a box from the origin to (2 4 8),
;;                    the point at a quarter, a half and three quarters is
;;                    (1/2 2 6).  Until then two places were declared, and
;;                    nothing calls it.
;;   :native-file-types  a file of the kernel's own format is written and
;;                    read as the type asked for.  A curve, a surface and
;;                    a box written with :file-type :ascii begin with a
;;                    line of text; written with :file-type :binary they
;;                    are other bytes that begin as a binary file does
;;                    (native-file-binary-p).  Each file read as its own
;;                    type gives the curve, the surface and the box back:
;;                    the control points, weights and knots (to the last
;;                    bit from the binary file, to 1e-12 from the text),
;;                    six faces and the box's volume.  Each read as the
;;                    other type is an error.  Until 2026-12-06's seventh
;;                    round the type was ignored on the way to the kernel
;;                    and :binary wrote and read the text file.  A second
;;                    write to a file replaces what it held: the box
;;                    alone written over each of the two files leaves a
;;                    file of the length of the same written afresh,
;;                    which reads as one brep and nothing else.  Until
;;                    then a second write was added to the end of the
;;                    file, and a read gave what the first had written.
;;                    The binary cases and the second write need a kernel
;;                    library built from that round's wrapper or later.
;;   :native-format-copied  the native format writes the kernel's own part
;;                    file: for a curve, a surface and a box, the file and
;;                    the string it writes hold the bytes of the file the
;;                    kernel writes of the same, followed for :file-type
;;                    :ascii by the line "// Finalized Output", for
;;                    :binary by nothing; and a native-reader reads each
;;                    back as the three.  Until 2026-12-06 the kernel's
;;                    file was copied as characters in the Lisp's default
;;                    encoding, and a binary one was an error on SBCL and
;;                    came out as other bytes on CCL.
;;   :native-reader-file-type  a native-reader reads its file as its
;;                    file-type input says, :ascii unless it is given: a
;;                    text part file read by default and a binary one read
;;                    as :binary hold the three objects, and a binary file
;;                    read by default or a text one read as :binary is an
;;                    error.  Until 2026-12-06 it had no such input.
;;   :brep-file-types  a brep-reader reads a brep file of the kernel's own
;;                    (written by its C++ entry for that, which the smlib
;;                    system does not bind) as its file-type input says:
;;                    the box's six faces from a text file by default or as
;;                    :ascii and from a binary file as :binary; a binary
;;                    file read as text, a text one read as :binary and a
;;                    binary part file are errors.  Until 2026-12-06 every
;;                    file was read as text; :binary needs a kernel library
;;                    built from that day's wrapper or later.  Where the
;;                    brep files cannot be written, :ok unasked.
;;   :non-part-files-refused  read as text, an empty file, a text file of
;;                    something else and a directory are errors, as a
;;                    directory read as binary is; a part file written with
;;                    nothing in it, text or binary, reads as no curves, no
;;                    surfaces and no breps, by read-native-file and by a
;;                    native-reader; and a brep-reader of a directory or of
;;                    an empty file is refused by the smlib system before the
;;                    kernel is asked, in its own words (the kernel's reader
;;                    of usd-brep v1.0.1 answered a brep of nothing for a
;;                    directory and faulted on an empty file; v1.0.2 answers
;;                    no brep for both).  Until 2026-12-06 the three read as
;;                    text answered three empty lists; until 2026-12-09 the
;;                    two brep-reader cases passed by the order they ran in.
;;   :full-device-signaled  a part file written to a device with no room
;;                    (/dev/full), as text and as binary, is an error.
;;                    Until 2026-12-06 the kernel entry answered success
;;                    for it; this needs a kernel library built from that
;;                    day's wrapper or later.  Where there is no /dev/full,
;;                    :ok unasked.
;;   :point-in-brep   a brep's in? says whether a point is on or inside it.
;;                    Of a box: its center and a point just inside a face
;;                    are, a point far off and one just outside are not,
;;                    and a point on a face, on an edge and on a vertex
;;                    are.  Of a box with a cube cut out of its middle: a
;;                    point in the cavity is not, one in the wall and one
;;                    on the cavity's face are.  Of a face alone: a point
;;                    on it is and one above or beside it is not.  With
;;                    the kernel entry made to answer that it could not
;;                    say, in? is an error.
;;   :breps-merged    a merged-brep holds all of the breps it is given,
;;                    none of them changed and nothing intersected: two
;;                    boxes apart are twelve faces and the sum of the two
;;                    volumes, three that overlap eighteen and the sum of
;;                    the three, one box is that box; a bad status of the
;;                    kernel entry is an error.
;;   :planar-face-made  a trimmed-surface-2 that is planar and has no
;;                    holes is one face bounded by its island: a rectangle
;;                    of four lines, the same as one closed polyline and a
;;                    circle have their areas, and an island that is not
;;                    in one plane or does not close is an error.
;;                    Until 2026-12-06's seventh round the kernel library
;;                    had none of the three entries these go through
;;                    (their names were listed as known to be absent), and
;;                    each ended in the Lisp's error for a C function that
;;                    is not there: these three need a kernel library
;;                    built from that round's wrappers or later.
;;   :missing-entries-named  the two things asked of the smlib system that
;;                    still have no C function behind them say so by
;;                    name: a tessellation by way of a file
;;                    (:in-memory? nil, writeTriangles) and fit-points
;;                    (fit_cloud).
;;
;; Answers :ok or what it got, as writers-kernel-test does (its helpers and
;; those of smlib-natives-freed-test are used here).  A process without the
;; kernel answers :ok for all unasked, one that is meant to have it and
;; lacks it :kernel-missing, and a program built on an smlib system from
;; before 2026-12-05's fourth round is not asked.
;;

(defparameter *ki-enums*
  '(;; SmFileType (inc/SmTypes.h): SM_ASCII, SM_BINARY.  Two lists of the
    ;; smlib system name them.
    ("IW-FILE-TYPE#" ("IW-ASCII" 0) ("IW-BINARY" 1) ("ASCII" 0) ("BINARY" 1))
    ;; SmCurvePropertyType (inc/SmCurveTypes.h): SM_CP_...
    ("IW-CURVE-PROPERTY-TYPE#IW-CP-"
     ("PERPENDICULAR-TO-VECTOR" 0) ("INFLECTION-POINTS" 1) ("RADIUS-OF-CURVATURE" 2)
     ("FIRST-DERIVATIVE-LENGTH" 3) ("PARALLEL-TO-VECTOR" 4) ("SILHOUETTE-VECTOR" 5)
     ("SILHOUETTE-POINT" 6) ("X-NORMAL" 7) ("Y-NORMAL" 8) ("Z-NORMAL" 9) ("XYZ-NORMAL" 10)
     ("MINIMIZE-FIRST-DERIVATIVE" 11) ("MAXIMIZE-FIRST-DERIVATIVE" 12)
     ("MINIMIZE-RADIUS-OF-CURVATURE" 13) ("MAXIMIZE-RADIUS-OF-CURVATURE" 14)
     ("PLANE-CLASSIFY" 15) ("PLANE-INTERSECTION" 16) ("MINIMIZE-ANGLE-TO-PLANE" 17)
     ("MINIMIZE-DIRECTED-ANGLE" 18) ("MINIMIZE-CCW-ANGLE" 19)
     ("PROJECTED-POINT-MINIMIZE" 20) ("PROJECTED-POINT-MAXIMIZE" 21)
     ("CYLINDER-INTERSECTION" 22) ("DISTANCE-TO-POINT" 23) ("TANGENT-TO-CIRCLE" 24)
     ("POINT-INVERSION" 25) ("MAXIMA-TO-LINE" 26) ("MAXIMA-TO-PLANE" 27)
     ("PROJECTED-TANGENT-THROUGH-POINT" 28))
    ;; SmSolverOperationType (inc/SmCoreTypes.h): SM_SO_...
    ("IW-SOLVER-OPERATION-TYPE#IW-SO-"
     ("INTERSECT" 0) ("INTERSECT-WIREFRAME" 1) ("INTERSECTION-TEST" 2) ("MINIMIZE" 3)
     ("MAXIMIZE" 4) ("NORMALIZE" 5) ("AT-DISTANCE" 6) ("FIND" 7) ("RAYFIRE" 8)
     ("3D-SIGNED-DIRECTED-MINIMIZE" 9) ("3D-SIGNED-DIRECTED-MAXIMIZE" 10)
     ("SIGNED-DIRECTED-MINIMIZE" 11) ("DIRECTED-MINIMIZE" 12) ("DIRECTED-MAXIMIZE" 13)
     ("PROJECTED-MINIMIZE" 14) ("PROJECTED-MAXIMIZE" 15) ("PROJECTED-INTERSECT" 16)
     ("ROTATED-PROJECTED-INTERSECT" 17) ("PERSPECTIVE-INTERSECT" 18)
     ("SURFACE-PROJECTED-INTERSECT" 19) ("ANGLE-MINIMIZE" 20) ("SIGNED-ANGLE-MINIMIZE" 21)
     ("PROJECTED-TANGENCY" 22) ("SIGNED-PIVOT-MINIMIZE" 23)
     ("PROJECTED-TANGENT-THROUGH-POINT" 24))
    ;; SmContinuityType (inc/SmTypes.h): SM_CT_...
    ("IW-CONTINUITY-TYPE#IW-CT-"
     ("UNDEFINED" 0) ("DISCONTINUOUS" 1) ("C0" 2) ("G1" 3) ("G1R" 4) ("G1-G2" 5)
     ("G1-G2-G3" 6) ("C1" 7) ("C1-G2" 8) ("C1-G2-G3" 9) ("C1-C2" 10) ("C1-C2-G3" 11)
     ("C1-C2-C3" 12) ("CINFINITY" 13))
    ;; SmBooleanOperationType (inc/SmCoreTypes.h): SM_BO_...
    ("IW-BOOLEAN-OPERATION-TYPE#"
     ("UNKNOWN" 0) ("UNION" 1) ("INTERSECTION" 2) ("DIFFERENCE" 3) ("EXCLUSIVE_OR" 4)
     ("MERGE" 5) ("PARTIAL_MERGE" 6) ("IMPRINT" 7) ("IMPRINT_CLASSIFY" 8)
     ("EXTRACT_SEPARATE" 9) ("SLICE" 10))
    ;; no enum of the kernel: the numbers its merge of a list of breps
    ;; takes for the operation (SmMerge::merge_breps, src/SmMerge.cpp)
    ("BOOLEAN-OPERATION#" ("UNION" 0) ("INTERSECTION" 1) ("DIFFERENCE" 2) ("MERGE" 3)))
  "The enums of the smlib system: for each the start of its names, and each
name's end with the number the kernel has for it.")

(defparameter *ki-attributes*
  '(:iw-ai-color 100 :iw-ai-mark 101 :iw-ai-offsetmap 102 :iw-ai-generic 103
    :iw-ai-unknown 104 :iw-ai-surfacemap 105 :iw-ai-tag 106 :iw-ai-fillet-edgemap 107
    :iw-ai-fillet-vertmap 108 :iw-ai-fillet-regionmap 109 :iw-ai-fillet-edges 110
    :iw-ai-all-fillet-edges 111 :iw-ai-mass-properties 201 :iw-ai-poly-errorbounds 301
    :iw-ai-vertex-decimation-values 302 :iw-ai-quadric-vertex-values 303
    :iw-ai-quadric-edge-values 304 :iw-ai-quadric-vertex-n-values 305
    :iw-ai-poly-to-euvu 310 :iw-ai-mesh-attribute 311
    :iw-ai-user-1 10000 :iw-ai-user-2 20000 :iw-ai-user-3 30000)
  "The smlib system's names for the kernel's attributes, each with the
kernel's number (the SM_AI_ macros of inc/SmAttribute.h).")

(defparameter *ki-cases*
  '(:enum-numbers :other-numbers :faces-split-at-creases :curve-split-by-continuity
    :boolean-answers-read :failed-stl-write-signaled :extent-evaluated
    :native-file-types :native-format-copied :native-reader-file-type :brep-file-types
    :non-part-files-refused :full-device-signaled
    :point-in-brep :breps-merged :planar-face-made :missing-entries-named)
  "The cases of smlib-kernel-interface-test, in the order it answers them.")

(defun ki-enum-numbers ()
  ":ok, or a list of what differs: (name its-number the-kernel's) for a name of
*ki-enums* that the smlib system has with another number or (:missing) not
at all, and (name its-number :unlisted) for an enum name of the smlib system
that *ki-enums* does not hold.  A translator layer loaded on the smlib system
(the function its STEP assembly is written with is present, as
surf/source/formats.lisp looks for it) defines enums of its own in the same
package, which this list cannot hold; the unlisted check stands aside then."
  (let ((package (find-package :smlib)) (listed nil) (wrong nil)
        (translator? (let ((symbol (and (find-package :smlib)
                                        (find-symbol (symbol-name '#:write-hw-file-assembly) :smlib))))
                       (and symbol (fboundp symbol)))))
    (loop for (start . names) in *ki-enums*
          do (loop for (end number) in names
                   do (let* (;; in the case the Lisp keeps its names in
                             (name (glisp:upcase (string-downcase (concatenate 'string start end))))
                             (symbol (find-symbol name package))
                             (has (if (and symbol (boundp symbol)) (symbol-value symbol) :missing)))
                        (push name listed)
                        (unless (eql has number) (push (list name has number) wrong)))))
    ;; def-enum names its numbers ENUM#NAME
    (unless translator?
      (do-symbols (symbol package)
        (let ((name (symbol-name symbol)))
          (when (and (eq (symbol-package symbol) package) (find #\# name)
                     (boundp symbol) (integerp (symbol-value symbol))
                     (not (member name listed :test #'string=)))
            (push (list name (symbol-value symbol) :unlisted) wrong)))))
    (if wrong (sort wrong #'string< :key #'first) :ok)))

(defun ki-other-numbers ()
  (let ((ok (nf-symbol '#:iw-ok))
        (attribute-type (nf-symbol '#:attribute-type)))
    (nf-offenders
     :success (if (and ok (boundp ok) (eql (symbol-value ok) 1000))
                  :ok
                  (list :iw-ok (and ok (boundp ok) (symbol-value ok))))
     :attributes (or (loop for (name number) on *ki-attributes* by #'cddr
                           for has = (and attribute-type (fboundp attribute-type)
                                          (ignore-errors (funcall attribute-type name)))
                           unless (eql has number) collect (list name has number))
                     :ok))))

(defun ki-pieces (kernel curve continuity-type)
  "How many curves a subdivided-curve of CURVE has for CONTINUITY-TYPE, or
:signaled."
  (handler-case (the-object (make-object 'subdivided-curve :geometry-kernel kernel
                                         :curve-in curve :continuity-type continuity-type)
                            curves number-of-elements)
    (error () :signaled)))

(defun ki-continuity-checks (kernel)
  "Plist of :faces-split-at-creases and :curve-split-by-continuity."
  (let* (;; two flat halves that meet at a right angle along x = 1
         (creased (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                               :control-points (list (list (make-point 0 0 0) (make-point 0 1 0))
                                                     (list (make-point 1 0 0) (make-point 1 1 0))
                                                     (list (make-point 1 0 1) (make-point 1 1 1)))))
         (flat (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                            :control-points (list (list (make-point 0 0 0) (make-point 0 1 0))
                                                  (list (make-point 1 0 0) (make-point 1 1 0)))))
         ;; a cubic one way with a double knot in the middle: no crease
         (double-knot (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 3
                                   :v-knot-vector '(0 0 0 0 1/2 1/2 1 1 1 1)
                                   :control-points
                                   (list (list (make-point 0 0 0) (make-point 0 1 0))
                                         (list (make-point 1 0 1) (make-point 1 1 1))
                                         (list (make-point 2 0 -1) (make-point 2 1 -1))
                                         (list (make-point 3 0 2) (make-point 3 1 2))
                                         (list (make-point 4 0 0) (make-point 4 1 0))
                                         (list (make-point 5 0 1) (make-point 5 1 1)))))
         ;; a cubic with a corner at 1/4 (a triple knot), a double knot at
         ;; 1/2 and a single one at 3/4
         (curve (make-object 'b-spline-curve :geometry-kernel kernel :degree 3
                             :knot-vector '(0 0 0 0 1/4 1/4 1/4 1/2 1/2 3/4 1 1 1 1)
                             :control-points (list (make-point 0 0 0) (make-point 1 2 0)
                                                   (make-point 2 -1 1) (make-point 3 3 0)
                                                   (make-point 4 0 -1) (make-point 5 2 1)
                                                   (make-point 6 0 0) (make-point 7 2 0)
                                                   (make-point 8 -1 1) (make-point 9 0 0)))))
    (labels ((kernel-call (name &rest arguments)
               (apply (nf-symbol name) kernel arguments))
             (faces (surface &rest continuity)
               ;; the faces the kernel makes of SURFACE in a brep of its own
               (handler-case
                   (length (apply #'kernel-call '#:make-faces-from-surface
                                  (kernel-call '#:make-brep :tolerance 1d-5) surface continuity))
                 (error () :signaled)))
             (of-brep (surface &rest continuity)
               (handler-case
                   (the-object (apply #'make-object 'surf::brep-from-surface :geometry-kernel kernel
                                      :surface surface :sew-and-orient-brep? nil continuity)
                               faces number-of-elements)
                 (error () :signaled)))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want)))
             (refused (continuity-type)
               (handler-case
                   (list :answered (length (kernel-call '#:curve-subdivide-at-discontinuities
                                                        :curve curve :continuity-type continuity-type
                                                        :continuity-angle 0)))
                 (error () :ok))))
      (list :faces-split-at-creases
            (nf-offenders
             :creased-by-default (wanted (faces creased) 2)
             :creased-at-c0 (wanted (faces creased :continuity-type :c0) 2)
             :creased-at-discontinuous (wanted (faces creased :continuity-type :discontinuous) 1)
             :flat-at-c0 (wanted (faces flat :continuity-type :c0) 1)
             :double-knot-at-c0 (wanted (faces double-knot :continuity-type :c0) 1)
             :double-knot-at-cinfinity (wanted (faces double-knot :continuity-type :cinfinity) 2)
             :brep-from-creased-surface (wanted (of-brep creased) 2)
             :brep-from-flat-surface (wanted (of-brep flat) 1)
             ;; brep-from-surface's own input for the kind of continuity
             :brep-from-creased-surface-at-c0 (wanted (of-brep creased :continuity-type :c0) 2)
             :brep-from-creased-surface-unsplit
             (wanted (of-brep creased :continuity-type :discontinuous) 1)
             :brep-from-double-knot-at-cinfinity
             (wanted (of-brep double-knot :continuity-type :cinfinity) 2))
            :curve-split-by-continuity
            (nf-offenders
             :pieces (wanted (mapcar #'(lambda (continuity-type) (ki-pieces kernel curve continuity-type))
                                     '(:discontinuous :c0 :g1 :g1r :g1_g2 :c1 :c1_g2 :c1_c2 :cinfinity))
                             '(1 2 2 2 2 3 3 4 4))
             ;; the kernel's own names, of which subdivided-curve offers nine
             :by-name (wanted (mapcar #'(lambda (continuity-type)
                                          (handler-case
                                              (length (kernel-call '#:curve-subdivide-at-discontinuities
                                                                   :curve curve
                                                                   :continuity-type continuity-type
                                                                   :continuity-angle 0))
                                            (error () :signaled)))
                                      '(:c0 :c1 :c1-c2 :c1-c2-c3))
                              '(2 3 4 4))
             :no-such-place (nf-offenders :zero (refused 0) :ten (refused 10))
             :no-such-name (refused :smooth))))))

(defun ki-answer-checks (kernel)
  "Plist of :boolean-answers-read and :failed-stl-write-signaled."
  (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
         (near (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                            :center (make-point 1 1 1)))
         (far (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                           :center (make-point 20 30 40)))
         (file (namestring (glisp:temporary-file :extension "stl")))
         (binary-file (format nil "~a-binary" file))
         (nowhere (format nil "~a-no-such-directory/box.stl" file)))
    (labels ((kernel-call (name &rest arguments)
               (apply (nf-symbol name) kernel arguments))
             (answered (function &optional entry value)
               ;; what FUNCTION answers, or :signaled; with ENTRY, while the
               ;; kernel entry of that name answers VALUE for its first call
               (multiple-value-bind (counts signaled? answer)
                   (nf-calls function nil :instead (and entry (list entry value)))
                 (declare (ignore counts))
                 (if signaled? :signaled answer)))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want)))
             (valid? () (kernel-call '#:brep-assert-valid (the-object box %native-brep%)))
             (intersect? (other)
               (kernel-call '#:brep-intersect? (the-object box %native-brep%)
                            (the-object other %native-brep%)))
             (filled () (length (kernel-call '#:get-filled-regions box)))
             (written (file format)
               ;; :ok when the box was written to FILE without an error
               (let ((ended (answered #'(lambda ()
                                          (the-object box (write-stl-file file :format format))
                                          :returned)))
                     (size (and (probe-file file)
                                (with-open-file (in file :element-type '(unsigned-byte 8))
                                  (file-length in)))))
                 (if (and (eq ended :returned) size (plusp size))
                     :ok
                     (list :ended ended :bytes size)))))
      (unwind-protect
           (list :boolean-answers-read
                 (nf-offenders
                  :valid (wanted (answered #'valid?) t)
                  :valid-when-two (wanted (answered #'valid? '#:iwbrep-assert-valid 2) t)
                  :not-valid-when-zero (wanted (answered #'valid? '#:iwbrep-assert-valid 0) :signaled)
                  :intersecting (wanted (answered #'(lambda () (intersect? near))) t)
                  :apart (wanted (answered #'(lambda () (intersect? far))) nil)
                  :intersecting-when-two
                  (wanted (answered #'(lambda () (intersect? far)) '#:iwbrep-brep-intersect? 2) t)
                  :filled-regions (wanted (answered #'filled) 1)
                  :void-when-two (wanted (answered #'filled '#:iw-region-is-void 2) 0))
                 :failed-stl-write-signaled
                 (nf-offenders
                  :text-written (written file :ascii)
                  :binary-written (written binary-file :binary)
                  :bad-status
                  (wanted (answered #'(lambda ()
                                        (the-object box (write-stl-file file))
                                        :returned)
                                    '#:iwpolybrep-write-to-stl-file 1001)
                          :signaled)
                  :no-such-directory
                  (nf-offenders
                   :text (wanted (answered #'(lambda ()
                                               (the-object box (write-stl-file nowhere))
                                               :returned))
                                 :signaled)
                   :binary (wanted (answered #'(lambda ()
                                                 (the-object box (write-stl-file nowhere :format :binary))
                                                 :returned))
                                   :signaled))))
        (dolist (name (list file binary-file))
          (when (probe-file name) (delete-file name)))))))

(defun ki-extent-check ()
  "Plist of :extent-evaluated."
  (flet ((smlib-call (name &rest arguments)
           (apply (nf-symbol name) arguments)))
    (list :extent-evaluated
          (handler-case
              (let* ((extent (smlib-call '#:iw-make-extent3d
                                         (smlib-call '#:iw-make-point3d 0d0 0d0 0d0)
                                         (smlib-call '#:iw-make-point3d 2d0 4d0 8d0)))
                     (point (smlib-call '#:iw-extent3d-evaluate extent 0.25d0 0.5d0 0.75d0))
                     (got (unwind-protect (list (smlib-call '#:iwpoint3d-index point 0)
                                                (smlib-call '#:iwpoint3d-index point 1)
                                                (smlib-call '#:iwpoint3d-index point 2))
                            (smlib-call '#:delete-iwpoint3d point))))
                (if (every #'(lambda (has want) (< (abs (- has want)) 1d-12)) got '(0.5d0 2d0 6d0))
                    :ok
                    (list :got got :wanted '(0.5d0 2d0 6d0))))
            (error () :signaled)))))

(defun ki-native-file-checks (kernel)
  "Plist of :native-file-types."
  (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
         (curve (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                             :control-points (list (make-point 0 0 0) (make-point 1/3 2 0.1)
                                                   (make-point 3 2/7 -1) (make-point 4 0 pi))))
         (surface (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                               :control-points (list (list (make-point 0 0 0) (make-point 0 1/3 0))
                                                     (list (make-point 1 0 0.1) (make-point 1 1 pi)))))
         (text-file (namestring (glisp:temporary-file :extension "iwp")))
         (binary-file (format nil "~a-binary" text-file)))
    (labels ((kernel-call (name &rest arguments)
               (apply (nf-symbol name) kernel arguments))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want)))
             (octets (file)
               (with-open-file (in file :element-type '(unsigned-byte 8))
                 (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                   (read-sequence octets in)
                   octets)))
             (data (object)
               (multiple-value-list (the-object object b-spline-data)))
             (alike (got want exact?)
               (cond ((and (numberp got) (numberp want))
                      (if exact? (= got want) (< (abs (- got want)) 1d-12)))
                     ((and (consp got) (consp want))
                      (and (alike (car got) (car want) exact?) (alike (cdr got) (cdr want) exact?)))
                     ((and (vectorp got) (vectorp want))
                      (and (= (length got) (length want))
                           (every #'(lambda (has is) (alike has is exact?)) got want)))
                     (t (equal got want))))
             (same (got want exact?)
               (if (alike got want exact?) :ok (list :got got :wanted want)))
             (read-back (file type exact?)
               ;; :ok when FILE read as TYPE holds what was written
               (handler-case
                   (let* ((read (kernel-call '#:read-native-file file :quiet? t :file-type type))
                          (counts (list (length (getf read :curves)) (length (getf read :surfaces))
                                        (length (getf read :breps)))))
                     (if (not (equal counts '(1 1 1)))
                         (list :curves-surfaces-breps counts)
                         (nf-offenders
                          :curve (same (data (make-object 'surf::curve :geometry-kernel kernel
                                                          :native-curve-iw (first (getf read :curves))))
                                       (data curve) exact?)
                          :surface (same (data (make-object 'surf::surface :geometry-kernel kernel
                                                            :native-surface-iw
                                                            (first (getf read :surfaces))))
                                         (data surface) exact?)
                          :brep (let ((brep (make-object 'surf::brep :geometry-kernel kernel
                                                         :%native-brep% (first (getf read :breps)))))
                                  (nf-offenders
                                   :faces (wanted (the-object brep faces number-of-elements) 6)
                                   :volume (same (the-object brep volume) (the-object box volume)
                                                 nil))))))
                 (error () :signaled)))
             (refused (file type)
               (handler-case
                   (progn (kernel-call '#:read-native-file file :quiet? t :file-type type)
                          :answered)
                 (error () :ok)))
             (rewritten (file type)
               ;; :ok when the box alone, written to FILE that holds
               ;; something already, is all that FILE then holds
               (let ((fresh (format nil "~a-fresh" file)))
                 (unwind-protect
                      (handler-case
                          (progn
                            (dolist (name (list file fresh))
                              (kernel-call '#:write-native-file name :breps (list box)
                                           :quiet? t :file-type type))
                            (let ((read (kernel-call '#:read-native-file file :quiet? t
                                                     :file-type type)))
                              (wanted (list (length (octets file))
                                            (length (getf read :curves)) (length (getf read :surfaces))
                                            (length (getf read :breps)))
                                      (list (length (octets fresh)) 0 0 1))))
                        (error () :signaled))
                   (when (probe-file fresh) (delete-file fresh))))))
      (unwind-protect
           (list :native-file-types
                 (handler-case
                     (progn
                       (dolist (file-and-type (list (list text-file :ascii) (list binary-file :binary)))
                         (kernel-call '#:write-native-file (first file-and-type)
                                      :curves (list curve) :surfaces (list surface) :breps (list box)
                                      :quiet? t :file-type (second file-and-type)))
                       (let ((text (octets text-file)) (binary (octets binary-file))
                             (binary? (nf-symbol '#:native-file-binary-p)))
                         (nf-offenders
                          :text-is-text (wanted (map 'string #'code-char (subseq text 0 2)) "//")
                          :binary-is-not-the-text (if (equalp text binary) :the-same-bytes :ok)
                          :begins-as-its-type
                          (if (and binary? (fboundp binary?))
                              (wanted (list (funcall binary? text-file) (funcall binary? binary-file))
                                      '(nil t))
                              :no-such-function)
                          :text-read (read-back text-file :ascii nil)
                          :binary-read (read-back binary-file :binary t)
                          :binary-read-as-text (refused binary-file :ascii)
                          :text-read-as-binary (refused text-file :binary)
                          ;; the box alone written over each file: its
                          ;; length is that of the same written to a
                          ;; file that was not there, and a read gives
                          ;; the box and nothing else
                          :second-write-replaces
                          (nf-offenders
                           :text (rewritten text-file :ascii)
                           :binary (rewritten binary-file :binary)))))
                   (error () :signaled)))
        (dolist (name (list text-file binary-file))
          (when (probe-file name) (delete-file name)))))))

(defun ki-native-io-checks (kernel)
  "Plist of :native-format-copied, :native-reader-file-type, :brep-file-types,
:non-part-files-refused and :full-device-signaled."
  (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
         (curve (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                             :control-points (list (make-point 0 0 0) (make-point 1/3 2 0.1)
                                                   (make-point 3 2/7 -1) (make-point 4 0 pi))))
         (surface (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                               :control-points (list (list (make-point 0 0 0) (make-point 0 1/3 0))
                                                     (list (make-point 1 0 0.1) (make-point 1 1 pi)))))
         (base (namestring (glisp:temporary-file :extension "iwp")))
         (folder (namestring (make-pathname :name nil :type nil :version nil :defaults base)))
         (trailer (map '(vector (unsigned-byte 8)) #'char-code (format nil "// Finalized Output~%")))
         (files nil))
    (labels ((kernel-call (name &rest arguments)
               (apply (nf-symbol name) kernel arguments))
             (file (suffix)
               (let ((name (format nil "~a-~a" base suffix))) (push name files) name))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want)))
             (octets (file)
               (with-open-file (in file :element-type '(unsigned-byte 8))
                 (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                   (read-sequence octets in)
                   octets)))
             (same-bytes (got want)
               (if (equalp got want)
                   :ok
                   (list :bytes (length got) :wanted (length want) :first-difference (mismatch got want))))
             (signaled (function)
               (handler-case (progn (funcall function) :answered)
                 (error () :ok)))
             (counts (function)
               ;; the curves, surfaces and breps of the reader FUNCTION makes, or :signaled
               (handler-case (let ((reader (funcall function)))
                               (list (the-object reader curves number-of-elements)
                                     (the-object reader surfaces number-of-elements)
                                     (the-object reader breps number-of-elements)))
                 (error () :signaled)))
             (reader (&rest inputs)
               #'(lambda () (apply #'make-object 'native-reader :geometry-kernel kernel inputs)))
             (read-counts (file type)
               (handler-case
                   (let ((read (kernel-call '#:read-native-file file :quiet? t :file-type type)))
                     (list (length (getf read :curves)) (length (getf read :surfaces))
                           (length (getf read :breps))))
                 (error () :signaled)))
             (kernel-file (type)
               ;; the curve, the surface and the box in a part file of TYPE,
               ;; written by the kernel
               (let ((name (file (format nil "kernel-~(~a~)" type))))
                 (kernel-call '#:write-native-file name :curves (list curve) :surfaces (list surface)
                              :breps (list box) :quiet? t :file-type type)
                 name))
             (by-format (stream-or-file type)
               (with-format (native stream-or-file :file-type type)
                 (write-the-object curve cad-output)
                 (write-the-object surface cad-output)
                 (write-the-object box cad-output)))
             (copied (type)
               ;; :ok when the native format's file and string hold the
               ;; kernel's bytes, a text file followed by its trailer, and
               ;; read back as the three objects
               (handler-case
                   (let* ((want (let ((written (octets (kernel-file type))))
                                  (if (eq type :ascii)
                                      (concatenate '(vector (unsigned-byte 8)) written trailer)
                                      written)))
                          (format-file (file (format nil "format-~(~a~)" type)))
                          (string (with-output-to-string (out) (by-format out type))))
                     (by-format format-file type)
                     (nf-offenders
                      :file (same-bytes (octets format-file) want)
                      :string (same-bytes (map '(vector (unsigned-byte 8)) #'char-code string) want)
                      :file-read (wanted (counts (reader :file-name format-file :file-type type)) '(1 1 1))
                      :string-read (wanted (counts (reader :smlib-string string :file-type type)) '(1 1 1))))
                 (error (condition) (list :signaled (princ-to-string condition)))))
             (brep-file (type)
               ;; a brep file of TYPE of the kernel's own, holding the box,
               ;; written by its C++ entry (as nf-kernel-brep-file does);
               ;; nil where that cannot be done
               (let ((name (file (format nil "brep-~(~a~)" type))))
                 (ignore-errors
                   (and (eql (nf-c-call "_ZNK6SmBrep11WriteToFileEPKc10SmFileTypeiid"
                                        :pointer (the-object box %native-brep%) :string name
                                        :int (if (eq type :binary) 1 0) :int 1 :int 0 :double 0d0
                                        :unsigned-long)
                             (symbol-value (nf-symbol '#:iw-ok)))
                        (probe-file name)
                        name))))
             (brep-faces (file &rest inputs)
               (the-object (apply #'make-object 'surf::brep-reader :geometry-kernel kernel
                                  :file-name file inputs)
                           faces number-of-elements))
             (faces (file &rest inputs)
               (handler-case (apply #'brep-faces file inputs)
                 (error () :signaled)))
             (refused (function phrase)
               ;; :ok when FUNCTION ends in the error check-native-file-type
               ;; signals, whose message has PHRASE in it: the smlib system's
               ;; own refusal, before the kernel is asked, and not a fault in
               ;; the kernel that the Lisp turned into an error
               (handler-case (list :answered (funcall function))
                 (error (condition)
                   (let ((text (princ-to-string condition)))
                     (if (search phrase text) :ok (list :signaled text)))))))
      (unwind-protect
           (let ((text (kernel-file :ascii))
                 (binary (kernel-file :binary))
                 (empty (file "empty"))
                 (other (file "other"))
                 (nothing-text (file "nothing-ascii"))
                 (nothing-binary (file "nothing-binary"))
                 (brep-text (brep-file :ascii))
                 (brep-binary (brep-file :binary)))
             (with-open-file (out empty :direction :output :if-exists :supersede))
             (with-open-file (out other :direction :output :if-exists :supersede)
               (format out "A text file~%of two lines.~%"))
             (kernel-call '#:write-native-file nothing-text :quiet? t :file-type :ascii)
             (kernel-call '#:write-native-file nothing-binary :quiet? t :file-type :binary)
             (list :native-format-copied
                   (nf-offenders :text (copied :ascii) :binary (copied :binary))
                   :native-reader-file-type
                   (nf-offenders
                    :text-by-default (wanted (counts (reader :file-name text)) '(1 1 1))
                    :binary-as-binary (wanted (counts (reader :file-name binary :file-type :binary)) '(1 1 1))
                    :binary-by-default (wanted (counts (reader :file-name binary)) :signaled)
                    :text-as-binary (wanted (counts (reader :file-name text :file-type :binary)) :signaled))
                   :brep-file-types
                   (if (not (and brep-text brep-binary))
                       :ok
                       (nf-offenders
                        :text-by-default (wanted (faces brep-text) 6)
                        :text-as-text (wanted (faces brep-text :file-type :ascii) 6)
                        :binary-as-binary (wanted (faces brep-binary :file-type :binary) 6)
                        :binary-by-default (wanted (faces brep-binary) :signaled)
                        :text-as-binary (wanted (faces brep-text :file-type :binary) :signaled)
                        :part-file-as-binary (wanted (faces binary :file-type :binary) :signaled)))
                   :non-part-files-refused
                   (nf-offenders
                    ;; the two brep-reader cases first, judged on the
                    ;; refusal's own words.  The kernel's reader of usd-brep
                    ;; v1.0.1 answered a brep of nothing for a directory and
                    ;; faulted on an empty file, which the Lisp turned into an
                    ;; error and after which the kernel was not to be trusted,
                    ;; so until 2026-12-09 these two passed by the order they
                    ;; ran in; v1.0.2 answers no brep for both.
                    :brep-reader-directory (refused #'(lambda () (brep-faces folder)) "is a directory")
                    :brep-reader-empty (refused #'(lambda () (brep-faces empty)) "is empty")
                    :empty (wanted (read-counts empty :ascii) :signaled)
                    :other-text (wanted (read-counts other :ascii) :signaled)
                    :directory (wanted (read-counts folder :ascii) :signaled)
                    :directory-as-binary (wanted (read-counts folder :binary) :signaled)
                    :nothing-written-text (wanted (read-counts nothing-text :ascii) '(0 0 0))
                    :nothing-written-binary (wanted (read-counts nothing-binary :binary) '(0 0 0))
                    :nothing-written-by-reader
                    (wanted (counts (reader :file-name nothing-text)) '(0 0 0)))
                   :full-device-signaled
                   (if (not (probe-file "/dev/full"))
                       :ok
                       (nf-offenders
                        :text (signaled #'(lambda ()
                                            (kernel-call '#:write-native-file "/dev/full" :breps (list box)
                                                         :quiet? t :file-type :ascii)))
                        :binary (signaled #'(lambda ()
                                              (kernel-call '#:write-native-file "/dev/full" :breps (list box)
                                                           :quiet? t :file-type :binary)))))))
        (dolist (name files)
          (when (probe-file name) (delete-file name)))))))

(defun ki-restored-entry-checks (kernel)
  "Plist of :point-in-brep, :breps-merged, :planar-face-made and
:missing-entries-named."
  (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
         (near (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                            :center (make-point 1 1 1)))
         (third (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                             :center (make-point -1 1 -1)))
         (apart (make-object 'box-solid :geometry-kernel kernel :width 1 :length 1 :height 1
                             :center (make-point 10 0 0)))
         (cube (make-object 'box-solid :geometry-kernel kernel :width 1 :length 1 :height 1))
         (hollow (make-object 'subtracted-solid :geometry-kernel kernel :brep box :other-brep cube))
         (sheet (the-object (make-object 'planar-surface :geometry-kernel kernel
                                         :p00 (make-point 0 0 0) :p01 (make-point 0 1 0)
                                         :p10 (make-point 1 0 0) :p11 (make-point 1 1 0))
                            brep))
         (corners (list (make-point 0 0 0) (make-point 2 0 0) (make-point 2 1 0) (make-point 0 1 0))))
    (labels ((answered (function &optional entry value)
               ;; what FUNCTION answers, or :signaled; with ENTRY, while the
               ;; kernel entry of that name answers VALUE for its first call
               (multiple-value-bind (counts signaled? answer)
                   (nf-calls function nil :instead (and entry (list entry value)))
                 (declare (ignore counts))
                 (if signaled? :signaled answer)))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want)))
             (about (got want)
               ;; GOT is a list of numbers, each within 1e-6 of its place in WANT
               (if (and (listp got) (= (length got) (length want))
                        (every #'(lambda (has is) (and (realp has) (< (abs (- has is)) 1d-6)))
                               got want))
                   :ok
                   (list :got got :wanted want)))
             (in (brep &rest points)
               ;; for each of POINTS, lists of three coordinates: is it in BREP
               (mapcar #'(lambda (point)
                           (handler-case
                               (and (the-object brep (in? (make-point (first point) (second point)
                                                                      (third point))))
                                    t)
                             (error () :signaled)))
                       points))
             (merged (&rest breps)
               ;; the faces and the volume of a merged-brep of BREPS
               (handler-case
                   (let ((merged (make-object 'surf::merged-brep :geometry-kernel kernel :breps breps)))
                     (list (the-object merged faces number-of-elements) (the-object merged volume)))
                 (error () :signaled)))
             (segment (from to)
               (make-object 'linear-curve :geometry-kernel kernel :start from :end to))
             (planar (island)
               ;; the faces and the area of a planar trimmed-surface-2 of ISLAND
               (handler-case
                   (let ((brep (the-object (make-object 'surf::trimmed-surface-2 :geometry-kernel kernel
                                                        :planar? t :island island)
                                           brep)))
                     (list (the-object brep faces number-of-elements) (the-object brep area)))
                 (error () :signaled)))
             (error-naming (name function)
               ;; :ok when FUNCTION signals an error whose text has NAME in it
               (let ((text (handler-case (progn (funcall function) nil)
                             (error (condition) (princ-to-string condition)))))
                 (cond ((null text) :answered)
                       ((search name text) :ok)
                       (t (list :error-text text))))))
      (list :point-in-brep
            (nf-offenders
             ;; the box is 2 by 3 by 4 about the origin
             :inside-and-outside
             (wanted (in box '(0 0 0) '(0.999 0 0) '(50 0 0) '(1.001 0 0)) '(t t nil nil))
             :on-face-edge-vertex (wanted (in box '(1 0 0) '(1 1.5 0) '(1 1.5 2)) '(t t t))
             ;; its middle cut out: the cavity, the wall, the cavity's face
             :hollow (wanted (in hollow '(0 0 0) '(0.8 0 0) '(0.5 0 0) '(50 0 0)) '(nil t t nil))
             ;; a face alone has no inside: on it, above it, beside it
             :sheet (wanted (in sheet '(0.5 0.5 0) '(0.5 0.5 1) '(5 5 0)) '(t nil nil))
             :kernel-could-not-say
             (wanted (answered #'(lambda () (the-object box (in? (make-point 0 0 0))))
                               '#:iw-brep-point-classify -1)
                     :signaled))
            :breps-merged
            (nf-offenders
             :two-apart (about (merged box apart) '(12 25))
             :three-that-overlap (about (merged box near third) '(18 72))
             :one (about (merged box) '(6 24))
             :parts-unchanged (wanted (mapcar #'(lambda (brep) (the-object brep faces number-of-elements))
                                              (list box near third apart))
                                      '(6 6 6 6))
             :bad-status (wanted (answered #'(lambda () (merged box apart)) '#:iwbrep-merge-brep 1001)
                                 :signaled))
            :planar-face-made
            (nf-offenders
             :four-lines (about (planar (mapcar #'segment corners (append (rest corners)
                                                                          (list (first corners)))))
                                '(1 2))
             :closed-polyline
             (about (planar (make-object 'b-spline-curve :geometry-kernel kernel :degree 1
                                         :control-points (append corners (list (first corners)))))
                    '(1 2))
             :circle (about (planar (make-object 'arc-curve :geometry-kernel kernel :radius 1
                                                 :start-angle 0 :end-angle 2pi))
                            (list 1 pi))
             :not-in-a-plane
             (wanted (planar (list (segment (make-point 0 0 0) (make-point 2 0 0))
                                   (segment (make-point 2 0 0) (make-point 2 1 1))
                                   (segment (make-point 2 1 1) (make-point 0 1 0))
                                   (segment (make-point 0 1 0) (make-point 0 0 0))))
                     :signaled)
             :open (wanted (planar (mapcar #'segment (butlast corners) (rest corners))) :signaled))
            :missing-entries-named
            (nf-offenders
             :triangles-by-way-of-a-file
             (error-naming "writeTriangles"
                           #'(lambda () (the-object box (tessellation :in-memory? nil))))
             :fit-points
             (error-naming "fit_cloud" #'(lambda () (funcall (nf-symbol '#:fit-points)))))))))

(define-object smlib-kernel-interface-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((and (wk-kernel)
                (let ((delete (nf-symbol '#:delete-merge-breps-array))) (and delete (fboundp delete))))
           (append (list :enum-numbers (ki-enum-numbers)
                         :other-numbers (ki-other-numbers))
                   (ki-continuity-checks (the kernel))
                   (ki-answer-checks (the kernel))
                   (ki-extent-check)
                   (ki-native-file-checks (the kernel))
                   (ki-native-io-checks (the kernel))
                   (ki-restored-entry-checks (the kernel))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *ki-cases* append (list key answer))))))))

(register-test-definition 'smlib-kernel-interface-test)
