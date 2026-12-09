;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

(defmacro nf-set-definitions (&rest pairs)
  "SETF of function definitions, for a test that swaps a function of the
smlib system for a counting or failing one and puts it back: the same PAIRS
as SETF takes.  A delivered image locks Gendl's packages (Allegro's
package-definition-lock on each of gdl:*packages-to-lock*), where a plain
SETF of a kernel function's fdefinition is refused as a redefinition of
locked code.  The lock is lifted for the SETF alone, as
regression/threads/source/kb-thread-safety-harness.lisp lifts it for its
own swap; where there is no such lock this is SETF."
  #+allegro `(excl:without-package-locks (setf ,@pairs))
  #-allegro `(setf ,@pairs))

;;
;; The native memory of a solid is given back once the solid is garbage.
;;
;; Until 2026-12-03 it never was on SBCL and CCL: the finalizer the smlib
;; system registered for each native pointer held that pointer, so the
;; pointer was never collected and its finalizer never ran.  A thousand
;; box-solids cost 60 MB of resident memory that no garbage collection
;; returned, the Lisp heap staying flat.
;;
;; What is tested, on the Lisps where the frees are noted by finalizers
;; and worked off by smlib::free-pending-natives (SBCL and CCL):
;;
;;   :natives-freed   solids are built and dropped, the garbage collector
;;                    is run, and the kernel's count of native frees done
;;                    goes up by at least half the number of solids
;;                    dropped.  Half, not all: a conservative collector
;;                    may keep a few alive from the stack, and the count
;;                    is taken as soon as that many are in.
;;   :kept-solid      a solid held throughout, and a boolean of it, give
;;                    the same volume after all that as before: nothing
;;                    still in use was freed.
;;
;;   :stacks-counted-once  one stacks registered for two owners through
;;                    two pointer objects to its address is counted as one
;;                    stacks with two owners.  SBCL makes a fresh pointer
;;                    object for each foreign call's result, and until
;;                    2026-12-05 the owners were counted by pointer object:
;;                    each owner then had a count of its own.
;;   :stacks-freed-once    and it is freed once, when the second owner
;;                    lets go, not once for each.
;;   :failed-free-others-run  of three frees noted, the second signaling
;;                    an error, the first and the third are done and
;;                    counted, and nothing is left noted.  Until 2026-12-05
;;                    the error left the third undone and none counted.
;;   :failed-free-reported    the failure is counted and reported with a
;;                    warning, not passed over in silence.
;;
;;   :subdivide-array-deleted, :loft-array-deleted  a native array made to
;;                    carry curves to one kernel call, or to hold its
;;                    results until they are read, is deleted before the
;;                    call's caller has its answer: the smlib system's
;;                    new-tarray... functions are called as often as its
;;                    delete-tarray... functions while a curve is divided at
;;                    its corners and while a surface is lofted.  Until
;;                    2026-12-05 neither array was ever deleted, and the loft
;;                    made a second one, of rail parameters it then ignored.
;;   :subdivide-array-deleted-on-error, :loft-array-deleted-on-error,
;;   :planar-face-array-deleted-on-error  the same when the call signals
;;                    an error: the reading of the pieces, the loft's kernel
;;                    call and the planar face's are each made to signal one.
;;   :brep-parts-arrays-deleted  the same count over the seven functions
;;                    that read a brep's faces, edges, vertices, regions and
;;                    shells, a region's shells and an edge's faces, each of
;;                    which left its array behind at every call until
;;                    2026-12-05; -on-error, the same with the reading of the
;;                    faces made to signal.
;;   :one-call-arrays-deleted  and over four more operations that make an
;;                    array for one kernel call: a linear sweep, the copy of
;;                    a face to a brep of its own, an approximated curve and
;;                    a composite curve.  :ok, or the operations that left
;;                    arrays behind, each with its counts.
;;
;; The cases of nf-review-checks count the same way, by the calls of the
;; smlib system's own foreign functions, over operations that until
;; 2026-12-05 (second round) left a native behind at every call:
;;
;;   :uv-domains-deleted  the extent the kernel library allocates to answer a
;;                    surface's natural parameter domain is deleted as often
;;                    as it is asked for, while an area is computed, a curve
;;                    projected and dropped, a surface cut by a plane, its
;;                    silhouettes made and a face trimmed; -on-error, the
;;                    same when the plane section's kernel call signals.
;;   :intersect-test-natives-deleted  asking whether two breps intersect
;;                    deletes the curves the kernel found and both arrays.
;;   :curve-arrays-deleted, -on-error  the arrays that only carry curves out
;;                    of a kernel call are deleted before the caller has its
;;                    answer, and when the call signals an error.
;;   :iso-curve-arrays-deleted-as-made  trimming curves to a face deletes its
;;                    two arrays of curves by the function for such arrays.
;;   :fillet-array-deleted, -on-error  the array of edge indices a fillet is
;;                    handed is deleted, the filleted box has the volume it
;;                    always had, and a fillet that cannot be made signals.
;;   :brep-solve-natives-deleted  the nearest point of one brep to another is
;;                    what it was, and the two copies of the breps and every
;;                    copy of a solution made to find it are deleted.
;;   :offset-copy-deleted  an offset solid has the volume it always had, and
;;                    the copy the kernel worked from is deleted.
;;   :merge-container-copies-nothing  a merge container is made without a
;;                    copy of a brep on the Lisp side; the kernel entry makes
;;                    its own.
;;   :manifold-copies-deleted  a merge made manifold deletes the brep its
;;                    manifold copy replaces, and a copy that could not be
;;                    made manifold (the kernel call is made to say so) is
;;                    deleted.
;;   :separate-array-deleted  the array the separate operation answers its
;;                    breps in is deleted once they are read.
;;   :offset-curve-point-deleted  the plane normal an offset curve is handed.
;;   :nonrational-stacks-owned  the stacks holding a non-rational
;;                    approximation's data is given the curve as its owner.
;;   :answered-curves-freed, :offset-results-freed,
;;   :bounding-box-extents-freed  what a call answers to its caller, or makes
;;                    and leaves to a finalizer, is freed once it is garbage:
;;                    the call is made twenty times, the answers dropped, and
;;                    the garbage collector run until the frees for half of
;;                    what was made are in.
;;   :kept-natives-usable  curves and a solid held throughout all that give
;;                    the same points and the same bounding box after as
;;                    before: nothing still in use was freed.
;;
;; The cases of nf-ownership-checks are of natives that were answered to a
;; caller, or left to an owner, that could not keep them alive or give them
;; back (2026-12-05, third round):
;;
;;   :intersection-points-copied  the points at which two breps touch are
;;                    answered as 3D points, and the native array they were
;;                    read from is deleted before the caller has them.  Until
;;                    then they were pointers into that array, which a
;;                    finalizer deleted while they were still held: read
;;                    after a garbage collection, they gave whatever the
;;                    freed memory had been used for since.  The points of a
;;                    brep-intersect object are at those places.
;;   :new-curve-stacks-owned  the NLib stacks that holds the data of a curve
;;                    made by reparameterizing another, or by removing its
;;                    knots, is given that curve as its owner, so that it is
;;                    freed when the curve is garbage: of the stacks the
;;                    smlib system makes meanwhile, each is given an owner or
;;                    freed before the caller has its answer, twenty such
;;                    curves dropped have their stacks freed, and one held
;;                    meanwhile gives the same point after as before.
;;   :input-stacks-released  a stacks made only for what a kernel routine is
;;                    handed is released: the one an extended curve makes for
;;                    the curve it extends, which the routine does not use,
;;                    and the one the parameters along a loft's spine were
;;                    put in.  An extended curve and a spine loft held
;;                    through garbage collections give the same points after.
;;   :c11-surface-stacks-owned  the stacks of a C11 bicubic surface fitted to
;;                    points is given the surface as its owner: none is left
;;                    without one, the stacks of twenty such surfaces dropped
;;                    are freed, and one held meanwhile gives the same points.
;;   :subsurface-stacks-owned  the stacks of an approximated subsurface are
;;                    given the new surface as their owner, not the surface
;;                    it is cut from, which until then gained five for every
;;                    subsurface and kept them for as long as it lived.
;;   :poly-breps-freed  the poly breps of a solid, twenty made and dropped, are
;;                    given back once they are garbage, and one held meanwhile
;;                    gives the same mesh after as before.  Until then none
;;                    ever was.  That takes an entry of the kernel library
;;                    that one built before 2026-12-05 does not have: with
;;                    such a library (smlib::delete-iwpolybrep-present? answers
;;                    nil) the case stands aside, :ok unasked.
;;
;; What these cases hold is asked for its points through the NLib data the
;; stacks holds, not through an object that may have copied it.
;;
;; The cases of nf-leftover-checks are of what the rounds before left
;; (2026-12-05, fourth round):
;;
;;   :reduced-curve-beziers  a quartic curve that is a cubic with its degree
;;                    raised is answered as one cubic Bezier with the cubic's
;;                    four control points: the degree reduction succeeds, and
;;                    the stacks of the reduced curve, which that curve owns,
;;                    is left to it.  Of the stacks made meanwhile each is
;;                    given an owner or freed, and those of twenty reduced
;;                    curves dropped are freed.  Until then the Beziers of
;;                    every such curve signaled an undefined function,
;;                    clean-stacks, where the reduced curve's stacks was to be
;;                    released.
;;   :mesh-arrays-deleted  the six native arrays a poly brep's mesh is read
;;                    through are deleted before the caller has the mesh, and
;;                    when the reading of the first of them signals an error.
;;                    Until then such an error left all six behind.
;;   :failed-merge-released  a boolean of a list of breps (merge-breps, which
;;                    boolean-tree is made with) that fails gives back the
;;                    native array its copies of the breps went to the kernel
;;                    in: when the kernel refuses the operation (it is handed
;;                    the number of no operation), when its boolean fails (the
;;                    union of a box and one a billionth of a unit thin, which
;;                    this kernel cannot make; were it to make it, the array
;;                    is to be deleted all the same), and when an object in
;;                    the list is no brep, where the copies already made are
;;                    deleted with it.  A list of no breps signals an error
;;                    before anything is made.  Until then the array was left
;;                    at each failure, the copies made before an object that
;;                    was no brep were left, and the empty list went to the
;;                    kernel, which read before the start of the empty array.
;;                    A union and an intersection asked for after all that are
;;                    what they always were.  What the kernel library itself
;;                    then deletes cannot be counted from here.
;;   :poly-brep-quiet  making a poly brep writes nothing on the C standard
;;                    output, and answers the count of its lamina edges as a
;;                    second value: none, for a box.  Until then the kernel
;;                    library printed that count and whether faces had failed
;;                    at every conversion ("0 Lamina Edges, 0 Failed Faces.")
;;                    and handed neither back.  What is written is caught by
;;                    pointing file descriptor 1 at a file for the length of
;;                    the call (nf-c-output).  With a kernel library built
;;                    before then, which still prints and answers no count
;;                    (the second value is nil), the case stands aside, :ok
;;                    unasked, as it does where the output cannot be caught.
;;                    An smlib system from before the count was answered is
;;                    judged by the output alone.
;;
;; The cases of nf-fifth-round-checks are of what the fourth round listed
;; and left (2026-12-05, fifth round):
;;
;;   :kernel-booleans-read  an answer the kernel writes as an SmBoolean, an
;;                    int, to a variable it is handed is read as that int.
;;                    The variable was made and read as a long, twice as
;;                    wide, and the half the kernel never wrote decided the
;;                    answer.  Asked for: whether the tolerances of a box
;;                    were updated when they were validated (0 or 1, and the
;;                    tolerances-updated? of a validated-solid, which
;;                    signaled an error at any other number); whether a
;;                    curve is on a plane, for one that is and one that is
;;                    not (until then every curve was answered to be on
;;                    every plane: the number was asked whether it was a
;;                    null pointer); and whether a point was dropped on a
;;                    curve (a failed drop was answered as a success at
;;                    parameter 0.0 wherever the unwritten half was not
;;                    zero).  Each answer is held against the int that the
;;                    kernel entry left in the variable (nf-int-written),
;;                    and before each the stack such variables are made on
;;                    is filled with ones (nf-dirty-foreign-stack), so that
;;                    what the kernel does not write is not zero by luck.
;;   :failed-boolean-released  the boolean of a solid with others
;;                    (closed-boolean-operation, which united-solid,
;;                    subtracted-solid and intersected-solid are made with)
;;                    and the separating one (closed-boolean-separate-operation)
;;                    make a copy of each brep for the kernel, and when an
;;                    operation fails the kernel has deleted none of them.
;;                    The copies made and the breps deleted are counted: when
;;                    the kernel refuses the operation (a slice by a solid,
;;                    which it has only for a sheet; were it to make one,
;;                    nothing is asked), when its entry is made to answer
;;                    that the first operation failed, or the second (the
;;                    first having deleted one copy itself), when the
;;                    separating entry is, when a later object is no brep
;;                    (nothing is copied before that is known), and with no
;;                    brep to combine the first with (an error before
;;                    anything is made).  Until then every copy the kernel
;;                    had not deleted was left.  A union, a difference and an
;;                    intersection asked for after all that are what they
;;                    always were.
;;   :reduced-curve-stacks  reduce-curve-degree makes one stacks, for the
;;                    curve it answers, which that curve then owns and
;;                    which is freed when no curve is answered.  Until
;;                    then it also handed the kernel entry the stacks of
;;                    the curve it was given.  For a curve that owns none
;;                    (one the kernel made of a brep's edge) it made one
;;                    more, which nothing ever freed.  For a curve that
;;                    owns more than one (a fitted curve of degree 4) it
;;                    handed the entry a list where a pointer is wanted:
;;                    an error of type, signaled after the new curve's
;;                    stacks was made and before anything owned it.  The
;;                    stacks made and left are counted for both curves
;;                    (nf-stacks-counts), and the Beziers of the fitted
;;                    curve, which are found through a reduction, are
;;                    asked for.
;;   :native-read-quiet  reading a file of the kernel's own format with
;;                    :quiet? t writes nothing on the C standard output.
;;                    Until then the kernel library printed the file's
;;                    name at every read ("Input file is: ..."), which no
;;                    caller could stop.  A box is written, read back
;;                    while what is written to file descriptor 1 is caught
;;                    (nf-c-output), and must come back as one brep.
;;                    Where the output cannot be caught the case answers
;;                    :ok on the brep alone.  Nothing tells a kernel
;;                    library built before then from one built since but
;;                    the line itself, so with such a library the case
;;                    answers what was printed and the test fails: the
;;                    library is to be built again.
;;
;; The case of nf-sixth-round-checks is of what the fifth round listed and
;; left (2026-12-05, sixth round):
;;
;;   :failed-native-read-released  a read of a file of the kernel's own
;;                    format that fails leaves nothing allocated.  The
;;                    kernel fills the caller's four arrays as it reads and
;;                    returns at the first error, so after a bad status
;;                    they hold what was read before it: curves, surfaces
;;                    and breps that are the caller's to delete, among
;;                    places still null.  A file of two curves, two surfaces
;;                    and three boxes is written, and read from copies cut off
;;                    at a fiftieth, a fifth, a half and nine tenths of
;;                    its length, and from a name no file has; what the
;;                    kernel entry left in the arrays is looked at as it
;;                    returns, and the deletes are counted.  Each read is
;;                    to signal, delete each array once and delete every
;;                    curve, surface and brep that was left, and the cut
;;                    files between them are to have left some of each
;;                    (so that the case asks something).  Until then the
;;                    error was signaled with the arrays and all in them
;;                    left.  A good read with a brep that cannot be sewn
;;                    (the sewing entry is made to answer a bad status) is
;;                    to signal and delete the arrays, which were left
;;                    until then; and the whole file read after all that
;;                    is one curve, one surface and three breps.
;;
;; The cases of nf-seventh-round-checks are of what the sixth round listed
;; and left (2026-12-06, seventh round):
;;
;;   :failed-native-write-released  a write of a file of the kernel's own
;;                    format that fails leaves nothing allocated.  The four
;;                    arrays that carry the curves, surfaces and breps to
;;                    the kernel are made for the one call.  A curve, a
;;                    surface and a box are written to a file in a
;;                    directory that is not there, to a good file with the
;;                    kernel entry made to answer a bad status, and with a
;;                    file type there is not: each is to signal with every
;;                    array that was made deleted, and the error for a bad
;;                    status is to say the status and the file.  Until then
;;                    the arrays were left at each.  A good write deletes
;;                    them as before, and what it wrote reads back.
;;   :brep-file-read-released  a brep read from a brep file of the kernel's
;;                    own format is given back once the object it was read
;;                    for is garbage, and a read that fails is an error.
;;                    The kernel writes a box to a file (the smlib system
;;                    has no entry for that, so the kernel's own
;;                    SmBrep::WriteToFile is called by the name GCC gives
;;                    it; where that cannot be done these are not asked).
;;                    A brep-reader of the file has the box's six faces;
;;                    of twenty that are made and dropped, the breps of at
;;                    least ten are deleted once the garbage collector has
;;                    run; and a brep-reader of a file that is not there,
;;                    of the file cut in half and of a part file is an
;;                    error that names the file.  Until then the brep was
;;                    deleted on Allegro CL and LispWorks only, and each
;;                    of the three reads answered a brep of no faces.  The
;;                    three errors need a kernel library built from this
;;                    round's wrapper or later, which looks at the
;;                    kernel's status.
;;
;; The cases of nf-eighth-round-checks are of what the seventh round listed
;; and left (2026-12-06, eighth round):
;;
;;   :merged-brep-released  a merged-brep gives back the brep it makes.  It
;;                    starts from a copy of its first brep, merges the
;;                    others into the copy and sews it.  A merged-brep of a
;;                    box 2 by 3 by 4 and a unit cube apart from it has
;;                    twelve faces and a volume of 25.  Of twenty made and
;;                    dropped, the copies of at least ten are deleted once
;;                    the garbage collector has run: sewn, not sewn, and
;;                    with the kernel's merge made to answer a bad status
;;                    (an error, the copy dropped).  Twenty copies asked of
;;                    brep-copy itself and dropped go the same way.  Until
;;                    then nothing deleted any of them.  Twenty native
;;                    breps of merged-breps that are kept, their objects
;;                    dropped, while twenty more are made, dropped and
;;                    collected, still answer twelve faces and 25 when the
;;                    kernel is asked afterwards; and the two boxes are as
;;                    they were.
;;
;;   :planar-face-curves-released  a planar trimmed-surface-2 makes copies
;;                    of its island's curves for the new face, which takes
;;                    them.  Four lines about a rectangle 2 by 1 give one
;;                    face of area 2, and none of the copies is deleted.
;;                    Three of the four lines (an open loop), and four lines
;;                    not in one plane, are refused: the error is signaled
;;                    and as many curves are deleted as were copied, where
;;                    until then none was.  That needs a kernel library with
;;                    the entry that asks the kernel's first step by itself
;;                    (IwBrep_PlanarFaceCurvesStatus); with an older one the
;;                    two cases answer what was made and deleted.  With a
;;                    hole the error for holes comes before any curve,
;;                    surface or brep is made, and a planar face given a
;;                    basis-surface makes no copy of it; both were made and
;;                    left behind until then.  A face made to fail after the
;;                    first step has passed deletes no curve.  The first
;;                    face, kept, still answers one face and area 2 after
;;                    all of that and three collections, and no free failed.
;;
;;   :brep-from-regions-released  make-brep-from-regions copies a brep and
;;                    has the kernel keep the regions asked for.  The one
;;                    region of a box 2 by 3 by 4 gives a brep of six faces
;;                    and volume 24, with every array of regions made on
;;                    the way deleted.  A region of another brep is refused,
;;                    alone or after one of the box's own: the error is
;;                    signaled with every copy of the brep and every array
;;                    it made deleted, where until then one copy and one
;;                    array stayed.  Of twenty breps made and dropped the
;;                    copies of at least ten are deleted once the garbage
;;                    collector has run; twenty kept while twenty more are
;;                    made, dropped and collected still answer six faces
;;                    and 24, and so does the box.
;;
;; The address the stacks cases use is not a stacks and not memory at all;
;; the two switches that make a free touch the kernel are bound off around
;; them, and the owners are kept for the life of the process so that no
;; finalizer ever releases it.
;;
;; A process without the kernel, a Lisp whose frees go another way
;; (Allegro CL's finalizer thread), and a program built on an smlib
;; system from before the count existed answer :ok for all unasked, as
;; smlib-solids-test does; one that is MEANT to have the kernel
;; (GENDL_SOLIDS) and lacks it answers :kernel-missing.  The stacks cases
;; and the failed-free cases each stand aside (:ok unasked) where the smlib
;; system is from before their own counts existed, the array cases where it
;; is from before with-native-array, the cases of nf-review-checks where it is
;; from before with-natural-uv-domain and own-native-curves, and the cases of
;; nf-ownership-checks and nf-leftover-checks where it is from before
;; read-tarraypoint3d, and the cases of nf-fifth-round-checks,
;; nf-sixth-round-checks, nf-seventh-round-checks and nf-eighth-round-checks
;; where it is from before delete-merge-breps-array.
;;

(defparameter *nf-review-cases*
  '(:uv-domains-deleted :uv-domain-deleted-on-error
    :intersect-test-natives-deleted
    :curve-arrays-deleted :curve-arrays-deleted-on-error
    :iso-curve-arrays-deleted-as-made
    :fillet-array-deleted :fillet-array-deleted-on-error
    :brep-solve-natives-deleted
    :offset-copy-deleted
    :merge-container-copies-nothing :manifold-copies-deleted
    :separate-array-deleted
    :offset-curve-point-deleted
    :nonrational-stacks-owned
    :answered-curves-freed :offset-results-freed :bounding-box-extents-freed
    :kept-natives-usable)
  "The cases of nf-review-checks, in the order it answers them.")

(defparameter *nf-ownership-cases*
  '(:intersection-points-copied
    :new-curve-stacks-owned
    :input-stacks-released
    :c11-surface-stacks-owned
    :subsurface-stacks-owned
    :poly-breps-freed)
  "The cases of nf-ownership-checks, in the order it answers them.")

(defparameter *nf-leftover-cases*
  '(:reduced-curve-beziers
    :mesh-arrays-deleted
    :failed-merge-released
    :poly-brep-quiet)
  "The cases of nf-leftover-checks, in the order it answers them.")

(defparameter *nf-fifth-round-cases*
  '(:kernel-booleans-read
    :failed-boolean-released
    :reduced-curve-stacks
    :native-read-quiet)
  "The cases of nf-fifth-round-checks, in the order it answers them.")

(defparameter *nf-sixth-round-cases*
  '(:failed-native-read-released)
  "The cases of nf-sixth-round-checks, in the order it answers them.")

(defparameter *nf-seventh-round-cases*
  '(:failed-native-write-released :brep-file-read-released)
  "The cases of nf-seventh-round-checks, in the order it answers them.")

(defparameter *nf-eighth-round-cases*
  '(:merged-brep-released :planar-face-curves-released :brep-from-regions-released)
  "The cases of nf-eighth-round-checks, in the order it answers them.")

(defparameter *nf-cases* (append '(:natives-freed :kept-solid
                                   :stacks-counted-once :stacks-freed-once
                                   :failed-free-others-run :failed-free-reported
                                   :subdivide-array-deleted :subdivide-array-deleted-on-error
                                   :loft-array-deleted :loft-array-deleted-on-error
                                   :planar-face-array-deleted-on-error
                                   :brep-parts-arrays-deleted :brep-parts-arrays-deleted-on-error
                                   :one-call-arrays-deleted)
                                 *nf-review-cases*
                                 *nf-ownership-cases*
                                 *nf-leftover-cases*
                                 *nf-fifth-round-cases*
                                 *nf-sixth-round-cases*
                                 *nf-seventh-round-cases*
                                 *nf-eighth-round-cases*))

(defparameter *nf-solids* 200
  "How many solids the test builds and drops.")

(defun nf-symbol (name)
  "The symbol NAME of the smlib package, or nil."
  (let ((package (find-package :smlib)))
    (and package (find-symbol (string name) package))))

(defun nf-judged-here? ()
  "True where native frees are noted by finalizers and counted."
  (and #+(or sbcl ccl) t #-(or sbcl ccl) nil
       (let ((count (nf-symbol '#:*natives-freed*))
             (free (nf-symbol '#:free-pending-natives)))
         (and count (boundp count) free (fboundp free)))))

(defun nf-freed () (symbol-value (nf-symbol '#:*natives-freed*)))

(defun nf-collect ()
  "One full garbage collection, then the frees its finalizers noted."
  (let ((gc (find-symbol (string '#:gc) (find-package :trivial-garbage))))
    (funcall gc :full t))
  (sleep 0.1)
  (funcall (nf-symbol '#:free-pending-natives)))

(defun nf-build-and-drop (kernel count)
  "Build COUNT box-solids on KERNEL, ask each its native solid, keep none."
  (dotimes (n count)
    (the-object (make-object 'box-solid :geometry-kernel kernel
                             :width (+ 1 n) :length 2 :height 3)
                %native-brep%)))

(defun nf-value (name)
  "The value of the smlib variable NAME, or nil where there is none."
  (let ((symbol (nf-symbol name)))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defvar *nf-stacks-owners* nil
  "Every owner the stacks check has registered, kept for the life of the
process: an owner that became garbage would have its finalizer release an
address that was never a stacks.")

(defun nf-stacks-checks ()
  "Plist of the two stacks cases."
  (if (not (and (nf-symbol '#:*stacks-freed*) (boundp (nf-symbol '#:*stacks-freed*))
                (find-package :cffi)))
      (list :stacks-counted-once :ok :stacks-freed-once :ok)
      (let* ((make-pointer (find-symbol (string '#:make-pointer) (find-package :cffi)))
             ;; above any address a process has, and new for each run
             (address (+ (expt 2 62) (* 4096 (1+ (length *nf-stacks-owners*)))))
             (first (funcall make-pointer address))
             (second (funcall make-pointer address))
             (first-owner (list :stacks-check address 1))
             (second-owner (list :stacks-check address 2))
             (owners (nf-value '#:*stacks-owners*)))
        (push first-owner *nf-stacks-owners*)
        (push second-owner *nf-stacks-owners*)
        (progv (list (nf-symbol '#:*do-n_enurbs?*) (nf-symbol '#:*free-foreign-objects?*))
            (list nil nil)
          (let ((freed (nf-value '#:*stacks-freed*)))
            (funcall (nf-symbol '#:add-stacks) first-owner first)
            (funcall (nf-symbol '#:add-stacks) second-owner second)
            (let ((counted (gethash address owners)))
              (funcall (nf-symbol '#:release-stacks) first)
              (let ((freed-by-first (- (nf-value '#:*stacks-freed*) freed)))
                (funcall (nf-symbol '#:release-stacks) second)
                (let ((freed-by-both (- (nf-value '#:*stacks-freed*) freed))
                      (left (gethash address owners)))
                  (list :stacks-counted-once
                        (if (eql counted 2) :ok (list :owners-counted-at-the-address counted))
                        :stacks-freed-once
                        (if (and (= freed-by-first 0) (= freed-by-both 1) (null left))
                            :ok
                            (list :freed-by-first freed-by-first :freed-by-both freed-by-both
                                  :left left)))))))))))

(defun nf-failed-free-checks ()
  "Plist of the two failed-free cases."
  (if (not (and (nf-symbol '#:*native-free-failures*) (boundp (nf-symbol '#:*native-free-failures*))))
      (list :failed-free-others-run :ok :failed-free-reported :ok)
      (let* ((ran nil) (warned nil)
             (lock (nf-value '#:*pending-frees-lock*))
             (pending (nf-symbol '#:*pending-frees*))
             ;; the newest note is worked off first
             (jobs (list (cons #'(lambda (pointer) (declare (ignore pointer)) (push :first ran)) nil)
                         (cons #'(lambda (pointer) (declare (ignore pointer))
                                   (error "this free fails, for the test"))
                               nil)
                         (cons #'(lambda (pointer) (declare (ignore pointer)) (push :third ran)) nil)))
             (freed (nf-freed))
             (failures (nf-value '#:*native-free-failures*)))
        (bt:with-lock-held (lock)
          (dolist (job (reverse jobs)) (push job (symbol-value pending))))
        ;; A real free that a finalizer noted meanwhile is worked off by the
        ;; same call, so the counts are held to the three noted here from
        ;; below and to each other, not to exact figures.
        (let* ((answer (handler-bind ((warning #'(lambda (condition)
                                                   (push (format nil "~a" condition) warned)
                                                   (muffle-warning condition))))
                         (handler-case (funcall (nf-symbol '#:free-pending-natives))
                           (error (condition) (list :signaled (format nil "~a" condition))))))
               (counted (- (nf-freed) freed))
               (failed (- (nf-value '#:*native-free-failures*) failures))
               (left (count-if #'(lambda (job) (member job jobs)) (symbol-value pending)))
               (reported (count-if #'(lambda (text) (search "this free fails" text)) warned)))
          (list :failed-free-others-run
                (if (and (equal (reverse ran) '(:first :third))
                         (integerp answer) (>= answer 2) (= counted answer) (zerop left))
                    :ok
                    (list :ran (reverse ran) :answer answer :counted counted :left left))
                :failed-free-reported
                (if (and (>= failed 1) (= reported 1))
                    :ok
                    (list :failures failed :warnings warned)))))))

(defun nf-array-functions (prefix)
  "The smlib system's own functions whose names begin with PREFIX."
  (let ((package (find-package :smlib)) (prefix (string prefix)) (names nil))
    (do-symbols (symbol package names)
      (let ((name (symbol-name symbol)))
        (when (and (eq (symbol-package symbol) package)
                   (fboundp symbol)
                   (not (macro-function symbol))
                   (> (length name) (length prefix))
                   (string= prefix name :end2 (length prefix)))
          (pushnew symbol names))))))

(defun nf-array-counts (function &key fail)
  "List of three: how many native arrays the smlib system made and how many
it deleted while FUNCTION, of no arguments, ran (calls of its new-tarray...
and of its delete-tarray... foreign functions), and whether FUNCTION ended in
an error, which is not passed on.  FAIL names a function of the smlib system
that is to signal an error in place of its first call, as a kernel call that
fails would.  Every function is put back as it was before this returns."
  (let* ((makers (nf-array-functions '#:new-tarray))
         (deleters (nf-array-functions '#:delete-tarray))
         (failing (and fail (nf-symbol fail)))
         (names (append makers deleters (and failing (list failing))))
         (originals (mapcar #'fdefinition names))
         (made 0) (deleted 0) (failed? nil) (signaled? nil))
    (unwind-protect
         (progn
           (mapc #'(lambda (name original)
                     (nf-set-definitions (fdefinition name)
                           (cond ((eq name failing)
                                  #'(lambda (&rest arguments)
                                      (unless failed?
                                        (setq failed? t)
                                        (error "this call fails, for the test"))
                                      (apply original arguments)))
                                 ((member name makers)
                                  #'(lambda (&rest arguments) (incf made) (apply original arguments)))
                                 (t
                                  #'(lambda (&rest arguments) (incf deleted) (apply original arguments))))))
                 names originals)
           (handler-case (funcall function) (error () (setq signaled? t))))
      (mapc #'(lambda (name original) (nf-set-definitions (fdefinition name) original)) names originals))
    (list made deleted signaled?)))

(defun nf-arrays-judged (counts &key error?)
  ":ok when COUNTS, from nf-array-counts, shows at least one array made and
every one deleted, and an error signaled exactly when ERROR? says one was to
be."
  (destructuring-bind (made deleted signaled?) counts
    (if (and (plusp made) (= made deleted) (eq (not signaled?) (not error?)))
        :ok
        (list :arrays-made made :deleted deleted :signaled signaled?))))

(defun nf-array-checks (kernel)
  "Plist of the native array cases."
  (if (not (let ((with (nf-symbol '#:with-native-array))) (and with (macro-function with))))
      (list :subdivide-array-deleted :ok :subdivide-array-deleted-on-error :ok
            :loft-array-deleted :ok :loft-array-deleted-on-error :ok
            :planar-face-array-deleted-on-error :ok
            :brep-parts-arrays-deleted :ok :brep-parts-arrays-deleted-on-error :ok
            :one-call-arrays-deleted :ok)
      (let* ((corners (list (make-point 0 0 0) (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0)))
             (cornered (make-object 'b-spline-curve :geometry-kernel kernel
                                    :degree 1 :control-points corners))
             (arches (mapcar #'(lambda (y)
                                 (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                              :control-points (list (make-point 0 y 0) (make-point 1 y 1)
                                                                    (make-point 2 y 0))))
                             (list 0 1 2)))
             (sides (mapcar #'(lambda (from to)
                                (make-object 'linear-curve :geometry-kernel kernel :start from :end to))
                            (list (first corners) (second corners) (third corners))
                            (list (second corners) (third corners) (first corners))))
             (brep (funcall (nf-symbol '#:make-brep) kernel))
             (outline (make-object 'b-spline-curve :geometry-kernel kernel :degree 1
                                   :control-points (append corners (list (first corners)))))
             (box (the-object (make-object 'box-solid :geometry-kernel kernel
                                           :width 2 :length 3 :height 4)
                              %native-brep%)))
        ;; the curves' own native data is made before anything is counted
        (dolist (curve (cons cornered (cons outline (append arches sides))))
          (the-object curve native-curve-iw))
        (flet ((subdivide ()
                 (the-object (make-object 'subdivided-curve :geometry-kernel kernel
                                          :curve-in cornered :continuity-type :c0)
                             native-curves))
               ;; the rail parameters are the ones the loft made an array of and ignored
               (loft ()
                 (the-object (make-object 'lofted-surface :geometry-kernel kernel :curves arches
                                          :rail-1-params (list 0.0 0.5 1.0))
                             native-surface-iw))
               ;; the call is made to fail, so the curves stay their objects'
               (planar-face ()
                 (funcall (nf-symbol '#:create-planar-face) kernel brep
                          (mapcar #'(lambda (curve) (the-object curve native-curve-iw)) sides)
                          1.0d-3))
               (kernel-call (name &rest arguments)
                 (apply (nf-symbol name) kernel arguments)))
          (flet ((brep-parts ()
                   (let ((regions (kernel-call '#:get-regions-from-brep box))
                         (edges (kernel-call '#:get-edges-from-brep box)))
                     (kernel-call '#:get-faces-from-brep box)
                     (kernel-call '#:get-vertices-from-brep box)
                     (kernel-call '#:get-shells-from-brep box)
                     (kernel-call '#:get-shells-from-region (first (last regions)))
                     (kernel-call '#:get-faces-from-edge (first edges))))
                 (one-call (key function)
                   (let ((judged (nf-arrays-judged (nf-array-counts function))))
                     (unless (eq judged :ok) (list key judged)))))
          (list :subdivide-array-deleted
                (nf-arrays-judged (nf-array-counts #'subdivide))
                :subdivide-array-deleted-on-error
                (nf-arrays-judged (nf-array-counts #'subdivide :fail '#:extract-tarraybsplinecurvep)
                                  :error? t)
                :loft-array-deleted
                (nf-arrays-judged (nf-array-counts #'loft))
                :loft-array-deleted-on-error
                (nf-arrays-judged (nf-array-counts #'loft :fail '#:iwsplinesurface_createskinnedsurface)
                                  :error? t)
                ;; only the error: the library built here has no entry for a
                ;; planar face of 3D curves, so the call can do nothing else
                :planar-face-array-deleted-on-error
                (nf-arrays-judged (nf-array-counts #'planar-face
                                                   :fail '#:iwbrep-createplanarfacewith3dcurves)
                                  :error? t)
                :brep-parts-arrays-deleted
                (nf-arrays-judged (nf-array-counts #'brep-parts))
                :brep-parts-arrays-deleted-on-error
                (nf-arrays-judged (nf-array-counts #'brep-parts :fail '#:extract-tarrayfacep)
                                  :error? t)
                :one-call-arrays-deleted
                (or (append
                     (one-call :linear-sweep
                               #'(lambda ()
                                   (the-object (make-object 'extruded-solid :geometry-kernel kernel
                                                            :profile outline
                                                            :axis-vector (make-vector 0 0 1) :distance 4)
                                               %native-brep%)))
                     (one-call :copied-face
                               #'(lambda ()
                                   (kernel-call '#:copy-face-to-new-brep box
                                                (first (kernel-call '#:get-faces-from-brep box)))))
                     (one-call :approximated-curve
                               #'(lambda ()
                                   (the-object (make-object 'approximated-curve :geometry-kernel kernel
                                                            :curve-in (first arches) :tolerance 0.01)
                                               native-curve-iw)))
                     ;; the kernel deletes the curves it joins, so it is handed
                     ;; copies nothing else frees, as extruded-solid hands its
                     ;; profile to the sweep; the curve it answers is left
                     (one-call :composite-curve
                               #'(lambda ()
                                   (kernel-call '#:build-composite-curve
                                                (mapcar #'(lambda (side)
                                                            (the-object side (copy-new :finalize? nil)))
                                                        (list (first sides) (second sides)))))))
                    :ok)))))))

(defun nf-calls (function names &key fail instead)
  "Three values: a list of how many times each function of the smlib system
named in NAMES was called while FUNCTION, of no arguments, ran; whether
FUNCTION ended in an error, which is not passed on; and what FUNCTION
answered.  FAIL names a function of the smlib system that is to signal an
error in place of its first call; INSTEAD is a list of such a name and a
value that function is to answer in place of its first call, as a kernel
call that reports a failure does.  Neither may be one of NAMES.  Every
function is put back as it was before this returns."
  (let* ((counted (mapcar #'nf-symbol names))
         (special (cond (fail (nf-symbol fail)) (instead (nf-symbol (first instead)))))
         (wrapped (if special (append counted (list special)) counted))
         (originals (mapcar #'fdefinition wrapped))
         (counts (make-list (length counted) :initial-element 0))
         (done? nil) (signaled? nil) (answer nil))
    (unwind-protect
         (progn
           (loop for symbol in wrapped
                 for original in originals
                 for index from 0
                 do (nf-set-definitions (fdefinition symbol)
                          (let ((original original) (index index))
                            (if (< index (length counted))
                                #'(lambda (&rest arguments)
                                    (incf (nth index counts))
                                    (apply original arguments))
                                #'(lambda (&rest arguments)
                                    (cond (done? (apply original arguments))
                                          (fail (setq done? t)
                                                (error "this call fails, for the test"))
                                          (t (setq done? t)
                                             (second instead))))))))
           (handler-case (setq answer (funcall function))
             (error () (setq signaled? t))))
      (mapc #'(lambda (symbol original) (nf-set-definitions (fdefinition symbol) original)) wrapped originals))
    (values counts signaled? answer)))

(defun nf-balanced (function made deleted &key fail (error? nil) at-least?)
  ":ok when the smlib function named DELETED was called as often as the one
named MADE while FUNCTION ran, and that at least once; with AT-LEAST?, at
least as often, for natives that finalizers delete as well and of which one
from before may go in the meantime.  ERROR? says whether FUNCTION is to end
in an error, or :either; FAIL as for nf-calls."
  ;; frees that finalizers noted before are worked off first
  (when at-least? (nf-collect))
  (multiple-value-bind (counts signaled?) (nf-calls function (list made deleted) :fail fail)
    (destructuring-bind (made deleted) counts
      (if (and (plusp made)
               (if at-least? (>= deleted made) (= deleted made))
               (or (eq error? :either) (eq (not signaled?) (not error?))))
          :ok
          (list :made made :deleted deleted :signaled signaled?)))))

(defun nf-offenders (&rest keys-and-judgments)
  ":ok when every judgment is :ok, else a plist of the ones that are not."
  (or (loop for (key judged) on keys-and-judgments by #'cddr
            unless (eq judged :ok) append (list key judged))
      :ok))

(defun nf-freed-later (function made freed &key (direct 0))
  ":ok when what FUNCTION, of no arguments, made and dropped is freed once it
is garbage.  The smlib functions named in the list MADE are counted while
FUNCTION runs, and the one named FREED from then until the garbage collector
has been run often enough for it to have been called for half of what was
made, or for about ten seconds.  DIRECT is how many calls of FREED each
thing made also costs at once, which are wanted on top.  Frees noted before
FUNCTION ran are worked off first."
  (dotimes (n 2) (nf-collect))
  (let* ((makers (mapcar #'nf-symbol made))
         (freer (nf-symbol freed))
         (wrapped (append makers (list freer)))
         (originals (mapcar #'fdefinition wrapped))
         (made-count 0) (freed-count 0) (wanted 0))
    (unwind-protect
         (progn
           (mapc #'(lambda (symbol original)
                     (nf-set-definitions (fdefinition symbol)
                           (if (eq symbol freer)
                               #'(lambda (&rest arguments) (incf freed-count) (apply original arguments))
                               #'(lambda (&rest arguments) (incf made-count) (apply original arguments)))))
                 wrapped originals)
           (funcall function)
           (setq wanted (+ (* direct made-count) (floor made-count 2)))
           (do ((tries 0 (1+ tries)))
               ((or (>= freed-count wanted) (>= tries 40)))
             (nf-collect)))
      (mapc #'(lambda (symbol original) (nf-set-definitions (fdefinition symbol) original)) wrapped originals))
    (if (and (plusp made-count) (>= freed-count wanted))
        :ok
        (list :made made-count :freed freed-count :wanted wanted))))

(defun nf-review-checks (kernel)
  "Plist of *nf-review-cases*: natives that an operation makes for one kernel
call, or answers to its caller, and that until 2026-12-05 nothing gave back."
  (if (not (let ((with (nf-symbol '#:with-natural-uv-domain))
                 (own (nf-symbol '#:own-native-curves)))
             (and with (macro-function with) own (fboundp own))))
      (loop for key in *nf-review-cases* append (list key :ok))
      (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
             (near (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                :center (make-point 1 1 1)))
             (far (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                               :center (make-point 10 0 0)))
             (rod (make-object 'cylinder-solid :geometry-kernel kernel :radius 3 :length 12))
             (ball (make-object 'spherical-surface :geometry-kernel kernel :radius 5))
             (ground (make-object 'planar-surface :geometry-kernel kernel
                                  :p00 (make-point -5 -5 -1) :p01 (make-point -5 5 -1)
                                  :p10 (make-point 5 -5 -1) :p11 (make-point 5 5 -1)))
             (arch (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                :control-points (list (make-point 0 0 0) (make-point 1 0 1)
                                                      (make-point 2 0 0))))
             (half-circle (make-object 'arc-curve :geometry-kernel kernel :radius 2
                                       :start-angle 0 :end-angle pi))
             (square (list (make-point 0 0 0) (make-point 4 0 0) (make-point 4 4 0) (make-point 0 4 0)
                           (make-point 0 0 0)))
             (sheet (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                                 :control-points (list (list (make-point 0 0 0) (make-point 4 0 0))
                                                       (list (make-point 0 4 0) (make-point 4 4 0)))))
             (outline (mapcar #'(lambda (from to)
                                  (make-object 'linear-curve :geometry-kernel kernel :start from :end to))
                              (butlast square) (rest square)))
             (up (make-vector 0 0 1))
             (not-ok (1+ (nf-value '#:iw-ok)))
             (box-brep (the-object box %native-brep%))
             (near-brep (the-object near %native-brep%))
             (rod-brep (the-object rod %native-brep%))
             (box-face (the-object box (faces 0) %native-face%)))
        ;; the natives of what the cases work on are made before anything is counted
        (dolist (curve (cons arch (cons half-circle outline)))
          (the-object curve native-curve-iw))
        (the-object half-circle native-curve)
        (dolist (surface (list ball ground sheet))
          (the-object surface native-surface-iw))
        (the-object far %native-brep%)
        (the-object box edges number-of-elements)
        (the-object ball brep adaptive-tolerance)
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (plane-section ()
                   (kernel-call '#:intersect-surface-with-plane ball up (make-point 0 0 1)))
                 (silhouettes-of (surface eye)
                   (make-object 'silhouette-curves :geometry-kernel kernel :surface surface
                                :eye-point-or-vector eye))
                 (silhouettes ()
                   (the-object (silhouettes-of ball up) curves-and-uv-curves))
                 (projected ()
                   (the-object (make-object 'projected-curve :geometry-kernel kernel :curve-in arch
                                            :surface ground :projection-vector (make-vector 0 0 -1))
                               total-length))
                 (trimmed ()
                   (the-object (make-object 'trimmed-surface :geometry-kernel kernel
                                            :basis-surface sheet :island outline)
                               brep area))
                 (brep-plane-section ()
                   (kernel-call '#:brep-planar-section-curves rod-brep (make-point 0 0 0)
                                (make-vector 0 1 0)))
                 (face-boundary ()
                   (kernel-call '#:make-face-boundary-curves box-face))
                 (merge-container ()
                   (kernel-call '#:make-merge-container box-brep near-brep 1d-4 1d0))
                 (domains (function &rest keys)
                   (apply #'nf-balanced function
                          '#:iw-surface-get-natural-uv-domain '#:delete-iwextent2d keys))
                 (arrays (function &rest keys)
                   (nf-arrays-judged (apply #'nf-array-counts function keys)
                                     :error? (and (getf keys :fail) t)))
                 (blended (radius)
                   (make-object 'blended-solid :geometry-kernel kernel :brep box :default-radius radius))
                 (middle (curve)
                   (the-object curve (point (half (+ (the-object curve u1) (the-object curve u2))))))
                 (close-to? (number wanted)
                   (and (numberp number) (< (abs (- number wanted)) 1d-6)))
                 (many (function)
                   #'(lambda () (dotimes (n 20) (funcall function)))))
          (let* ((uv-domains
                   (nf-offenders
                    :area (domains #'(lambda ()
                                       (kernel-call '#:surface-area (the-object ground native-surface-iw)
                                                    1d-3))
                                   :error? :either)
                    :projected-curve (domains #'projected)
                    :dropped-curve (domains #'(lambda ()
                                                (the-object (make-object 'dropped-curve
                                                                         :geometry-kernel kernel
                                                                         :curve-in arch :surface ground)
                                                            total-length)))
                    :plane-section (domains #'plane-section)
                    :silhouettes (domains #'silhouettes)
                    :trimmed-face (domains #'trimmed)))
                 (uv-domain-on-error
                   (domains #'plane-section :fail '#:iw-surface-create-planar-section-curves :error? t))
                 (intersect-test
                   (progn
                     (nf-collect)
                     (multiple-value-bind (counts signaled? answer)
                         (nf-calls #'(lambda () (kernel-call '#:brep-intersect? box-brep near-brep))
                                   '(#:tarraycurvep-getat #:delete-iwcurve
                                     #:new-tarraycurvep #:delete-tarraycurvep
                                     #:new-tarraypoint3d #:delete-tarraypoint3d))
                       (destructuring-bind (curves curves-deleted curve-arrays curve-arrays-deleted
                                            point-arrays point-arrays-deleted)
                           counts
                         (if (and (not signaled?) (eq answer t)
                                  (plusp curves) (>= curves-deleted curves)
                                  (= curve-arrays 1) (>= curve-arrays-deleted 1)
                                  (= point-arrays 1) (>= point-arrays-deleted 1))
                             :ok
                             (list :answer answer :signaled signaled?
                                   :curves curves :curves-deleted curves-deleted
                                   :curve-arrays curve-arrays :curve-arrays-deleted curve-arrays-deleted
                                   :point-arrays point-arrays
                                   :point-arrays-deleted point-arrays-deleted))))))
                 (curve-arrays
                   (nf-offenders :brep-plane-section (arrays #'brep-plane-section)
                                 :plane-section (arrays #'plane-section)
                                 :silhouettes (arrays #'silhouettes)
                                 :face-boundary (arrays #'face-boundary)
                                 :projected-curve (arrays #'projected)))
                 (curve-arrays-on-error
                   (nf-offenders
                    :brep-plane-section (arrays #'brep-plane-section
                                                :fail '#:iwbrep-createplanarsectioncurves)
                    :plane-section (arrays #'plane-section
                                           :fail '#:iw-surface-create-planar-section-curves)
                    :silhouettes (arrays #'silhouettes :fail '#:iw-surface-create-silhouette-curves)
                    :face-boundary (arrays #'face-boundary :fail '#:iwface-createorientedtrimboundary)
                    :projected-curve (arrays #'projected
                                             :fail '#:iw-surface-create-parallel-projection-curves)
                    :trimmed-face (arrays #'trimmed :fail '#:iwbrep-makefacewithcurves)))
                 (iso-curve-arrays
                   (let ((seen (silhouettes-of (the-object rod (faces 0)) (make-vector 1 0 0))))
                     (dolist (curve (list-elements (the-object seen curves)))
                       (the-object curve native-curve-iw))
                     (nf-balanced #'(lambda () (the-object seen trimmed-curves-native))
                                  '#:new-tarraycurvep '#:delete-tarraycurvep)))
                 (fillet-array
                   (let* ((volume nil)
                          (judged (arrays #'(lambda () (setq volume (the-object (blended 0.3) volume))))))
                     (if (and (eq judged :ok) (close-to? volume 23.34084945431763d0))
                         :ok
                         (list :arrays judged :volume volume))))
                 ;; a radius the box has no room for
                 (fillet-array-on-error
                   (nf-arrays-judged (nf-array-counts #'(lambda () (the-object (blended 5) %native-brep%)))
                                     :error? t))
                 (brep-solve
                   (progn
                     (nf-collect)
                     (multiple-value-bind (counts signaled? answer)
                         (nf-calls #'(lambda () (the-object box (brep-solve far :minimize)))
                                   '(#:iwbrep-copy #:delete-iwbrep
                                     #:iwsolution-array-getat #:iwsolution-finalize))
                       (destructuring-bind (copies copies-deleted solutions solutions-deleted) counts
                         ;; the nearest point of the box to the far one is on its face at x = 1
                         (if (and (not signaled?) (= copies 2) (>= copies-deleted 2)
                                  (plusp solutions) (= solutions-deleted solutions)
                                  (typep answer '(vector * 3)) (close-to? (get-x answer) 1))
                             :ok
                             (list :answer answer :signaled signaled?
                                   :brep-copies copies :deleted copies-deleted
                                   :solutions solutions :solutions-deleted solutions-deleted))))))
                 (offset-copy
                   (progn
                     (nf-collect)
                     (multiple-value-bind (counts signaled? answer)
                         (nf-calls #'(lambda ()
                                       (the-object (make-object 'offset-solid :geometry-kernel kernel
                                                                :brep box :distance 0.1)
                                                   volume))
                                   '(#:iwbrep-copy #:delete-iwbrep))
                       (destructuring-bind (copies copies-deleted) counts
                         (if (and (not signaled?) (= copies 1) (>= copies-deleted 1)
                                  (close-to? answer 29.486932217280685d0))
                             :ok
                             (list :volume answer :signaled signaled?
                                   :brep-copies copies :deleted copies-deleted))))))
                 (container nil)
                 (merge-container-copies
                   (multiple-value-bind (counts signaled? answer)
                       (nf-calls #'merge-container '(#:iwbrep-copy #:new-iwmerge))
                     (setq container answer)
                     (if (and (not signaled?) (equal counts '(0 1)))
                         :ok
                         (list :brep-copies (first counts) :merges (second counts)
                               :signaled signaled?))))
                 (manifold-copies
                   (flet ((refused (function)
                            (nf-collect)
                            (multiple-value-bind (counts signaled?)
                                (nf-calls function '(#:iwbrep-copy #:delete-iwbrep)
                                          :instead (list '#:iwbrep-make-manifold not-ok))
                              (if (and (not signaled?) (= (first counts) 1) (>= (second counts) 1))
                                  :ok
                                  (list :brep-copies (first counts) :deleted (second counts)
                                        :signaled signaled?)))))
                     (nf-offenders
                      :merge-made-manifold
                      (nf-balanced #'(lambda ()
                                       (kernel-call '#:do-boolean-merge-operation container :merge t
                                                    :make-manifold? t))
                                   '#:iwbrep-copy '#:delete-iwbrep :at-least? t)
                      :merge-not-made-manifold
                      (let ((container (merge-container)))
                        (refused #'(lambda ()
                                     (kernel-call '#:do-boolean-merge-operation container :merge t
                                                  :make-manifold? t))))
                      :brep-not-made-manifold
                      (refused #'(lambda () (kernel-call '#:make-brep-manifold box-brep))))))
                 (separate-array
                   (multiple-value-bind (counts signaled? answer)
                       (nf-calls #'(lambda ()
                                     (kernel-call '#:closed-boolean-separate-operation
                                                  :first-brep box :other-brep near
                                                  :approximation-tolerance 1d-4 :angle-tolerance 1d0))
                                 '(#:delete-tarraybrepp))
                     (if (and (not signaled?) (equal counts '(1)) (= (length answer) 2))
                         :ok
                         (list :arrays-deleted (first counts) :breps (and (listp answer) (length answer))
                               :signaled signaled?))))
                 (offset-curve-point
                   (nf-balanced #'(lambda ()
                                    (kernel-call '#:make-offset-curve :curve arch
                                                 :plane-normal (make-vector 0 1 0)
                                                 :offset-distance 0.1 :tolerance 1d-4))
                                '#:new-iwpoint3d '#:delete-iwpoint3d :at-least? t))
                 (nonrational-stacks
                   (multiple-value-bind (counts signaled? answer)
                       (nf-calls #'(lambda ()
                                     (kernel-call '#:rational-to-nonrational half-circle :tolerance 1d-3))
                                 '(#:add-stacks))
                     (if (and (not signaled?) answer (equal counts '(1)))
                         :ok
                         (list :stacks-given-an-owner (first counts) :signaled signaled?
                               :answered (and answer t)))))
                 ;; held while the cases below free what was dropped, and asked again after
                 (kept-section (make-object 'planar-section-curve :geometry-kernel kernel :surface ball
                                            :plane-normal up :plane-point (make-point 0 0 1)))
                 (kept-silhouettes (silhouettes-of ball up))
                 (kept-crossing (make-object 'brep-intersect :geometry-kernel kernel
                                             :brep box :other-brep near))
                 (kept-offset (make-object 'offset-solid :geometry-kernel kernel :brep box :distance 0.1))
                 (kept-plain (make-object 'non-rational-curve :geometry-kernel kernel
                                          :curve-in half-circle))
                 (probe #'(lambda ()
                            (list (middle kept-section)
                                  (middle (the-object kept-silhouettes (all-curves 0)))
                                  (middle (the-object kept-crossing (edges 0)))
                                  (middle kept-plain)
                                  (kernel-call '#:brep-calculate-tight-bounding-box
                                               (the-object kept-offset %native-brep%)))))
                 (before (funcall probe))
                 (answered-curves
                   (nf-offenders
                    :plane-section (nf-freed-later (many #'plane-section) '(#:tarraycurvep-getat)
                                                   '#:delete-iwcurve)
                    :silhouettes (nf-freed-later (many #'silhouettes) '(#:tarraycurvep-getat)
                                                 '#:delete-iwcurve)
                    :face-boundary (nf-freed-later (many #'face-boundary) '(#:tarraybsplinecurvep-getat)
                                                   '#:delete-iwcurve)
                    :brep-intersection
                    (nf-freed-later (many #'(lambda () (kernel-call '#:brep-intersect box-brep near-brep)))
                                    '(#:tarraycurvep-getat) '#:delete-iwcurve)))
                 ;; each offset also deletes, at once, the copy it worked from
                 (offset-results
                   (nf-freed-later (many #'(lambda ()
                                             (kernel-call '#:make-offset-brep box-brep :distance 0.1
                                                          :extended-offset-p 0 :self-intersect-p 0)))
                                   '(#:iwbrep-makeoffsetbrep) '#:delete-iwbrep :direct 1))
                 (bounding-box-extents
                   (nf-freed-later (many #'(lambda ()
                                             (kernel-call '#:brep-calculate-tight-bounding-box box-brep)))
                                   '(#:new-iwextent3d) '#:delete-iwextent3d))
                 (after (funcall probe)))
            (list :uv-domains-deleted uv-domains
                  :uv-domain-deleted-on-error uv-domain-on-error
                  :intersect-test-natives-deleted intersect-test
                  :curve-arrays-deleted curve-arrays
                  :curve-arrays-deleted-on-error curve-arrays-on-error
                  :iso-curve-arrays-deleted-as-made iso-curve-arrays
                  :fillet-array-deleted fillet-array
                  :fillet-array-deleted-on-error fillet-array-on-error
                  :brep-solve-natives-deleted brep-solve
                  :offset-copy-deleted offset-copy
                  :merge-container-copies-nothing merge-container-copies
                  :manifold-copies-deleted manifold-copies
                  :separate-array-deleted separate-array
                  :offset-curve-point-deleted offset-curve-point
                  :nonrational-stacks-owned nonrational-stacks
                  :answered-curves-freed answered-curves
                  :offset-results-freed offset-results
                  :bounding-box-extents-freed bounding-box-extents
                  :kept-natives-usable (if (equalp before after)
                                           :ok
                                           (list :before before :after after))))))))

(defun nf-stacks-counts (function)
  "List of three: how many NLib stacks the smlib system made while FUNCTION,
of no arguments, ran (calls of its n_inurbs); how many of those it had neither
given an owner (add-stacks) nor freed (n_enurbs) when FUNCTION was done; and
whether FUNCTION ended in an error, which is not passed on.  Every function
is put back as it was before this returns."
  (let* ((names (mapcar #'nf-symbol '(#:n_inurbs #:add-stacks #:n_enurbs)))
         (originals (mapcar #'fdefinition names))
         (address (nf-symbol '#:native-address))
         (made nil) (settled nil) (signaled? nil))
    (unwind-protect
         (destructuring-bind (start own end) originals
           (nf-set-definitions (fdefinition (first names))
                 #'(lambda (stacks) (push (funcall address stacks) made) (funcall start stacks))
                 (fdefinition (second names))
                 #'(lambda (owner stacks)
                     (push (funcall address stacks) settled)
                     (funcall own owner stacks))
                 (fdefinition (third names))
                 #'(lambda (stacks) (push (funcall address stacks) settled) (funcall end stacks)))
           (handler-case (funcall function) (error () (setq signaled? t))))
      (mapc #'(lambda (name original) (nf-set-definitions (fdefinition name) original)) names originals))
    (list (length made)
          (count-if-not #'(lambda (stacks) (member stacks settled)) made)
          signaled?)))

(defun nf-stacks-judged (counts)
  ":ok when COUNTS, from nf-stacks-counts, shows at least one stacks made, none
left with neither an owner nor a free, and no error."
  (destructuring-bind (made left signaled?) counts
    (if (and (plusp made) (zerop left) (not signaled?))
        :ok
        (list :stacks-made made :left-with-no-owner left :signaled signaled?))))

(defun nf-ownership-checks (kernel)
  "Plist of *nf-ownership-cases*: natives that until 2026-12-05 were answered
to a caller, or left to an owner, that could not keep them alive or give them
back."
  (if (not (let ((read (nf-symbol '#:read-tarraypoint3d))) (and read (fboundp read))))
      (loop for key in *nf-ownership-cases* append (list key :ok))
      (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
             ;; touches the box at one corner of each, at (1 1.5 2), and nowhere else
             (corner (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                  :center (make-point 2 3 4)))
             (box-brep (the-object box %native-brep%))
             (corner-brep (the-object corner %native-brep%))
             (arch (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                :control-points (list (make-point 0 0 0) (make-point 1 0 1)
                                                      (make-point 2 0 0))))
             (arch-native (the-object arch native-curve))
             (half-circle (make-object 'arc-curve :geometry-kernel kernel :radius 2
                                       :start-angle 0 :end-angle pi))
             (arches (mapcar #'(lambda (y)
                                 (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                              :control-points (list (make-point 0 y 0) (make-point 1 y 1)
                                                                    (make-point 2 y 0))))
                             (list 0 1 2 3)))
             (spine (make-object 'linear-curve :geometry-kernel kernel
                                 :start (make-point 1 0 0) :end (make-point 1 3 0)))
             (grid (loop for y from 0 to 4
                         collect (loop for x from 0 to 4
                                       collect (make-point x y (* 0.2 (sin x) (cos y))))))
             (sheet (make-object 'fitted-surface :geometry-kernel kernel :points grid))
             ;; top, bottom, left and right of a square above the sheet, dropped on it
             (dropped (mapcar #'(lambda (from to)
                                  (make-object 'dropped-curve :geometry-kernel kernel :surface sheet
                                               :curve-in (make-object 'linear-curve :geometry-kernel kernel
                                                                      :start from :end to)))
                              (list (make-point 1 3 1) (make-point 1 1 1) (make-point 1 1 1) (make-point 3 1 1))
                              (list (make-point 3 3 1) (make-point 3 1 1) (make-point 1 3 1) (make-point 3 3 1))))
             (subsurface-arguments
               (append (list :surface sheet)
                       (mapcan #'(lambda (key uv-key curve)
                                   (list key curve uv-key (the-object curve uv-curve)))
                               (list :curve-top :curve-bottom :curve-left :curve-right)
                               (list :curve-top-uv :curve-bottom-uv :curve-left-uv :curve-right-uv)
                               dropped))))
        ;; the natives of what the cases work on are made before anything is counted
        (dolist (curve (cons half-circle (cons spine arches)))
          (the-object curve native-curve)
          (the-object curve native-curve-iw))
        (the-object sheet native-surface)
        (dolist (curve dropped)
          (the-object curve native-curve)
          (the-object curve uv-curve native-curve))
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (close-to? (number wanted)
                   (and (numberp number) (< (abs (- number wanted)) 1d-6)))
                 (3d-point? (object)
                   (and (typep object '(vector * 3)) (every #'numberp object)))
                 (at-corner? (point)
                   (and (3d-point? point) (close-to? (get-x point) 1) (close-to? (get-y point) 1.5)
                        (close-to? (get-z point) 2)))
                 (stacks (function)
                   (nf-stacks-judged (nf-stacks-counts function)))
                 (reparameterized ()
                   (kernel-call '#:gprcap arch-native :tolerance 1d-4))
                 (knots-removed ()
                   (kernel-call '#:tooccl arch-native :tolerance 1d-4))
                 (extended ()
                   (kernel-call '#:make-extend-curve half-circle :distance 1.0
                                :distance-type :absolute :extending-from :start :continuity :g2))
                 (spine-loft ()
                   (make-object 'lofted-surface :geometry-kernel kernel :curves arches
                                :use-ascssk? t :spine spine))
                 (collect ()
                   (dotimes (n 3) (nf-collect)))
                 (middle (native-curve)
                   (multiple-value-bind (from to) (kernel-call '#:get-curve-parameter-bounds native-curve)
                     (kernel-call '#:%get-point-on-curve native-curve (half (+ from to)))))
                 (on-surface (native-surface)
                   (list (kernel-call '#:%get-point-on-surface native-surface 0.5 0.5)
                         (kernel-call '#:%get-point-on-surface native-surface 0.25 0.75)))
                 (c11-surface ()
                   (kernel-call '#:interpolate-c11-surface grid))
                 (subsurface ()
                   (apply (nf-symbol '#:make-approximated-subsurface) kernel subsurface-arguments))
                 (stacks-owned-by (object)
                   (let ((owned (funcall (nf-symbol '#:get-stacks) object)))
                     (if (listp owned) (length owned) 1)))
                 (poly-brep ()
                   (kernel-call '#:make-poly-brep box-brep
                                :dCHTol 0.1 :dCrvTessAngle 15.0 :dSrfTessAngle 15.0))
                 (mesh (native-poly-brep)
                   (let ((data (kernel-call '#:poly-brep-get-brep-mesh native-poly-brep)))
                     (list (getf data :3d-points) (getf data :vertex-counts) (getf data :vertex-indices))))
                 (many (function)
                   #'(lambda () (dotimes (n 20) (funcall function)))))
          (let* ((intersection-points
                   (progn
                     (nf-collect)
                     (multiple-value-bind (counts signaled? answer)
                         (nf-calls #'(lambda ()
                                       (multiple-value-list
                                        (kernel-call '#:brep-intersect box-brep corner-brep)))
                                   '(#:new-tarraypoint3d #:delete-tarraypoint3d))
                       (let* ((points (second answer))
                              (copies? (and points (every #'3d-point? points)))
                              ;; a pointer into an array that may be gone is not read
                              (crossing (and copies?
                                             (make-object 'brep-intersect :geometry-kernel kernel
                                                          :brep box :other-brep corner)))
                              (centers (and crossing
                                            (mapcar #'(lambda (point) (the-object point center))
                                                    (list-elements (the-object crossing points))))))
                         (if (and (not signaled?) (= (first counts) 1) (>= (second counts) 1)
                                  copies? (every #'at-corner? points)
                                  centers (every #'at-corner? centers))
                             :ok
                             (list :signaled signaled?
                                   :point-arrays-made (first counts) :deleted-in-the-call (second counts)
                                   :points (length points)
                                   :answered-as (cond ((null points) nil)
                                                      (copies? :3d-points)
                                                      (t :pointers-into-the-array))
                                   :object-points-at centers))))))
                 (new-curve-stacks
                   (let* ((kept (list (reparameterized) (knots-removed)))
                          (before (mapcar #'middle kept))
                          (judged (nf-offenders
                                   :reparameterized (stacks #'reparameterized)
                                   :knots-removed (stacks #'knots-removed)
                                   :reparameterized-freed
                                   (nf-freed-later (many #'reparameterized) '(#:n_gprcap) '#:n_enurbs)
                                   :knots-removed-freed
                                   (nf-freed-later (many #'knots-removed) '(#:n_tooccl) '#:n_enurbs)))
                          (after (mapcar #'middle kept)))
                     (cond ((not (eq judged :ok)) judged)
                           ((equalp before after) :ok)
                           (t (list :kept-before before :after after)))))
                 (input-stacks
                   (let* ((kept-curve (extended))
                          (kept-loft (spine-loft))
                          (probe #'(lambda ()
                                     (list (middle kept-curve)
                                           (on-surface (the-object kept-loft native-surface)))))
                          (before (funcall probe))
                          (judged (nf-offenders
                                   :extended-curve (stacks #'extended)
                                   :spine-loft (stacks #'(lambda ()
                                                           (the-object (spine-loft) native-surface)))))
                          (after (progn (collect) (funcall probe))))
                     (cond ((not (eq judged :ok)) judged)
                           ((equalp before after) :ok)
                           (t (list :kept-before before :after after)))))
                 (c11-stacks
                   (let* ((kept (c11-surface))
                          (before (on-surface kept))
                          (judged (nf-offenders
                                   :made (stacks #'c11-surface)
                                   :freed (nf-freed-later (many #'c11-surface) '(#:n_fitslb)
                                                          '#:n_enurbs)))
                          (after (progn (collect) (on-surface kept))))
                     (cond ((not (eq judged :ok)) judged)
                           ((and (every #'3d-point? before) (equalp before after)) :ok)
                           (t (list :kept-before before :after after)))))
                 (subsurface-stacks
                   (let* ((owned-by-sheet (stacks-owned-by sheet))
                          (kept (subsurface))
                          (before (on-surface kept))
                          (judged (nf-offenders
                                   :new-surface
                                   (let ((owned (stacks-owned-by kept)))
                                     (if (= owned 5) :ok (list :stacks-the-new-surface-owns owned)))
                                   :surface-cut-from
                                   (let ((gained (- (stacks-owned-by sheet) owned-by-sheet)))
                                     (if (zerop gained) :ok (list :stacks-it-gained gained)))
                                   :freed (nf-freed-later (many #'subsurface) '(#:n_inurbs) '#:n_enurbs)))
                          (after (progn (collect) (on-surface kept))))
                     (cond ((not (eq judged :ok)) judged)
                           ((and (every #'3d-point? before) (equalp before after)) :ok)
                           (t (list :kept-before before :after after)))))
                 (poly-breps
                   (let ((present? (nf-symbol '#:delete-iwpolybrep-present?)))
                     (cond ((not (and present? (fboundp present?)))
                            ;; an smlib system with nothing to give a poly brep back with
                            (let ((made (first (nf-calls (many #'poly-brep)
                                                         '(#:brep-to-poly-brep-conversion)))))
                              (list :made made :freed 0 :wanted (floor made 2))))
                           ;; a kernel library from before the entry
                           ((not (funcall present?)) :ok)
                           (t (let* ((kept (poly-brep))
                                     (before (mesh kept))
                                     (judged (nf-freed-later (many #'poly-brep)
                                                             '(#:brep-to-poly-brep-conversion)
                                                             '#:delete-iwpolybrep))
                                     (after (progn (collect) (mesh kept))))
                                (cond ((not (eq judged :ok)) judged)
                                      ((and (first before) (every #'3d-point? (first before))
                                            (equalp before after))
                                       :ok)
                                      (t (list :kept-before before :after after)))))))))
            (list :intersection-points-copied intersection-points
                  :new-curve-stacks-owned new-curve-stacks
                  :input-stacks-released input-stacks
                  :c11-surface-stacks-owned c11-stacks
                  :subsurface-stacks-owned subsurface-stacks
                  :poly-breps-freed poly-breps))))))

(defun nf-c-call (name &rest types-and-arguments)
  "Calls the C function NAME through CFFI, which is looked for when this is
called and not when it is read: TYPES-AND-ARGUMENTS as for cffi:foreign-funcall,
the type of the answer last."
  (eval (list* (find-symbol (string '#:foreign-funcall) (find-package :cffi))
               name types-and-arguments)))

(defun nf-c-output (function)
  "The text written to file descriptor 1, the C standard output, while
FUNCTION, of no arguments, ran, as one string; or nil where it cannot be
caught (no CFFI, or a C library without dup, dup2, creat, close and fflush).
The descriptor is pointed at a file for the length of the call and put back
however the call is left.  Both the Lisp's and C's buffers are flushed before
and C's after, so that what is caught is what was written meanwhile."
  (let ((cffi (find-package :cffi)))
    (when (and cffi
               (let ((find (find-symbol (string '#:foreign-symbol-pointer) cffi)))
                 (and find (fboundp find)
                      (every #'(lambda (name) (ignore-errors (funcall find name)))
                             '("dup" "dup2" "creat" "close" "fflush")))))
      (let* ((file (merge-pathnames (format nil "nf-c-output-~a-~a.txt" (get-universal-time)
                                            (random 1000000))
                                    (glisp:temporary-folder)))
             (null-pointer (funcall (find-symbol (string '#:null-pointer) cffi)))
             (kept nil) (text nil))
        (finish-output *standard-output*)
        (nf-c-call "fflush" :pointer null-pointer :int)
        (setq kept (nf-c-call "dup" :int 1 :int))
        (when (>= kept 0)
          (let ((descriptor (nf-c-call "creat" :string (namestring file) :int #o600 :int)))
            (if (< descriptor 0)
                (nf-c-call "close" :int kept :int)
                (unwind-protect
                     (progn
                       (nf-c-call "dup2" :int descriptor :int 1 :int)
                       (nf-c-call "close" :int descriptor :int)
                       (unwind-protect (funcall function)
                         (finish-output *standard-output*)
                         (nf-c-call "fflush" :pointer null-pointer :int)
                         (nf-c-call "dup2" :int kept :int 1 :int)
                         (nf-c-call "close" :int kept :int))
                       (setq text (with-open-file (in file :external-format :latin-1)
                                    (let* ((characters (make-string (file-length in)))
                                           (end (read-sequence characters in)))
                                      (subseq characters 0 end)))))
                  (ignore-errors (delete-file file))))))
        text))))

(defun nf-leftover-checks (kernel)
  "Plist of *nf-leftover-cases*: what the rounds before 2026-12-05's fourth
left undone."
  (if (not (let ((read (nf-symbol '#:read-tarraypoint3d))) (and read (fboundp read))))
      (loop for key in *nf-leftover-cases* append (list key :ok))
      (let* ((cubic (list (make-point 0 0 0) (make-point 1 2 0) (make-point 3 2 0) (make-point 4 0 0)))
             ;; the cubic on those four points, written as a quartic
             (raised (destructuring-bind (p0 p1 p2 p3) cubic
                       (flet ((mix (a share-a b share-b)
                                (add-vectors (scalar*vector share-a a) (scalar*vector share-b b))))
                         (make-object 'b-spline-curve :geometry-kernel kernel :degree 4
                                      :control-points (list p0 (mix p0 1/4 p1 3/4) (mix p1 1/2 p2 1/2)
                                                            (mix p2 3/4 p3 1/4) p3)))))
             (raised-native (the-object raised native-curve))
             (box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
             (box-brep (the-object box %native-brep%)))
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (stacks (function)
                   (nf-stacks-judged (nf-stacks-counts function)))
                 (beziers (&rest keys)
                   (apply #'kernel-call '#:nurbs-to-beziers raised-native nil 3 :inherited nil raised nil
                          keys))
                 (many (function)
                   #'(lambda () (dotimes (n 20) (funcall function))))
                 (close-to? (number wanted)
                   (and (numberp number) (< (abs (- number wanted)) 1d-6)))
                 (merge-breps (operation &rest solids)
                   (kernel-call '#:merge-breps :breps solids :operation operation))
                 (tree-volume (operation &rest solids)
                   (the-object (make-object 'surf::boolean-tree :geometry-kernel kernel
                                            :breps solids :operation operation)
                               volume)))
          (let* ((reduced-curve-beziers
                   (let* ((answered (handler-case (the-object raised native-beziers)
                                      (error (condition)
                                        (list :signaled (remove #\Newline (format nil "~a" condition))))))
                          (points (and (vectorp answered) (= (length answered) 1) (aref answered 0))))
                     (cond ((not (vectorp answered)) answered)
                           ((not (and (= (length points) 4)
                                      (every #'(lambda (point wanted)
                                                 (coincident-point? point wanted :tolerance 1d-6))
                                             points cubic)))
                            (list :beziers (length answered) :control-points points))
                           (t (nf-offenders
                               :stacks (stacks #'beziers)
                               ;; each call frees the Beziers' own stacks at once
                               :freed (nf-freed-later (many #'(lambda () (beziers :control-points-only? t)))
                                                      '(#:n_toocdr) '#:n_enurbs :direct 1))))))
                 (mesh-arrays
                   (let* ((poly-brep (kernel-call '#:make-poly-brep box-brep
                                                  :dCHTol 0.1 :dCrvTessAngle 15.0 :dSrfTessAngle 15.0))
                          (mesh #'(lambda () (kernel-call '#:poly-brep-get-brep-mesh poly-brep))))
                     (nf-offenders
                      :read (nf-arrays-judged (nf-array-counts mesh))
                      :read-that-signals
                      (nf-arrays-judged (nf-array-counts mesh :fail '#:extract-tarrayulong)
                                        :error? t))))
                 (failed-merge
                   (let* ((near (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                             :center (make-point 1 1 1)))
                          (third (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                              :center (make-point -1 1 -1)))
                          (thin (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3
                                             :height 1d-9))
                          ;; the number of no operation the kernel knows, under a name
                          ;; made for it and bound only while it is asked for
                          (no-operation (intern (glisp:upcase "boolean-operation#no-such-operation")
                                                (find-package :smlib)))
                          (null-pointer (funcall (find-symbol (string '#:null-pointer)
                                                              (find-package :cffi)))))
                     (dolist (solid (list near third thin))
                       (the-object solid %native-brep%))
                     (nf-collect)
                     (nf-offenders
                      :operation-refused
                      (progv (list no-operation) (list 1000)
                        (nf-arrays-judged
                         (nf-array-counts #'(lambda () (merge-breps :no-such-operation box near third)))
                         :error? t))
                      :boolean-failed
                      (destructuring-bind (made deleted signaled?)
                          (nf-array-counts #'(lambda () (merge-breps :union box thin)))
                        (if (and (= made 1) (= deleted 1))
                            :ok
                            (list :arrays-made made :deleted deleted :signaled signaled?)))
                      :not-a-brep
                      (multiple-value-bind (counts signaled?)
                          (nf-calls #'(lambda () (merge-breps :union box near raised))
                                    '(#:iwbrep-copy #:delete-iwbrep
                                      #:new-tarraybrepp #:delete-tarraybrepp))
                        (destructuring-bind (copies copies-deleted arrays arrays-deleted) counts
                          (if (and signaled? (= copies 2) (>= copies-deleted 2)
                                   (= arrays arrays-deleted))
                              :ok
                              (list :signaled signaled? :copies copies :deleted copies-deleted
                                    :arrays arrays :arrays-deleted arrays-deleted))))
                      ;; the kernel entry is not to be reached: were it, it is
                      ;; made to answer that it failed, and is not called
                      :no-breps
                      (multiple-value-bind (counts signaled?)
                          (nf-calls #'(lambda () (merge-breps :union)) '(#:new-tarraybrepp)
                                    :instead (list '#:iwbrep-merge-breps null-pointer))
                        (if (and signaled? (equal counts '(0)))
                            :ok
                            (list :signaled signaled? :arrays-made (first counts))))
                      :booleans-after
                      (let ((union (tree-volume :union box near third))
                            (intersection (tree-volume :intersection box near)))
                        (if (and (close-to? union 60) (close-to? intersection 6))
                            :ok
                            (list :union union :intersection intersection))))))
                 (poly-brep-quiet
                   (let* ((answered nil)
                          (written (nf-c-output
                                    #'(lambda ()
                                        (setq answered
                                              (multiple-value-list
                                               (kernel-call '#:make-poly-brep box-brep
                                                            :dCHTol 0.1 :dCrvTessAngle 15.0
                                                            :dSrfTessAngle 15.0))))))
                          (lamina-edges (second answered))
                          ;; an smlib system that asks the library for the count
                          (asks? (nf-symbol '#:*lamina-edges-unanswered*)))
                     (cond ((null written) :ok)
                           ;; a kernel library from before it answered the count
                           ((and asks? (null lamina-edges)) :ok)
                           ;; an smlib system from before it asked is judged
                           ;; by the output alone
                           ((and (not (search "Lamina" written))
                                 (or (not asks?) (eql lamina-edges 0)))
                            :ok)
                           (t (list :lamina-edges-answered lamina-edges
                                    :written (string-trim '(#\Newline #\Space)
                                                          (subseq written 0 (min 60 (length written))))))))))
            (list :reduced-curve-beziers reduced-curve-beziers
                  :mesh-arrays-deleted mesh-arrays
                  :failed-merge-released failed-merge
                  :poly-brep-quiet poly-brep-quiet))))))

(defun nf-dirty-foreign-stack ()
  "Fills 64 kilobytes of the stack that foreign variables are made on with
bytes of all ones, where CFFI is there to do it with, and gives them back: a
variable made there afterwards starts out as all ones and not, as it does in
a process that has made few of them, as whatever was there.  That is in no
way a promise of the Lisp's, only what SBCL does; where it does something
else the variable starts as it would have."
  (let ((cffi (find-package :cffi)))
    (when cffi
      (eval `(,(find-symbol (string '#:with-foreign-object) cffi) (bytes :unsigned-char 65536)
               (dotimes (n 65536)
                 (setf (,(find-symbol (string '#:mem-aref) cffi) bytes :unsigned-char n) 255))))
      t)))

(defun nf-int-written (function name position)
  "Two values: what FUNCTION, of no arguments, answered, as the list of its
values, or :signaled when it ended in an error; and the C int found, each
time the smlib function named NAME returned meanwhile, in the variable it
had been handed the address of as its argument number POSITION, counted from
0, the newest first.  NAME is put back as it was before this returns."
  (let* ((symbol (nf-symbol name))
         (original (fdefinition symbol))
         (read (find-symbol (string '#:mem-ref) (find-package :cffi)))
         (written nil) (answer nil))
    (unwind-protect
         (progn
           (nf-set-definitions (fdefinition symbol)
                 #'(lambda (&rest arguments)
                     (multiple-value-prog1 (apply original arguments)
                       (push (funcall read (nth position arguments) :int) written))))
           (setq answer (handler-case (multiple-value-list (funcall function))
                          (error () :signaled))))
      (nf-set-definitions (fdefinition symbol) original))
    (values answer written)))

(defun nf-fifth-round-checks (kernel)
  "Plist of *nf-fifth-round-cases*: what 2026-12-05's fourth round listed and
left."
  (if (not (let ((delete (nf-symbol '#:delete-merge-breps-array))) (and delete (fboundp delete))))
      (loop for key in *nf-fifth-round-cases* append (list key :ok))
      (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
             (box-brep (the-object box %native-brep%))
             ;; in the plane z = 0, and not in it
             (flat (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                :control-points (list (make-point 0 0 0) (make-point 1 2 0)
                                                      (make-point 3 2 0) (make-point 4 0 0))))
             (bent (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                :control-points (list (make-point 0 0 0) (make-point 1 2 1)
                                                      (make-point 3 2 -1) (make-point 4 0 2))))
             (origin (make-point 0 0 0))
             (up (make-vector 0 0 1))
             (near (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                :center (make-point 1 1 1)))
             (third (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4
                                 :center (make-point -1 1 -1)))
             ;; of degree 4, so that its native curve owns more than one stacks
             (fitted (make-object 'fitted-curve :geometry-kernel kernel :degree 4
                                  :points (list (make-point 0 0 0) (make-point 1 2 0)
                                                (make-point 2 3 1) (make-point 3 2 0)
                                                (make-point 4 0 0) (make-point 5 -1 1)
                                                (make-point 6 0 0))))
             (tolerances (let ((united (make-object 'united-solid :geometry-kernel kernel
                                                    :brep box :other-brep near)))
                           (list :approximation-tolerance (the-object united approximation-tolerance)
                                 :angle-tolerance (the-object united angle-tolerance))))
             (null-pointer (and (find-package :cffi)
                                (funcall (find-symbol (string '#:null-pointer) (find-package :cffi))))))
        ;; the natives of what the cases work on are made before anything is counted
        (dolist (curve (list flat bent))
          (the-object curve native-curve-iw))
        (dolist (solid (list near third))
          (the-object solid %native-brep%))
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (on-plane (curve wanted)
                   (nf-dirty-foreign-stack)
                   (multiple-value-bind (answer written)
                       (nf-int-written #'(lambda ()
                                           (kernel-call '#:curve-on-plane? curve origin up
                                                        :distance-tolerance 1d-6))
                                       '#:iwcurve-on-plane? 4)
                     (if (and (listp answer) (eq (first answer) wanted)
                              (eql (first written) (if wanted 1 0)))
                         :ok
                         (list :answered (if (listp answer) (first answer) answer)
                               :kernel-wrote (first written)))))
                 (dropped (point tolerance)
                   (nf-dirty-foreign-stack)
                   (multiple-value-bind (answer written)
                       (nf-int-written #'(lambda ()
                                           (kernel-call '#:get-curve-dropped-point flat point
                                                        :distance-tolerance tolerance))
                                       '#:iwcurve-get-dropped-point 4)
                     (if (and (listp answer) (integerp (first written))
                              (eq (null (first answer)) (zerop (first written))))
                         :ok
                         (list :answered answer :kernel-wrote (first written)))))
                 (close-to? (number wanted)
                   (and (numberp number) (< (abs (- number wanted)) 1d-6)))
                 (closed-boolean (operation first &rest others)
                   (apply #'kernel-call '#:closed-boolean-operation
                          :first-brep first :rest-breps others :operation operation tolerances))
                 (failing-from (count function)
                   ;; the kernel entry answers that it failed, and is not
                   ;; called, from its call number COUNT on
                   (let* ((entry (nf-symbol '#:closed-boolean))
                          (original (fdefinition entry))
                          (calls 0))
                     (unwind-protect
                          (progn
                            (nf-set-definitions (fdefinition entry)
                                  #'(lambda (&rest arguments)
                                      (if (>= (incf calls) count)
                                          null-pointer
                                          (apply original arguments))))
                            (funcall function))
                       (nf-set-definitions (fdefinition entry) original))))
                 (copies-released (function &key (at-least 0) (error? t))
                   ;; :ok when FUNCTION ended in an error and at least as
                   ;; many breps were deleted meanwhile as copies were
                   ;; made, less the ones the kernel itself deleted
                   (nf-collect)
                   (multiple-value-bind (counts signaled?)
                       (nf-calls function '(#:iwbrep-copy #:delete-iwbrep))
                     (destructuring-bind (copies deleted) counts
                       (cond ((and (not signaled?) (eq error? :either)) :ok)
                             ((and signaled? (>= copies at-least) (>= deleted (- copies at-least))) :ok)
                             (t (list :signaled signaled? :copies copies :deleted deleted)))))))
          (let* ((kernel-booleans
                   (if (not (find-package :cffi))
                       :ok
                       (nf-offenders
                        :tolerances-updated
                        (progn
                          (nf-dirty-foreign-stack)
                          (multiple-value-bind (answer written)
                              (nf-int-written #'(lambda ()
                                                  (kernel-call '#:brep-validate-and-update-tolerances
                                                               box-brep))
                                              '#:iwbrep-validate-and-update-tolerances 2)
                            (if (and (listp answer) (member (second answer) '(0 1))
                                     (eql (second answer) (first written)))
                                :ok
                                (list :answered (if (listp answer) (second answer) answer)
                                      :kernel-wrote (first written)))))
                        :validated-solid
                        (progn
                          (nf-dirty-foreign-stack)
                          (let ((updated? (handler-case
                                              (the-object (make-object 'validated-solid
                                                                       :geometry-kernel kernel :brep box)
                                                          tolerances-updated?)
                                            (error () :signaled))))
                            (if (member updated? '(nil t))
                                :ok
                                (list :tolerances-updated? updated?))))
                        :curve-on-plane (on-plane flat t)
                        :curve-off-plane (on-plane bent nil)
                        ;; the kernel is not held to which drop succeeds,
                        ;; only the answer to what the kernel said
                        :dropped-point-below (dropped (make-point 2 1 0) 10.0)
                        :dropped-point-far (dropped (make-point 2 50 0) 0.001))))
                 (failed-boolean
                   (if (not null-pointer)
                       :ok
                       (let (;; the kernel's slice operation (usd-brep,
                             ;; inc/SmCoreTypes.h).  An smlib system that
                             ;; does not name it yet is given the name with
                             ;; the kernel's number, 10, for as long as it is
                             ;; asked for; one that does is left as it is
                             (slice (intern (glisp:upcase "iw-boolean-operation-type#slice") (find-package :smlib))))
                         (nf-offenders
                          :kernel-refuses
                          (progv (if (boundp slice) nil (list slice)) (list 10)
                            (copies-released #'(lambda () (closed-boolean :slice box near))
                                             :error? :either))
                          :first-operation-fails
                          (copies-released #'(lambda ()
                                               (failing-from 1 #'(lambda ()
                                                                   (closed-boolean :union box near third)))))
                          ;; the first operation deletes one copy itself
                          :second-operation-fails
                          (copies-released #'(lambda ()
                                               (failing-from 2 #'(lambda ()
                                                                   (closed-boolean :union box near third))))
                                           :at-least 1)
                          :separate-fails
                          (progn
                            (nf-collect)
                            (multiple-value-bind (counts signaled?)
                                (nf-calls #'(lambda ()
                                              (apply #'kernel-call '#:closed-boolean-separate-operation
                                                     :first-brep box :other-brep near tolerances))
                                          '(#:iwbrep-copy #:delete-iwbrep)
                                          :instead (list '#:closed-boolean-separate null-pointer))
                              (destructuring-bind (copies deleted) counts
                                (if (and signaled? (= copies 2) (>= deleted 2))
                                    :ok
                                    (list :signaled signaled? :copies copies :deleted deleted)))))
                          :not-a-brep
                          (copies-released #'(lambda () (closed-boolean :union box near flat)))
                          :no-other-breps
                          (copies-released #'(lambda () (closed-boolean :union box)))
                          :booleans-after
                          (let ((union (the-object (make-object 'united-solid :geometry-kernel kernel
                                                                :brep box :other-brep (list near third))
                                                   volume))
                                (difference (the-object (make-object 'subtracted-solid
                                                                     :geometry-kernel kernel
                                                                     :brep box :other-brep (list near third))
                                                        volume))
                                (intersection (the-object (make-object 'intersected-solid
                                                                       :geometry-kernel kernel
                                                                       :brep box :other-brep near)
                                                          volume)))
                            (if (and (close-to? union 60) (close-to? difference 12)
                                     (close-to? intersection 6))
                                :ok
                                (list :union union :difference difference
                                      :intersection intersection)))))))
                 (reduced-curve-stacks
                   (let (;; a curve the kernel makes of a brep's edge owns no stacks
                         (edge-native (kernel-call '#:kernel-native-curve
                                                   (the-object box (edges 0))))
                         (fitted-native (the-object fitted native-curve)))
                     (nf-offenders
                      :curve-owning-none
                      (nf-stacks-judged
                       (nf-stacks-counts #'(lambda ()
                                             (kernel-call '#:reduce-curve-degree edge-native 1d-2))))
                      :curve-owning-several
                      (nf-stacks-judged
                       (nf-stacks-counts #'(lambda ()
                                             (kernel-call '#:reduce-curve-degree fitted-native 1d-3))))
                      :beziers-of-such-a-curve
                      (let ((beziers (handler-case (the-object fitted native-beziers)
                                       (error () :signaled))))
                        (if (and (typep beziers 'sequence) (plusp (length beziers)))
                            :ok
                            (list :native-beziers beziers))))))
                 (native-read-quiet
                   (let ((file (namestring (glisp:temporary-file :extension "iwp")))
                         (read nil))
                     (unwind-protect
                          (progn
                            (kernel-call '#:write-native-file file :breps (list box) :quiet? t)
                            (let* ((text (nf-c-output
                                          #'(lambda ()
                                              (setq read (kernel-call '#:read-native-file file
                                                                      :quiet? t)))))
                                   (breps (length (getf read :breps))))
                              (cond ((/= breps 1) (list :breps-read breps))
                                    ((plusp (length text)) (list :printed text))
                                    (t :ok))))
                       (when (probe-file file) (delete-file file))))))
            (list :kernel-booleans-read kernel-booleans
                  :failed-boolean-released failed-boolean
                  :reduced-curve-stacks reduced-curve-stacks
                  :native-read-quiet native-read-quiet))))))

(defun nf-cut-file (from to fraction)
  "Writes the first FRACTION of the bytes of the file FROM to the file TO, and
answers TO."
  (with-open-file (in from :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (floor (* fraction (file-length in))) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      (with-open-file (out to :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
        (write-sequence bytes out))
      to)))

(defun nf-sixth-round-checks (kernel)
  "Plist of *nf-sixth-round-cases*: what 2026-12-05's fifth round listed and
left."
  (if (not (let ((delete (nf-symbol '#:delete-merge-breps-array))) (and delete (fboundp delete))))
      (loop for key in *nf-sixth-round-cases* append (list key :ok))
      (let* ((boxes (loop for center in (list (make-point 0 0 0) (make-point 1 1 1) (make-point -1 1 -1))
                          collect (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3
                                               :height 4 :center center)))
             (curves (loop for degree in '(2 3)
                           collect (make-object 'b-spline-curve :geometry-kernel kernel :degree degree
                                                :control-points (list (make-point 0 0 0) (make-point 1 2 1)
                                                                      (make-point 3 2 -1) (make-point 4 0 2)
                                                                      (make-point 5 1 0)))))
             (surfaces (loop for height in '(0 1)
                             collect (make-object 'b-spline-surface :geometry-kernel kernel
                                                  :u-degree 1 :v-degree 1
                                                  :control-points
                                                  (list (list (make-point 0 0 0) (make-point 0 1 0))
                                                        (list (make-point 1 0 0) (make-point 1 1 height))
                                                        (list (make-point 2 0 1) (make-point 2 1 1))))))
             (file (namestring (glisp:temporary-file :extension "iwp")))
             (cuts (loop for n from 1 to 4 collect (format nil "~a-cut-~d" file n)))
             (arrays '(#:delete-tarraycurvep #:delete-tarraysurfacep
                       #:delete-tarraylong #:delete-tarraybrepp))
             (entry (nf-symbol '#:iwbrepdata-read-part-from-file))
             (original (fdefinition entry))
             ;; the curves, surfaces and breps the kernel entry left in the
             ;; arrays at each read that failed
             (left-in-all nil))
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (in-array (extract array)
                   (count-if-not (nf-symbol '#:null-pointer-p) (funcall (nf-symbol extract) array)))
                 (failed-read (file)
                   (nf-collect)
                   (let ((left nil))
                     (unwind-protect
                          (progn
                            (nf-set-definitions (fdefinition entry)
                                  #'(lambda (context name curves surfaces trees breps format)
                                      (let ((status (funcall original context name curves surfaces
                                                             trees breps format)))
                                        (setq left (list (in-array '#:extract-tarraycurvep curves)
                                                         (in-array '#:extract-tarraysurfacep surfaces)
                                                         (in-array '#:extract-tarraybrepp breps)))
                                        status)))
                            (multiple-value-bind (counts signaled?)
                                (nf-calls #'(lambda () (kernel-call '#:read-native-file file :quiet? t))
                                          (append arrays '(#:delete-iwcurve #:delete-iwsurface
                                                           #:delete-iwbrep)))
                              (push left left-in-all)
                              ;; a finalizer may delete a native of before in
                              ;; the meantime, so at least what was left
                              (if (and signaled? left
                                       (equal (subseq counts 0 4) '(1 1 1 1))
                                       (every #'>= (subseq counts 4) left))
                                  :ok
                                  (list :signaled signaled? :left left :deleted counts))))
                       (nf-set-definitions (fdefinition entry) original)))))
          (unwind-protect
               (progn
                 (kernel-call '#:write-native-file file :curves curves :surfaces surfaces
                              :breps boxes :quiet? t)
                 (loop for cut in cuts
                       for fraction in '(1/50 1/5 1/2 9/10)
                       do (nf-cut-file file cut fraction))
                 (list
                  :failed-native-read-released
                  (nf-offenders
                   :no-such-file (failed-read (format nil "~a-not-there" file))
                   :cut-at-a-fiftieth (failed-read (first cuts))
                   :cut-at-a-fifth (failed-read (second cuts))
                   :cut-at-a-half (failed-read (third cuts))
                   :cut-at-nine-tenths (failed-read (fourth cuts))
                   ;; between them the cut files leave some of each kind
                   :something-was-left
                   (let ((totals (reduce #'(lambda (a b) (mapcar #'+ a b)) (remove nil left-in-all)
                                         :initial-value '(0 0 0))))
                     (if (every #'plusp totals) :ok (list :curves-surfaces-breps-left totals)))
                   :brep-not-sewn
                   (multiple-value-bind (counts signaled?)
                       (nf-calls #'(lambda ()
                                     (kernel-call '#:read-native-file file :quiet? t
                                                  :sew-and-shrink-breps? t))
                                 arrays
                                 :instead (list '#:iwbrep-sew-and-orient 1001))
                     (if (and signaled? (equal counts '(1 1 1 1)))
                         :ok
                         (list :signaled signaled? :arrays-deleted counts)))
                   :read-after
                   (let* ((read (handler-case (kernel-call '#:read-native-file file :quiet? t)
                                  (error () nil)))
                          (got (list (length (getf read :curves)) (length (getf read :surfaces))
                                     (length (getf read :breps)))))
                     (if (equal got '(2 2 3)) :ok (list :curves-surfaces-breps got))))))
            (dolist (name (cons file cuts))
              (when (probe-file name) (delete-file name))))))))

(defun nf-kernel-brep-file (brep file)
  "True when the kernel wrote BREP, a brep object, to FILE as a brep file of
its own format.  The smlib system has no entry for that: the kernel's
SmBrep::WriteToFile is called by its C++ name as GCC spells it, with the
file type for text and a new file asked for.  Nil where that cannot be done
(no CFFI, a library that spells the name another way)."
  (ignore-errors
    (and (eql (nf-c-call "_ZNK6SmBrep11WriteToFileEPKc10SmFileTypeiid"
                         :pointer (the-object brep %native-brep%) :string file
                         :int 0 :int 1 :int 0 :double 0d0 :unsigned-long)
              (symbol-value (nf-symbol '#:iw-ok)))
         (probe-file file)
         t)))

(defun nf-brep-file-checks (kernel box)
  ":ok, or what is not, for :brep-file-read-released.  BOX is a box-solid."
  (let* ((file (namestring (glisp:temporary-file :extension "brep")))
         (cut (format nil "~a-cut" file))
         (part (format nil "~a-part" file))
         (nowhere (format nil "~a-no-such-file" file)))
    (labels ((reader (file)
               (make-object 'surf::brep-reader :geometry-kernel kernel :file-name file))
             (faces (file)
               (handler-case (the-object (reader file) faces number-of-elements)
                 (error () :signaled)))
             (wanted (got want)
               (if (equal got want) :ok (list :got got :wanted want))))
      (unwind-protect
           (if (not (nf-kernel-brep-file box file))
               :ok
               (progn
                 (nf-cut-file file cut 0.5)
                 (funcall (nf-symbol '#:write-native-file) kernel part :breps (list box) :quiet? t)
                 (nf-offenders
                  :read (wanted (faces file) 6)
                  :freed-later
                  (nf-freed-later #'(lambda ()
                                      (dotimes (n 20) (the-object (reader file) %native-brep%)))
                                  '(#:iwbrep-readfromfile) '#:delete-iwbrep)
                  :no-such-file (wanted (faces nowhere) :signaled)
                  :cut-short (wanted (faces cut) :signaled)
                  :not-a-brep-file (wanted (faces part) :signaled)
                  :error-says-file
                  (let ((text (handler-case (progn (the-object (reader nowhere) %native-brep%) "")
                                (error (condition) (princ-to-string condition)))))
                    (if (search nowhere text) :ok (list :error-text text))))))
        (dolist (name (list file cut part))
          (when (probe-file name) (delete-file name)))))))

(defun nf-seventh-round-checks (kernel)
  "Plist of *nf-seventh-round-cases*: what 2026-12-05's sixth round listed and
left."
  (if (not (let ((delete (nf-symbol '#:delete-merge-breps-array))) (and delete (fboundp delete))))
      (loop for key in *nf-seventh-round-cases* append (list key :ok))
      (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
             (curve (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
                                 :control-points (list (make-point 0 0 0) (make-point 1 2 1)
                                                       (make-point 3 2 -1) (make-point 4 0 2))))
             (surface (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
                                   :control-points (list (list (make-point 0 0 0) (make-point 0 1 0))
                                                         (list (make-point 1 0 0) (make-point 1 1 1)))))
             (file (namestring (glisp:temporary-file :extension "iwp")))
             (nowhere (format nil "~a-no-such-directory/part.iwp" file))
             (made '(#:make-tarraycurvep #:make-tarraysurfacep #:make-tarraylong #:make-tarraybrepp))
             (deleted '(#:delete-tarraycurvep #:delete-tarraysurfacep
                        #:delete-tarraylong #:delete-tarraybrepp)))
        (labels ((kernel-call (name &rest arguments)
                   (apply (nf-symbol name) kernel arguments))
                 (write-to (file &rest keys)
                   (apply #'kernel-call '#:write-native-file file :curves (list curve)
                          :surfaces (list surface) :breps (list box) :quiet? t keys))
                 (released (function signals? &key instead)
                   ;; :ok when FUNCTION ended as SIGNALS? says and every
                   ;; array made while it ran was deleted
                   (multiple-value-bind (counts signaled?)
                       (nf-calls function (append made deleted) :instead instead)
                     (let ((made (subseq counts 0 4)) (deleted (subseq counts 4)))
                       (if (and (eq (not signaled?) (not signals?)) (equal made deleted))
                           :ok
                           (list :signaled signaled? :made made :deleted deleted))))))
          (unwind-protect
               (progn
                 ;; the natives of the three, and whatever a first write
                 ;; makes once, are made before anything is counted
                 (write-to file)
                 (delete-file file)
                 (list
                  :failed-native-write-released
                  (nf-offenders
                   :no-such-directory (released #'(lambda () (write-to nowhere)) t)
                   :bad-status (released #'(lambda () (write-to file)) t
                                         :instead (list '#:iwbrepdata-write-part-to-file 1001))
                   :no-such-file-type (released #'(lambda () (write-to file :file-type :no-such-type)) t)
                   :error-says-status-and-file
                   (let ((text (handler-case (progn (write-to nowhere) "")
                                 (error (condition) (princ-to-string condition)))))
                     (if (and (search "1001" text) (search nowhere text))
                         :ok
                         (list :error-text text)))
                   :good-write
                   (progn
                     (when (probe-file file) (delete-file file))
                     (nf-offenders
                      :arrays (released #'(lambda () (write-to file)) nil)
                      :read-back
                      (let* ((read (handler-case (kernel-call '#:read-native-file file :quiet? t)
                                     (error () nil)))
                             (got (list (length (getf read :curves)) (length (getf read :surfaces))
                                        (length (getf read :breps)))))
                        (if (equal got '(1 1 1)) :ok (list :curves-surfaces-breps got))))))
                  :brep-file-read-released (nf-brep-file-checks kernel box)))
            (when (probe-file file) (delete-file file)))))))

(defun nf-merged-brep-checks (kernel)
  ":ok, or what is not, for :merged-brep-released."
  (let ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
        (apart (make-object 'box-solid :geometry-kernel kernel :width 1 :length 1 :height 1
                            :center (make-point 10 0 0))))
    (labels ((native (&rest keys)
               ;; the native brep of a new merged-brep of the two boxes,
               ;; the object itself kept by nothing
               (the-object (apply #'make-object 'surf::merged-brep :geometry-kernel kernel
                                  :breps (list box apart) keys)
                           %native-brep%))
             (facts (native-brep)
               ;; faces and volume as the kernel answers them now, through
               ;; a new object
               (handler-case
                   (let ((brep (make-object 'surf::brep :geometry-kernel kernel
                                            :%native-brep% native-brep)))
                     (list (the-object brep faces number-of-elements) (the-object brep volume)))
                 (error () :signaled)))
             (right? (facts faces volume)
               (and (consp facts)
                    (eql (first facts) faces)
                    (<= (abs (- (second facts) volume)) (* 1d-9 volume))))
             (freed-later (function)
               (nf-freed-later function '(#:iwbrep-copy) '#:delete-iwbrep)))
      (nf-offenders
       :merged (let ((facts (handler-case (facts (native)) (error () :signaled))))
                 (if (right? facts 12 25) :ok (list :got facts :wanted '(12 25))))
       :freed-later (freed-later #'(lambda () (dotimes (n 20) (native))))
       :not-sewn-freed-later
       (freed-later #'(lambda () (dotimes (n 20) (native :sew-tolerances nil))))
       :failed-merge-freed-later
       (freed-later #'(lambda ()
                        (dotimes (n 20)
                          (nf-calls #'native nil :instead (list '#:iwbrep-merge-brep 1001)))))
       :copy-freed-later
       (freed-later #'(lambda ()
                        (dotimes (n 20) (funcall (nf-symbol '#:brep-copy) kernel box))))
       :kept-usable
       (let ((kept nil))
         (dotimes (n 20) (push (handler-case (native) (error () nil)) kept))
         (dotimes (n 20) (handler-case (native) (error () nil)))
         (dotimes (n 3) (nf-collect))
         (let ((wrong (count-if-not #'(lambda (native-brep)
                                        (and native-brep (right? (facts native-brep) 12 25)))
                                    kept)))
           (if (zerop wrong) :ok (list :wrong wrong :of (length kept)))))
       :boxes-as-they-were
       (let ((facts (list (facts (the-object box %native-brep%))
                          (facts (the-object apart %native-brep%)))))
         (if (and (right? (first facts) 6 24) (right? (second facts) 6 1))
             :ok
             (list :got facts)))))))

(defun nf-planar-face-checks (kernel)
  ":ok, or what is not, for :planar-face-curves-released."
  (labels ((lines (&rest points)
             ;; the closed loop of lines through POINTS, each line's own
             ;; native data made, so that only copies are counted later
             (let ((curves (mapcar #'(lambda (from to)
                                       (make-object 'linear-curve :geometry-kernel kernel
                                                    :start from :end to))
                                   points (append (rest points) (list (first points))))))
               (dolist (curve curves curves)
                 (the-object curve native-curve)
                 (the-object curve native-curve-iw))))
           (planar (&rest keys)
             ;; a new planar trimmed-surface-2 with its brep made
             (let ((surface (apply #'make-object 'surf::trimmed-surface-2 :geometry-kernel kernel
                                   :planar? t keys)))
               (the-object surface brep %native-brep%)
               surface))
           (facts (native-brep)
             ;; faces and area as the kernel answers them now, through a new
             ;; object
             (handler-case
                 (let ((brep (make-object 'surf::brep :geometry-kernel kernel
                                          :%native-brep% native-brep)))
                   (list (the-object brep faces number-of-elements) (the-object brep area)))
               (error () :signaled)))
           (right? (facts)
             (and (consp facts) (eql (first facts) 1) (<= (abs (- (second facts) 2)) 1d-9)))
           (counted (function names &key (signaled? nil) instead)
             ;; :ok when none of the smlib functions NAMES was called while
             ;; FUNCTION ran and it ended in an error exactly when SIGNALED?
             (dotimes (n 2) (nf-collect))
             (multiple-value-bind (counts signaled)
                 (nf-calls function names :instead instead)
               (if (and (every #'zerop counts) (eq (not signaled) (not signaled?)))
                   :ok
                   (list :calls (mapcar #'(lambda (name count) (list (string name) count))
                                        names counts)
                         :signaled signaled))))
           (refused (island)
             ;; :ok when the face is refused and every copy made of ISLAND's
             ;; curves is deleted before the error is passed on
             (dotimes (n 2) (nf-collect))
             (nf-balanced #'(lambda () (planar :island island))
                          '#:new-iwbsplinecurve '#:delete-iwcurve :error? t)))
    (let* ((square (lines (make-point 0 0 0) (make-point 2 0 0) (make-point 2 1 0) (make-point 0 1 0)))
           (bent (lines (make-point 0 0 0) (make-point 2 0 0) (make-point 2 1 1) (make-point 0 1 0)))
           (inner (lines (make-point 0.5 0.25 0) (make-point 1 0.25 0)
                         (make-point 1 0.75 0) (make-point 0.5 0.75 0)))
           (ground (make-object 'planar-surface :geometry-kernel kernel
                                :p00 (make-point -1 -1 0) :p01 (make-point -1 3 0)
                                :p10 (make-point 4 -1 0) :p11 (make-point 4 3 0)))
           (failures (nf-symbol '#:*native-free-failures*))
           (failed-before (symbol-value failures))
           (kept (handler-case (the-object (planar :island square) brep %native-brep%)
                   (error () nil))))
      (the-object ground native-surface)
      (the-object ground native-surface-iw)
      (nf-offenders
       :face-made (if (and kept (right? (facts kept))) :ok (list :got (and kept (facts kept))))
       ;; the brep's from now on: none of the copies is deleted here
       :face-keeps-its-curves
       (counted #'(lambda () (planar :island square)) '(#:delete-iwcurve #:delete-iwbsplinecurve))
       :open-loop-curves-deleted (refused (butlast square))
       :not-in-one-plane-curves-deleted (refused bent)
       :holes-refused-first
       (counted #'(lambda () (planar :island square :holes (list inner) :basis-surface ground))
                '(#:new-iwbsplinecurve #:new-iwbsplinesurface #:new-iwbrep) :signaled? t)
       :basis-not-copied
       (counted #'(lambda () (planar :island square :basis-surface ground))
                '(#:new-iwbsplinesurface))
       ;; a face that fails after its curves passed the kernel's first
       ;; step: the curves are left as they are, here untouched, and go
       ;; back by this test's hand
       :later-failure-leaves-curves
       (let ((copies (mapcar #'(lambda (curve)
                                 (funcall (nf-symbol '#:make-b-spline-curve*) kernel
                                          (surf::kernel-native-curve kernel curve)
                                          :schedule-finalization? nil))
                             square))
             (brep (funcall (nf-symbol '#:make-brep) kernel)))
         (unwind-protect
              (counted #'(lambda ()
                           (funcall (nf-symbol '#:create-planar-face) kernel brep copies 1.0d-3))
                       '(#:delete-iwcurve #:delete-iwbsplinecurve)
                       :signaled? t
                       :instead (list '#:iwbrep-createplanarfacewith3dcurves 1001))
           (mapc (nf-symbol '#:delete-iwcurve) copies)))
       :kept-face-usable
       (progn (dotimes (n 3) (nf-collect))
              (if (and kept (right? (facts kept))) :ok (list :got (and kept (facts kept)))))
       :no-free-failed
       (let ((failed (- (symbol-value failures) failed-before)))
         (if (zerop failed) :ok (list :failed-frees failed)))))))

(defun nf-brep-from-regions-checks (kernel)
  ":ok, or what is not, for :brep-from-regions-released."
  (let* ((box (make-object 'box-solid :geometry-kernel kernel :width 2 :length 3 :height 4))
         (apart (make-object 'box-solid :geometry-kernel kernel :width 1 :length 1 :height 1
                             :center (make-point 10 0 0)))
         (own (first (funcall (nf-symbol '#:get-non-infinite-regions) kernel box)))
         (other (first (funcall (nf-symbol '#:get-non-infinite-regions) kernel apart)))
         (names '(#:iwbrep-copy #:delete-iwbrep #:new-tarrayregionp #:delete-tarrayregionp)))
    (labels ((from-regions (&rest regions)
               (funcall (nf-symbol '#:make-brep-from-regions) kernel box regions))
             (facts (native-brep)
               ;; faces and volume as the kernel answers them now, through
               ;; a new object
               (handler-case
                   (let ((brep (make-object 'surf::brep :geometry-kernel kernel
                                            :%native-brep% native-brep)))
                     (list (the-object brep faces number-of-elements) (the-object brep volume)))
                 (error () :signaled)))
             (right? (facts)
               (and (consp facts) (eql (first facts) 6) (<= (abs (- (second facts) 24)) 24d-9)))
             (refused (&rest regions)
               ;; :ok when the call ends in an error with every copy of the
               ;; brep and every array of regions it made deleted
               (dotimes (n 2) (nf-collect))
               (multiple-value-bind (counts signaled?)
                   (nf-calls #'(lambda () (apply #'from-regions regions)) names)
                 (destructuring-bind (copies deleted arrays arrays-deleted) counts
                   (if (and signaled? (>= deleted copies) (= arrays arrays-deleted))
                       :ok
                       (list :brep-copies copies :deleted deleted :arrays arrays
                             :arrays-deleted arrays-deleted :signaled signaled?))))))
      (nf-offenders
       :made (let ((facts (handler-case (facts (from-regions own)) (error () :signaled))))
               (if (right? facts) :ok (list :got facts)))
       :arrays-deleted
       (multiple-value-bind (counts signaled?) (nf-calls #'(lambda () (from-regions own)) names)
         (destructuring-bind (copies deleted arrays arrays-deleted) counts
           (declare (ignore deleted))
           (if (and (not signaled?) (= copies 1) (plusp arrays) (= arrays arrays-deleted))
               :ok
               (list :brep-copies copies :arrays arrays :arrays-deleted arrays-deleted
                     :signaled signaled?))))
       :other-region-refused (refused other)
       :other-region-among-own-refused (refused own other)
       :freed-later
       (nf-freed-later #'(lambda () (dotimes (n 20) (from-regions own)))
                       '(#:iwbrep-copy) '#:delete-iwbrep)
       :kept-usable
       (let ((kept nil))
         (dotimes (n 20) (push (handler-case (from-regions own) (error () nil)) kept))
         (dotimes (n 20) (handler-case (from-regions own) (error () nil)))
         (dotimes (n 3) (nf-collect))
         (let ((wrong (count-if-not #'(lambda (native-brep)
                                        (and native-brep (right? (facts native-brep))))
                                    kept)))
           (if (zerop wrong) :ok (list :wrong wrong :of (length kept)))))
       :box-as-it-was
       (let ((facts (facts (the-object box %native-brep%))))
         (if (right? facts) :ok (list :got facts)))))))

(defun nf-eighth-round-checks (kernel)
  "Plist of *nf-eighth-round-cases*: what 2026-12-06's seventh round listed
and left."
  (if (not (let ((delete (nf-symbol '#:delete-merge-breps-array))) (and delete (fboundp delete))))
      (loop for key in *nf-eighth-round-cases* append (list key :ok))
      (list :merged-brep-released (nf-merged-brep-checks kernel)
            :planar-face-curves-released (nf-planar-face-checks kernel)
            :brep-from-regions-released (nf-brep-from-regions-checks kernel))))

(define-object smlib-natives-freed-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((and (wk-kernel) (nf-judged-here?)) (the checks))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *nf-cases* append (list key answer))))))

   (checks
    (let* ((before-volume (the kept volume))
           (before-drilled (the drilled volume))
           (start (nf-freed)))
      (nf-build-and-drop (the kernel) *nf-solids*)
      ;; Finalizers run when the Lisp gets to them: collect until enough
      ;; frees are in, for at most about ten seconds.
      (do ((tries 0 (1+ tries)))
          ((or (>= (- (nf-freed) start) (floor *nf-solids* 2)) (>= tries 40)))
        (nf-collect))
      (let ((freed (- (nf-freed) start)))
        (append
         (list :natives-freed
               (if (>= freed (floor *nf-solids* 2))
                   :ok
                   (list :freed freed :of *nf-solids*))
               :kept-solid
               ;; asked afresh of the kernel, not read from the slots' caches
               (let ((volume (the-object (make-object 'subtracted-solid :geometry-kernel (the kernel)
                                                      :brep (the kept) :other-brep (the pin))
                                         volume)))
                 (if (and (= (the kept volume) before-volume)
                          (<= (abs (- volume before-drilled)) (* 1d-9 before-drilled)))
                     :ok
                     (list :volume volume :before before-drilled))))
         (nf-stacks-checks)
         (nf-failed-free-checks)
         (nf-array-checks (the kernel))
         (nf-review-checks (the kernel))
         (nf-ownership-checks (the kernel))
         (nf-leftover-checks (the kernel))
         (nf-fifth-round-checks (the kernel))
         (nf-sixth-round-checks (the kernel))
         (nf-seventh-round-checks (the kernel))
         (nf-eighth-round-checks (the kernel)))))))

  :hidden-objects
  ((kept :type 'box-solid :geometry-kernel (the kernel)
         :width 20 :length 20 :height 10)
   (pin :type 'cylinder-solid :geometry-kernel (the kernel)
        :radius 3 :length 12
        :orientation (alignment :top (the (face-normal-vector :rear))))
   (drilled :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the kept) :other-brep (the pin))))

(register-test-definition 'smlib-natives-freed-test)
