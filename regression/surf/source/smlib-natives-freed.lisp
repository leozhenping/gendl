;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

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
;; system is from before their own counts existed, and the array cases
;; where it is from before with-native-array.
;;

(defparameter *nf-cases* '(:natives-freed :kept-solid
                           :stacks-counted-once :stacks-freed-once
                           :failed-free-others-run :failed-free-reported
                           :subdivide-array-deleted :subdivide-array-deleted-on-error
                           :loft-array-deleted :loft-array-deleted-on-error
                           :planar-face-array-deleted-on-error
                           :brep-parts-arrays-deleted :brep-parts-arrays-deleted-on-error
                           :one-call-arrays-deleted))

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
                     (setf (fdefinition name)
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
      (mapc #'(lambda (name original) (setf (fdefinition name) original)) names originals))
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
         (nf-array-checks (the kernel)))))))

  :hidden-objects
  ((kept :type 'box-solid :geometry-kernel (the kernel)
         :width 20 :length 20 :height 10)
   (pin :type 'cylinder-solid :geometry-kernel (the kernel)
        :radius 3 :length 12
        :orientation (alignment :top (the (face-normal-vector :rear))))
   (drilled :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the kept) :other-brep (the pin))))

(register-test-definition 'smlib-natives-freed-test)
