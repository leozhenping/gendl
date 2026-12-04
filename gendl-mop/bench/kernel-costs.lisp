;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; What the object kernel itself costs, on the classic kernel and on
;;;; the MOP kernel, from one source.  No geometry: plain objects,
;;;; numbers, a chain of children and a sequence of them.  Load this
;;;; file in a Gendl image nobody else is using:
;;;;
;;;;     gdl-ccl -n -b --load gendl-mop/bench/kernel-costs.lisp
;;;;     gdl-sbcl --non-interactive --load gendl-mop/bench/kernel-costs.lisp
;;;;
;;;; It compiles kernel-costs-model.lisp, the file beside it, once with
;;;; gdl:*kernel* :classic and once with :mop (each into a package named
;;;; for its kernel, the fasls in the temporary directory), checks that
;;;; the two kernels give the same answers on the model, and only then
;;;; times them.  The model file's opening comment says what each
;;;; measure is.
;;;;
;;;; A measure is run *WARMUPS* times unrecorded and then *RUNS* times;
;;;; the figure reported is the MEDIAN of those runs, in nanoseconds an
;;;; operation, with the fastest and slowest run beside it in the
;;;; detailed listing.  The heap is collected before each run's setup,
;;;; outside the timed part.  The two kernels take turns measure by
;;;; measure.  Memory is the bytes still in use after a full collection
;;;; with the objects held, less the bytes before they were made.
;;;;
;;;; The run ends with a table in Markdown, classic against MOP with the
;;;; ratio, and one readable form of all the figures.  In the
;;;; environment, GENDL_BENCH_RUNS sets the number of timed runs
;;;; (default 7) and GENDL_BENCH_SCALE divides the sizes of the repeated
;;;; loops (default 1; 10 for a quick look).  The deep chain stays 1,000
;;;; levels and the wide tree 10,000 children at any scale; GENDL_BENCH_DEEP
;;;; and GENDL_BENCH_WIDE set those, to see how a cost grows with size.
;;;;
;;;; This file is a measurement, not a test: it fails only when the
;;;; kernels disagree or something signals.

(defpackage #:gendl-kernel-costs
  (:use #:common-lisp)
  (:export #:*runs* #:*warmups* #:*scale* #:scaled #:*deep-levels* #:*wide-children*
           #:measure #:measure-bytes #:full-gc))

(in-package #:gendl-kernel-costs)

(defun environment-integer (name default)
  (let ((text (uiop:getenv name)))
    (or (and text (ignore-errors (parse-integer text))) default)))

(defparameter *runs* (max 1 (environment-integer "GENDL_BENCH_RUNS" 7)))
(defparameter *warmups* 2)
(defparameter *scale* (max 1 (environment-integer "GENDL_BENCH_SCALE" 1)))
(defparameter *deep-levels* (max 1 (environment-integer "GENDL_BENCH_DEEP" 1000)))
(defparameter *wide-children* (max 1 (environment-integer "GENDL_BENCH_WIDE" 10000)))

(defparameter *results* nil
  "One entry a measure and kernel: (key kernel unit median least most).")

(defparameter *directory*
  (make-pathname :name nil :type nil :version nil
                 :defaults (or *load-truename* *default-pathname-defaults*)))

(defun scaled (count)
  (max 1 (floor count *scale*)))

(defun full-gc ()
  #+sbcl (sb-ext:gc :full t)
  #+ccl (ccl:gc)
  #+allegro (excl:gc t)
  nil)

(defun used-bytes ()
  "Bytes of heap in use, or nil where this file does not know how to ask."
  #+sbcl (sb-kernel:dynamic-usage)
  #+ccl (values (ccl::%usedbytes))
  #-(or sbcl ccl) nil)

(defun median (numbers)
  (let* ((sorted (sort (copy-list numbers) #'<))
         (count (length sorted))
         (middle (floor count 2)))
    (if (oddp count)
        (nth middle sorted)
        (/ (+ (nth (1- middle) sorted) (nth middle sorted)) 2))))

(defun record (key kernel unit figures)
  (push (list key kernel unit
              (float (median figures) 1d0)
              (float (reduce #'min figures) 1d0)
              (float (reduce #'max figures) 1d0))
        *results*)
  (format t "~&  ~24a ~8a ~14,1f ~a  (least ~,1f, most ~,1f)~%"
          key kernel (float (median figures) 1d0) unit
          (float (reduce #'min figures) 1d0) (float (reduce #'max figures) 1d0))
  (finish-output))

(defun now-ns ()
  "A monotonic clock in nanoseconds.  Not get-internal-real-time: SBCL
reads that from a coarse clock that steps every few milliseconds."
  #+sbcl (multiple-value-bind (seconds nanoseconds)
             (sb-unix:clock-gettime sb-unix:clock-monotonic)
           (+ (* seconds 1000000000) nanoseconds))
  #+ccl (ccl:current-time-in-nanoseconds)
  #-(or sbcl ccl) (* (get-internal-real-time)
                     (/ 1000000000 internal-time-units-per-second)))

(defun measure (kernel key operations setup run)
  "Time RUN, a function of what SETUP answers, which performs OPERATIONS
operations.  SETUP is called before every run and is not timed."
  (let ((figures nil))
    (dotimes (n (+ *warmups* *runs*))
      (full-gc)
      (let* ((state (funcall setup))
             (start (now-ns)))
        (funcall run state)
        (let ((elapsed (- (now-ns) start)))
          (when (>= n *warmups*)
            (push (/ elapsed operations) figures)))))
    (record key kernel "ns/op" figures)))

(defvar *held* nil
  "What a memory measure made, held here so that nothing but this
variable decides how long it lives.")

(defun measure-bytes (kernel key count make)
  "Bytes kept by what MAKE answers, for each of COUNT things it holds."
  (when (used-bytes)
    (let ((figures nil))
      (dotimes (n 5)
        (setq *held* nil)
        (full-gc) (full-gc)
        (let ((before (used-bytes)))
          (setq *held* (funcall make))
          (full-gc) (full-gc)
          (push (/ (- (used-bytes) before) count) figures)))
      (setq *held* nil)
      (record key kernel "bytes" figures))))

;;; the model, once a kernel

(defparameter *kernels* '(:classic :mop))

(defun kernel-package (kernel)
  (find-package (concatenate 'string (symbol-name '#:gendl-kernel-costs-) (symbol-name kernel))))

(defun kernel-function (kernel name)
  (symbol-function (find-symbol (symbol-name name) (kernel-package kernel))))

(defun load-model (kernel)
  (let ((gdl:*kernel* kernel)
        (source (merge-pathnames "kernel-costs-model.lisp" *directory*))
        (fasl (merge-pathnames (format nil "kernel-costs-model-~(~a~)-~a.~a"
                                       kernel (glisp:unique-name "bench")
                                       (pathname-type (compile-file-pathname "x.lisp")))
                               (uiop:temporary-directory))))
    (multiple-value-bind (output warnings? failure?) (compile-file source :output-file fasl)
      (declare (ignore warnings?))
      (when (or (null output) failure?)
        (error "kernel-costs-model.lisp did not compile under ~s" kernel))
      (load output)
      (ignore-errors (delete-file output)))))

(defun report ()
  (let ((keys nil))
    (dolist (entry (reverse *results*))
      (pushnew (first entry) keys))
    (setq keys (reverse keys))
    (format t "~&~%~a ~a, ~a, ~d timed runs a measure (median), scale ~d, ~
               deep ~d, wide ~d~%~%"
            (lisp-implementation-type) (lisp-implementation-version)
            (machine-type) *runs* *scale* *deep-levels* *wide-children*)
    (format t "| measure | unit | classic | mop | mop / classic |~%|---|---|---:|---:|---:|~%")
    (dolist (key keys)
      (flet ((entry (kernel)
               (find-if (lambda (entry) (and (eq (first entry) key) (eq (second entry) kernel)))
                        *results*)))
        (let ((classic (entry :classic)) (mop (entry :mop)))
          (when (and classic mop)
            (format t "| ~(~a~) | ~a | ~,1f | ~,1f | ~:[-~;~:*~,2f~] |~%"
                    key (third classic) (fourth classic) (fourth mop)
                    (and (plusp (fourth classic)) (/ (fourth mop) (fourth classic))))))))
    (format t "~%~s~%"
            (list :lisp (lisp-implementation-type) :version (lisp-implementation-version)
                  :runs *runs* :scale *scale*
                  :results (reverse *results*)))
    (finish-output)))

(defun run ()
  (dolist (kernel *kernels*)
    (load-model kernel))
  ;; the same answers first
  (let ((answers (mapcar (lambda (kernel) (funcall (kernel-function kernel '#:answers)))
                         *kernels*)))
    (format t "~&answers under ~s: ~s~%" (first *kernels*) (first answers))
    (unless (every (lambda (other) (equal other (first answers))) (rest answers))
      (error "The kernels disagree: ~{~%  ~s~}" (mapcar #'list *kernels* answers)))
    (format t "~&the kernels agree on ~d answers~%" (length (first answers))))
  ;; then the costs, the kernels taking turns
  (dolist (measure (funcall (kernel-function (first *kernels*) '#:measures)))
    (dolist (kernel *kernels*)
      (funcall (kernel-function kernel '#:run-measure) kernel measure)))
  (report))

;;; The deep chain's first demand nests about two thousand demands, one
;;; inside the other (down the chain for REACH, back up it for ORIGIN),
;;; which is more stack than a thread gets by default: the classic
;;; kernel ran out of SBCL's 2 MB at about 165 levels.  So the whole run
;;; is made on a thread with room.

(defparameter *stack-bytes* (* 512 1024 1024))

(defun call-with-deep-stack (function)
  (let* ((outcome nil)
         (body (lambda ()
                 (setq outcome
                       (handler-case (progn (funcall function) :finished)
                         (serious-condition (condition) condition))))))
    #+sbcl
    (progn
      (setf (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned-long)
            *stack-bytes*)
      (sb-thread:join-thread (sb-thread:make-thread body :name "kernel-costs")))
    #+ccl
    (ccl:join-process
     (ccl:process-run-function (list :name "kernel-costs"
                                     :stack-size *stack-bytes*
                                     :vstack-size *stack-bytes*)
                               body))
    #-(or sbcl ccl)
    (funcall body)
    (unless (eq outcome :finished)
      (error "The kernel-costs run did not finish: ~a" outcome))))

(call-with-deep-stack #'run)
