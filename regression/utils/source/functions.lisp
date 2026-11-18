;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-utils)


(defvar *gdl-test-definitions* nil)

(defvar *seed-files-hash* (make-hash-table))
(defvar *input-directories-hash* (make-hash-table))


(defun register-test-definition* (symbol &key source-pathname)
  (when source-pathname
    (let ((seed-data-file
            (make-pathname
             :name (string-downcase symbol) :type "seed"
             :directory (pathname-directory
                         (merge-pathnames "../seed-data/" source-pathname))
             :defaults source-pathname)))
      (ensure-directories-exist seed-data-file)
      ;;(with-open-file (out seed-data-file :direction :output :if-exists :supersede :if-does-not-exist :create) (print nil out))
      (setf (gethash symbol *seed-files-hash*) seed-data-file)
      (setf (gethash symbol *input-directories-hash*)
            (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../inputs/" seed-data-file)))))
  (pushnew symbol *gdl-test-definitions*))


(defun compute-seed-data-pathname (load-path &key (system :regression))

  (let* ((load-base (make-pathname :defaults (asdf:output-file 'asdf:compile-bundle-op system)
                                   :name nil :type nil))
         (enough-pathname (uiop:enough-pathname load-path load-base)))

    (print-variables load-path load-base enough-pathname )
    
    (merge-pathnames enough-pathname (glisp:system-home system))))




(defmacro register-test-definition (symbol)
  `(register-test-definition*
    ,symbol :source-pathname (glisp:source-pathname)))


#+nil
(defmacro register-test-definition (symbol)
  `(register-test-definition*
    ,symbol :source-pathname (glisp:source-pathname)
                             ;;
                             ;; Have to find the path more explicitly for sbcl because
                             ;; of apparently missing *source-pathname* functionality.
                             ;;
    #+sbcl (compute-seed-data-pathname *load-pathname*)))
  

#+nil
(defun register-test-definition (symbol)
  (pushnew symbol *gdl-test-definitions*))


(defun get-regression-data (symbol)
  (multiple-value-list (the-object (make-object symbol) :regression-test-data)))

(defun get-regression-data-from-object (object)
  (multiple-value-list (the-object object :regression-test-data)))

(defun test-object (object)
  (ensure-same (get-seed-data (the-object object type)) (get-regression-data-from-object object) :test 'equivalent-data))

(defun seed-test-data (symbol)
  (let ((*print-length* nil))
    (with-open-file (out (gethash symbol *seed-files-hash*)
		         :direction :output
		         :if-exists :supersede
		         :if-does-not-exist :create
                         :external-format :utf-8)
      (print (get-regression-data symbol) out))))


#+nil
(defun seed-all-test-data (&key (times 1))
  (dolist (symbol *gdl-test-definitions*)
    (format t "Seeding data ~afor ~s...~%" 
	    (if (= times 1) "" (format nil "with stress-test of ~a iterations " times))  symbol)
    (dotimes (n times) (seed-test-data symbol) (when (> times 1) (glisp:gc-full)))))


(defun seed-all-test-data ()
  (dolist (symbol *gdl-test-definitions*)
    (format t "Seeding data for ~s...~%" symbol)
    (with-error-handling (:timeout 20) (seed-test-data symbol))))

(defun seed-readtable ()
  "The readtable seeds are read with.  A seed is printed by whichever Lisp
seeded it, and an ANSI image (CCL, SBCL ...) prints T, NIL and every other
symbol in upper case.  Allegro's modern mode reads names as written, so
there NIL would be a symbol named \"NIL\" rather than the empty list, and T
not the true value: every seed holding either failed against the very
same data (make-keyword, raster-render-test, 2026-11-16).  On a modern
image the seed is read downcased, which gives T and NIL their own names;
strings, characters and |escaped| names are untouched, and other symbols
are compared without regard to case anyway (equivalent-symbols), so a seed
written in either case reads the same."
  (let ((readtable (copy-readtable *readtable*)))
    #+allegro
    (when (eq excl:*current-case-mode* :case-sensitive-lower)
      (setf (readtable-case readtable) :downcase))
    readtable))

(defun get-seed-data (symbol)
  (let ((seed-file (gethash symbol *seed-files-hash*)))
    (if (and seed-file (probe-file seed-file))
	(with-open-file (in seed-file
			    :direction :input
			    :if-does-not-exist nil
			    ;;:external-format :utf-8
			    )
	  (print-variables seed-file)
	  ;; seeds are printed by images whose default is double-float, so
	  ;; their doubles carry no exponent marker
	  (let (*read-eval* (*readtable* (seed-readtable))
		(*read-default-float-format* 'double-float))
	    (read in)))
	(error "No seed file for ~a~%" symbol))))

(defun read-all-seed-data ()
  (dolist (symbol *gdl-test-definitions*)
    (format t "  ~s~%" symbol)
    (get-seed-data symbol))
  t)



(defun read-all-regression-data ()
  (dolist (symbol *gdl-test-definitions*)
    (format t "  ~s~%" symbol)
    (get-regression-data symbol))
  t)


(defun add-regression-test (symbol)
  (let ((lift:*test-evaluate-when-defined?* nil)
        (test
         (format nil 
                 "(lift:addtest (gdl-lift-utils::gdl-regression-tests) ~s (lift:ensure-same (gdl-lift-utils::get-seed-data '~s) (gdl-lift-utils::get-regression-data '~s) :test 'gdl-lift-utils::equivalent-data))" symbol symbol symbol)))
    (eval (read-from-string test))))



(defvar *regression-test-report* nil)
(defparameter *passed-report-size* 64)
(defvar *regression-tests-result* nil)
(defvar *regression-test-result* nil)

(defun run-regression-tests (&key (print-length 10))
  (let ((lift:*test-print-test-case-names* t)
	(lift:*lift-debug-output* *standard-output*)
	(lift:*test-break-on-errors?* nil)
	(lift:*test-break-on-failures?* nil)
	(*print-length* print-length))
    #+allegro (glisp:close-old-areas)
    (setq *regression-test-report*
      (with-output-to-string (out)
	(lift:describe-test-result (lift:run-tests :suite 'gdl-regression-tests
						   :report-pathname (merge-pathnames "gdl-regression-tests-result.txt"
										     (user-homedir-pathname))) out)))
    #+allegro (glisp:open-old-areas)

    (setq *regression-tests-result* lift:*test-result*)
    (if (< (length *regression-test-report*) *passed-report-size*)
	*regression-test-report*
      "Some test failed check variable gdl-lift-utils::*regression-test-report* for details")))



(defun run-regression-tests-pass-fail (&key (print-length 10))
  (< (length (run-regression-tests :print-length print-length)) *passed-report-size*))

#+nil
(defun run-regression-test (symbol &key (print-length 10))
  (let ((lift:*test-print-test-case-names* t)
	(lift:*lift-debug-output* *standard-output*)
	(lift:*test-break-on-errors?* nil)
	(lift:*test-break-on-failures?* nil)
	#+allegro (*chain-beziers-for-display?* t)
	(*print-length* print-length)
	(lift:*lift-report-pathname* (merge-pathnames "gdl-regression-test-result.txt"
						      (user-homedir-pathname))))
    (setq *regression-test-result* (lift:run-test :suite 'gdl-regression-tests :test-case symbol))
    (with-output-to-string (out)
      (lift:describe-test-result *regression-test-result* out))))

(defun list-failures()
  (when lift:*test-result*
    (mapcar 'lift::test-method (lift:failures lift:*test-result*))))

(defun list-errors()
  (when lift:*test-result*
        (mapcar 'lift::test-method (lift:errors lift:*test-result*))))

(defun seed-failures()
  (when lift:*test-result*
    (mapcar #'(lambda (failure)
		(format t "Seeding ~a ...~%" (lift::test-method failure))
		(seed-test-data (intern (symbol-name (lift::test-method failure)) :gdl-lift-tests)))
	    (lift:failures lift:*test-result*)))
  nil)

;;
;; Comparing a test's data with its seed.  Until 2026-11-18 this was
;; equivalent-lists and equivalent-atoms, which flattened both sides
;; (dropping every NIL and all nesting) and called two numbers equal by
;; their absolute values within 11, or within 10 percent above 100.
;;

(defparameter *seed-tolerance* 1d-9
  "Number. Two numbers of a seed and its data agree when
|a-b| <= *seed-tolerance* * max(1, |a|, |b|): an absolute floor below
magnitude 1 and a relative tolerance above it.  Two rationals must be =.")

(defun equivalent-numbers (a b)
  (if (and (rationalp a) (rationalp b))
      (= a b)
      (<= (abs (- a b)) (* *seed-tolerance* (max 1 (abs a) (abs b))))))

(defun equivalent-symbols (a b)
  "Same package, same name but for case: one seed serves both case modes."
  (and (eq (symbol-package a) (symbol-package b))
       (string-equal (symbol-name a) (symbol-name b))))

(defun equivalent-data (seed data)
  "True when DATA matches SEED: the same shape, numbers within
*seed-tolerance* (equivalent-numbers), symbols by equivalent-symbols,
strings by string=, everything else by equal."
  (cond ((and (numberp seed) (numberp data)) (equivalent-numbers seed data))
        ((and (consp seed) (consp data))
         (loop (unless (equivalent-data (pop seed) (pop data)) (return nil))
               (unless (and (consp seed) (consp data))
                 (return (equivalent-data seed data)))))
        ((and (symbolp seed) (symbolp data)) (equivalent-symbols seed data))
        ((and (stringp seed) (stringp data)) (string= seed data))
        ((and (vectorp seed) (vectorp data))
         (and (= (length seed) (length data)) (every #'equivalent-data seed data)))
        ((and (arrayp seed) (arrayp data))
         (and (equal (array-dimensions seed) (array-dimensions data))
              (loop for i below (array-total-size seed)
                    always (equivalent-data (row-major-aref seed i)
                                            (row-major-aref data i)))))
        (t (equal seed data))))

(defun quick-test (symbol &key (times 100) (report-interval 10) (warmup-runs 0)
			       (output-stream *trace-output*))
  (stress-test symbol 
	       :times times :report-interval report-interval
	       :warmup-runs warmup-runs :output-stream output-stream))

(defun stress-test (symbol &key (times 1000) (report-interval 100) (warmup-runs 100)
				(output-stream *trace-output*))
  
  (dotimes (n warmup-runs)
    (the-object (make-object (glisp:intern symbol :gdl-lift-tests)) regression-test-data))
  
  (multiple-value-bind (mem1-prev mem2-prev) (glisp:get-mem-info)
    (let ((mem1-orig mem1-prev) (mem2-orig mem2-prev))
      (dotimes (n times)
	(when (and (not (zerop n)) (zerop (mod n report-interval)))
	  (format output-stream "Processing iteration ~a...~%" n)
	  (multiple-value-bind (mem1 mem2) (glisp:get-mem-info)
	    (when (or (/= mem1 mem1-prev)(/= mem2 mem2-prev))
	      (format output-stream "
Memory status changed from: ~a/~a to
                            ~a/~a~%" mem1-prev mem2-prev mem1 mem2))
	    (setq mem1-prev mem1 mem2-prev mem2)))
	(the-object (make-object (intern symbol :gdl-lift-tests)) regression-test-data) 
	(glisp:gc-scavenge)
        )
      
      (glisp:gc-full)
      
      (format output-stream "Summary For test def ~a:~%~%" symbol) 
      
      (multiple-value-bind (mem1 mem2) (glisp:get-mem-info)
	(if (or (/= mem1 mem1-orig)
		(/= mem2 mem2-orig))
	    (format output-stream "
Cumulative memory change from ~a/~a to
                              ~a/~a for a diff of 
                              ~a/~a~%"
		    mem1-orig 
		    mem2-orig 
		    mem1 
		    mem2 
		    (- mem1 mem1-orig) 
		    (- mem2 mem2-orig))
	  (format output-stream "*** Memory status unchanged. ***~%~%"))))))

(defun stress-tests (&key (symbols *gdl-test-definitions*)
			  (times 100)
			  (report-interval 10)
			  (warmup-runs 10)
			  ;;(outfile (format nil "~~/~a.out" (gwl::iso-time (get-universal-time))))
			  )
  
  ;;(with-open-file (out outfile :direction :output :if-exists :supersede 
  ;;:if-does-not-exist :create))

  (let ((out *trace-output*))
    (dolist (symbol symbols)
      (format out "Running Stresstests for ~a...~%~%" symbol)
      (with-error-handling (:error? t :timeout 300)
	(stress-test symbol 
		     :times times 
		     :report-interval report-interval
		     :warmup-runs warmup-runs
		     :output-stream out)))))




