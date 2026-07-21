;;;; kb-throughput-ab.lisp -- throughput A/B: structural thread-safety vs
;;;; with-response-lock stopgap, on a shared tree.  Session 4+ of the
;;;; structural thread-safety task; see gendl-kb-referencing-thread-safety-design.md.
;;;;
;;;; Legacy condition: compile this file with *compile-structural-thread-safety?* NIL
;;;; and run with :lock? t (replicates gwl:with-response-lock discipline).
;;;; Structural condition: set both gendl flags T, recompile+reload, run :lock? nil.

(in-package :gdl-user)

(define-object tp-leaf ()
  :input-slots (ix base)
  :computed-slots
  ((value (let ((acc (+ (the base) (the ix))))
            (dotimes (i 200 acc)
              (setq acc (mod (+ (* acc 31) i) 1000003)))))))

(define-object tp-tree ()
  :input-slots ((n-leaves 100) (base 42 :settable))
  :objects
  ((elems :type 'tp-leaf
           :sequence (:size (the n-leaves))
           :ix (the-child index)
           :base (the base))))

(defun tp-expected (base ix)
  (let ((acc (+ base ix)))
    (dotimes (i 200 acc)
      (setq acc (mod (+ (* acc 31) i) 1000003)))))

(defun tp-request (tree n-leaves reads state)
  (let ((acc 0))
    (dotimes (i reads acc)
      (let ((ix (mod (incf (car state) 7919) n-leaves)))
        (incf acc (the-object tree (elems ix) value))))))

(defun tp-run (&key (workers 6) (requests 5000) (reads 20) (set-every 200)
                 (lock? nil) (n-leaves 100))
  (let* ((tree (make-object 'tp-tree :n-leaves n-leaves))
         (lock (when lock? (bt2:make-lock)))
         (totals (make-array workers :initial-element 0))
         (errors (make-array workers :initial-element nil))
         (set-count 0))
    (dotimes (i n-leaves) (the-object tree (elems i) value)) ; warm before timing
    (let ((start (get-internal-real-time)))
      (let ((threads
              (loop for w below workers collect
                (let ((w w))
                  (bt2:make-thread
                   (lambda ()
                     (handler-case
                         (let ((state (cons (* w 1009) nil)))
                           (dotimes (r requests)
                             (when (and (zerop w) (plusp set-every)
                                        (zerop (mod (1+ r) set-every)))
                               (if lock
                                   (bt2:with-lock-held (lock)
                                     (the-object tree (set-slot! :base (+ 42 (incf set-count)))))
                                   (the-object tree (set-slot! :base (+ 42 (incf set-count))))))
                             (if lock
                                 (bt2:with-lock-held (lock)
                                   (incf (aref totals w) (tp-request tree n-leaves reads state)))
                                 (incf (aref totals w) (tp-request tree n-leaves reads state)))))
                       (serious-condition (c)
                         (setf (aref errors w) (format nil "~a" c)))))
                   :name (format nil "tp-worker-~d" w))))))
        (mapc #'bt2:join-thread threads))
      (let* ((elapsed (/ (- (get-internal-real-time) start)
                         internal-time-units-per-second))
             (total-reads (* workers requests reads))
             (final-base (+ 42 set-count)))
        (list :workers workers :lock? lock?
              :structural gendl::*run-with-structural-thread-safety?*
              :elapsed (float elapsed)
              :total-reads total-reads
              :reads-per-sec (round total-reads (max elapsed 1/1000))
              :sets set-count
              :errors (remove nil (coerce errors 'list))
              :consistent (loop for i below n-leaves
                                always (= (the-object tree (elems i) value)
                                          (tp-expected final-base i))))))))
