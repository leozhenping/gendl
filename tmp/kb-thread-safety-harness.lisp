;;; -*- mode: lisp; coding: utf-8 -*-
;;;
;;; Characterization harness for KB-referencing thread-safety races.
;;; Design doc: tmp/gendl-kb-referencing-thread-safety-design.md (2026-07-21).
;;;
;;; NO CORE EDITS. This file only INSTALLS a barrier-injected copy of
;;; gendl::add-notify-cons for the dynamic extent of a test, and RESTORES the
;;; original afterward (unwind-protect). It is the runtime equivalent of
;;; trace/advice, used to open the vulnerable read->write window deterministically.
;;;
;;; Loadable into gendl-ccl (CCL, 9080) and gendl-sbcl (SBCL, 9090).

(in-package :gdl-user)

;;; ------------------------------------------------------------------
;;; 1. Reusable cyclic N-thread rendezvous barrier (bt2-based, portable).
;;;    Forces all racing threads to the SAME instant inside the vulnerable
;;;    window (after the read, before the write).
;;; ------------------------------------------------------------------

(defstruct (ts-barrier (:constructor %make-ts-barrier))
  (n 0 :type fixnum)
  (arrived 0 :type fixnum)
  (generation 0 :type fixnum)
  (lock (bt2:make-lock :name "ts-barrier"))
  (cv (bt2:make-condition-variable :name "ts-barrier-cv")))

(defun make-ts-barrier (n) (%make-ts-barrier :n n))

(defun ts-barrier-wait (b &key (timeout 10))
  "Block until N threads have arrived, then release all. TIMEOUT (s) is a
safety valve so a mis-set barrier can never hang the shared image."
  (bt2:with-lock-held ((ts-barrier-lock b))
    (let ((gen (ts-barrier-generation b)))
      (incf (ts-barrier-arrived b))
      (if (>= (ts-barrier-arrived b) (ts-barrier-n b))
          (progn
            (setf (ts-barrier-arrived b) 0)
            (incf (ts-barrier-generation b))
            (bt2:condition-broadcast (ts-barrier-cv b))
            :releaser)
          (let ((deadline (+ (get-internal-real-time)
                             (* timeout internal-time-units-per-second))))
            (loop while (= gen (ts-barrier-generation b))
                  do (let ((remaining (/ (- deadline (get-internal-real-time))
                                         internal-time-units-per-second)))
                       (when (<= remaining 0) (return :timeout))
                       (bt2:condition-wait (ts-barrier-cv b) (ts-barrier-lock b)
                                           :timeout remaining)))
            :waiter)))))

;;; ------------------------------------------------------------------
;;; 2. Window hook + faithful, barrier-injectable copy of add-notify-cons.
;;;
;;; Line-for-line transcription of live gendl::add-notify-cons
;;; (base/rest/source/utilities.lisp:1035), with the three in-place mutations
;;; (steps E/F, G, H of the design doc) rewritten from push/pushnew/setf into an
;;; explicit READ -> hook -> WRITE so a barrier can be dropped into the exact
;;; vulnerable instant. With the hook NIL the semantics are identical to the
;;; original (proven by the A/B faithfulness check in section 4).
;;; ------------------------------------------------------------------

(defvar *ts-anc-hook* nil
  "NIL, or a function of (phase value notify-cons) called INSIDE the
add-notify-cons mutation window. PHASE is one of :e :f :g :h.")

(defun ts-anc-window (phase value notify-cons)
  (let ((hook *ts-anc-hook*))
    (when hook (funcall hook phase value notify-cons))))

(defun add-notify-cons--instrumented (notify-cons value &optional self message)
  ;; --- prologue: verbatim from core (Issue #69 aggregate guard) ---
  (when (and self message)
    (let ((aggregate (gdl-acc::%aggregate% (first notify-cons))))
      (when (and (consp aggregate) (first aggregate)
                 (not (consp (gdl-acc::%aggregate% self))))
        (let ((agg (first aggregate)))
          (if agg
              (let ((num-value (gdl-acc::number-of-elements agg)))
                (when (and (consp num-value)
                           (let ((value (funcall message self)))
                             (not (and (consp value)
                                       (typep (first value) 'gendl::gdl-basis)))))
                  (add-notify-cons--instrumented (list self message) num-value)))
              (let ((error-message (format nil "Invalid internal Gendl data structure: ~s" notify-cons)))
                (ecase gendl::*invalid-aggregate-behavior*
                  (:error (error error-message))
                  (:warn (warn error-message))
                  ((nil) nil))))))))
  ;; --- core mutation, read->hook->write at each vulnerable window ---
  (let ((second (second value)))
    (if (and (listp second) (< (length second) gendl::*dep-hash-threshhold*))
        (let ((matching-sublist (assoc (first notify-cons) (second value))))
          (if matching-sublist
              ;; step E: (pushnew (second notify-cons) (rest matching-sublist))
              (let ((old (cdr matching-sublist))
                    (item (second notify-cons)))
                (ts-anc-window :e value notify-cons)
                (unless (member item old)
                  (setf (cdr matching-sublist) (cons item old))))
              ;; step F: (push (copy-list notify-cons) (second value))
              (let ((old (second value)))
                (ts-anc-window :f value notify-cons)
                (setf (second value) (cons (copy-list notify-cons) old)))))
        (progn
          ;; step G: list -> hash promotion, in place
          (when (listp second)
            (ts-anc-window :g value notify-cons)
            (setf (second value) (gendl::alist-to-hash second)))
          ;; step H: (pushnew (second notify-cons) (gethash (first notify-cons) (second value)))
          (let* ((ht (second value))
                 (key (first notify-cons))
                 (item (second notify-cons))
                 (old (gethash key ht)))
            (ts-anc-window :h value notify-cons)
            (unless (member item old)
              (setf (gethash key ht) (cons item old))))))))

;;; ------------------------------------------------------------------
;;; 3. Install / restore machinery + test KB fixtures.
;;; ------------------------------------------------------------------

(defmacro ts-without-redef-locks (&body body)
  "Allegro locks the gendl package against redefinition; lift the lock for the
dynamic extent of the fdefinition swap. No-op elsewhere."
  #+allegro `(excl:without-package-locks ,@body)
  #-allegro `(progn ,@body))

(defun install-instrumented-anc ()
  "Swap gendl::add-notify-cons's function cell to the instrumented copy,
stashing the original on the symbol's plist. Idempotent."
  (unless (get 'gendl::add-notify-cons 'ts-original-fn)
    (setf (get 'gendl::add-notify-cons 'ts-original-fn)
          (fdefinition 'gendl::add-notify-cons)))
  (ts-without-redef-locks
    (setf (fdefinition 'gendl::add-notify-cons) #'add-notify-cons--instrumented))
  t)

(defun restore-anc ()
  "Restore the original gendl::add-notify-cons."
  (let ((orig (get 'gendl::add-notify-cons 'ts-original-fn)))
    (when orig
      (ts-without-redef-locks
        (setf (fdefinition 'gendl::add-notify-cons) orig))
      (remprop 'gendl::add-notify-cons 'ts-original-fn)
      t)))

(defmacro with-instrumented-anc ((&key hook) &body body)
  "Install the instrumented add-notify-cons with HOOK bound globally (so child
threads see it), run BODY, then ALWAYS reset the hook and restore the original."
  `(progn
     (install-instrumented-anc)
     (setf *ts-anc-hook* ,hook)
     (unwind-protect (progn ,@body)
       (setf *ts-anc-hook* nil)
       (restore-anc))))

;;; --- fixtures: a shared depended-on slot read by N distinct child objects ---

(define-object ts-reader ()
  :input-slots (root-ref (my-tag :na))
  :computed-slots
  ((value (list :reader (the my-tag) (the root-ref shared)))))

(define-object ts-root ()
  :computed-slots
  ((shared 42 :settable)
   (reader-list (list (the r0) (the r1) (the r2) (the r3) (the r4) (the r5))))
  :objects
  ((r0 :type 'ts-reader :root-ref self :my-tag :r0)
   (r1 :type 'ts-reader :root-ref self :my-tag :r1)
   (r2 :type 'ts-reader :root-ref self :my-tag :r2)
   (r3 :type 'ts-reader :root-ref self :my-tag :r3)
   (r4 :type 'ts-reader :root-ref self :my-tag :r4)
   (r5 :type 'ts-reader :root-ref self :my-tag :r5)))

;;; ------------------------------------------------------------------
;;; 4. Assertions, faithfulness check, and the Race B driver.
;;; ------------------------------------------------------------------

;; Same-object fixture: three slots on one root all read shared (exercises the
;; step-E sublist pushnew as well as the step-F alist push).
(define-object ts-multi ()
  :computed-slots
  ((shared 42 :settable)
   (a (list :a (the shared)))
   (b (list :b (the shared)))
   (c (list :c (the shared)))))

(defun ts-slot-cell (root acc-name)
  "The raw value cons stored in ROOT's slot named by ACC-NAME (a gdl-acc string)."
  (slot-value root (glisp:intern (string acc-name) :gdl-acc)))

(defun ts-dependant-set (root acc-name)
  "Set of (object . message-keyword) recorded on ROOT's ACC-NAME notify
structure, reading it directly and handling both the alist and hash forms."
  (let ((notify (second (ts-slot-cell root acc-name)))
        (result '()))
    (flet ((collect (obj messages)
             (dolist (m messages)
               (push (cons obj (make-keyword (string m))) result))))
      (if (hash-table-p notify)
          (maphash #'collect notify)
          (dolist (group notify) (collect (first group) (rest group)))))
    result))

(defun %set-equal (a b)
  (and (= (length a) (length b))
       (null (set-difference a b :test #'equal))
       (null (set-difference b a :test #'equal))))

(defun ts-dependant-labels (root acc-name)
  "Normalize dependants to stable labels so two independently-built trees are
comparable: ts-reader children -> their my-tag; the root itself -> :root."
  (mapcar (lambda (pair)
            (let ((obj (car pair)) (msg (cdr pair)))
              (cons (if (typep obj 'ts-reader) (the-object obj my-tag) :root)
                    msg)))
          (ts-dependant-set root acc-name)))

(defun check-anc-faithfulness ()
  "A/B proof that the instrumented add-notify-cons (hook NIL) records exactly the
same notify structure as the original, on both the F path (distinct objects) and
the E path (same object, distinct messages). Compares by stable labels, since the
two runs necessarily build separate object trees."
  (flet ((run-f ()
           (let ((root (make-object 'ts-root)))
             (the-object root shared)
             (dolist (r (the-object root reader-list)) (the-object r value))
             (ts-dependant-labels root 'shared)))
         (run-e ()
           (let ((root (make-object 'ts-multi)))
             (the-object root shared)
             (the-object root a) (the-object root b) (the-object root c)
             (ts-dependant-labels root 'shared))))
    (restore-anc)
    (let ((orig-f (run-f)) (orig-e (run-e)))
      (install-instrumented-anc)
      (setf *ts-anc-hook* nil)
      (let ((inst-f (run-f)) (inst-e (run-e)))
        (restore-anc)
        (list :f-path-faithful (%set-equal orig-f inst-f)
              :e-path-faithful (%set-equal orig-e inst-e)
              :f-edges (length orig-f)
              :e-edges (length orig-e))))))

(defun run-race-b (&key (racers 2))
  "Deterministically reproduce Race B: RACERS threads each demand a distinct
child's VALUE slot, all of which read the shared slot; a barrier parks every
thread inside the add-notify-cons write window (after reading the notify cell,
before writing it back) so their pushes race. Returns a plist; :REPRODUCED T
means at least one dependency edge was silently lost."
  (let* ((root (make-object 'ts-root))
         (readers (subseq (the-object root reader-list) 0 racers))
         (barrier (make-ts-barrier racers)))
    ;; Pre-bind shared so every demand hits add-notify-cons (not first-demand).
    (the-object root shared)
    (let* ((shared-cell (ts-slot-cell root 'shared))
           (hook (lambda (phase value notify-cons)
                   (declare (ignore notify-cons))
                   (when (and (eq phase :f) (eq value shared-cell))
                     (ts-barrier-wait barrier))))
           (expected (mapcar (lambda (r) (cons r :value)) readers)))
      (with-instrumented-anc (:hook hook)
        (let ((threads (loop for r in readers
                             collect (let ((r r))
                                       (bt2:make-thread
                                        (lambda () (the-object r value))
                                        :name "ts-race-b")))))
          (dolist (th threads) (bt2:join-thread th))))
      (let* ((actual (ts-dependant-set root 'shared))
             (surviving (loop for e in expected
                              count (member e actual :test #'equal)))
             (lost (- (length expected) surviving)))
        (list :race :b
              :racers racers
              :expected-edges (length expected)
              :surviving-edges surviving
              :lost-edges lost
              :reproduced (plusp lost))))))


;;; ------------------------------------------------------------------
;;; 5. Convenience runner + on-ramp for the remaining races.
;;; ------------------------------------------------------------------

(defun run-characterization (&key (b-racers 5) (d-referencers 5) (d-sets 300))
  "Run the full characterization suite and return a report.
Each :REPRODUCED T is a RED test: the race exists on this image today.
A/B/C1/C2 are deterministic; D is a stochastic storm with a post-hoc
corruption probe."
  (list :impl (lisp-implementation-type)
        :anc-faithful (check-anc-faithfulness)
        :race-a (run-race-a)
        :race-b (run-race-b :racers b-racers)
        :race-c1 (run-race-c1)
        :race-c2 (run-race-c2)
        :race-d (run-race-d :referencers d-referencers :sets d-sets)))

;;; --- TODO: Race C (list -> hash promotion), design doc s2 Race C ---
;;;
;;; The :g and :h window hooks are ALREADY wired into
;;; add-notify-cons--instrumented, so no new instrument is needed. What is
;;; needed is a fixture whose shared-slot notify list sits at the promotion
;;; boundary (*dep-hash-threshhold* = 1000):
;;;   - Pre-populate shared's notify cell to exactly threshhold distinct
;;;     (object . (message)) entries so BOTH racers take the hash branch and
;;;     collide on (setf (second value) (alist-to-hash second)) at :g; assert
;;;     no edge lost across the promotion; and
;;;   - a MIXED variant pre-populated to threshhold-1 so one racer list-pushes
;;;     onto the alist while the other promotes-and-drops it (the "push onto the
;;;     old alist about to be dropped" loss). Barrier one racer at :f and the
;;;     other at :g.
;;; ts-dependant-set already handles the hash form of the notify structure.

;;; --- TODO: Race A (first-demand cache write), design doc s2 Race A ---
;;;
;;; DIFFERENT window from add-notify-cons: this is step C of
;;; with-dependency-tracking (base/source/utilities.lisp:243) -- the
;;; (setf (message-symbol self) value) after computing a VIRGIN slot. Two
;;; threads both read %unbound%, both compute, both setf; the loser's value AND
;;; its initial (copy-list *notify-cons*) edge in position 2 are discarded.
;;; Instrumenting this needs a hook between the %unbound% read and the cache
;;; setf. Cleanest no-core-edit approach: a per-slot :around on the reader, or
;;; a dedicated instrumented computed-slot whose body checks a barrier. Assert
;;; (a) body computed once (a counter), and (b) the initial edge survives.

;;; --- TODO: Race D (invalidation vs demand), design doc s2 Race D ---
;;;
;;; One thread loops (gendl::unbind-dependent-slots root 'shared-acc) [the
;;; setter/invalidator] while N threads reference dependent slots. Reuses the
;;; ts-root fixture. Assert: no error raised (iterate-while-mutate on the notify
;;; list/hash) and no stale read. This is the race that the per-object/subtree
;;; write lock (design doc D4) is specifically meant to cover; the notify-mutation
;;; fixes (D1/D2/D3) do not fully address it.

;;; ------------------------------------------------------------------
;;; 6. Race C drivers -- list -> hash promotion (design doc s2 Race C).
;;; ------------------------------------------------------------------

(defun ts-prepopulate-notify (cell n)
  "Fill CELL's notify slot with N distinct synthetic (object message) entries,
simulating a slot that already has N recorded dependants."
  (setf (second cell)
        (loop repeat n collect (list (gensym "PRE-") :pre))))

(defun run-race-c1 ()
  "Race C variant (ii)+(iii): DOUBLE PROMOTION. Both racers read the alist at
exactly *dep-hash-threshhold*, both take the hash branch, both build and swap a
promoted hash. Choreography: both park at the :g barrier (so both hold the
alist), then R1 promotes first, parks at :h; R2 promotes second (overwriting
R1's hash) and finishes; R1 then writes its edge into the ORPHANED hash.
R1's dependency edge is deterministically lost."
  (let* ((root (make-object 'ts-root))
         (readers (the-object root reader-list))
         (r1 (first readers)) (r2 (second readers))
         (g-barrier (make-ts-barrier 2))
         (sem-a (bt2:make-semaphore)) (sem-b (bt2:make-semaphore)))
    (the-object root shared)
    (let ((cell (ts-slot-cell root 'shared)))
      (ts-prepopulate-notify cell gendl::*dep-hash-threshhold*)
      (let ((hook (lambda (phase value notify-cons)
                    (when (eq value cell)
                      (let ((who (first notify-cons)))
                        (cond ((eq phase :g)
                               (ts-barrier-wait g-barrier)
                               (when (eq who r2)
                                 (bt2:wait-on-semaphore sem-a :timeout 10)))
                              ((and (eq phase :h) (eq who r1))
                               (bt2:signal-semaphore sem-a)
                               (bt2:wait-on-semaphore sem-b :timeout 10))
                              ((and (eq phase :h) (eq who r2))
                               (bt2:signal-semaphore sem-b))))))))
        (with-instrumented-anc (:hook hook)
          (let ((threads
                  (list (bt2:make-thread (lambda () (the-object r1 value))
                                         :name "ts-c1-r1")
                        (bt2:make-thread (lambda () (the-object r2 value))
                                         :name "ts-c1-r2"))))
            (dolist (th threads) (bt2:join-thread th)))))
      (let* ((deps (ts-dependant-set root 'shared))
             (r1? (and (member (cons r1 :value) deps :test #'equal) t))
             (r2? (and (member (cons r2 :value) deps :test #'equal) t)))
        (list :race :c1-double-promotion
              :final-form (if (hash-table-p (second cell)) :hash :alist)
              :pre-expected gendl::*dep-hash-threshhold*
              :pre-surviving (count :pre deps :key #'cdr)
              :r1-edge-present r1?
              :r2-edge-present r2?
              :reproduced (not (and r1? r2?)))))))

(defun run-race-c2 ()
  "Race C scenario (i): PUSH ONTO THE DYING ALIST. Pusher Q parks inside the :f
window holding the old (threshhold-1)-entry head; the driver commits a filler
push (simulating an interleaved Race-B-style push that tips the length to the
threshold); promoter P then enters, reads the full alist, and parks at :g; Q
commits its push (incidentally dropping the filler -- that loss is Race B);
finally P commits a hash built from its STALE snapshot, which never saw Q's
push. Q's dependency edge is deterministically lost across the promotion."
  (let* ((root (make-object 'ts-root))
         (readers (the-object root reader-list))
         (q (first readers)) (p (second readers))
         (arrived-q (bt2:make-semaphore)) (go-q (bt2:make-semaphore))
         (arrived-p (bt2:make-semaphore)) (go-p (bt2:make-semaphore))
         (filler-obj (gensym "FILLER-")))
    (the-object root shared)
    (let ((cell (ts-slot-cell root 'shared)))
      (ts-prepopulate-notify cell (1- gendl::*dep-hash-threshhold*))
      (let ((hook (lambda (phase value notify-cons)
                    (when (eq value cell)
                      (let ((who (first notify-cons)))
                        (cond ((and (eq phase :f) (eq who q))
                               (bt2:signal-semaphore arrived-q)
                               (bt2:wait-on-semaphore go-q :timeout 10))
                              ((and (eq phase :g) (eq who p))
                               (bt2:signal-semaphore arrived-p)
                               (bt2:wait-on-semaphore go-p :timeout 10))))))))
        (with-instrumented-anc (:hook hook)
          (let ((tq (bt2:make-thread (lambda () (the-object q value))
                                     :name "ts-c2-q")))
            (bt2:wait-on-semaphore arrived-q :timeout 10)
            ;; committed interleaved push -> length now exactly threshhold
            (setf (second cell) (cons (list filler-obj :pre) (second cell)))
            (let ((tp (bt2:make-thread (lambda () (the-object p value))
                                       :name "ts-c2-p")))
              (bt2:wait-on-semaphore arrived-p :timeout 10)
              (bt2:signal-semaphore go-q)
              (bt2:join-thread tq)
              (bt2:signal-semaphore go-p)
              (bt2:join-thread tp)))))
      (let* ((deps (ts-dependant-set root 'shared))
             (q? (and (member (cons q :value) deps :test #'equal) t))
             (p? (and (member (cons p :value) deps :test #'equal) t)))
        (list :race :c2-push-onto-dying-alist
              :final-form (if (hash-table-p (second cell)) :hash :alist)
              :pre-expected (1- gendl::*dep-hash-threshhold*)
              :pre-surviving (count :pre deps :key #'cdr)
              :q-edge-present q?
              :p-edge-present p?
              :reproduced (not q?))))))

;;; ------------------------------------------------------------------
;;; 7. Race A driver -- first-demand cache write (design doc s2 Race A).
;;;
;;; Window: step C of with-dependency-tracking (base/source/utilities.lisp:243),
;;; the (setf (message-symbol self) value) after computing a VIRGIN slot. The
;;; body's execution IS the read->write window, so a fixture whose victim body
;;; parks at a barrier reproduces the race with no instrumentation of the core
;;; macro at all: both threads observe %unbound%, both compute, both setf; the
;;; loser's value AND its initial notify edge (position 2 of the value cons)
;;; are silently discarded.
;;; ------------------------------------------------------------------

(defvar *ts-a-barrier* nil)   ; globals (not thread-local bindings) so child
(defvar *ts-a-count* 0)       ; threads see them; reset in unwind-protect.
(defvar *ts-a-lock* (bt2:make-lock :name "ts-a-count"))

(define-object ts-race-a-root ()
  :computed-slots
  ((victim (progn
             (bt2:with-lock-held (*ts-a-lock*) (incf *ts-a-count*))
             (let ((b *ts-a-barrier*)) (when b (ts-barrier-wait b)))
             (gensym "VICTIM-")))
   (d1 (list :d1 (the victim)))
   (d2 (list :d2 (the victim)))))

(defun ts-slot-bound-p (root acc-name)
  (not (eq (first (gendl::ensure-list (ts-slot-cell root acc-name)))
           'gdl-rule::%unbound%)))

(defun run-race-a ()
  "Two threads demand D1 and D2, each of whose body demands the virgin VICTIM.
The in-body barrier guarantees both are inside the compute before either
caches. Asserts: (1) body computed twice; (2) only ONE initial edge survives in
victim's notify cell; (3) the two demanders hold DIVERGENT victim values; and
(4) end-to-end harm: invalidating victim afterward unbinds only the winner --
the loser remains bound, serving a provably stale value."
  (let* ((root (make-object 'ts-race-a-root))
         (barrier (make-ts-barrier 2)))
    (setf *ts-a-barrier* barrier *ts-a-count* 0)
    (unwind-protect
        (let ((threads (list (bt2:make-thread (lambda () (the-object root d1))
                                              :name "ts-a-d1")
                             (bt2:make-thread (lambda () (the-object root d2))
                                              :name "ts-a-d2"))))
          (dolist (th threads) (bt2:join-thread th)))
      (setf *ts-a-barrier* nil))
    (let* ((deps (ts-dependant-set root 'victim))
           (d1-victim (second (the-object root d1)))
           (d2-victim (second (the-object root d2)))
           (d1-edge? (and (member (cons root :d1) deps :test #'equal) t))
           (d2-edge? (and (member (cons root :d2) deps :test #'equal) t)))
      ;; end-to-end harm: invalidate victim; only the surviving edge is reached.
      (gendl::unbind-dependent-slots root (glisp:intern (string 'victim) :gdl-acc))
      (let ((d1-stale? (ts-slot-bound-p root 'd1))
            (d2-stale? (ts-slot-bound-p root 'd2)))
        (list :race :a-first-demand
              :compute-count *ts-a-count*
              :edges-recorded (length deps)
              :d1-edge-present d1-edge? :d2-edge-present d2-edge?
              :values-diverged (not (eq d1-victim d2-victim))
              :loser-stale-after-invalidation
              (cond ((and d1-edge? (not d2-edge?)) d2-stale?)
                    ((and d2-edge? (not d1-edge?)) d1-stale?)
                    (t :n/a))
              :reproduced (and (= *ts-a-count* 2)
                               (= (length deps) 1)))))))

;;; ------------------------------------------------------------------
;;; 8. Race D driver -- invalidation vs. demand (design doc s2 Race D).
;;;
;;; Unlike A/B/C this is a STOCHASTIC storm, per the doc's own sketch: one
;;; setter loops set-slot! on the shared slot (each set walks shared's notify
;;; structure via %unbind-dependent-slots%) while N referencers loop demanding
;;; their derived slots (each demand pushes onto that same structure via
;;; add-notify-cons, uninstrumented -- the REAL core function is in play).
;;; Characterization output: error counts per thread role, plus a post-hoc
;;; corruption probe: after the storm, one final set of SHARED to a sentinel
;;; must invalidate every reader; any reader still serving a pre-sentinel
;;; value lost its dependency edge during the storm.
;;; ------------------------------------------------------------------

(defun run-race-d (&key (referencers 5) (sets 300))
  (let* ((root (make-object 'ts-root))
         (all-readers (the-object root reader-list))
         ;; Cycling permits oversubscription (referencers > readers): several
         ;; threads then hammer the SAME derived cell, a harsher variant.
         (readers (loop for i below referencers
                        collect (nth (mod i (length all-readers)) all-readers)))
         (stop nil)
         (setter-errors 0)
         (reader-errors (make-list referencers :initial-element 0)))
    ;; establish initial binding + edges
    (the-object root shared)
    (dolist (r readers) (the-object r value))
    (restore-anc) ; belt & braces: ensure the REAL core add-notify-cons is live
    (let* ((reader-threads
             (loop for r in readers
                   for i from 0
                   collect (let ((r r) (i i))
                             (bt2:make-thread
                              (lambda ()
                                (loop until stop
                                      do (handler-case (the-object r value)
                                           (error () (incf (nth i reader-errors))))))
                              :name (format nil "ts-d-ref~d" i)))))
           (setter-thread
             (bt2:make-thread
              (lambda ()
                (loop for i from 1 to sets
                      do (handler-case
                             (the-object root (set-slot! :shared i))
                           (error () (incf setter-errors)))))
              :name "ts-d-setter")))
      (bt2:join-thread setter-thread)
      (setf stop t)
      (dolist (th reader-threads) (bt2:join-thread th)))
    ;; post-hoc corruption probe
    (the-object root (set-slot! :shared :sentinel))
    (let* ((stale (loop for r in readers
                        unless (eq (third (the-object r value)) :sentinel)
                          collect (the-object r my-tag)))
           (deps (ts-dependant-set root 'shared)))
      (list :race :d-invalidate-vs-demand
            :referencers referencers :sets sets
            :setter-errors setter-errors
            :reader-errors (reduce #'+ reader-errors)
            :stale-readers stale
            :edges-now (length deps)
            :reproduced (or (plusp setter-errors)
                            (plusp (reduce #'+ reader-errors))
                            (and stale t))))))


;;; ------------------------------------------------------------------
;;; 9. Structural-mode regression gates (added 2026-07-21, session 3).
;;;
;;; These exercise the REAL, uninstrumented core path with the structural
;;; thread-safety prototype compiled in (*compile-structural-thread-safety?*
;;; non-nil when THIS FILE was compiled) and enabled at runtime
;;; (*run-with-structural-thread-safety?* non-nil).  The deterministic
;;; barrier choreography of sections 4-6 targets the legacy windows via
;;; the instrumented copy and continues to characterize the LEGACY path;
;;; the gates below assert absence of edge loss on the new path under
;;; real contention.  Race A's driver (section 7) needs no variant: with
;;; compute-once in play it goes green as-is (compute-count 1, both
;;; edges survive, at the cost of the ~10s in-body barrier timeout for
;;; the single computing thread).  Race D's gate remains the sentinel
;;; probe of section 8; as of session 3b (setter/invalidation side
;;; landed: in-place claim/drain/finalize on the same cons, reader
;;; re-validation, marker release on all exits) it is EXPECTED GREEN --
;;; :stale-readers NIL with zero errors, never mere error-absence.
;;; ------------------------------------------------------------------

(defun structural-mode-active-p ()
  (and gendl:*run-with-structural-thread-safety?* t))

(defun run-race-b-structural (&key (rounds 50))
  "Per round: fresh ts-root, bind SHARED, then all six readers demand VALUE
concurrently through the real add-notify-cons.  Green iff every round records
exactly the six distinct edges with none lost; duplicate log entries are
counted separately (tolerated by design, but interesting)."
  (let ((lost 0) (dup-rounds 0))
    (dotimes (round rounds)
      (let* ((root (make-object 'ts-root))
             (readers (the-object root reader-list)))
        (the-object root shared)
        (let ((threads (mapcar (lambda (r)
                                 (bt2:make-thread
                                  (lambda () (the-object r value))))
                               readers)))
          (mapc #'bt2:join-thread threads))
        (let* ((edges (ts-dependant-labels root 'shared))
               (distinct (remove-duplicates edges :test #'equal)))
          (when (> (length edges) (length distinct)) (incf dup-rounds))
          (unless (= (length distinct) 6) (incf lost)))))
    (list :race :b-structural-mode
          :structural-mode (structural-mode-active-p)
          :rounds rounds :expected-distinct-edges 6
          :rounds-with-lost-edges lost
          :rounds-with-duplicate-entries dup-rounds
          :green (zerop lost))))

(defun run-race-c-structural (&key (fillers 1500) (racers 6) (per-racer 100))
  "Concurrent edge recording on a cell already past *dep-hash-threshhold*.
Green iff the notify structure never promotes to a hash and every racer edge
survives.  (Race C is gone by construction on the structural path: there is
no promotion; this gate guards against its reintroduction.)"
  (let* ((cell (list 42 (loop repeat fillers
                              collect (list (gensym "FILLER") 'gdl-acc::x))))
         (threads (loop for tid below racers
                        collect (let ((tid tid))
                                  (bt2:make-thread
                                   (lambda ()
                                     (dotimes (i per-racer)
                                       (gendl::add-notify-cons
                                        (list (list :racer tid i) 'gdl-acc::y)
                                        cell))))))))
    (mapc #'bt2:join-thread threads)
    (let ((notify (second cell))
          (expected (+ fillers (* racers per-racer))))
      (list :race :c-structural-mode
            :structural-mode (structural-mode-active-p)
            :still-a-list (listp notify)
            :expected expected
            :got (and (listp notify) (length notify))
            :green (and (listp notify) (= (length notify) expected))))))

(defun run-characterization-structural ()
  "Regression gate for the structural thread-safety prototype.  Requires this
file compiled under *compile-structural-thread-safety?* and the runtime flag
on.  ALL gates green expected (A, B, C, D x3, and the R0 version-tree gate, the cnm re-entry gate, and the self-inval gate).  D is stochastic and therefore run three
times; its green criterion is the sentinel probe (:stale-readers NIL with
zero errors) on every run -- never mere error-absence."
  (unless (structural-mode-active-p)
    (warn "structural runtime flag is off; these gates are then meaningless"))
  (list (run-race-a)
        (run-race-b-structural)
        (run-race-c-structural)
        (run-race-d)
        (run-race-d :referencers 6 :sets 1000)
        (run-race-d :referencers 12 :sets 1000)
        (run-version-tree-gate)
        (run-cnm-reentry-gate)
        (run-self-inval-gate)))

;;; ------------------------------------------------------------------
;;; Section 10 -- R0 gate: %version-tree% integrity under concurrent
;;; remembered sets (response-lock retirement prerequisite)
;;;
;;; SET-SLOT!'s :remember? bookkeeping mutates the root's %version-tree%
;;; (push/nconc + sort + getf setf) under *BINDING-LOCK*, which was a
;;; no-op stub until R0 activated it as a real recursive lock; before
;;; that, the gwl response lock incidentally serialized it.  This gate
;;; drives N threads of concurrent remembered sets against a two-level
;;; tree and asserts the tree survives.  Expected RED on a pre-R0 image
;;; (stub lock), GREEN post-R0 in BOTH legacy and structural modes (the
;;; lock does not branch on the structural flags).
;;; ------------------------------------------------------------------

(define-object ts-vt-leaf ()
  :input-slots ((val 0 :settable)))

(define-object ts-vt-branch ()
  :input-slots ((leaf-count 4) (val 0 :settable))
  :objects ((leaf :type 'ts-vt-leaf :sequence (:size (the leaf-count)))))

(define-object ts-vt-root ()
  :input-slots ((branches 4) (leaf-count 4))
  :objects ((branch :type 'ts-vt-branch :sequence (:size (the branches))
                    :leaf-count (the leaf-count))))

(defun ts-vt-targets (root)
  "All settable targets in the two-level tree: every branch and every leaf."
  (let (targets)
    (dolist (b (list-elements (the-object root branch)))
      (push b targets)
      (dolist (l (list-elements (the-object b leaf)))
        (push l targets)))
    (nreverse targets)))

(defun ts-vt-check (root targets)
  "Integrity report on ROOT's %version-tree% after concurrent sets on
TARGETS.  Checks: proper (non-circular, non-dotted) list -- stub-lock
corruption of the nconc/sort bookkeeping can produce cycles, so every
traversal here is guarded by LIST-LENGTH; well-formed alist (every entry
a cons of root-path + even proper plist); no duplicate root-path keys;
every target has an entry whose :VAL agrees with the target's actual
final slot value (the whole set-slot! body is atomic under
*binding-lock*, so slot and tree entry must agree); sorted invariant
(nil-path head entry, then non-decreasing root-path lengths)."
  (let* ((vt (gdl-acc::%version-tree% root))
         (proper (and (listp vt) (ignore-errors (list-length vt))))
         (well-formed
           (and proper
                (every (lambda (entry)
                         (and (consp entry)
                              (listp (first entry))
                              (ignore-errors (list-length (first entry)))
                              (let ((plist-len (ignore-errors (list-length (rest entry)))))
                                (and plist-len (evenp plist-len)))))
                       vt)))
         (no-dups (and well-formed
                       (= (length vt)
                          (length (remove-duplicates vt :key #'first :test #'equalp)))))
         (missing
           (when well-formed
             (loop for target in targets
                   for path = (the-object target root-path)
                   for entry = (assoc path vt :test #'equalp)
                   unless (and entry
                               (equalp (getf (rest entry) :val)
                                       (the-object target val)))
                     collect path)))
         (sorted
           (and well-formed
                (consp vt)
                (null (first (first vt)))
                (loop for (a b) on (rest vt)
                      while b
                      always (<= (length (first a)) (length (first b)))))))
    (list :proper-list (and proper t)
          :well-formed well-formed
          :no-duplicate-paths no-dups
          :missing-or-mismatched missing
          :sorted sorted
          :entries (and (listp vt) (ignore-errors (list-length vt))))))

(defun run-version-tree-gate (&key (threads 8) (sets-per-thread 200)
                                   (branches 4) (leaves 4) (join-timeout 120))
  "R0 gate.  THREADS workers each perform SETS-PER-THREAD remembered
set-slot! calls round-robin over all branch and leaf targets of a fresh
two-level tree, then %version-tree% integrity is checked.  Green iff
zero worker errors, zero hung workers, tree well-formed, no duplicate
path keys, every target's entry equal to its final slot value, and the
sorted invariant holds.  Workers are joined with a poll loop bounded by
JOIN-TIMEOUT seconds: on a stub-lock (pre-R0) image the corrupted
nconc/sort bookkeeping can send a worker into a cycle, and a hung
worker is itself a red result, not a reason for the gate to hang."
  (let* ((root (make-object 'ts-vt-root :branches branches :leaves leaves))
         (targets (coerce (ts-vt-targets root) 'vector))
         (n (length targets))
         (errors nil)
         (error-lock (bt2:make-lock))
         (hung 0))
    (let ((workers
            (loop for tid below threads
                  collect (let ((tid tid))
                            (bt2:make-thread
                             (lambda ()
                               (handler-case
                                   (dotimes (i sets-per-thread)
                                     (let ((target (aref targets (mod (+ tid (* i threads)) n))))
                                       (the-object target
                                                   (set-slot! :val (list tid i)
                                                              :warn-on-non-toplevel? nil))))
                                 (error (e)
                                   (bt2:with-lock-held (error-lock)
                                     (push (format nil "~a" e) errors))))))))))
      (let ((deadline (+ (get-universal-time) join-timeout)))
        (dolist (w workers)
          (loop while (and (bt2:thread-alive-p w)
                           (< (get-universal-time) deadline))
                do (sleep 0.2))
          (if (bt2:thread-alive-p w)
              (incf hung)
              (bt2:join-thread w)))))
    (let ((check (ts-vt-check root (coerce targets 'list))))
      (append (list :gate :version-tree-r0
                    :threads threads :sets-per-thread sets-per-thread
                    :targets n
                    :errors (length errors)
                    :error-samples (subseq errors 0 (min 3 (length errors)))
                    :hung-workers hung)
              check
              (list :green (and (null errors)
                                (zerop hung)
                                (getf check :well-formed)
                                (getf check :no-duplicate-paths)
                                (null (getf check :missing-or-mismatched))
                                (getf check :sorted)))))))

;;; ------------------------------------------------------------------
;;; Section 11 -- (call-next-method) slot-default re-entry
;;;
;;; A slot default of (call-next-method) re-enters
;;; with-dependency-tracking on the SAME cell via the gdl-acc method
;;; chain while the outer claim is computing (base-html-page does this
;;; for doctype-string / head-class / title).  Structural mode must
;;; compute through the re-entrant demand rather than diagnose a
;;; circular reference; first seen in production as "Recursive demand
;;; of GDL-ACC::DOCTYPE-STRING" on the krishna-iast flag-T deploy,
;;; 2026-07-23.  Green in both legacy and structural modes.
;;; ------------------------------------------------------------------

(define-object ts-cnm-base ()
  :input-slots ((greeting "hello")
                (salutation "dear")))

(define-object ts-cnm-derived (ts-cnm-base)
  :input-slots ((greeting (concatenate 'string (call-next-method) "-derived"))
                (salutation (call-next-method))))

(defun run-cnm-reentry-gate (&key (threads 8))
  "Single-thread demand of both call-next-method-defaulted slots, then
THREADS concurrent first demands of GREETING on a fresh instance
(claim + re-entry + waiter paths all exercised).  Green iff no errors
and every result equals the derived value."
  (let* ((single (let ((obj (make-object 'ts-cnm-derived)))
                   (list (the-object obj greeting) (the-object obj salutation))))
         (obj2 (make-object 'ts-cnm-derived))
         (results (make-array threads :initial-element nil))
         (errors nil)
         (error-lock (bt2:make-lock)))
    (let ((workers
            (loop for i below threads
                  collect (let ((i i))
                            (bt2:make-thread
                             (lambda ()
                               (handler-case
                                   (setf (aref results i) (the-object obj2 greeting))
                                 (error (e)
                                   (bt2:with-lock-held (error-lock)
                                     (push (format nil "~a" e) errors))))))))))
      (mapc #'bt2:join-thread workers))
    (let ((green (and (null errors)
                      (equal single (list "hello-derived" "dear"))
                      (every (lambda (r) (equal r "hello-derived"))
                             (coerce results 'list)))))
      (list :gate :cnm-reentry
            :single single
            :concurrent-distinct (remove-duplicates (coerce results 'list) :test #'equal)
            :errors (length errors)
            :error-samples (subseq errors 0 (min 3 (length errors)))
            :green green))))

;;; ------------------------------------------------------------------
;;; Section 12 -- self-invalidation during own computation
;;;
;;; A rule that reads a settable slot and then set-slot!s it (gwl's
;;; register-html-section! pattern: read-then-set of
;;; %html-section-root-paths% from inside main-div) invalidates ITSELF
;;; mid-compute: the read records the edge, the set's walk reaches the
;;; computing cell.  Pre-guard structural mode stole the cell's own
;;; marker, failing the publish into an infinite recompute /
;;; re-invalidate livelock (krishna-iast flag-T deploy, 2026-07-23).
;;; With the self-steal guard the walk skips own-thread markers and the
;;; computation publishes once.  Expected semantics (legacy-faithful):
;;; one compute, value from pre-set reads, slot updated, and the
;;; computing cell left valid but unregistered in the set slot's
;;; rebuilt log (so a later external set does NOT recompute it, exactly
;;; as legacy).  Join-timeout-bounded so a pre-guard image reports RED
;;; instead of hanging.
;;; ------------------------------------------------------------------

(defvar *ts-si-count* 0)

(define-object ts-self-inval ()
  :input-slots ((scratch nil :settable))
  :computed-slots
  ((page (progn
           (incf *ts-si-count*)
           (let ((seen (the scratch)))
             (the (set-slot! :scratch (cons :run seen)
                             :warn-on-non-toplevel? nil)))
           :rendered))
   (scratch-echo (copy-list (the scratch)))))

(defun run-self-inval-gate (&key (timeout 15))
  "Demand PAGE (the read-then-set rule) in a worker bounded by TIMEOUT
seconds; then check legacy-faithful outcomes and that ordinary
invalidation of other dependents still works."
  (setq *ts-si-count* 0)
  (let* ((obj (make-object 'ts-self-inval))
         (result :hang)
         (worker (bt2:make-thread
                  (lambda ()
                    (setq result
                          (handler-case (the-object obj page)
                            (error (e) (format nil "ERR: ~a" e))))))))
    (let ((deadline (+ (get-universal-time) timeout)))
      (loop while (and (bt2:thread-alive-p worker)
                       (< (get-universal-time) deadline))
            do (sleep 0.2))
      (unless (bt2:thread-alive-p worker) (bt2:join-thread worker)))
    (if (eq result :hang)
        (list :gate :self-inval :green nil :hung-worker t
              :computes *ts-si-count*)
        (let* ((computes-after-page *ts-si-count*)
               (scratch-after (the-object obj scratch))
               (echo-1 (the-object obj scratch-echo))
               ;; external toplevel set: normal dependents (scratch-echo)
               ;; must recompute; page (skipped + unregistered, legacy
               ;; semantics) must stay cached.
               (ignore (the-object obj (set-slot! :scratch (list :external))))
               (echo-2 (the-object obj scratch-echo))
               (page-again (the-object obj page))
               (computes-final *ts-si-count*))
          (declare (ignore ignore))
          (list :gate :self-inval
                :page-result result
                :computes computes-after-page
                :scratch-after-page scratch-after
                :echo-before echo-1 :echo-after-external-set echo-2
                :page-cached? (= computes-final computes-after-page)
                :green (and (eq result :rendered)
                            (= computes-after-page 1)
                            (equal scratch-after '(:run))
                            (equal echo-1 '(:run))
                            (equal echo-2 '(:external))
                            (eq page-again :rendered)
                            (= computes-final computes-after-page)))))))
