;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Sequences under several threads (2026-11-20).  Until then:
;;; - a member is made the first time it is asked for, and two threads
;;;   asking at once each made one and went on with their own;
;;; - a variable sequence's insert!, delete! and reset! ran under a lock
;;;   that locked nothing, and insert! tested for the index before it;
;;; - a thread reading a sequence's members while another resized it
;;;   could ask for an index past the end of the new size, and signal.
;;;
;;; The test does each from several threads at once: all ask the same
;;; members of fresh sequences and must be handed the same objects; all
;;; insert the same index of a variable sequence and only one may
;;; succeed; readers list the members while one thread resizes the
;;; sequence, and none may signal.

(define-object sequence-members-kid ()
  :computed-slots ((twice (* 2 (the index)))))

(define-object sequence-members-tree ()
  :input-slots ((n 200 :settable))
  :objects ((kids :type 'sequence-members-kid
                  :sequence (:size (the n)))
            (vkids :type 'sequence-members-kid
                   :sequence (:indices (list 0 1 2)))))

(defun sequence-members-pool (count)
  "Starts COUNT threads and answers two functions.  The first, called
with a function of one argument, has every thread call it once on its own
number, all released together, waits for them, and answers the list of
their values and, as second value, how many signalled.  The second stops
the threads.  The threads are started once and reused: on ECL 26.5.5
with bordeaux-threads 0.9.4, starting several hundred threads in a row
can itself fail.  Each thread has a semaphore of its own, so each takes
exactly one turn a round."
  (let* ((work nil)
         (gos (mapcar #'(lambda (n)
                          (declare (ignore n))
                          (bt2:make-semaphore :name "sequence-members-go"))
                      (list-of-numbers 0 (1- count))))
         (done (bt2:make-semaphore :name "sequence-members-done"))
         (results (make-array count :initial-element nil))
         (signalled (list 0))
         (stop (list nil))
         (lock (bt2:make-lock :name "sequence-members-test"))
         (threads (mapcar #'(lambda (n go)
                              (bt2:make-thread
                               #'(lambda ()
                                   (loop
                                     (bt2:wait-on-semaphore go)
                                     (when (car stop) (return))
                                     (handler-case (setf (aref results n) (funcall work n))
                                       (serious-condition ()
                                         (setf (aref results n) nil)
                                         (bt2:with-lock-held (lock)
                                           (incf (car signalled)))))
                                     (bt2:signal-semaphore done)))
                               :name "sequence-members-test"))
                          (list-of-numbers 0 (1- count))
                          gos)))
    (values
     #'(lambda (function)
         (let ((before (car signalled)))
           (setq work function)
           (fill results nil)
           (mapc #'bt2:signal-semaphore gos)
           (dotimes (n count) (bt2:wait-on-semaphore done))
           (values (coerce results 'list) (- (car signalled) before))))
     #'(lambda ()
         (setf (car stop) t)
         (mapc #'bt2:signal-semaphore gos)
         (mapc #'bt2:join-thread threads)))))

(defun sequence-members-cases (&key (threads 8) (trees 20) (members 200) (resizes 200))
  "Plist of what the three parts found."
  (multiple-value-bind (in-threads stop-threads) (sequence-members-pool threads)
    (unwind-protect
         (let ((gdl::*notify-cons* nil)        ; the caller is a computed slot
               (shared-members 0) (shared-vmembers 0) (signalled 0)
               (inserts-succeeded 0) (index-listed 0)
               (reader-signals 0))
           ;; 1. the same members of fresh sequences, standard and variable
           (dotimes (tree-number trees)
             (let ((tree (make-object 'sequence-members-tree :n members)))
               (multiple-value-bind (seen errors)
                   (funcall in-threads
                            #'(lambda (thread)
                                (declare (ignore thread))
                                (list (mapcar #'(lambda (i) (the-object tree (kids i)))
                                              (list-of-numbers 0 (1- members)))
                                      (mapcar #'(lambda (i) (the-object tree (vkids i)))
                                              (list 0 1 2)))))
                 (incf signalled errors)
                 (dotimes (i members)
                   (when (every #'(lambda (s) (and s (eq (nth i (first s)) (nth i (first (first seen))))))
                                seen)
                     (incf shared-members)))
                 (dotimes (i 3)
                   (when (every #'(lambda (s) (and s (eq (nth i (second s)) (nth i (second (first seen))))))
                                seen)
                     (incf shared-vmembers))))))
           ;; 2. every thread inserts the same index; only one may
           (dotimes (tree-number trees)
             (let ((tree (make-object 'sequence-members-tree)))
               (the-object tree vkids list-elements)
               (multiple-value-bind (results errors)
                   (funcall in-threads
                            #'(lambda (thread)
                                (declare (ignore thread))
                                (handler-case (progn (the-object tree vkids (insert! 7)) :inserted)
                                  (error () :refused))))
                 (incf signalled errors)
                 (incf inserts-succeeded (count :inserted results))
                 (incf index-listed (count 7 (the-object tree vkids element-index-list))))))
           ;; 3. readers list the members while this thread resizes the sequence
           (let* ((tree (make-object 'sequence-members-tree :n 100))
                  (stop (list nil))
                  (lock (bt2:make-lock :name "sequence-members-readers"))
                  (readers
                    (mapcar #'(lambda (n)
                                (declare (ignore n))
                                (bt2:make-thread
                                 #'(lambda ()
                                     (loop until (car stop)
                                           do (handler-case
                                                  (reduce #'+ (mapcar #'(lambda (kid) (the-object kid twice))
                                                                      (the-object tree kids list-elements)))
                                                (serious-condition ()
                                                  (bt2:with-lock-held (lock) (incf reader-signals))))))
                                 :name "sequence-members-reader"))
                            (list-of-numbers 0 (1- (max 1 (floor threads 2)))))))
             (dotimes (k resizes)
               (the-object tree (set-slot! :n (+ 50 (mod (* 37 k) 150)))))
             (setf (car stop) t)
             (mapc #'bt2:join-thread readers)
             (let ((n (the-object tree n)))
               (list :threads-that-signalled signalled
                     :members-shared shared-members
                     :members (* trees members)
                     :variable-members-shared shared-vmembers
                     :variable-members (* trees 3)
                     :inserts-succeeded inserts-succeeded
                     :index-listed index-listed
                     :inserts-expected trees
                     :reader-signals reader-signals
                     :final-size-right (= (length (the-object tree kids list-elements)) n)))))
      (funcall stop-threads))))


(define-object sequence-members ()
  :computed-slots
  ((regression-test-data (sequence-members-cases))))

(register-test-definition 'sequence-members)
