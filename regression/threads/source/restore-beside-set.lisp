;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A root keeps, in its version tree, the slots that have been set
;;; anywhere below it: write-snapshot writes that list out and update!
;;; puts the values back from it.  set-slot! adds to the list and
;;; restore-slot-default! takes away from it, and both sort it in place.
;;; set-slot! has done so under a lock (gdl::*binding-lock*) since
;;; 2026-07; restore-slot-default! held nothing until 2026-11-20, so a
;;; restore beside a set in the same tree could lose an entry or leave
;;; the list cut short.  It now takes the same lock.
;;;
;;; The test sets one slot of every child of a tree from several threads
;;; while as many threads restore another slot of every child, set
;;; beforehand.  Afterwards the version tree must list the first slot for
;;; every child and the second for none, and every child must answer the
;;; value set and the default restored.

(define-object restore-beside-set-child ()
  :input-slots ((x 1 :settable) (y 2 :settable)))

(define-object restore-beside-set-tree ()
  :input-slots ((size 400))
  :objects ((kids :type 'restore-beside-set-child
                  :sequence (:size (the size)))))

(defun restore-beside-set-cases (&key (threads 4) (kids 400))
  "Plist: threads that signalled; children; children whose x the version
tree lists; children whose y it still lists; children that answer the x
set; children that answer y's default."
  (let* ((gdl::*notify-cons* nil)       ; the caller is a computed slot
         (tree (make-object 'restore-beside-set-tree :size kids))
         (signalled (list 0))
         (lock (bt2:make-lock :name "restore-beside-set-test")))
    (dotimes (n kids)
      (the-object tree (kids n) (set-slot! :y 20)))
    (flet ((worker (thread function)
             (bt2:make-thread
              #'(lambda ()
                  (handler-case
                      (loop for n from thread below kids by threads
                            do (funcall function n))
                    (serious-condition ()
                      (bt2:with-lock-held (lock) (incf (car signalled))))))
              :name "restore-beside-set-test")))
      (mapc #'bt2:join-thread
            (append
             (mapcar #'(lambda (thread)
                         (worker thread
                                 #'(lambda (n)
                                     (the-object tree (kids n) (set-slot! :x (+ 100 n))))))
                     (list-of-numbers 0 (1- threads)))
             (mapcar #'(lambda (thread)
                         (worker thread
                                 #'(lambda (n)
                                     (the-object tree (kids n) (restore-slot-default! :y)))))
                     (list-of-numbers 0 (1- threads))))))
    (let ((version-tree (gdl-acc::%version-tree% tree)))
      (flet ((listed (key)
               (count-if #'(lambda (entry)
                             (not (eq (getf (rest entry) key :not-listed) :not-listed)))
                         version-tree)))
        (list :threads-that-signalled (car signalled)
              :children kids
              :x-listed (listed :x)
              :y-listed (listed :y)
              :x-right (count-if #'(lambda (n) (eql (the-object tree (kids n) x) (+ 100 n)))
                                 (list-of-numbers 0 (1- kids)))
              :y-default (count-if #'(lambda (n) (eql (the-object tree (kids n) y) 2))
                                   (list-of-numbers 0 (1- kids))))))))


(define-object restore-beside-set ()
  :computed-slots
  ((regression-test-data (restore-beside-set-cases))))

(register-test-definition 'restore-beside-set)
