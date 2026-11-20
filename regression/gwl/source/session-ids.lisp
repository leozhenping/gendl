;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;; Session ids (2026-11-19).  An id used to be (random 999) in hex
;;; followed by the second, so sessions minted within one second shared
;;; ids by the hundred, each later one stored over an earlier: of 800
;;; minted at once, 531 kept their own.  An id is now 128 random bits, 32
;;; hex digits, taken together with its place in the table under the
;;; registries' lock.  And every store and lookup of a session makes its
;;; key with gwl:instance-key, where some places used to upcase the id
;;; and others not, so that a session under an id with lower-case letters
;;; in it could be stored and found but not cleared.
;;;
;;; The test mints sessions from several threads at once, as fast as they
;;; will go, and wants every one under an id of its own, of the new
;;; shape; then registers a page under an id of mixed case given by hand
;;; and wants it found, its address kept, and both gone when it is
;;; cleared by that id as a string.

(define-object session-ids-page (base-html-page))

(defun session-ids-cases (&key (threads 8) (sessions 100))
  "Plist: sessions minted; how many ids are distinct; how many sessions
are found under their own id holding their own object; how many ids are
32 hex digits in the case glisp:upcase gives; how many are left after
each is cleared, and how many ids are still set aside; then, for a page
under a mixed-case id given by hand, whether it was found, whether its
address was kept, and whether clearing it removed both."
  (let* ((part (let ((*package* (find-package :keyword)))
                 (prin1-to-string 'session-ids-page)))
         (minted (make-array threads :initial-element nil))
         (workers (mapcar #'(lambda (thread)
                              (bt2:make-thread
                               #'(lambda ()
                                   (dotimes (n sessions)
                                     (let ((object (gwl::%gwl-make-object% part)))
                                       (push (cons (the-object object instance-id) object)
                                             (aref minted thread)))))
                               :name "session-ids-test"))
                          (list-of-numbers 0 (1- threads)))))
    (mapc #'bt2:join-thread workers)
    (let* ((pairs (apply #'append (coerce minted 'list)))
           (table (make-hash-table :test #'equal))
           (right (count-if #'(lambda (pair)
                                (eq (first (gethash (gwl:instance-key (car pair))
                                                    gwl:*instance-hash-table*))
                                    (cdr pair)))
                            pairs))
           (shaped (count-if #'(lambda (pair)
                                 (let ((id (car pair)))
                                   (and (stringp id)
                                        (= (length id) 32)
                                        (every #'(lambda (char) (digit-char-p char 16)) id)
                                        (string= id (glisp:upcase id)))))
                             pairs)))
      (dolist (pair pairs) (setf (gethash (car pair) table) t))
      (dolist (pair pairs) (gwl::clear-instance (car pair)))
      (let* ((left (count-if #'(lambda (pair)
                                 (gethash (gwl:instance-key (car pair)) gwl:*instance-hash-table*))
                             pairs))
             (set-aside (hash-table-count gwl::*reserved-instance-keys*))
             (id "Session-Ids-Mixed-Case")
             (key (gwl:instance-key id))
             (page (make-object 'session-ids-page :instance-id id)))
        (gwl:register-instance! id (list page))
        (the-object page (register-session-local-published-url! "/session-ids-test/mixed-case"))
        (let ((found? (eq (first (gethash key gwl:*instance-hash-table*)) page))
              (address? (and (gethash key gwl::*url-hash-table*) t)))
          (gwl::clear-instance id)
          (list :minted (length pairs)
                :distinct-ids (hash-table-count table)
                :found-under-their-own-id right
                :of-the-new-shape shaped
                :left-after-clearing left
                :still-set-aside set-aside
                :mixed-case-found (if found? :found :missing)
                :mixed-case-address (if address? :kept :missing)
                :mixed-case-cleared (if (gethash key gwl:*instance-hash-table*)
                                        :still-there
                                        :cleared)
                :mixed-case-address-cleared (if (gethash key gwl::*url-hash-table*)
                                                :still-there
                                                :cleared)))))))


(define-object session-ids ()
  :computed-slots
  ((regression-test-data (session-ids-cases))))

(register-test-definition 'session-ids)
