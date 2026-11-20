;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;; An invite-gate counts each invite's uses in a table every request
;;; thread stores into.  Until 2026-11-19 the count was found, raised and
;;; stored with no lock: two requests at once could lose a use, and the
;;; table took stores from several threads.  The count is now made under
;;; the gate's own lock (invite-gate::note-invite-use!), and the roster
;;; reads under it.
;;;
;;; The test counts uses from several threads at once, of one token they
;;; all share and of tokens of their own, and wants every use counted.

(defun invite-gate-uses-cases (&key (threads 8) (uses 2000) (own-tokens 50))
  "Plist: the uses counted for the token every thread used, of THREADS
times USES; the tokens the gate has seen; and the uses counted for all
the threads' own tokens together, of THREADS times USES."
  (let* ((gate (invite-gate:make-gate :name "invite-gate-uses-test"
                                      :prefix "/invite-gate-uses-test"))
         (workers (mapcar #'(lambda (thread)
                              (bt2:make-thread
                               #'(lambda ()
                                   (dotimes (n uses)
                                     (invite-gate::note-invite-use! gate "shared-token")
                                     (invite-gate::note-invite-use!
                                      gate (format nil "token-~a-~a" thread (mod n own-tokens)))))
                               :name "invite-gate-uses-test"))
                          (list-of-numbers 0 (1- threads)))))
    (mapc #'bt2:join-thread workers)
    (let ((table (invite-gate::gate-seen gate))
          (own 0))
      (maphash #'(lambda (token cell)
                   (unless (string= token "shared-token")
                     (incf own (car cell))))
               table)
      (list :shared-token-uses (car (gethash "shared-token" table))
            :tokens-seen (hash-table-count table)
            :own-token-uses own))))


(define-object invite-gate-uses ()
  :computed-slots
  ((regression-test-data (invite-gate-uses-cases))))

(register-test-definition 'invite-gate-uses)
