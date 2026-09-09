;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; restore-slot-default! must undo a set-slot! -- on a settable
;;; computed-slot and on an input-slot -- and the dependants must
;;; recompute from the default; and the cell must go on working through
;;; a second set and restore.  Under *run-with-structural-thread-safety?*
;;; (the production default since 2026-07-22) the restore was a no-op
;;; for every set slot until 2026-09-09: the structural walk keeps a
;;; settable cell's pinned value by design, and the restore had skipped
;;; its own unbind on the strength of a comment.  Found through sluice's
;;; svg pan/zoom reset, which never cleared.  The data are
;;; mode-independent: the same seed must hold with the flag T or NIL.

(define-object restore-slot-default-probe ()
  :input-slots ((inp 1 :settable))
  :computed-slots ((memo 1 :settable)
                   (dep (* 10 (the memo)))))

(define-object restore-slot-default ()
  :computed-slots
  ((regression-test-data
    (let ((o (make-object 'restore-slot-default-probe)))
      (the-object o dep)
      (the-object o (set-slot! :memo 5))
      (the-object o (set-slot! :inp 7))
      (let ((dep-while-set (the-object o dep)))
        (the-object o (restore-slot-default! :memo))
        (the-object o (restore-slot-default! :inp))
        (let ((memo (the-object o memo))
              (inp (the-object o inp))
              (dep (the-object o dep))
              (status (the-object o (slot-status :memo))))
          (the-object o (set-slot! :memo 9))
          (let ((dep-9 (the-object o dep)))
            (the-object o (restore-slot-default! :memo))
            (list :dep-while-set dep-while-set
                  :memo-restored memo
                  :inp-restored inp
                  :dep-restored dep
                  :status-after-restore status
                  :dep-after-second-set dep-9
                  :dep-after-second-restore (the-object o dep)))))))))

(register-test-definition 'restore-slot-default)
