;;;; -*- coding: utf-8 -*-
;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :gdl-lift-tests)

;;; Regression wrapper for the KB-referencing thread-safety gates.
;;; The gates themselves live in kb-thread-safety-harness.lisp (loaded
;;; as part of this :threads module); the design rationale is in
;;; ../gendl-kb-referencing-thread-safety-design.md.
;;;
;;; REGRESSION-TEST-DATA runs a quick glisp atomics smoke check plus
;;; the full structural characterization suite, reducing each gate to
;;; a (label verdict) pair.  Expected seed: every verdict :GREEN.
;;;
;;; For interactive use: (gdl-lift-utils:quick-test :kb-thread-safety :times 1)
;;; (each run is the full suite -- keep :times low).

(define-object kb-thread-safety ()

  :computed-slots
  ((atomics-smoke
    (let* ((cell (list nil))
           (threads (loop repeat 4
                          collect (bt2:make-thread
                                   (lambda ()
                                     (dotimes (i 250)
                                       (glisp:atomic-push-car i cell)))))))
      (mapc #'bt2:join-thread threads)
      (= (length (car cell)) 1000)))

   (regression-test-data
    (append
     (list :atomics-smoke (if (the atomics-smoke) :green :red))
     (mapcan (lambda (gate)
               ;; Two verdict conventions in the harness: hardening
               ;; gates carry :green t/nil; the original race probes
               ;; (A, D) carry :reproduced, where NIL means pass.
               (let ((label (or (getf gate :race) (getf gate :gate)
                                (first gate)))
                     (green (let ((g (getf gate :green :missing)))
                              (if (eq g :missing)
                                  (null (getf gate :reproduced))
                                  g))))
                 (list label (if green :green :red))))
             (gdl-user::run-characterization-structural))))))

(register-test-definition 'kb-thread-safety)
