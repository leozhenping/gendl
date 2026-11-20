;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; follow-root-path finds an object from its root path: a list of
;;; message names, innermost first, each with an index when it names a
;;; member of a sequence.  Until 2026-11-20 it spliced the path into a
;;; the-object form and gave that to eval, so whatever stood in an index
;;; position was evaluated as Lisp; and web requests hand it paths made
;;; from their own text.  It now sends each step as a message and passes
;;; an index as it stands.
;;;
;;; The test gives it a path whose index is a form that would set a
;;; variable of the test's own, and reports what became of the variable;
;;; and checks that ordinary paths find what they found before.

(defvar *follow-root-path-probe* :untouched)

(define-object follow-root-path-hub ()
  :input-slots (n)
  :computed-slots ((tag (list :hub (the n)))))

(define-object follow-root-path-kid ()
  :input-slots ((n 0))
  :objects ((hub :type 'follow-root-path-hub
                 :n (the n))))

(define-object follow-root-path-tree ()
  :objects ((kids :type 'follow-root-path-kid
                  :sequence (:size 5)
                  :n (the-child index))
            (one :type 'follow-root-path-hub
                 :n :one)))

(defun follow-root-path-cases ()
  "Plist: the probe variable after a path with a form for an index was
followed; then what five ordinary paths found."
  (let ((tree (make-object 'follow-root-path-tree)))
    (setq *follow-root-path-probe* :untouched)
    (list :form-as-index
          (progn
            (ignore-errors
             (the-object tree (follow-root-path
                               (list (list :kids '(setq *follow-root-path-probe* :evaluated))))))
            *follow-root-path-probe*)
          :empty-path
          (eq (the-object tree (follow-root-path nil)) tree)
          :child
          (the-object tree (follow-root-path '(:one)) tag)
          :member
          (the-object tree (follow-root-path '((:kids 3))) n)
          :below-member
          (the-object tree (follow-root-path '(:hub (:kids 3))) tag)
          :own-root-path
          (let ((hub (the-object tree (kids 2) hub)))
            (eq (the-object tree (follow-root-path (the-object hub root-path))) hub)))))


(define-object follow-root-path-data ()
  :computed-slots
  ((regression-test-data (follow-root-path-cases))))

(register-test-definition 'follow-root-path-data)
