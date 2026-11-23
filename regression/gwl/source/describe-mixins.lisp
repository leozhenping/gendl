;;;;  -*- Coding: utf-8-unix -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; describe_object's first line names a type's mixins, for an agent about
;; to write a type like it.  define-object gives vanilla-mixin to every
;; object by itself, so nobody writes it; until 2026-11-23 the line listed
;; it for every plain type ("(mixins: vanilla-mixin)"), and agents copied
;; it into their own mixin lists.  It is now left out: a plain type's line
;; names no mixins, a type that mixes something in names that.
;;

(define-object describe-mixins-plain ()
  :computed-slots ((a 1)))

(define-object describe-mixins-box (box)
  :computed-slots ((a 1)))

(defun describe-mixins-first-line (type)
  "The first line of describe_object's text for TYPE, in lower case."
  (let ((text (gendl-lisply:describe-object-type (string type) :package :gwl-lift-tests)))
    (string-downcase (subseq text 0 (or (position #\Newline text) (length text))))))

(defun describe-mixins-cases ()
  (flet ((line (type) (describe-mixins-first-line type))
         (has (word line) (and (search word line) t)))
    (let ((plain (line 'describe-mixins-plain))
          (base (line 'base-object))
          (box (line 'box))
          (own (line 'describe-mixins-box)))
      (list :plain-names-vanilla (has "vanilla-mixin" plain)
            :plain-names-mixins (has "mixins:" plain)
            :base-object-names-vanilla (has "vanilla-mixin" base)
            :box-names-base-object (has "(mixins: base-object)" box)
            :own-type-names-box (has "(mixins: box)" own)))))

(define-object describe-mixins (base-object)
  :computed-slots
  ((regression-test-data (describe-mixins-cases))))

(register-test-definition 'describe-mixins)
