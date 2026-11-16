;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; make-keyword (base/source/utilities.lisp).  Since 2026-10-20 a single
;;; symbol argument is answered from a per-symbol memo and a single string
;;; skips the general path's list, apply and concatenation; both must give
;;; what the general path gives, which upcases the argument's printed
;;; name, drops one leading colon, and drops a second if the first left
;;; one.  Profiled on EGCL, a web page's render made four thousand calls,
;;; nearly all from message-list and the trickle-down chase, each 121 us.

(defparameter *make-keyword-corpus*
  (list 'deck 'gdl-acc::length :length nil t "deck" "DECK" ":deck" "::deck" 42 3.5
        'gdl-user::|mixedCase| "mixed Case" #\a))

(defun make-keyword-general-path (&rest strings)
  "The general path alone, as make-keyword was before the memo."
  (gendl::%make-keyword
   (apply #'gendl::string-append
          (mapcar #'(lambda (string) (string (gendl::%make-keyword string))) strings))))

(defun make-keyword-single-arguments ()
  "Each corpus item through make-keyword against the general path, twice
over so the second answer comes from the memo.  Any item the two disagree
on is listed with both answers."
  (let ((general (mapcar #'make-keyword-general-path *make-keyword-corpus*))
        (first-pass (mapcar #'make-keyword *make-keyword-corpus*))
        (second-pass (mapcar #'make-keyword *make-keyword-corpus*)))
    (list :differs (loop for item in *make-keyword-corpus*
                         for g in general for f in first-pass
                         unless (eq g f) collect (list item g f))
          :stable (equal first-pass second-pass)
          :keywords (every #'keywordp first-pass)
          :memoized (and (eq (gethash 'deck gendl::*symbol-keyword-memo*) :deck) t))))

(defun make-keyword-several-arguments ()
  "The general path is still the answer for several arguments, and for none."
  (list (make-keyword "a" 'b :c) (make-keyword) (make-keyword nil nil)
        (make-keyword "deck" 'deck)))

(defun make-keyword-message-list ()
  "message-list goes through the memo: the same keywords, from the same
symbols, on a second call."
  (let ((o (make-object 'make-keyword-probe)))
    (let ((first-call (the-object o (message-list :category :all)))
          (second-call (the-object o (message-list :category :all))))
      (list :stable (equal first-call second-call)
            :has-slots (and (member :width first-call) (member :area first-call) (member :child first-call) t)
            :trickle-down (the-object o child width)))))

(define-object make-keyword-probe ()
  :input-slots ((width 3) (height 4))
  :computed-slots ((area (* (the width) (the height))))
  :trickle-down-slots (width)
  :objects ((child :type 'make-keyword-probe-child)))

(define-object make-keyword-probe-child () :input-slots (width))

;;; Not named make-keyword: in this package that is gendl:make-keyword, the
;;; function under test, and a define-object of that name makes it a class
;;; too -- refused outright where the gendl package is locked (the Genworks
;;; GDL images), and a class nobody asked for everywhere else.

(define-object make-keyword-test ()
  :computed-slots
  ((regression-test-data
    (list :single (make-keyword-single-arguments)
          :several (make-keyword-several-arguments)
          :message-list (make-keyword-message-list)))))

(register-test-definition 'make-keyword-test)
