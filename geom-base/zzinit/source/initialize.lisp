;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(defparameter *settings* (list (list 'cl-who:*prologue* cl-who:*prologue* "<!doctype HTML>")
			       (list 'cl-who:*attribute-quote-char* cl-who:*attribute-quote-char* #\")
			       ;;(list 'cl-who:*downcase-tokens-p* cl-who:*downcase-tokens-p* nil)
			       (list 'cl-who:*downcase-tokens-p* cl-who:*downcase-tokens-p* t)
			       (list 'gdl:*gs-path* gdl:*gs-path* #'(lambda() (glisp:find-gs-path)))))

(defun initialize () (glisp:set-settings *settings*))

