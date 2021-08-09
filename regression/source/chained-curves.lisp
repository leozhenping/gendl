;;
;; Copyright 2002, 2009 Genworks International and Genworks BV 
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

(defun chain-curves (curves)
  (flet ((rectify (start-or-end curve)
	   (ecase start-or-end
	     (:start curve)
	     (:end (theo curve reverse)))))
    (let* ((curve (first curves))
	   (end (theo curve end))
	   (rest (rest curves))
	   (neighbor-plist (dolist (candidate rest)
			     (cond ((coincident-point? end (theo candidate start))
				    (return (list :start candidate)))
				   ((coincident-point? end (theo candidate end))
				    (return (list :end candidate)))
				   (t nil)))))

      (cons curve
	    (when neighbor-plist
	      (chain-curves (let ((neighbor (apply #'rectify neighbor-plist)))
			      (cons neighbor (remove (second neighbor-plist) rest)))))))))


(define-object chained-curve-test (base-object)
  :computed-slots
  ((file-name (merge-pathnames "simple-island.iwp"
			       gdl-lift-utils::*lift-data-directory*))
   (curves (list-elements (the reader curves)))
   (chained-curves (chain-curves (the curves)))
   (regression-test-data (mapcar (lambda (curve)
				   (multiple-value-list
				    (theo curve b-spline-data)))
				 (the chained-curves))))

  :objects
  ((reader :type 'native-reader
	   :file-name (the file-name))))

(register-test-definition 'chained-curve-test)
