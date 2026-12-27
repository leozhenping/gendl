;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; The suite's own verdict (regression/utils/source/functions.lisp).
;;; run-regression-tests-pass-fail answers by what the report says, not by
;;; how long it is: the count of tests run is part of the passing line, so
;;; a suite of a hundred tests or more has a longer line than a suite of
;;; ninety-nine.  The reports here are of the form lift writes.

(defun suite-verdict-report (count &optional (ending "all passed!"))
  (format nil "Test Report for GDL-REGRESSION-TESTS: ~d test~:p run, ~a" count ending))

(defun suite-verdict-cases ()
  (flet ((verdict (report)
           (gdl-lift-utils::regression-report-passed-p report)))
    (list :tests-9 (verdict (suite-verdict-report 9))
          :tests-99 (verdict (suite-verdict-report 99))
          :tests-100 (verdict (suite-verdict-report 100))
          :tests-102 (verdict (suite-verdict-report 102))
          :tests-12345 (verdict (suite-verdict-report 12345))
          :line-ended (verdict (format nil "~a~%" (suite-verdict-report 102)))
          :one-failure (verdict (suite-verdict-report 102 "1 Failure."))
          :failure-with-details
          (verdict (format nil "~a~%~%Failure: a test that quotes \"all passed!\"~%"
                           (suite-verdict-report 102 "1 Failure.")))
          :empty (verdict "")
          :no-report (verdict nil))))

(define-object suite-verdict ()
  :computed-slots
  ((regression-test-data (suite-verdict-cases))))

(register-test-definition 'suite-verdict)
