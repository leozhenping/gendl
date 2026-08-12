;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(gdl:define-package :gdl-lift-utils (:use :lift)
  (:export #:register-test-definition #:stress-test #:define-regression-tests #:run-regression-tests-pass-fail
           #:*input-directories-hash*
           #:seed-all-test-data #:*regression-test-report*))

(gdl:define-package :gdl-lift-tests (:use :gdl-lift-utils))
