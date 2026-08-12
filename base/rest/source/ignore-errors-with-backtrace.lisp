;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defmacro ignore-errors-with-backtrace (&body body)
  "Like IGNORE-ERRORS, but in case of failure, return backtrace string as third value."
  `(block %debug-escape
     (handler-bind
         ((error (lambda (condition)
                   (let ((backtrace (glisp:get-backtrace condition)))
                     (return-from %debug-escape (values nil condition backtrace))))))
       ,@body)))






