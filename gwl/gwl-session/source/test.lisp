;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-user)

(define-object test (gwl::session-control-mixin base-html-sheet)
  
  :computed-slots
  ((expires-at (+ (get-universal-time) 10))
   (recovery-url "/test.gdl")
   (recovery-expires-at (+ (the expires-at) (* 60 2))))) ;; 2 minutes after the recovery instance created

;;
;; FLAG -- move into main package.lisp for GWL.
;;
(eval-when (compile load eval) (export 'session-control-mixin))

(define-view (html-format test) ()
  
  :output-functions
  ((main-sheet
    ()
    (html
     (:html
      (:body
       (when gwl:*developing?* (the (write-development-links)))
       (:p (the write-self-link))
       (with-html-form () ((:input :type :submit)))))))))
    

(publish :path "/test.gdl"
         :function #'(lambda (req ent)
                       (gwl-make-object req ent "gwl-user::test")))
