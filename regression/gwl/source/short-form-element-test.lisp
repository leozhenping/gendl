;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-user)


(define-object test-form-short (base-ajax-sheet)
  
  :computed-slots 
  ((main-sheet-body (with-cl-who-string ()
                      (str (the development-links))
                      (str (the main-section main-div))
                      )))
  
  :objects
  ((main-section :type 'short-main-section)))

(define-lens (html-format test-form-short)())

(define-object short-main-section (base-ajax-sheet)

  :objects
  ((username :type 'text-form-control   
             :size 35
             :maxlength 30
             :allow-nil? t
             :default "Ron Paul"
             :ajax-submit-on-change? t
             )))


(define-lens (html-format short-main-section)()
  :output-functions
  ((inner-html
    ()
    (with-cl-who ()
      (with-html-form (:cl-who? t)
        (str (the username html-string))
        ((:input :type :submit :value " OK " )))))))

                                     
                                     
(publish-gwl-app  "/fes" "gwl-user::test-form-short")
