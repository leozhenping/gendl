;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-user)

;;
;; The gdlAjax allowlist, by example.  Open /ajax-allowlist: its button
;; calls bump!, which the page rendered with gdl-ajax-call, so the call
;; passes under the default allowlist (:emitted); a gdlAjax naming any
;; other function on this session -- set-slot! on count, say -- is
;; refused with 403.  /ajax-allowlist-open says :any and admits
;; everything, as every page did before 2026-10-20.
;;
(define-object ajax-allowlist-test (base-ajax-sheet)

  :computed-slots
  ((count 0 :settable)

   (main-sheet-body (with-cl-who-string ()
                      (str (the main-section main-div)))))

  :objects
  ((main-section :type 'sheet-section
                 :inner-html (with-cl-who-string ()
                               (str (the development-links))
                               (:p "Count: " (str (the count)))
                               (:p (:button :onclick (the (gdl-ajax-call :function-key :bump!))
                                            "Bump")))))

  :functions
  ((bump! () (the (set-slot! :count (1+ (the count)))))))


(define-object ajax-allowlist-open (ajax-allowlist-test)
  :input-slots ((ajax-callable-functions :any)))


(publish-gwl-app "/ajax-allowlist" 'ajax-allowlist-test)
(publish-gwl-app "/ajax-allowlist-open" 'ajax-allowlist-open)
