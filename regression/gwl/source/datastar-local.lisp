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
;; A datastar-mixin page loads Datastar from the copy gwl ships under
;; /static/3rdpty/datastar/ when its local-assets? is true, the default,
;; and from gwl:*datastar-url* (the CDN) only when it is nil, as with the
;; other libraries there.  Until 2026-11-23 every such page loaded it from
;; the CDN.  The test makes a page each way and reads what its head names;
;; with local-assets? true no script in the head may come from another
;; origin.
;;

(define-object datastar-local-page (datastar-mixin base-html-page))

(defun datastar-local-cases ()
  (let ((local (make-object 'datastar-local-page))
        (remote (make-object 'datastar-local-page :local-assets? nil)))
    (let ((local-head (the-object local datastar-head-content))
          (remote-head (the-object remote datastar-head-content)))
      (list :local-url (the-object local datastar-url)
            :local-in-head (and (search "src=\"/static/3rdpty/datastar/datastar-1.0.4.js\"" local-head) t)
            :local-script-from-other-origin (and (or (search "src=\"http" local-head)
                                                     (search "src=\"//" local-head))
                                                 t)
            :remote-url-is-cdn (equal (the-object remote datastar-url) gwl:*datastar-url*)
            :remote-in-head (and (search gwl:*datastar-url* remote-head) t)))))

(define-object datastar-local (base-object)
  :computed-slots
  ((regression-test-data (datastar-local-cases))))

(register-test-definition 'datastar-local)
