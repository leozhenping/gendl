;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(define-object update (base-html-sheet)

  :input-slots
  (return-to))

(define-lens (html-format update)()
  :output-functions
  ((main-sheet
    ()
    (let ((root (the :root))
          (return-to-root-path (the :return-to :root-path)))
      
      ;; a developer's page (*developing?*): elsewhere its address shows
      ;; the page and updates nothing
      (when *developing?* (the return-to (:update!)))
      ;; FLAG -- handle condition where this part no longer exists
      ;; after update.
      ;;
      (the-object root (:follow-root-path return-to-root-path) 
                  (:write-html-sheet))))))


(define-object update-full (base-html-sheet)
  :input-slots
  (return-to))

(define-lens (html-format update-full)()
  :output-functions
  ((main-sheet
    ()
    (let ((root (the :root))
          (return-to-root-path (the :return-to :root-path)))
      
      (when *developing?* (the-object root (:update!)))
      ;; FLAG -- handle condition where this part no longer exists
      ;; after update.
      ;;
      (the-object root (:follow-root-path return-to-root-path) 
                  (:write-html-sheet))))))


(define-object break-on (base-html-sheet)

  :input-slots
  (break-on)

  :functions
  ((write-html-sheet
    nil
    ;; a developer's page (*developing?*)
    (when *developing?* (set-self (the break-on)))
    (the break-on write-html-sheet))))





