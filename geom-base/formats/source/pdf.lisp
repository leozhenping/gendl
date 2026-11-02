;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-format pdf (2d-output)
  :documentation (:author "David J Cooper Jr [Genworks]"
                  :description "PDF is the most developed output format in GDL currently. Using PDF you can produce wireframe
renderings for geometric objects, text output with specified fonts and sizes, and arbitrary PDF commands. Full-blown typeset 
output is coming later.")

  ;;
  ;; The external-format and element-type a PDF FILE is opened with
  ;; by with-format (macro-redefs.lisp).  A PDF is a byte stream that
  ;; cl-pdf writes as characters, one per byte, so the file must be
  ;; opened with a single-byte encoding and no line-ending
  ;; translation: latin-1 everywhere, :octets on Allegro/Windows
  ;; (its :latin1 would still write CRLF).  Allegro/unix used to say
  ;; :default, which is whatever the locale says -- utf-8 on a modern
  ;; box, and every byte above 127 doubles (2026-09-21).  Since that
  ;; date the document is rendered in memory and written to the file
  ;; as bytes wherever the stream takes them, so these matter only on
  ;; a character-only stream (CCL, SBCL with a character element
  ;; type); they are kept truthful regardless.  The element-type
  ;; values follow cl-pdf/config.lisp.
  ;;

  :slots ((external-format
	   #+ccl :latin1
	   #+sbcl :latin-1
	   #+(or egcl dotcl ecl clasp) :latin-1
	   #-(or allegro ccl sbcl egcl dotcl ecl clasp) :default
	   #+(and allegro mswindows) :octets
	   #+(and allegro unix) :latin1
	   )

	  (element-type #+(and pdf-binary sbcl) :default
			#+(and pdf-binary ccl) '(unsigned-byte 8)
			#+(and pdf-binary allegro) nil
			#-(or sbcl ccl allegro egcl dotcl ecl clasp) (error "Need element-type for ~a~% "
						       (lisp-implementation-type))
			#-pdf-binary gdl:*with-format-element-type*))
  
  :functions
  ((postnet-bar 
    (digits)
    (let ((low-bar 3.6) (high-bar 9) (spacing 3.9))
      (pdf:with-saved-state (pdf:set-line-width 1.44)
        (pdf:move-to 0 0)
        (pdf:line-to 0 high-bar) (pdf:stroke)
        (pdf:translate spacing 0) (pdf:move-to 0 0)
        (dolist (digit digits)
          (write-env (:postnet-digit digit high-bar low-bar spacing)))
        (pdf:line-to 0 high-bar) (pdf:stroke))))
   

   (postnet-digit 
    (digit high-bar low-bar spacing)
    
    (let ((bits (aref +postnet-bits+ digit)))
      (dolist (bit bits)
        (pdf:line-to 0 (if bit high-bar low-bar)) (pdf:stroke) 
        (pdf:translate spacing 0) (pdf:move-to 0 0))))))


