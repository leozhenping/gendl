;;; cl-pdf copyright 2002-2005 Marc Battyani see license.txt for the details
;;; You can reach me at marc.battyani@fractalconcept.com or marc@battyani.net
;;; The homepage of cl-pdf is here: http://www.fractalconcept.com/asp/html/cl-pdf.html

(in-package :pdf)


(defmacro with-page ((&rest args) &body body)
  `(let* ((*page* (make-instance 'page ,@args)))
     (with-standard-io-syntax
       ;;
       ;; FLAG -- DJC set *read-default-float-format* to be compatible with GDL's default.
       ;;
       (let ((*read-default-float-format* 'double-float))
         (setf (content (content-stream *page*))
           (with-output-to-string (*page-stream*)
             ,@body))))
     t))

;;
;; cl-pdf 20231021 (the release in Quicklisp dists from 2023-10 on,
;; 2026-01-01 included) calls extended-ascii-p from pdf.lisp when it
;; writes a name object ("/Catalog"), but defines it only in
;; pdf-parser.lisp, which cl-pdf.asd does not compile: the first page
;; written dies with an undefined function.  Found 2026-10-08 moving
;; the vendored dist forward.  The definition is the parser's own.
;;
(unless (fboundp 'extended-ascii-p)
  (setf (fdefinition 'extended-ascii-p)
        (lambda (char) (<= 128 (char-code char) 253))))

