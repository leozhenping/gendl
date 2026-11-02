;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;; --- PDF output: in memory, then bytes -------------------------------------
;;;
;;; A PDF is a byte stream whose cross-reference table records the
;;; byte offset of every object; cl-pdf takes those offsets from
;;; `file-position' on the stream it writes.  So the stream it writes
;;; must count one per byte, and the bytes must reach the target
;;; unchanged.  Until 2026-09-21 with-format got there by way of a
;;; temporary file: cl-pdf wrote the file, the file was read back as
;;; a string and the string written to the target.  Every step of
;;; that trip has an encoding, and any one of them being multi-byte
;;; (a utf-8 default, a utf-8 HTTP reply stream) doubled every byte
;;; above 127 -- embedded fonts, images -- and left the offsets
;;; pointing short of their objects.  Base-14 drawings never showed
;;; it; the first document with an embedded TrueType did.
;;;
;;; Now: cl-pdf writes into an in-memory stream that is exact and
;;; bivalent on every Lisp (a flexi-stream over an octet buffer,
;;; latin-1, so a character is a byte and `write-byte' works too --
;;; cl-pdf writes bytes under its :pdf-binary feature, characters
;;; otherwise), the result is a vector of octets, and
;;; `write-pdf-octets' hands them to the target stream in whatever
;;; form it takes: bytes to a binary or bivalent stream (an HTTP
;;; reply stream, an Allegro simple-stream), characters to a
;;; character-only stream, which must then carry a single-byte
;;; encoding -- the file case does, by the pdf format's own
;;; external-format slot, and a stream that declares a multi-byte
;;; encoding is refused with an error that says why.  No temporary
;;; file, no reading back, nothing to delete.

(defun call-with-pdf-buffer (function)
  "Call FUNCTION with a fresh in-memory output stream suited to cl-pdf
-- a bivalent latin-1 flexi-stream over an octet buffer, whose
file-position is the byte count -- and return what was written as a
vector of (unsigned-byte 8)."
  (let* ((buffer (flexi-streams:make-in-memory-output-stream))
         (out (flexi-streams:make-flexi-stream buffer :external-format :latin-1)))
    (funcall function out)
    (finish-output out)
    (flexi-streams:get-output-stream-sequence buffer)))

(defun octet-capable-stream-p (stream)
  "Does STREAM take `write-sequence' of octets?  A binary or bivalent
stream by its element type; every Allegro simple-stream (files,
sockets, HTTP replies) whatever it reports; a broadcast stream, whose
element type is T."
  (let ((element-type (stream-element-type stream)))
    (or #+allegro (typep stream 'excl:simple-stream)
        (eq element-type t)
        (and (not (eq element-type 'character))
             (not (eq element-type 'base-char))
             (ignore-errors (subtypep '(unsigned-byte 8) element-type))))))

(defun multi-byte-external-format-p (stream)
  "T when STREAM's external format is known to encode some characters
as more than one byte (utf-8 and friends), NIL when it is known to be
single-byte or cannot be told.  Only the positive case is acted on.
A string stream holds characters, not encoded bytes, so whatever format
it reports (Clasp's say :UCS-4) does not apply."
  (when (typep stream 'string-stream)
    (return-from multi-byte-external-format-p nil))
  (let* ((ef (ignore-errors (stream-external-format stream)))
         (name (ignore-errors
                (string-downcase
                 (princ-to-string
                  #+ccl (if (typep ef 'ccl:external-format) (ccl:external-format-character-encoding ef) ef)
                  #-ccl (if (consp ef) (first ef) ef))))))
    (and name
         (or (search "utf" name)
             (search "ucs" name)
             (search "euc" name)
             (search "shift" name)
             (search "gbk" name)
             (search "big5" name))
         t)))

(defun write-pdf-octets (octets stream)
  "Write OCTETS, a finished PDF, to STREAM: as bytes when the stream
takes them, else as characters through a single-byte encoding.  A
character-only stream that declares a multi-byte encoding cannot
carry a PDF and is refused."
  (cond ((octet-capable-stream-p stream)
         (write-sequence octets stream))
        ((multi-byte-external-format-p stream)
         (error "with-format cannot write a PDF to ~s: it is a character stream with the multi-byte external format ~s.  Open the target as a binary stream, or as a character stream with a single-byte encoding (:latin1); an HTTP reply wants :format :binary on its publish."
                stream (stream-external-format stream)))
        (t
         (let ((string (make-string (length octets))))
           (loop for byte across octets
                 for i from 0
                 do (setf (char string i) (code-char byte)))
           (write-string string stream))))
  (values))


(defmacro with-format ((format stream-or-file &rest args) &body body)
  "Void [Macro]. Used to establish an output format and a stream to which data is to be sent. This
supports a full range of output options such as page dimensions, view transforms, view scales, etc.

A file named by STREAM-OR-FILE is opened with the format's own
`external-format' and `element-type' slots.  For the pdf and
pdf-multipage formats the document is rendered in memory and written
to the target as bytes (see `write-pdf-octets'); a stream passed in
must be binary, bivalent, or single-byte encoded.

:example


A bare 3D object writes a blank pdf page; draw it through a
`base-view` inside a `base-drawing`:

```lisp
 (define-object box-drawing (base-drawing)
   :objects
   ((main-view :type 'base-view
               :projection-vector (getf *standard-views* :trimetric)
               :object-roots (list (the box)))
    (box :type 'box :length 100 :width 100 :height 100 :hidden? t)))

 (gdl::with-format (pdf \"/tmp/box.pdf\")
    (write-the-object (make-object 'box-drawing) cad-output))
```

"

  (let ((flag (gensym))
        (pdf-out (gensym "PDF-OUT")))
    `(let ((*%format%* (make-object ',format ,@args)) ; by the format's kernel (kernel-make-object)
	   (file? (or (stringp ,stream-or-file) (pathnamep ,stream-or-file)))
           ;; A lens reads and prints floats under Gendl's double-float
           ;; convention whatever the image's global default (see
           ;; glisp:with-default-float-format).
           (*read-default-float-format* 'double-float))

       (let ((*stream* (if file?
                           (apply #'open
				  (append
				   (list
				    ,stream-or-file
				    :if-does-not-exist
				    (or (format-slot if-does-not-exist) :create)
				    :if-exists (or (format-slot if-exists) :error)
				    :direction (or (format-slot direction) :output))
				   (let ((external-format (format-slot external-format)))
				     (when external-format
				       (list :external-format external-format)))
				   (let ((element-type (format-slot element-type)))
				     (when element-type
				       (list :element-type element-type)))))
                           ,stream-or-file))
             (,flag t))

         (unwind-protect
              (progn
                (multiple-value-prog1
                    ,(case format
                       (pdf
                        `(write-pdf-octets
                          (call-with-pdf-buffer
                           (lambda (,pdf-out)
                             (pdf:with-document ()
                               (pdf:with-page
                                   (:bounds (make-array 4 :initial-contents
                                                        (list 0 0 (format-slot page-width)
                                                              (format-slot page-length))))
                                 (with-format-slots (page-width page-length background-color)
                                   (setq background-color (coerce (lookup-color background-color
                                                                                :ground :background) 'list))
                                   (pdf:with-saved-state
                                     (apply #'pdf:set-rgb-stroke (coerce background-color 'list))
                                     (apply #'pdf:set-rgb-fill (coerce background-color 'list))
                                     (pdf:move-to 0 0)
                                     (pdf:line-to page-width 0)
                                     (pdf:line-to page-width page-length) (pdf:line-to 0 page-length)
                                     (pdf:line-to 0 0) (pdf:fill-and-stroke)))
                                 (with-format-slots (page-width page-length)
                                   (pdf:translate (half page-width) (half page-length)))
                                 ,@body)
                               (pdf:write-document ,pdf-out))))
                          *stream*))

                       (pdf-multipage
                        `(write-pdf-octets
                          (call-with-pdf-buffer
                           (lambda (,pdf-out)
                             (pdf:with-document ()
                               ,@body
                               (pdf:write-document ,pdf-out))))
                          *stream*))

                       ;; FLAG -- consider having default
                       ;; initialize-output and finalize-output
                       ;; methods instead of these special
                       ;; cases. Special case is only really
                       ;; needed when we need to wrap things like
                       ;; in PDF.
                       ;;
                       (dxf `(progn (format *stream* *dxf-header*
                                            (or (and (format-slot units)
                                                     (getf *dxf-units*
                                                           (format-slot units)))
                                                (getf *dxf-units* :no-units)))
                                    ,@body
                                    (write-string *dxf-footer* *stream*)))
                       (otherwise `(progn (write-env (:initialize-output) )
                                          ,@body
                                          (write-env (:finalize-output)))))
                  (setq ,flag nil)))
           (when (and (or (stringp ,stream-or-file) (pathnamep ,stream-or-file)) (streamp *stream*))
             (close *stream* :abort ,flag))) nil))))



(in-package :pdf)

(defmethod write-to-page ((string string) (encoding single-byte-encoding) &optional escape)
  ;; There is no point to interpret \n and others in a special way
  ;; as they are not control characters within content stream

  (write-char #\( *page-stream*)
  (if (or escape
	  ;;
	  ;; DJC -- commented out the next two lines, will lodge Issue.
	  ;;
          ;;#+lispworks (lw:text-string-p string)		; may include unicode
          ;;#+allegro t
	  )
      (loop with charset = (charset encoding)
            for char across string
            do (case char
                 ((#\( #\) #\\)
                  (write-char #\\ *page-stream*)
                  (write-char char *page-stream*))
                 ;(#\Newline
                 ; (write-string "\\n" *page-stream*))
                 ;(#\Return
                 ; (write-string "\\r" *page-stream*))
                 ;(#\Tab
                 ; (write-string "\\t" *page-stream*))
                 (otherwise
                  (write-char (if #+lispworks (lw:base-char-p char)
                                  #+(or allegro sbcl) (standard-char-p char)
                                  #-(or lispworks allegro sbcl) t
                                  char
                                  (code-char (char-external-code char charset)))
                              *page-stream*))))
      (write-string string *page-stream*))
  (write-string ") " *page-stream*))
