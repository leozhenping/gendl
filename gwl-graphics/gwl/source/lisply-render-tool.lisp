(in-package :gendl-lisply)

;;;; render_png: an optional extra Lisply tool, specific to Gendl and
;;;; Genworks GDL backends. Renders geometry to a wireframe PNG via
;;;; the standalone drawing system (geom-base/drawing) and returns it
;;;; as an MCP image content block (base64), so vision-capable LLMs
;;;; can see the geometry they are building while iterating on model
;;;; definitions.  Rendered in process by gendl-raster (the svg lens,
;;;; then anti-aliased lines and the Hershey stroke font for the text)
;;;; when zpng is in the image; otherwise through the raster formats,
;;;; which need Gnu Ghostscript (gdl:*gs-path*).

(defun base64-encode-file (path)
  "Return the contents of the file at PATH as a base64 string."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in)
                             :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      (uiop:symbol-call :cl-base64 :usb8-array-to-base64-string bytes))))

;; lisply-image-case and lisply-find-package live in
;; gwl/lisply-backend/source/functions.lisp, shared with lisp_eval.

(defun render-png-handler (arguments)
  (let* ((expression (rest (assoc :EXPRESSION arguments)))
         (package-name (or (rest (assoc :PACKAGE arguments)) "GDL-USER"))
         (projection (or (rest (assoc :PROJECTION arguments)) "trimetric"))
         (layout (rest (assoc :LAYOUT arguments)))
         (leaves-entry (assoc :LEAVES arguments))
         (leaves (if leaves-entry (rest leaves-entry) t))
         (hidden-lines (rest (assoc :HIDDEN-LINES arguments)))
         (page-width (rest (assoc :PAGE-WIDTH arguments)))
         (page-length (rest (assoc :PAGE-LENGTH arguments))))
    (unless expression
      (error "render_png requires an 'expression' argument."))
    (let* ((*package* (lisply-find-package package-name))
           (value (eval (read-from-string expression)))
           (objects (if (listp value) value (list value)))
           (output-file (merge-pathnames
                         (format nil "~a.png" (glisp:unique-name "render"))
                         (glisp:temporary-folder))))
      (when (gendl-raster:raster-available?)
        ;; In process: no file, no Ghostscript.
        (let ((octets (apply #'gendl-raster:drawing-png
                             (append
                              (if leaves
                                  (list :object-roots objects)
                                  (list :objects objects))
                              (if layout
                                  (list :layout (make-keyword (lisply-image-case layout)))
                                  (list :projection (make-keyword (lisply-image-case projection))))
                              (when hidden-lines
                                (list :hidden-lines (make-keyword (lisply-image-case hidden-lines))))
                              (when page-width (list :width page-width))
                              (when page-length (list :length page-length))))))
          (return-from render-png-handler
            (list `(("type" . "image")
                    ("data" . ,(uiop:symbol-call :cl-base64 :usb8-array-to-base64-string octets))
                    ("mimeType" . "image/png"))))))
      (apply (if layout
                 'gdl-user::generate-multi-view-drawing
                 'gdl-user::generate-single-view-drawing)
             :format :png
             :output-file output-file
             (append
              (if leaves
                  (list :object-roots objects)
                  (list :objects objects))
              (if layout
                  (list :views-config (make-keyword (lisply-image-case layout)))
                  (list :projection-vector (make-keyword (lisply-image-case projection))))
              (when hidden-lines
                (list :hidden-lines (make-keyword (lisply-image-case hidden-lines))))
              (when page-width (list :width page-width))
              (when page-length (list :length page-length))))
      (let ((data (base64-encode-file output-file)))
        (delete-file output-file)
        (list `(("type" . "image")
                ("data" . ,data)
                ("mimeType" . "image/png")))))))

(register-lisply-tool
 "render_png"
 (make-tool-def
  :name "render_png"
  :description "Render Gendl/GDL geometry as a wireframe technical drawing and return it as a PNG image (MCP image content). Evaluates a Lisp expression yielding a GDL object (or list of objects) and draws it from the requested projection or multi-view layout. Use this to SEE the geometry you are building while iterating on model definitions."
  :properties
  '(("expression"
     . (("type" . "string")
        ("description" . "Lisp expression evaluating to a GDL object or list of objects, e.g. \"(make-object 'box :width 10 :length 6 :height 4)\" or a reference to an existing instance.")))
    ("projection"
     . (("type" . "string")
        ("description" . "Single-view direction: top, bottom, left, right, front, rear, or trimetric (default). Ignored when layout is given.")))
    ("layout"
     . (("type" . "string")
        ("description" . "Optional multi-view preset: orthographic-3view, standard-4view, isometric-plus-ortho, six-view-standard, or comparison-views.")))
    ("leaves"
     . (("type" . "boolean")
        ("description" . "If true (default), draw the leaves of the given object(s); if false, draw the object(s) directly.")))
    ("hidden-lines"
     . (("type" . "string")
        ("description" . "Hidden-line treatment: draw (default, plain wireframe), remove (edges hidden behind solid faces are left out), or dashed (hidden edges drawn dashed).")))
    ("package"
     . (("type" . "string")
        ("description" . "Package in which to evaluate expression (default GDL-USER).")))
    ("page-width"
     . (("type" . "number")
        ("description" . "Page width in points (default 612).")))
    ("page-length"
     . (("type" . "number")
        ("description" . "Page length in points (default 792)."))))
  :required '("expression"))
 #'render-png-handler)
