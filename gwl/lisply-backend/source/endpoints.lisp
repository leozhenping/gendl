(in-package :gendl-lisply)

;;;; Lisply Supported Endpoints

;; Define supported Lisply endpoints for common Gendl operations
;; including those needed for Lisply handshaking e.g. /lisply/tools/list

(defun %lisply-request-header (req name)
  "The value of request header NAME, case-insensitively, from REQ's
non-standard-header alist, or NIL -- without the memoizing lookup of
header-slot-value."
  (dolist (cell (net.aserve::request-headers req))
    (when (string-equal (string (car cell)) name)
      (return (cdr cell)))))

(defun lisply-authorized-p (req)
  "T when no secret is required, or REQ carries it as X-Lisply-Secret."
  (let ((secret (lisply-secret)))
    (cond ((null secret) t)
          ((eq secret :unavailable) nil)      ; a secret file was named but cannot be read
          (t (let ((given (%lisply-request-header req "x-lisply-secret")))
               (and (stringp given) (string= given secret)))))))

(defparameter *lisply-authorizer*
  (make-instance 'net.aserve:function-authorizer
                 :function (lambda (req ent auth)
                             (declare (ignore auth))
                             (if (lisply-authorized-p req)
                                 t
                                 (progn
                                   (with-http-response (req ent :response *response-forbidden*
                                                                :content-type "text/plain")
                                     (with-http-body (req ent)
                                       (write-string "Forbidden." *html-stream*)))
                                   :done))))
  "Guards every /lisply endpoint (see *LISPLY-SECRET*).")

(defun decode-lisply-request (body-string)
  "BODY-STRING decoded as JSON, its object keys interned the way the
endpoints look them up (\"code\" -> :CODE): cl-json's own default key
conversion, bound here rather than taken from the global setting.  An
application loaded into the same image may change that setting for its
own requests; one that set it to IDENTITY turned \"code\" into :|code|,
and lisp-eval found no code and answered NIL for everything."
  (let ((json:*json-identifier-name-to-lisp* #'json:camel-case-to-lisp)
        (json:*json-symbols-package* (find-package :keyword)))
    (with-input-from-string (ss body-string)
      (json:decode-json ss))))

(defvar *lisply-doc-providers* nil
  "Ordered list of registered Lisply documentation provider plists.
Each entry has :id, :description, :provider, optional :path, and :content-type.")

(defun register-lisply-doc (id description provider &key path (content-type "text/markdown; charset=utf-8"))
  "String. Register or replace a Lisply documentation entry under ID in `*lisply-doc-providers*`.
PROVIDER may be a function designator of 1 arg `(id)` returning markdown/text, a pathname,
a file path string, or a literal content string."
  (let* ((entry (list :id id
                      :description description
                      :provider provider
                      :path path
                      :content-type content-type))
         (pos (position id *lisply-doc-providers* :key (lambda (e) (getf e :id)) :test #'string=)))
    (if pos
        (setf (nth pos *lisply-doc-providers*) entry)
        (setq *lisply-doc-providers* (append *lisply-doc-providers* (list entry))))
    id))

(defun %url-decode (str)
  (with-output-to-string (out)
    (let ((len (length str))
          (i 0))
      (loop while (< i len)
            do (let ((ch (char str i)))
                 (cond ((and (char= ch #\%) (<= (+ i 3) len))
                        (let ((code (ignore-errors (parse-integer str :start (+ i 1) :end (+ i 3) :radix 16))))
                          (if code
                              (progn (write-char (code-char code) out) (incf i 3))
                              (progn (write-char ch out) (incf i)))))
                       ((char= ch #\+)
                        (write-char #\Space out)
                        (incf i))
                       (t
                        (write-char ch out)
                        (incf i))))))))

(defun %resolve-lisply-doc-file (relative-or-abs)
  (let* ((rel (if (and (stringp relative-or-abs)
                       (>= (length relative-or-abs) 12)
                       (string= relative-or-abs "/src/gendl/" :end1 11))
                  (subseq relative-or-abs 11)
                  (namestring relative-or-abs)))
         (candidates (remove nil
                             (list (probe-file relative-or-abs)
                                   (when (and (boundp 'glisp:*gendl-source-home*) glisp:*gendl-source-home*)
                                     (probe-file (merge-pathnames rel glisp:*gendl-source-home*)))
                                   (probe-file (merge-pathnames rel #P"/src/gendl/"))
                                   (when (and (boundp 'glisp:*gendl-home*) glisp:*gendl-home*)
                                     (probe-file (merge-pathnames rel glisp:*gendl-home*)))
                                   (when (and (boundp 'glisp:*gdl-home*) glisp:*gdl-home*)
                                     (probe-file (merge-pathnames rel glisp:*gdl-home*)))))))
    (first candidates)))

(defun %read-doc-file-string (path)
  (let ((resolved (%resolve-lisply-doc-file path)))
    (when resolved
      (with-open-file (in resolved :direction :input :external-format :utf-8)
        (let* ((len (file-length in))
               (buf (make-string len))
               (n (read-sequence buf in)))
          (if (= n len) buf (subseq buf 0 n)))))))

(defun %find-lisply-doc-package (name)
  (or (find-package name)
      (find-package (lisply-image-case name))
      (find-package (string-upcase name))
      (find-package (string-downcase name))))

(defun %find-lisply-doc-symbol (spec)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) spec))
         (colon (position #\: trimmed)))
    (cond (colon
           (let* ((pkg-name (subseq trimmed 0 colon))
                  (rest-start (if (and (< (1+ colon) (length trimmed))
                                       (char= (char trimmed (1+ colon)) #\:))
                                  (+ colon 2)
                                  (1+ colon)))
                  (sym-name (subseq trimmed rest-start))
                  (pkg (if (zerop (length pkg-name))
                           (find-package :keyword)
                           (%find-lisply-doc-package pkg-name))))
             (when (and pkg (plusp (length sym-name)))
               (or (find-symbol (lisply-image-case sym-name) pkg)
                   (find-symbol (string-upcase sym-name) pkg)
                   (find-symbol (string-downcase sym-name) pkg)))))
          ((plusp (length trimmed))
           (loop for pkg-name in '(:gdl-user :geom-base :surf :gdl :gwl :batten :manifold-mesh)
                 for pkg = (find-package pkg-name)
                 for sym = (and pkg
                                (or (find-symbol (lisply-image-case trimmed) pkg)
                                    (find-symbol (string-upcase trimmed) pkg)
                                    (find-symbol (string-downcase trimmed) pkg)))
                 when sym return sym)))))

(defun %yayao-fn (name)
  (let ((pkg (find-package :yayao)))
    (when pkg
      (let ((sym (find-symbol (symbol-name name) pkg)))
        (when (and sym (fboundp sym)) sym)))))

(defun %fallback-describe-symbol-markdown (sym)
  (let ((cls (find-class sym nil))
        (fdoc (documentation sym 'function))
        (vdoc (documentation sym 'variable))
        (tdoc (documentation sym 'type)))
    (with-output-to-string (out)
      (format out "# ~(~a:~a~)~%~%" (package-name (symbol-package sym)) (symbol-name sym))
      (cond ((and cls (typep cls 'gdl::gdl-class))
             (or (ignore-errors
                   (write-string (describe-object-type (symbol-name sym) :package (symbol-package sym)) out))
                 (format out "~a~%" (or (getf (gdl::gdl-documentation cls) :description) "GDL object."))))
            (fdoc (format out "~a~%" fdoc))
            (vdoc (format out "~a~%" vdoc))
            (tdoc (format out "~a~%" tdoc))
            (t (format out "*No documentation recorded.*~%"))))))

(defun %fetch-ref-doc (spec)
  (let ((sym (%find-lisply-doc-symbol spec)))
    (when sym
      (let ((md-fn (%yayao-fn '#:describe-symbol-markdown)))
        (values (if md-fn
                    (funcall md-fn sym)
                    (%fallback-describe-symbol-markdown sym))
                "text/markdown; charset=utf-8")))))

(defun %one-line-doc-summary (doc)
  (let ((raw (if (consp doc) (getf doc :description) doc)))
    (when (stringp raw)
      (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) raw))
             (nl (position #\Newline trimmed))
             (line (if nl (subseq trimmed 0 nl) trimmed)))
        (if (> (length line) 110)
            (concatenate 'string (subseq line 0 107) "...")
            line)))))

(defun %fetch-pkg-doc (pkg-name)
  (let ((pkg (%find-lisply-doc-package (string-trim '(#\Space #\Tab #\Newline #\Return) pkg-name))))
    (when pkg
      (let ((list-fn (%yayao-fn '#:list-symbols))
            (desc-fn (%yayao-fn '#:describe-symbol)))
        (values
         (with-output-to-string (out)
           (format out "# Package `~(~a~)`~%~%" (package-name pkg))
           (if (and list-fn desc-fn)
               (let ((entries (funcall list-fn pkg :external-only? t)))
                 (format out "~d exported definitions.~%~%" (length entries))
                 (dolist (pair '((:object . "Objects")
                                 (:format . "Formats")
                                 (:macro . "Macros")
                                 (:function . "Functions")
                                 (:variable . "Variables")
                                 (:class . "Classes")))
                   (let ((items (remove-if-not (lambda (e) (eq (getf e :kind) (car pair))) entries)))
                     (when items
                       (format out "## ~a (~d)~%~%" (cdr pair) (length items))
                       (dolist (e items)
                         (let* ((s (getf e :symbol))
                                (pl (funcall desc-fn s))
                                (summary (%one-line-doc-summary (getf pl :doc))))
                           (format out "- `~(~a~)`~@[ -- ~a~]~%" s summary)))
                       (format out "~%")))))
               (let ((syms nil))
                 (do-external-symbols (s pkg)
                   (when (eq (symbol-package s) pkg) (push s syms)))
                 (dolist (s (sort syms #'string< :key #'symbol-name))
                   (format out "- `~(~a~)`~%" s)))))
         "text/markdown; charset=utf-8")))))

(defun %probe-live-cap (pkg-designator sym-name &rest args)
  (let* ((pkg (find-package pkg-designator))
         (sym (and pkg (find-symbol (symbol-name sym-name) pkg))))
    (when (and sym (fboundp sym))
      (ignore-errors (apply sym args)))))

(defun %live-geometry-kernel ()
  (let ((surf (find-package :surf)))
    (when surf
      (let ((sym (find-symbol (symbol-name '#:*geometry-kernel*) surf)))
        (when (and sym (boundp sym)) (symbol-value sym))))))

(defun %topic-cad-exchange-doc (id)
  (declare (ignore id))
  (let* ((kernel (%live-geometry-kernel))
         (brep-export? (and kernel (%probe-live-cap :surf '#:usd-brep-export-available? kernel)))
         (brep-import? (and kernel (%probe-live-cap :surf '#:usd-brep-import-available? kernel)))
         (mesh-bool? (%probe-live-cap :geom-base '#:mesh-boolean-available?))
         (step-avail? (let ((s (and (find-package :surf)
                                    (find-symbol (symbol-name '#:read-step-file) :surf))))
                        (and s (fboundp s) (find-package :smlib)
                             (find-class (find-symbol (symbol-name '#:geometry-kernel) :smlib) nil)
                             t))))
    (with-output-to-string (out)
      (format out "# Topic: CAD & OpenUSD Exchange~%~%")
      (format out "## Live Image Capabilities~%")
      (format out "- OpenUSD `.usda`/`.usdz` export & import: **available** (pure Common Lisp)~%")
      (format out "- OpenUSD exact `omniSolid` `BrepArray` export: **~:[unavailable (mesh fallback)~;available~]**~%" brep-export?)
      (format out "- OpenUSD exact `omniSolid` `BrepArray` import: **~:[unavailable (meshes & metadata only)~;available~]**~%" brep-import?)
      (format out "- Mesh booleans (`united-mesh`, `subtracted-mesh`, `intersected-mesh`): **~:[unavailable~;available~]**~%" mesh-bool?)
      (format out "- STEP / IGES exchange: **~:[Genworks GDL SMLib only~;available~]**~%~%" step-avail?)
      (format out "## OpenUSD Outbound Export (`.usda` / `.usdz`)~%~%")
      (format out "```lisp~%")
      (format out "(geom-base:write-usd obj \"/tmp/part.usdz\" :up-axis :y :physics? t :representation :both)~%")
      (format out "(geom-base:write-usd obj \"/tmp/part.usda\" :representation :brep)~%")
      (format out "(geom-base:usd-string obj :variants (list (list \"config\" :default \"a\" :choices (list (cons \"a\" obj-a) (cons \"b\" obj-b)))))~%")
      (format out "```~%~%")
      (format out "- Format `geom-base:usd` slots: `:representation` (`:both` default, `:brep`, `:mesh`), `:up-axis` (`:z` or `:y`), `:meters-per-unit`, `:physics?`, `:variants`, `:native-primitives?`, `:instance-prototypes?`, `:sections`, `:min-sections`, `:max-triangles`, `:deduplicate-meshes?` (default `t`; repeated meshes hoist into `/_Prototypes` with composed prim path `/.../Mesh/Mesh` vs `/.../Mesh` when `nil`). Cached primitive meshes and deduplicated prototypes assume outward canonical winding on rotated copies.~%~%")
      (format out "## OpenUSD Inbound Import & SysML v2 Digital Thread~%~%")
      (format out "```lisp~%")
      (format out "(surf:read-usd \"/tmp/part.usda\")~%")
      (format out "(surf:read-usdz \"/tmp/part.usdz\")~%")
      (format out "(surf:usd-read-breps \"/tmp/part.usda\")~%")
      (format out "(surf:sysml-v2-usd-demo)~%")
      (format out "```~%~%")
      (format out "Inspect symbols directly with `get_docs(id=\"ref:geom-base:write-usd\")`, `get_docs(id=\"ref:geom-base:usd\")`, `get_docs(id=\"ref:surf:read-usd\")`, or `get_docs(id=\"pkg:geom-base\")`.~%"))))

(defun %topic-mesh-stl-manifold-doc (id)
  (declare (ignore id))
  (let ((mesh-bool? (%probe-live-cap :geom-base '#:mesh-boolean-available?))
        (manifold? (%probe-live-cap :manifold-mesh '#:available?)))
    (with-output-to-string (out)
      (format out "# Topic: Mesh Booleans, STL & OpenSCAD~%~%")
      (format out "## Live Image Capabilities~%")
      (format out "- `geom-base:mesh-boolean-available?`: **~:[nil~;t~]**~%" mesh-bool?)
      (format out "- `manifold-mesh:available?`: **~:[nil~;t~]**~%~%" manifold?)
      (format out "## Declarative Mesh Booleans (`geom-base`)~%~%")
      (format out "- Objects: `geom-base:united-mesh`, `geom-base:subtracted-mesh`, `geom-base:intersected-mesh` (take `:mesh` and `:other-mesh`, plus optional `:sections`).~%")
      (format out "- Wrap meshable assemblies with `geom-base:meshed-object`, construct custom closed meshes with `geom-base:mesh-solid`, or import binary STL via `geom-base:stl-file-mesh`.~%")
      (format out "- Non-closed operands or missing engine signal `geom-base:mesh-boolean-error`.~%~%")
      (format out "```lisp~%")
      (format out "(define-object drilled-plate (base-object)~%")
      (format out "  :hidden-objects ((plate :type 'box :width 40 :length 30 :height 10)~%")
      (format out "                   (hole :type 'cylinder :radius 5 :length 16 :orientation (alignment :rear (make-vector 0 0 1))))~%")
      (format out "  :objects ((result :type 'subtracted-mesh :mesh (the plate) :other-mesh (the hole))))~%~%")
      (format out "(geom-base:write-mesh-stl (list part) \"/tmp/part.stl\")~%")
      (format out "(multiple-value-bind (octets report) (geom-base:stl-octets (list part))~%")
      (format out "  (geom-base:stl-report-text report))~%")
      (format out "```~%~%")
      (format out "Also supports OpenSCAD output via `(with-format (scad \"/tmp/part.scad\") (write-the-object part cad-output))`.~%"))))

(defun %topic-batten-nurbs-doc (id)
  (declare (ignore id))
  (let* ((batten? (not (null (find-package :batten))))
         (bk (and (find-package :surf)
                  (let ((s (find-symbol (symbol-name '#:*batten-geometry-kernel*) :surf)))
                    (and s (boundp s) t))))
         (cur (%live-geometry-kernel)))
    (with-output-to-string (out)
      (format out "# Topic: Batten Pure-CL NURBS~%~%")
      (format out "## Live Image Capabilities~%")
      (format out "- `:batten` package loaded: **~:[no~;yes~]**~%" batten?)
      (format out "- `surf:*batten-geometry-kernel*` available: **~:[no~;yes~]**~%" bk)
      (format out "- Current `surf:*geometry-kernel*`: `~(~s~)`~%~%" (type-of cur))
      (format out "## Core NURBS Types & Usage~%~%")
      (format out "- Curves (`surf`): `b-spline-curve`, `arc-curve`, `circular-curve`, `elliptical-curve`, `fitted-curve`, `trimmed-curve`.~%")
      (format out "- Surfaces (`surf`): `b-spline-surface`, `lofted-surface`, `revolved-surface`, `ruled-surface`, `coons-surface`, `planar-surface`, `fitted-surface`.~%")
      (format out "- Pass `:geometry-kernel surf:*batten-geometry-kernel*` to any curve/surface to compute purely in Common Lisp even when SMLib is active, or inspect `:batten` directly via `get_docs(id=\"pkg:batten\")`.~%"))))

(defun %topic-make-gdl-app-doc (id)
  (declare (ignore id))
  (with-output-to-string (out)
    (format out "# Topic: Standalone Distributions (`make-gdl-app` & `gdl-app`)~%~%")
    (format out "Build standalone GDL runtime executables and distributions with `gdl:make-gdl-app` or by instantiating `gdl:gdl-app` and sending `(the make!)`.~%~%")
    (format out "```lisp~%")
    (format out "(gdl:make-gdl-app~%")
    (format out "  :application-name \"my-app\"~%")
    (format out "  :destination-directory \"/tmp/my-app/\"~%")
    (format out "  :overwrite? t~%")
    (format out "  :application-fasls (list \"/path/to/my-app.fasl\")~%")
    (format out "  :restart-app-function 'my-pkg:start-app)~%")
    (format out "```~%~%")
    (format out "## Key Inputs (`gdl:gdl-app`)~%")
    (format out "- `:application-name`, `:destination-directory`, `:overwrite?`, `:overwrite-validation-function`~%")
    (format out "- `:application-fasls`, `:pre-load-form`, `:post-load-form`, `:pre-make-function`, `:post-make-function`~%")
    (format out "- `:restart-init-function`, `:restart-app-function`, `:gdlinit-content`~%")
    (format out "- `:build-level` (`:runtime`, `:pro`, `:gwl`, etc.), `:static-folders`~%")
    (format out "- Runtime native libraries (`libmanifoldc`, SMLib shared libraries where used) are loaded dynamically at runtime via CFFI/UFFI library paths.~%")))

(defun %register-default-lisply-docs ()
  (register-lisply-doc "claude-lisply-md"
                       "Gendl Lisply backend API and HTTP service documentation"
                       #P"gwl/lisply-backend/CLAUDE.md"
                       :path "/src/gendl/gwl/lisply-backend/CLAUDE.md")
  (register-lisply-doc "claude-gendl-md"
                       "Main Gendl documentation and development guide"
                       #P"CLAUDE.md"
                       :path "/src/gendl/CLAUDE.md")
  (register-lisply-doc "glime-md"
                       "Message lookup and reference checking: the gendl_messages and gendl_check tools"
                       #P"gwl/lisply-backend/GLIME.md"
                       :path "/src/gendl/gwl/lisply-backend/GLIME.md")
  (register-lisply-doc "topic:cad-exchange"
                       "Quickstart card: OpenUSD (.usda/.usdz, BrepArray, UsdPhysics, variantSets, read-usd), STEP/IGES status, and CAD exchange"
                       #'%topic-cad-exchange-doc)
  (register-lisply-doc "topic:mesh-stl-manifold"
                       "Quickstart card: Manifold mesh booleans (united-mesh, subtracted-mesh, intersected-mesh), mesh-solid, STL, and OpenSCAD"
                       #'%topic-mesh-stl-manifold-doc)
  (register-lisply-doc "topic:batten-nurbs"
                       "Quickstart card: Pure-CL Batten NURBS curves, surfaces, and *batten-geometry-kernel*"
                       #'%topic-batten-nurbs-doc)
  (register-lisply-doc "topic:make-gdl-app"
                       "Quickstart card: Standalone GDL runtime distributions via make-gdl-app and gdl-app"
                       #'%topic-make-gdl-app-doc))

(%register-default-lisply-docs)

(defun lisply-doc-list ()
  "Alist suitable for JSON encoding as `/lisply/docs/list`."
  (let ((entries
          (mapcar (lambda (entry)
                    (let ((id (getf entry :id))
                          (desc (getf entry :description))
                          (path (getf entry :path)))
                      (if path
                          `((:id . ,id) (:description . ,desc) (:path . ,path))
                          `((:id . ,id) (:description . ,desc)))))
                  *lisply-doc-providers*))
        (templates
          (list `((:id . "ref:<pkg>:<sym>")
                  (:template . t)
                  (:description . "Dynamic symbol lookup returning untruncated markdown reference (e.g. ref:geom-base:write-usd, ref:manifold-mesh:mesh-boolean, ref:gdl:make-gdl-app; ref:<sym> searches default packages)."))
                `((:id . "pkg:<pkg>")
                  (:template . t)
                  (:description . "Dynamic package index listing all exported definitions grouped by kind (e.g. pkg:geom-base, pkg:surf, pkg:batten, pkg:manifold-mesh).")))))
    `((:docs . ,(coerce (append entries templates) 'vector)))))

(defun fetch-lisply-doc (id)
  "Values: (values content content-type) for doc ID, or NIL if unknown."
  (let* ((decoded (%url-decode (string id)))
         (entry (find decoded *lisply-doc-providers* :key (lambda (e) (getf e :id)) :test #'string=)))
    (cond (entry
           (let ((provider (getf entry :provider))
                 (ctype (or (getf entry :content-type) "text/markdown; charset=utf-8")))
             (cond ((or (functionp provider) (and (symbolp provider) (fboundp provider)))
                    (multiple-value-bind (text custom-ctype) (funcall provider decoded)
                      (values text (or custom-ctype ctype))))
                   ((pathnamep provider)
                    (values (%read-doc-file-string provider) ctype))
                   ((stringp provider)
                    (values (or (when (getf entry :path) (%read-doc-file-string (getf entry :path)))
                                (%read-doc-file-string provider)
                                provider)
                            ctype))
                   (t (values nil ctype)))))
          ((and (>= (length decoded) 4) (string-equal decoded "ref:" :end1 4))
           (%fetch-ref-doc (subseq decoded 4)))
          ((and (>= (length decoded) 4) (string-equal decoded "pkg:" :end1 4))
           (%fetch-pkg-doc (subseq decoded 4)))
          (t (values nil nil)))))

(defun lisply-bot-instructions ()
  "String. Concise Gendl/GDL bot onboarding instructions served at `/lisply/instructions`."
  "Gendl / Genworks GDL Lisply Backend (MCP)
- Evaluate expressions in GDL-USER (or pass package: \"GDL-USER\"); only the first top-level form in lisp_eval runs, so wrap multiple forms in (progn ...).
- Before writing define-object or (the ...) code: call describe_object(type) for inputs, gendl_messages(type/form/chain) for inherited messages, and gendl_check(text/file) to catch invalid (the ...) references.
- Live API & Topic Docs: call get_docs_list(), then get_docs(id=\"topic:cad-exchange\") for OpenUSD (.usda/.usdz, BrepArray, UsdPhysics, variantSets, read-usd), Mesh Booleans (Manifold united-mesh/subtracted-mesh/intersected-mesh), STL/SCAD, Batten NURBS, and make-gdl-app; or get_docs(id=\"ref:<pkg>:<symbol>\") for any live symbol docstring/slots (e.g. \"ref:geom-base:write-usd\", \"ref:surf:read-usd\", \"ref:gdl:make-gdl-app\").")

(defun publish-lisply-endpoints (server)
  "Publish the standard Lisply endpoints on SERVER, each but the ping
behind *lisply-authorizer*.  A publisher: ENABLE-LISPLY! puts it on
*PUBLISHERS*."
  (progn
    ;; Basic ping endpoint for alive test.  Left open even when a
    ;; secret is set: it answers only "pong", and container
    ;; healthchecks, watchdogs and dashboards ask it without one.
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* *lisply-ping-endpoint*)
     :server server
     :content-type "text/plain"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (format *html-stream* "pong")))))

    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/resources/list")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (json:encode-json nil *html-stream*)))))

    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/prompts/list")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (json:encode-json nil *html-stream*)))))

    ;; General-purpose evaluation including compile-file, load-file,
    ;; ql:quickload of systems etc. - powerful so need to be careful
    ;; with this.
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix*
                        *lisply-eval-endpoint*)
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (let* ((body-string (request-body-text req))
                (json-input (when (plusp (length body-string))
                              (decode-lisply-request body-string)))
                (code (rest (assoc :CODE json-input)))
                (requested-package
                  (or (rest (assoc :PACKAGE json-input))
                      (package-name *package*)))
                (eval-package nil)
                stdout-string
                result
                (error
                  (unless json-input
                    (format nil "Malformed or missing input.
This endpoint needs a json object with {code: <lisp-expression>}.
What we got was:

  ~s

" body-string)))
                success)
           (when (and (null error) code)
             (handler-case
                 (progn
                   (setq stdout-string
                         (with-output-to-string (*standard-output*)
                           (setq result
                                 (let ((*package*
                                         (setq eval-package
                                               (lisply-find-package requested-package)))
                                       ;; the REPL convention of a Gendl image,
                                       ;; whatever the global default
                                       (*read-default-float-format* 'double-float)
                                       (*standard-output*
                                         *standard-output*))
                                   (eval
                                    (read-from-string code))))))
                   (setq success t))
               (error (condition)
                 (setq error (format nil "~a" condition))
                 (setq success nil))))
           (with-http-response (req ent)
             (with-http-body (req ent)
               (let ((json-alist
                       `(("success" . ,success)
                         ("result" . ,(glisp:with-default-float-format (format nil "~s" result)))
                         ("stdout" . ,stdout-string)
                         ,@(when eval-package
                             `(("package" . ,(package-name eval-package))))
                         ,@(when error `(("error" . ,error))))))
                 (json:encode-json-alist json-alist
                                         *html-stream*)))))))

    ;; Tools list endpoint - required for Lisply initialization
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/tools/list")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (write-string (generate-lisply-tool-description) *html-stream*)))))

    ;; Optional extra-tools dispatch endpoint.
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/tools/call")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (let* ((body-string (request-body-text req))
                (json-input (when (plusp (length body-string))
                              (decode-lisply-request body-string)))
                (name (rest (assoc :NAME json-input)))
                (arguments (rest (assoc :ARGUMENTS json-input))))
           (multiple-value-bind (content error-p)
               (call-extra-tool name arguments)
             (with-http-response (req ent)
               (with-http-body (req ent)
                 (json:encode-json-alist
                  `(("content" . ,(coerce content 'vector))
                    ,@(when error-p `(("isError" . t))))
                  *html-stream*)))))))

    ;; Onboarding instructions endpoint
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/instructions")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "text/plain; charset=utf-8"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (write-string (lisply-bot-instructions) *html-stream*)))))

    ;; Documentation list endpoint
    (publish
     :path (concatenate 'string *lisply-endpoint-prefix* "/docs/list")
     :server server
     :authorizer *lisply-authorizer*
     :content-type "application/json"
     :function
     #'(lambda (req ent)
         (with-http-response (req ent)
           (with-http-body (req ent)
             (json:encode-json (lisply-doc-list) *html-stream*)))))

    ;; Dynamic documentation dispatch (/lisply/docs/<id>)
    (let ((docs-prefix (concatenate 'string *lisply-endpoint-prefix* "/docs/")))
      (publish-prefix
       :prefix docs-prefix
       :server server
       :authorizer *lisply-authorizer*
       :function
       #'(lambda (req ent)
           (let* ((uri-path (net.uri:uri-path (request-uri req)))
                  (doc-id (if (>= (length uri-path) (length docs-prefix))
                              (subseq uri-path (length docs-prefix))
                              "")))
             (if (or (zerop (length doc-id)) (string= doc-id "list"))
                 (with-http-response (req ent :content-type "application/json")
                   (with-http-body (req ent)
                     (json:encode-json (lisply-doc-list) *html-stream*)))
                 (multiple-value-bind (content ctype) (fetch-lisply-doc doc-id)
                   (if (stringp content)
                       (with-http-response (req ent :content-type (or ctype "text/markdown; charset=utf-8"))
                         (with-http-body (req ent)
                           (write-string content *html-stream*)))
                       (with-http-response (req ent :response *response-not-found*
                                                    :content-type "application/json")
                         (with-http-body (req ent)
                           (json:encode-json-alist
                            `(("error" . "Document not found")
                              ("id" . ,(%url-decode doc-id)))
                            *html-stream*))))))))))))


(defun initialize-lisply-endpoints ()
  "Publish the standard Lisply endpoints on every server now.  This
does not opt the image in for later server starts; ENABLE-LISPLY! does
both."
  (with-all-servers (server) (publish-lisply-endpoints server)))


;;; Lisply is OPT-IN (2026-10-19).  /lisply/lisp-eval evaluates the Lisp
;;; it is sent, so an image that does not serve an MCP client should not
;;; publish it; until now every image did, from the moment GWL loaded,
;;; open to anyone who could reach the server unless a lisply secret was
;;; configured.  An image that does serve one -- a container started by
;;; docker/build-build/start-services.lisp, for instance -- calls
;;; (gendl-lisply:enable-lisply!) once its servers are up, or sets
;;; gendl-lisply:*publish-lisply?* true before this file loads.

(defvar *publish-lisply?* nil
  "True when this image publishes the Lisply endpoints on every server
(see ENABLE-LISPLY!).  NIL by default.")

(defun enable-lisply! (&key (publish-now t))
  "Opt this image in to the Lisply endpoints: they join *PUBLISHERS*, so
every later start publishes them, and with PUBLISH-NOW (the default) they
are published on the servers at once.  Returns T."
  (setq *publish-lisply?* t)
  (pushnew 'publish-lisply-endpoints *publishers*)
  (when publish-now (initialize-lisply-endpoints))
  t)

(when *publish-lisply?* (pushnew 'publish-lisply-endpoints *publishers*))
