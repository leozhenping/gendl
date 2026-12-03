;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :yayao)

;;; Static-site generation: the in-memory \"crawl\" that reconstructs
;;; HTML pages directly from page objects, no HTTP and no HTML
;;; parsing.  CONTRACT NOTE: only base-html-page's own slots are relied
;;; upon -- main-sheet, body, title, use-ajax?/use-x3dom?/
;;; use-svgpanzoom?, tailwind-css-ref, body-class.  Nothing is taken
;;; from the legacy internal mixins (main-sheet-body,
;;; write-html-sheet, ...), which are expected to be rewritten or
;;; stripped down; base-html-page is the guaranteed surface.
;;;
;;; Static pages are fully inert: ajax, x3dom and svgpanzoom are all
;;; disabled and sample geometry is embedded as inline SVG rendered
;;; server-side by sample-svg.  Entry point: (yayao:render-static-site).

(defun %sanitize-file-component (string)
  "STRING with pathname-hostile characters replaced (e.g. the * in
vanilla-mixin* would otherwise make a wild pathname)."
  (with-output-to-string (out)
    (loop for ch across string
          do (cond ((or (alphanumericp ch) (char= ch #\-) (char= ch #\.))
                    (write-char ch out))
                   ((char= ch #\*) (write-string "_star" out))
                   ((char= ch #\?) (write-string "_p" out))
                   (t (write-char #\_ out))))))

(defun %static-file-name (pkg sym)
  (string-downcase (format nil "~a--~a.html"
                           (%sanitize-file-component (format nil "~a" pkg))
                           (%sanitize-file-component (symbol-name sym)))))

(defun %static-package-index-name (pkg)
  (string-downcase (format nil "index--~a.html" pkg)))

(defun %plain-description (plist &key (limit 158))
  "First ~LIMIT characters of PLIST's docstring description as plain
text for a <meta name=description>: markdown emphasis and code markers
crudely stripped, whitespace collapsed, cut at a word boundary.  nil
when there is no string description."
  (let* ((doc (getf plist :doc))
         (description (if (consp doc) (getf doc :description) doc)))
    (when (stringp description)
      (let* ((text (with-output-to-string (out)
                     (loop for ch across description
                           do (case ch
                                ((#\* #\` #\[ #\] #\#) nil)
                                ((#\Newline #\Tab #\Return) (write-char #\Space out))
                                (t (write-char ch out))))))
             (text (string-trim " " (glisp:replace-regexp text "  +" " "))))
        (cond ((zerop (length text)) nil)
              ((<= (length text) limit) text)
              (t (let ((cut (or (position #\Space text :from-end t :end limit)
                                limit)))
                   (concatenate 'string (subseq text 0 cut) " ..."))))))))

(define-object static-page-mixin (base-html-page)
  :documentation
  (:description "Base for static documentation pages: every client-side
mechanism off, Tailwind via CDN fallback until the shared pipeline has
a yayao entry.")

  :input-slots
  ((packages nil)
   (package-key nil)
   ;; Crawl/AI-ingestion polish: canonical-prefix is the absolute URL
   ;; prefix the site is served under (e.g.
   ;; "https://genworks.com/reference/"); page-file-name this page's
   ;; file name under it; meta-description the plain-text summary.
   ;; All nil-safe: with no prefix the pages carry no canonical tag.
   (canonical-prefix nil)
   (page-file-name nil)
   (meta-description nil)
   ;; The compiled yayao Tailwind css as served by the gendl static
   ;; tree on the SAME host (gwl/static/yayao/ -> /static/yayao/).
   ;; Override to nil to fall back to the Tailwind CDN off-host.
   (tailwind-css-ref "/static/yayao/css/yayao.css"))

  :computed-slots
  ((use-ajax? nil)
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   (body-class "bg-gray-100")

   (additional-header-content
    (string-append
     (call-next-method)
     (with-lhtml-string ()
       (when (the meta-description)
         (htm (:meta :name "description" :content (the meta-description))))
       (when (and (the canonical-prefix) (the page-file-name))
         (htm (:link :rel "canonical"
                     :href (string-append (the canonical-prefix)
                                          (the page-file-name))))))))

   (header-html
    (with-lhtml-string ()
      (:header :class "z-10 flex items-center gap-4 border-b border-gray-200 bg-white px-4 py-2 shadow-sm"
               (:a :href "index.html" :class "text-lg font-semibold tracking-tight hover:text-blue-700"
                   "Gendl Documentation")
               (:span :class "rounded bg-amber-100 px-1.5 py-0.5 text-xs text-amber-800" "static")
               (:nav :class "ml-4 flex gap-2 text-sm"
                     (dolist (pkg (the packages))
                       (htm (:a :href (%static-package-index-name pkg)
                                :class (string-append
                                        "rounded px-2 py-0.5 hover:bg-blue-50 "
                                        (if (eql pkg (the package-key))
                                            "bg-blue-100 font-medium"
                                            ""))
                                (str (string-downcase (symbol-name pkg))))))))))))

(define-object static-symbol-page (static-page-mixin)
  :input-slots
  (subject-symbol
   subject-plist
   symbol-index
   (sample-html nil)
   (sample-caption nil))

  :computed-slots
  ((title (format nil "~(~a~) -- Gendl Documentation"
                  (the subject-symbol)))

   (body
    (with-lhtml-string ()
      (:div :class "flex min-h-dvh flex-col"
            (str (the header-html))
            (:div :class "flex flex-1"
                  (:nav :class "sticky top-0 max-h-dvh w-72 shrink-0 self-start overflow-y-auto border-r border-gray-200 bg-gray-50 p-2"
                        (str (symbol-sidebar-html
                              (the symbol-index) (the subject-symbol)
                              (lambda (sym current?)
                                (with-lhtml-string ()
                                  (:a :class (symbol-sidebar-link-class current?)
                                      :href (%static-file-name (the package-key) sym)
                                      (str (string-downcase (symbol-name sym)))))))))
                  (:main :class "min-h-0 flex-1 p-6"
                         (str (symbol-detail-html (the subject-plist)
                                                  (the subject-symbol)
                                                  :sample-html (the sample-html)
                                                  :sample-caption (the sample-caption))))))))))

(define-object static-package-index-page (static-page-mixin)
  :input-slots
  (symbol-index)

  :computed-slots
  ((title (format nil "~(~a~) package -- Gendl Documentation"
                  (the package-key)))

   (body
    (with-lhtml-string ()
      (:div :class "flex min-h-dvh flex-col"
            (str (the header-html))
            (:main :class "mx-auto w-full max-w-5xl flex-1 p-6"
                   (:h1 :class "mb-4 font-mono text-2xl font-semibold"
                        (str (string-downcase (symbol-name (the package-key)))))
                   (:div :class "grid grid-cols-2 gap-2 md:grid-cols-3"
                         (dolist (entry (the symbol-index))
                           (let ((sym (getf entry :symbol)))
                             (htm (:a :href (%static-file-name (the package-key) sym)
                                      :class "rounded-lg border border-gray-200 bg-white px-3 py-2 font-mono text-sm shadow-sm hover:border-blue-300 hover:bg-blue-50"
                                      (str (string-downcase (symbol-name sym)))
                                      (:span :class "ml-2 text-xs uppercase text-gray-400"
                                             (str (string-downcase
                                                   (symbol-name (getf entry :kind))))))))))))))))

(define-object static-landing-page (static-page-mixin)
  :input-slots
  (package-counts)

  :computed-slots
  ((title "Gendl Documentation")

   (body
    (with-lhtml-string ()
      (:div :class "flex min-h-dvh flex-col"
            (str (the header-html))
            (:main :class "mx-auto w-full max-w-3xl flex-1 p-10"
                   (:h1 :class "mb-2 text-3xl font-semibold" "Gendl Documentation")
                   (:p :class "mb-8 text-gray-600"
                       "Reference documentation generated from the yayao data layer.")
                   (:div :class "grid gap-4 md:grid-cols-2"
                         (dolist (pair (the package-counts))
                           (htm (:a :href (%static-package-index-name (first pair))
                                    :class "rounded-xl border border-gray-200 bg-white p-5 shadow-sm hover:border-blue-300 hover:bg-blue-50"
                                    (:div :class "font-mono text-lg font-semibold"
                                          (str (string-downcase (symbol-name (first pair)))))
                                    (:div :class "text-sm text-gray-500"
                                          (fmt "~a documented symbols"
                                               (second pair)))))))))))))

(defun %llms-topic-guides-markdown ()
  "## Curated CAD & Exchange Quickstart Guides

### OpenUSD Exchange (.usda / .usdz)
- Outbound export: `(geom-base:write-usd obj \"/tmp/part.usdz\" :up-axis :y :physics? t :representation :both)` or `(geom-base:write-usd obj \"/tmp/part.usda\")`.
- Format `geom-base:usd`: `:representation` (`:both`, `:brep`, `:mesh`), `:up-axis` (`:z`, `:y`), `:physics?`, `:variants`, `:native-primitives?`, `:instance-prototypes?`.
- Exact B-rep export (`omniSolid` `BrepArray`) activates automatically when `(surf:usd-brep-export-available? surf:*geometry-kernel*)` is true.
- Inbound import: `(surf:read-usd \"/tmp/part.usda\")`, `(surf:read-usdz \"/tmp/part.usdz\")`, `(surf:usd-read-breps path)`, and `(surf:sysml-v2-usd-demo)`.

### Mesh Booleans, STL & OpenSCAD
- CSG mesh objects (`geom-base`): `geom-base:united-mesh`, `geom-base:subtracted-mesh`, `geom-base:intersected-mesh`, `geom-base:meshed-object`, `geom-base:mesh-solid`, `geom-base:stl-file-mesh`.
- Probe engine availability via `(geom-base:mesh-boolean-available?)` (backed by `manifold-mesh:mesh-boolean` / `manifold-mesh:available?`).
- STL & OpenSCAD (`geom-base`): `(geom-base:write-mesh-stl objects file)`, `(geom-base:stl-octets objects)`, `(geom-base:stl-check triangles)`, `(geom-base:stl-report-text report)`, `(geom-base:read-stl source)`, and `geom-base:scad` format.

### Batten Pure-CL NURBS
- Curves & surfaces (`surf`): `surf:b-spline-curve`, `surf:b-spline-surface`, `surf:lofted-surface`, `surf:revolved-surface`, `surf:ruled-surface`, `surf:coons-surface`.
- Alternate pure-CL kernel: `surf:batten-geometry-kernel` and `surf:*batten-geometry-kernel*`, backed by the pure-CL `:batten` package.

### Standalone Applications (make-gdl-app)
- Build standalone executables via `(gdl:make-gdl-app :application-name \"my-app\" :destination-directory \"/tmp/my-app/\" :overwrite? t :application-fasls ...)` or instantiate `gdl:gdl-app` and send `(the make!)`.
")

(defun %write-llms-full-txt (path counts-and-indices)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (format out "# Gendl / Genworks GDL Full Reference Documentation~%~%")
    (format out "> Consolidated markdown reference generated from the yayao documentation data layer.~%~%")
    (write-string (%llms-topic-guides-markdown) out)
    (terpri out)
    (dolist (entry counts-and-indices)
      (destructuring-bind (pkg index) entry
        (let* ((spec (assoc (%package-keyword pkg) *doc-package-specs*))
               (summary (and spec (getf (cdr spec) :summary))))
          (format out "~%## Package `~(~a~)` (~d symbols)~%~%" pkg (length index))
          (when summary (format out "~a~%~%" summary))
          (dolist (sym-entry index)
            (let* ((sym (getf sym-entry :symbol))
                   (plist (describe-symbol sym))
                   (kind (getf plist :kind))
                   (doc (getf plist :doc))
                   (desc (if (consp doc) (getf doc :description) doc)))
              (cond
                ((eq kind :object)
                 (when (%non-empty-string? desc)
                   (format out "### `~(~a:~a~)` (object)~%~%" pkg sym)
                   (let ((mixins (remove 'gendl:vanilla-mixin (getf plist :mixins))))
                     (when mixins
                       (format out "**Mixins:** ~{`~(~s~)`~^, ~}~%~%" mixins)))
                   (format out "~a~%~%" (string-trim '(#\Space #\Tab #\Newline #\Return) desc))
                   (let ((own-inputs (remove-if-not
                                      (lambda (m)
                                        (and (null (getf m :inherited-from))
                                             (member (getf m :category)
                                                     '(:required-input-slot :optional-input-slot
                                                       :settable-optional-input-slot
                                                       :defaulted-input-slot :settable-defaulted-input-slot))))
                                      (getf plist :messages))))
                     (when own-inputs
                       (format out "**Inputs:**~%")
                       (dolist (m own-inputs)
                         (format out "- `~(~a~)`~@[ -- ~a~]~%" (getf m :name) (getf m :doc)))
                       (format out "~%")))))
                ((%non-empty-string? desc)
                 (write-string (describe-symbol-markdown sym) out)
                 (terpri out))))))))))

(defun render-static-site (&key (directory "/tmp/yayao-site/")
                                output-directory
                                (packages *default-doc-packages*)
                                (canonical-prefix nil))
  "Plist. Generate a fully static documentation site under DIRECTORY (or OUTPUT-DIRECTORY) by in-memory traversal of the documented corpus: one page per symbol (sample geometry inlined as server-rendered SVG when available), one index per package, a landing page, `llms.txt`, `llms-full.txt`, and (when CANONICAL-PREFIX is given) `sitemap.xml`. Returns `(:pages N :with-svg N :packages N :files N)`."
  (let ((directory (or output-directory directory))
        (prefix (or canonical-prefix "")))
    (ensure-directories-exist directory)
    (let ((pages 0) (with-svg 0) (counts nil) (counts-and-indices nil) (file-names nil))
      (dolist (pkg packages)
        (let ((index (list-symbols pkg)))
          (push (list pkg (length index)) counts)
          (push (list pkg index) counts-and-indices)
          (let* ((fname (%static-package-index-name pkg))
                 (page (make-object 'static-package-index-page
                                    :package-key pkg :packages packages
                                    :symbol-index index
                                    :canonical-prefix canonical-prefix
                                    :page-file-name fname
                                    :meta-description
                                    (format nil "Reference index of the ~a documented symbols in the ~(~a~) package of Gendl / Genworks GDL."
                                            (length index) pkg))))
            (push fname file-names)
            (with-open-file (out (merge-pathnames fname directory)
                                 :direction :output :if-exists :supersede)
              (write-string (the-object page main-sheet) out)))
          (dolist (entry index)
            (let* ((sym (getf entry :symbol))
                   (kind (getf entry :kind))
                   (plist (describe-symbol sym))
                   (class (when (eq kind :object)
                            (handler-case (sample-class sym)
                              (error () nil)
                              (storage-condition () nil))))
                   (svg (and class
                             (handler-case (sample-svg class)
                               (error () nil)
                               (storage-condition () nil))))
                   (svg (and svg (search "<svg" svg :test #'char-equal) svg)))
              (when svg (incf with-svg))
              (let ((page (make-object
                           'static-symbol-page
                           :subject-symbol sym
                           :subject-plist plist
                           :package-key pkg
                           :packages packages
                           :symbol-index index
                           :canonical-prefix canonical-prefix
                           :page-file-name (%static-file-name pkg sym)
                           :meta-description
                           (or (%plain-description plist)
                               (format nil "~(~a~): documented ~(~a~) in the ~(~a~) package of Gendl / Genworks GDL."
                                       sym (getf plist :kind) pkg))
                           :sample-html
                           (cond (svg
                                  (format nil "<div class='relative h-96 w-full overflow-hidden rounded-lg border border-gray-200 bg-white shadow-inner'>~a</div>"
                                          svg))
                                 ((geometric-symbol-p sym) (sample-unavailable-html sym)))
                           :sample-caption
                           (let ((example-class (ensure-sample-class sym)))
                             (when (and svg example-class)
                               (format nil "from :examples (~(~a~))" example-class))))))
                (push (%static-file-name pkg sym) file-names)
                (with-open-file (out (merge-pathnames (%static-file-name pkg sym) directory)
                                     :direction :output :if-exists :supersede)
                  (write-string (the-object page main-sheet) out))
                (incf pages))))))
      (setq counts (nreverse counts)
            counts-and-indices (nreverse counts-and-indices))
      (let ((page (make-object 'static-landing-page
                               :packages packages
                               :package-counts counts
                               :canonical-prefix canonical-prefix
                               :page-file-name "index.html"
                               :meta-description
                               (format nil "Reference documentation for Gendl and Genworks GDL: ~a documented symbols across the ~{~(~a~)~^, ~} package~p, generated from the yayao documentation data layer."
                                       (reduce #'+ counts :key #'second)
                                       (mapcar #'first counts)
                                       (length counts)))))
        (push "index.html" file-names)
        (with-open-file (out (merge-pathnames "index.html" directory)
                             :direction :output :if-exists :supersede)
          (write-string (the-object page main-sheet) out)))
      (setq file-names (nreverse file-names))

      ;; llms.txt & llms-full.txt: machine-friendly markdown entry points
      (with-open-file (out (merge-pathnames "llms.txt" directory)
                           :direction :output :if-exists :supersede)
        (format out "# Gendl / Genworks GDL Reference Documentation~%~%~
> Reference documentation for the Gendl and Genworks GDL ~
knowledge-based engineering systems: one page per documented symbol ~
(objects, formats, functions, macros, variables, classes), with server-rendered sample ~
geometry, generated from the yayao documentation data layer.~%~%~
## Packages~%~%~{- [~(~a~) package index](~aindex--~(~2:*~a~).html): ~*~a documented symbols~%~}~%~
## Full Reference & Guides~%~%~
- Full consolidated markdown reference: [llms-full.txt](~allms-full.txt)~%~
- Every symbol page is standalone static HTML at ~a<package>--<symbol>.html~%~
~@[- Full page list: [sitemap](~asitemap.xml)~%~]~
- The interactive documentation browser (per-visitor sessions; not for crawling) lives at /yayao on this host~%~
- About the engine: https://genworks.com/ -- concepts: https://genworks.com/concepts/index.html -- training & docs: https://genworks.dev/~%"
                (mapcan (lambda (pair) (list (first pair) prefix (second pair)))
                        counts)
                prefix
                prefix
                (when canonical-prefix canonical-prefix)))

      (%write-llms-full-txt (merge-pathnames "llms-full.txt" directory)
                            counts-and-indices)

      (when canonical-prefix
        (with-open-file (out (merge-pathnames "sitemap.xml" directory)
                             :direction :output :if-exists :supersede)
          (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~%~{  <url><loc>~a</loc></url>~%~}</urlset>~%"
                  (mapcar (lambda (f) (string-append canonical-prefix f))
                          file-names))))

      (list :pages pages :with-svg with-svg :packages (length packages)
            :files (length file-names)))))


;;; ---- Format v4 Lisply Corpus Exporter (CORPUS.md) ----

(defun %corpus-utc-timestamp (&optional (universal-time (get-universal-time)))
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ"
            year month day hour min sec)))

(defun %corpus-term-char? (ch)
  (or (and (char>= ch #\a) (char<= ch #\z))
      (and (char>= ch #\0) (char<= ch #\9))
      (char= ch #\_)))

(defun %corpus-extract-terms (text)
  "List of Strings.  Extract unique lowercase `[a-z0-9_]' runs of length >= 2 in order."
  (let ((seen (make-hash-table :test #'equal))
        (terms nil)
        (len (length text))
        (i 0))
    (loop while (< i len)
          do (let ((ch (char-downcase (char text i))))
               (if (%corpus-term-char? ch)
                   (let ((start i))
                     (incf i)
                     (loop while (and (< i len) (%corpus-term-char? (char-downcase (char text i))))
                           do (incf i))
                     (when (>= (- i start) 2)
                       (let ((tok (string-downcase (subseq text start i))))
                         (unless (gethash tok seen)
                           (setf (gethash tok seen) t)
                           (push tok terms)))))
                   (incf i))))
    (nreverse terms)))

(defun %corpus-preview-line (text)
  (with-input-from-string (in text)
    (loop for line = (read-line in nil nil)
          while line
          for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
          when (plusp (length trimmed))
            return trimmed
          finally (return ""))))

(defun %corpus-line-count (text)
  (1+ (count #\Newline text)))

(defun %corpus-cap-text (text max-chars)
  (if (and max-chars (> (length text) max-chars))
      (subseq text 0 max-chars)
      text))

(defun %corpus-normalize-root (root)
  (let ((s (substitute #\/ #\\ (namestring root))))
    (if (and (plusp (length s)) (char= (char s (1- (length s))) #\/))
        s
        (concatenate 'string s "/"))))

(defun export-lisply-corpus (output-path &key packages
                                              (name "gendl-reference")
                                              (distribution :public)
                                              ;; where this Gendl's source is: asked of the
                                              ;; system when ASDF is here to ask, else the
                                              ;; images' own place for it
                                              (repo-root (namestring
                                                          (or (ignore-errors (glisp:system-home :gendl nil))
                                                              "/src/gendl/")))
                                              (max-chars 1600))
  "Plist.  Export documented exported symbols across PACKAGES (default
`*default-doc-packages*') to OUTPUT-PATH as a Format v4 `CORPUS.md'-compliant
`.sexp' file with one snippet per documented exported object, format, macro,
function, variable, or class."
  (let* ((pkg-list (or packages *default-doc-packages*))
         (root-slash (%corpus-normalize-root repo-root))
         (slug (string-downcase name))
         (source-kw (intern slug :keyword))
         (now (%corpus-utc-timestamp))
         (total-bytes 0)
         (file-entries nil))
    (dolist (pkg pkg-list)
      (dolist (entry (list-symbols pkg :external-only? t))
        (let* ((sym (getf entry :symbol))
               (plist (describe-symbol sym)))
          (when (getf plist :documented?)
            (let* ((md (string-trim '(#\Space #\Tab #\Newline #\Return)
                                    (describe-symbol-markdown sym)))
                   (snippet (%corpus-cap-text md max-chars)))
              (when (plusp (length snippet))
                (incf total-bytes (length snippet))
                (let* ((pkg-slug (%sanitize-file-component (format nil "~(~a~)" pkg)))
                       (sym-slug (%sanitize-file-component (string-downcase (symbol-name sym))))
                       (rel-path (format nil "reference/~a--~a.md" pkg-slug sym-slug))
                       (full-path (concatenate 'string root-slash rel-path))
                       (section (format nil "~(~a:~a~) (~(~a~))" pkg sym (or (getf plist :kind) :symbol)))
                       (end-line (max 0 (1- (%corpus-line-count snippet))))
                       (snippet-plist (list :start-line 0
                                            :end-line end-line
                                            :snippet snippet
                                            :preview (%corpus-preview-line snippet)
                                            :section section
                                            :language :markdown
                                            :terms (%corpus-extract-terms snippet))))
                  (push (list :source source-kw
                              :path full-path
                              :repo "gendl"
                              :repo-root repo-root
                              :language :markdown
                              :mtime now
                              :snippets (list snippet-plist))
                        file-entries))))))))
    (setq file-entries (nreverse file-entries))
    (let* ((checksum (format nil "~d-~d" (length file-entries) total-bytes))
           (config (list :sources (list (list :name slug :distribution distribution))
                         :preextract-snippets t
                         :preextract-max-chars max-chars))
           (corpus (list :version 4
                         :generated-at now
                         :corpus slug
                         :name slug
                         :distribution distribution
                         :generator "yayao-corpus 1"
                         :checksum checksum
                         :config config
                         :files file-entries)))
      (ensure-directories-exist output-path)
      (with-open-file (out output-path :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create
                                       :external-format :utf-8)
        (let ((*print-case* :downcase)
              (*print-pretty* nil)
              (*print-level* nil)
              (*print-length* nil)
              (*print-circle* nil)
              (*print-readably* nil)
              (*package* (find-package :keyword)))
          (prin1 corpus out)
          (terpri out)))
      (list :path (namestring output-path)
            :files (length file-entries)
            :snippets (length file-entries)
            :bytes total-bytes))))
