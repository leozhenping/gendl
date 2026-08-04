;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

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
                        (dolist (entry (the symbol-index))
                          (let ((sym (getf entry :symbol)))
                            (htm (:a :class (string-append
                                             "block rounded px-2 py-1 text-sm hover:bg-blue-50 "
                                             (if (eql sym (the subject-symbol))
                                                 "bg-blue-100 font-medium"
                                                 ""))
                                     :href (%static-file-name (the package-key) sym)
                                     (str (string-downcase (symbol-name sym))))))))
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

(defun render-static-site (&key (directory "/tmp/yayao-site/")
                                (packages (list :gdl :geom-base :surf :gwl))
                                (canonical-prefix nil))
  "Generate a fully static documentation site under DIRECTORY by
in-memory traversal of the documented corpus: one page per symbol
(sample geometry inlined as server-rendered SVG when available), one
index per package, and a landing page.  Pages are reconstructed from
base-html-page's main-sheet -- no HTTP server, no crawling, no HTML
parsing.  Returns (:pages N :with-svg N :packages N)."
  (ensure-directories-exist directory)
  (let ((pages 0) (with-svg 0) (counts nil) (file-names nil))
    (dolist (pkg packages)
      (let ((index (list-symbols pkg)))
        (push (list pkg (length index)) counts)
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
                 (plist (describe-symbol sym))
                 (class (ignore-errors (sample-class sym)))
                 (svg (and class (ignore-errors (sample-svg class))))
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
                               ;; Same contract as the live browser: say why
                               ;; there is no picture rather than omitting the
                               ;; section and leaving the reader to guess.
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
    (setq counts (nreverse counts))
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

    ;; Crawl/AI-ingestion extras, only meaningful with a public URL.
    (when canonical-prefix
      (with-open-file (out (merge-pathnames "sitemap.xml" directory)
                           :direction :output :if-exists :supersede)
        (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~%~{  <url><loc>~a</loc></url>~%~}</urlset>~%"
                (mapcar (lambda (f) (string-append canonical-prefix f))
                        file-names)))
      ;; llms.txt: the emerging convention for pointing language-model
      ;; crawlers at the canonical, ingestion-friendly content.
      (with-open-file (out (merge-pathnames "llms.txt" directory)
                           :direction :output :if-exists :supersede)
        (format out "# Gendl / Genworks GDL Reference Documentation~%~%~
> Reference documentation for the Gendl and Genworks GDL ~
knowledge-based engineering systems: one page per documented symbol ~
(objects, functions, macros, variables), with server-rendered sample ~
geometry, generated from the yayao documentation data layer.~%~%~
## Packages~%~%~{- [~(~a~) package index](~aindex--~(~2:*~a~).html): ~*~a documented symbols~%~}~%~
## Notes~%~%~
- Every symbol page is standalone static HTML at ~a<package>--<symbol>.html~%~
- Full page list: [sitemap](~asitemap.xml)~%~
- The interactive documentation browser (per-visitor sessions; not for crawling) lives at /yayao on this host~%~
- About the engine: https://genworks.com/ -- concepts: https://genworks.com/concepts/index.html -- training: https://gornschool.com/~%"
                (mapcan (lambda (pair) (list (first pair) canonical-prefix (second pair)))
                        counts)
                canonical-prefix canonical-prefix)))

    (list :pages pages :with-svg with-svg :packages (length packages)
          :files (length file-names))))
