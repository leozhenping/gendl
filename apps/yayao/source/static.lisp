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

(define-object static-page-mixin (base-html-page)
  :documentation
  (:description "Base for static documentation pages: every client-side
mechanism off, Tailwind via CDN fallback until the shared pipeline has
a yayao entry.")

  :input-slots
  ((packages nil)
   (package-key nil))

  :computed-slots
  ((use-ajax? nil)
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   (tailwind-css-ref nil)
   (body-class "bg-gray-100")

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
                                (packages (list :gdl :geom-base :surf :gwl)))
  "Generate a fully static documentation site under DIRECTORY by
in-memory traversal of the documented corpus: one page per symbol
(sample geometry inlined as server-rendered SVG when available), one
index per package, and a landing page.  Pages are reconstructed from
base-html-page's main-sheet -- no HTTP server, no crawling, no HTML
parsing.  Returns (:pages N :with-svg N :packages N)."
  (ensure-directories-exist directory)
  (let ((pages 0) (with-svg 0) (counts nil))
    (dolist (pkg packages)
      (let ((index (list-symbols pkg)))
        (push (list pkg (length index)) counts)
        (let ((page (make-object 'static-package-index-page
                                 :package-key pkg :packages packages
                                 :symbol-index index)))
          (with-open-file (out (merge-pathnames (%static-package-index-name pkg) directory)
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
              (with-open-file (out (merge-pathnames (%static-file-name pkg sym) directory)
                                   :direction :output :if-exists :supersede)
                (write-string (the-object page main-sheet) out))
              (incf pages))))))
    (let ((page (make-object 'static-landing-page
                             :packages packages
                             :package-counts (nreverse counts))))
      (with-open-file (out (merge-pathnames "index.html" directory)
                           :direction :output :if-exists :supersede)
        (write-string (the-object page main-sheet) out)))
    (list :pages pages :with-svg with-svg :packages (length packages))))
