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

;;; Experimental phase-4 web UI: the yadd-replacement documentation
;;; browser over the yayao data layer.  Modern conventions throughout:
;;; base-html-page (no graphics-sheet mixins), viewport-html-div for
;;; sample geometry, TailwindCSS classes (served from the shared
;;; tailwind pipeline when (the tailwind-css-ref) is wired; otherwise
;;; base-html-page falls back to the Tailwind CDN, which is fine for
;;; development).
;;;
;;; Published at /yayao by publish.lisp's publish-yayao, which rides
;;; on gwl:*publishers* and so comes up automatically with any image
;;; that has :yayao loaded.

(defun smlib? ()
  "True when this image has the SMLib geometry kernel, i.e. it is a
Genworks GDL Enterprise image rather than a free Gendl one.  Without
it, the surf package holds only a handful of curve classes and no
surface or solid primitive can be instantiated or drawn."
  (and (glisp:featurep :smlib) t))

(defun geometric-symbol-p (sym)
  "True when SYM names a class descending from geom-base:base-object,
i.e. something we would expect to be able to draw."
  (let ((class (find-class sym nil)))
    (and class
         (member (find-class 'geom-base:base-object)
                 (glisp:class-precedence-list class))
         t)))

(defun sample-unavailable-html (sym)
  "Explanatory note for a geometric SYM which cannot show sample
geometry, in place of silently omitting the section.  Distinguishes the
edition-level reason (no SMLib) from the ordinary one (the class needs
inputs we cannot invent)."
  ;; NB: the caller (symbol-detail-html) already wraps this in a
  ;; <section> carrying the "Sample geometry" heading, so emit the body
  ;; only.
  (with-lhtml-string ()
    (:div :class "rounded-lg border border-gray-200 bg-gray-50 p-4"
          (if (and (eql (symbol-package sym) (find-package :surf))
                   (not (smlib?)))
              (htm (:p :class "text-sm text-gray-600"
                       "Not available in this image: drawing a "
                       (:span :class "font-mono" (str (string-downcase (symbol-name sym))))
                       " requires the SMLib geometry kernel, which ships with Genworks
GDL Enterprise rather than with free Gendl."))
              (htm (:p :class "text-sm text-gray-600"
                       "No sample shown: this object has no "
                       (:span :class "font-mono" ":examples")
                       " sample definition, and it cannot be instantiated from its
defaults alone -- it needs inputs which cannot be invented here (a
reference curve or surface, an explicit point list, and so on)."))))))

(defun sample-error-html (sym condition)
  "Note shown when sample geometry was attempted and threw.  Reports the
actual condition rather than a bare 'failed to render'."
  (with-lhtml-string ()
    (:div :class "p-4 text-sm"
          (:p :class "font-semibold text-red-700"
              (fmt "Sample geometry for ~(~a~) failed to render." sym))
          (:p :class "mt-1 text-gray-600"
              (str (if (and (eql (symbol-package sym) (find-package :surf))
                            (not (smlib?)))
                       "This image has no SMLib geometry kernel; surface and solid
primitives require Genworks GDL Enterprise.  Underlying error: "
                       "Underlying error: ")))
          (:pre :class "mt-1 overflow-x-auto whitespace-pre-wrap text-xs text-gray-700"
                (esc (princ-to-string condition))))))

(defun symbol-sidebar-link-class (current?)
  "CSS classes for one sidebar <a>, shared by the live browser and the
static-site generator so the two navigations render identically.
cursor-pointer is needed unconditionally: the live browser's <a> has
no href (it navigates via onclick), so without it no pointer cursor
would show; it is harmless on the static site's href-based <a>."
  (string-append "block cursor-pointer rounded px-2 py-1 text-sm hover:bg-blue-50 "
                 (if current? "bg-blue-100 font-medium" "")))

(defun symbol-sidebar-html (symbol-index current-sym link-fn)
  "Sidebar symbol link list for SYMBOL-INDEX, highlighting CURRENT-SYM.
Shared by the live browser (ui.lisp) and the static-site generator
(static.lisp): they differ only in navigation mechanism (ajax
set-current-symbol! vs a plain href), and previously duplicated the
dolist/class logic in both places, free to drift.  LINK-FN is called
with (sym current?) and must return one rendered <a> tag as an HTML
string -- typically a with-lhtml-string call to a :a element using
symbol-sidebar-link-class plus whichever navigation attribute it
needs."
  (with-lhtml-string ()
    (dolist (entry symbol-index)
      (let ((sym (getf entry :symbol)))
        (str (funcall link-fn sym (eql sym current-sym)))))))

(defun symbol-detail-html (plist sym &key sample-html sample-caption)
  "HTML for SYM's detail pane, rendered from its describe-symbol PLIST.
Shared by the live browser and the static-site generator.  SAMPLE-HTML,
when given, is embedded as the Sample-geometry section (a viewport div
on live pages, an inline SVG on static ones)."
  (with-lhtml-string ()
    (let* ((kind (getf plist :kind))
           (doc (getf plist :doc))
           (description (if (consp doc) (getf doc :description) doc))
           (examples (and (consp doc) (getf doc :examples)))
           (messages (getf plist :messages)))
      (htm
       (:div :class "mx-auto max-w-4xl"
             (:div :class "mb-4 flex items-baseline gap-3"
                   (:h1 :class "font-mono text-2xl font-semibold"
                        (str (string-downcase (symbol-name sym))))
                   (:span :class "rounded bg-blue-100 px-2 py-0.5 text-xs uppercase tracking-wide text-blue-800"
                          (str (string-downcase (symbol-name kind))))
                   (:span :class "text-sm text-gray-500"
                          (str (string-downcase (package-name (symbol-package sym))))))
             (when (getf plist :mixins)
               (htm (:div :class "mb-4 text-sm text-gray-600"
                          "mixins: "
                          (dolist (mixin (getf plist :mixins))
                            (htm (:span :class "mr-2 font-mono text-gray-800"
                                        (str (string-downcase (format nil "~s" mixin)))))))))
             (when (stringp description)
               (htm (:section :class "prose prose-sm mb-6 max-w-none rounded-lg border border-gray-200 bg-white p-4 shadow-sm"
                              (str (render-markdown description)))))
             (when sample-html
               (htm (:section :class "mb-6"
                              (:h2 :class "mb-2 text-base font-semibold"
                                   "Sample geometry"
                                   (when sample-caption
                                     (htm (:span :class "ml-2 rounded bg-green-100 px-1.5 py-0.5 text-xs font-normal text-green-800"
                                                 (str sample-caption)))))
                              (str sample-html))))
             (when (stringp examples)
               (htm (:section :class "prose prose-sm mb-6 max-w-none rounded-lg border border-gray-200 bg-white p-4 shadow-sm"
                              (:h2 :class "text-base font-semibold" "Examples")
                              (str (render-markdown examples)))))
             (when messages
               (let ((documented (remove-if-not (lambda (m) (stringp (getf m :doc)))
                                                messages)))
                 (htm (:section :class "mb-6"
                                (:h2 :class "mb-2 text-base font-semibold"
                                     (fmt "Messages (~a documented, ~a total)"
                                          (length documented) (length messages)))
                                (:div :class "overflow-hidden rounded-lg border border-gray-200 bg-white shadow-sm"
                                      (dolist (m (safe-sort documented #'string<
                                                            :key (lambda (m) (symbol-name (getf m :name)))))
                                        (htm (:div :class "border-b border-gray-100 px-4 py-3 last:border-b-0"
                                                   (:div :class "mb-1 flex items-baseline gap-2"
                                                         (:span :class "font-mono text-sm font-medium"
                                                                (str (string-downcase (symbol-name (getf m :name)))))
                                                         (:span :class "rounded bg-gray-100 px-1.5 py-0.5 text-xs text-gray-600"
                                                                (str (string-downcase (symbol-name (getf m :category)))))
                                                         (when (getf m :inherited-from)
                                                           (htm (:span :class "text-xs text-gray-400"
                                                                       (fmt "from ~(~a~)" (getf m :inherited-from))))))
                                                   (:div :class "prose prose-sm max-w-none text-sm text-gray-700"
                                                         (str (render-markdown (getf m :doc)))))))))))))))))

;; session-control-mixin [2026-08-04]: without it NOTHING expires --
;; every visit (and every crawler hit) minted an immortal instance in
;; *instance-hash-table*.  With it, gdlAjax and %present-part refresh
;; expires-at (default session-duration 20 min) and expired sessions
;; get reaped.  Crawlers are pointed at the static site instead (see
;; static.lisp + the /reference/ publish in tw-site-2025).
(define-object browser (session-control-mixin base-html-page)

  :documentation
  (:author "Genworks International"
   :description "Experimental yayao documentation browser. Phase-4
prototype of the yadd replacement: package/symbol navigation over the
yayao data layer, markdown docstring rendering, and live sample
geometry via viewport-html-div for instantiable geometric objects.")

  :input-slots
  ((packages (list :gdl :geom-base :surf :gwl)))

  :computed-slots
  ((title "Gendl Documentation (yayao)")

   ;; Compiled css from the shared /projects/apps/tailwind v4 pipeline
   ;; (npm run dev:yayao / build:yayao on elsie).  Until the compiled
   ;; file exists, nil makes base-html-page fall back to the Tailwind
   ;; CDN, so development keeps working either way.  The static dir is
   ;; published by publish-browser! below.
   ;; yayao's compiled Tailwind css lives INSIDE the gendl static
   ;; tree (gwl/static/yayao/ in source), which every build variant
   ;; copies wholesale to <gdl-home>/static/ and gwl::publish-statics
   ;; serves at /static/.  So it is findable at runtime in a built image
   ;; with no path computation and no publish of our own -- unlike
   ;; glisp:source-pathname / *gendl-source-home*, which are NIL in a
   ;; built image.  nil here makes base-html-page fall back to the
   ;; Tailwind CDN, which is fine for development before the first
   ;; (npm run build:yayao).
   (tailwind-css-ref (when (and gwl:*static-home*
                                (probe-file (merge-pathnames "yayao/css/yayao.css"
                                                             gwl:*static-home*)))
                       "/static/yayao/css/yayao.css"))

   (current-symbol nil :settable)

   (current-package (or (the package-choice value) :geom-base))

   (symbol-index (list-symbols (the current-package)))

   (current-plist (when (the current-symbol)
                    (describe-symbol (the current-symbol))))

   (current-class (and (the current-symbol)
                       (find-class (the current-symbol) nil)))

   (geometric? (and (the current-symbol)
                    (geometric-symbol-p (the current-symbol))))

   ;; Preferred: the <x>-sample define-object evaluated from the
   ;; :examples docstring (proper inputs).  ensure-sample-class never
   ;; evaluates the procedural generate-sample-drawing calls.
   (example-sample-class
    (let ((class (and (the current-symbol)
                      (ensure-sample-class (the current-symbol)))))
      (and class
           (ignore-errors
             (and (the-object (make-object class) bounding-box) t))
           class)))

   ;; Fallback: the class itself, when a bare (make-object class) can
   ;; evaluate geometry.  leaves alone is not enough: required inputs
   ;; (e.g. torus :major-radius) only fail once geometric messages
   ;; evaluate, so force the bounding-box as a probe.
   (bare-sample-ok? (and (the geometric?)
                         (not (eql (the current-symbol) 'geom-base:base-object))
                         (ignore-errors
                           (let ((obj (make-object (the current-symbol))))
                             (and (the-object obj leaves)
                                  (the-object obj bounding-box)
                                  t)))
                         t))

   (sample-ok? (or (and (the example-sample-class) t)
                   (the bare-sample-ok?)))

   (sample-type (cond ((the example-sample-class))
                      ((the bare-sample-ok?) (the current-symbol))
                      (t 'geom-base:null-geometric-object)))

   (body-class (string-append "h-dvh overflow-hidden bg-gray-100 "
                              (or (call-next-method) "")))

   (additional-header-content
    (string-append
     (with-lhtml-string ()
       (:script (str (the viewport-renderers-js-baseline))))
     (call-next-method)))

   (filter-js "
function yayaoFilter (q) {
  q = q.toLowerCase();
  document.querySelectorAll('#yayao-symbol-list a').forEach(function (a) {
    a.style.display = (a.textContent.toLowerCase().indexOf(q) >= 0) ? '' : 'none';
  });
}")

   ;; Sidebar and detail pane are rendered as toplevel ajax FRAGMENTS.
   ;; This is load-bearing: browser is a plain base-html-page with no
   ;; base-html-div child sections, so (the html-sections) is nil and a
   ;; gdlAjax response would have nothing to replace -- the server ran
   ;; set-current-symbol! correctly but answered <document></document>
   ;; and the page never changed.  fragment-div self-registers each key
   ;; it renders, so any key whose slot-status is :invalidated at
   ;; response time gets recomputed and shipped.  See the
   ;; html-fragments / fragment-div docstrings in
   ;; gwl/ajax/source/skeleton-ui-element.lisp.
   (sidebar-html
    (symbol-sidebar-html
     (the symbol-index) (the current-symbol)
     (lambda (sym current?)
       (with-lhtml-string ()
         (:a :class (symbol-sidebar-link-class current?)
             :onclick (the (gdl-ajax-call
                            :function-key :set-current-symbol!
                            :arguments (list sym)))
             (str (string-downcase (symbol-name sym))))))))

   (body
    (with-lhtml-string ()
      (:div :class "flex h-dvh flex-col"
            (:header :class "z-10 flex items-center gap-4 border-b border-gray-200 bg-white px-4 py-2 shadow-sm"
                     (:span :class "text-lg font-semibold tracking-tight" "Gendl Documentation")
                     (:span :class "rounded bg-amber-100 px-1.5 py-0.5 text-xs text-amber-800" "yayao preview")
                     (:div :class "text-sm" (str (the package-choice form-control)))
                     (:input :id "yayao-filter" :type "search" :placeholder "Filter symbols..."
                             :class "ml-auto w-64 rounded-md border border-gray-300 px-2 py-1 text-sm"
                             :oninput "yayaoFilter(this.value)"))
            (:div :class "flex min-h-0 flex-1"
                  (:nav :id "yayao-symbol-list"
                        :class "w-72 shrink-0 overflow-y-auto border-r border-gray-200 bg-gray-50 p-2"
                        (str (the (fragment-div :sidebar-html))))
                  (:main :class "min-h-0 flex-1 overflow-y-auto p-6"
                         (str (the (fragment-div :package-note-html)))
                         (str (the (fragment-div :detail-html))))))
      (:script (str (the filter-js)))))

   (detail-html
    (if (null (the current-plist))
        (with-lhtml-string ()
          (:div :class "mx-auto mt-16 max-w-xl rounded-xl border border-gray-200 bg-white p-8 text-center shadow-sm"
                (:h1 :class "mb-2 text-xl font-semibold" "yayao documentation browser")
                (:p :class "text-sm text-gray-600"
                    "Choose a package and select a symbol from the sidebar. Geometric objects with :examples samples (or instantiable defaults) also display live sample geometry.")))
        (symbol-detail-html
         (the current-plist) (the current-symbol)
         :sample-html (the sample-section-html)
         :sample-caption
         (when (the example-sample-class)
           (format nil "from :examples (~(~a~))" (the example-sample-class))))))

   ;; Package-level banner.  This is the ONLY place the missing surf
   ;; primitives can be explained: on a free Gendl image they are not
   ;; absent samples, they are absent SYMBOLS -- list-symbols :surf
   ;; returns 3 entries against 91 on an Enterprise image -- so no
   ;; per-symbol note could ever fire for them.  Without this the
   ;; reader just sees a near-empty package and draws their own
   ;; conclusion.
   (package-note-html
    (if (and (eql (the current-package) :surf) (not (smlib?)))
        (with-lhtml-string ()
          (:div :class "mx-auto mb-6 max-w-4xl rounded-lg border border-amber-200 bg-amber-50 p-4"
                (:h2 :class "text-sm font-semibold text-amber-900"
                     "Most of this package is not present in this image")
                (:p :class "mt-1 text-sm text-amber-800"
                    (fmt "This is a free Gendl image, which has no SMLib geometry kernel, so ~
only ~a surf symbol~:p ~:*~[are~;is~:;are~] loaded -- the curve classes which Gendl ~
implements natively.  The surface and solid modeling primitives -- NURBS surfaces and ~
solids, boolean operations, filleting and shelling, STEP and IGES exchange -- ship with ~
Genworks GDL Enterprise, and this documentation browser will list them when run there."
                         (length (the symbol-index))))
                (:p :class "mt-2"
                    (:a :href "https://genworks.com/products/index.html"
                        :class "text-sm font-semibold text-amber-900 underline hover:text-amber-700"
                        "Genworks GDL products →"))))
        ""))

   ;; Three outcomes, all of them visible to the reader: the sample
   ;; renders; it cannot be built and we say why (edition vs missing
   ;; inputs); or it threw and we report the actual condition.  nil
   ;; means no section at all, which is right only for non-geometric
   ;; symbols.  Previously the middle case was silently omitted and the
   ;; last one was a bare "failed to render" with the condition thrown
   ;; away by ignore-errors.
   (sample-section-html
    (cond ((the sample-ok?)
           (with-lhtml-string ()
             (:div :class "relative h-96 w-full overflow-hidden rounded-lg border border-gray-200 bg-white shadow-inner"
                   (str (multiple-value-bind (html condition)
                            (ignore-errors (the viewport div))
                          (or html (sample-error-html (the current-symbol) condition)))))))
          ((the geometric?) (sample-unavailable-html (the current-symbol)))
          (t nil))))

  :objects
  ((package-choice :type 'menu-form-control
                   :size 1
                   :default :geom-base
                   :ajax-submit-on-change? t
                   :choice-plist (mapcan (lambda (p)
                                           (list p (string-downcase (symbol-name p))))
                                         (the packages)))

   (sample :type (the sample-type))

   (viewport :type 'viewport-html-div
             :image-format :svg
             :display-list-object-roots (list (the sample))))

  :functions
  ((set-current-symbol!
    (sym)
    (the (set-slot! :current-symbol sym)))))

;;; publish-yayao / publish-browser! now live in publish.lisp, which
;;; registers the publisher on gwl:*publishers* so /yayao comes up with
;;; the image (the yadd pattern) instead of needing a hand publish.
