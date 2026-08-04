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

(defparameter *static-directory*
  (merge-pathnames "../static/"
                   (make-pathname :name nil :type nil
                                  :defaults (glisp:source-pathname)))
  "Pathname. Directory holding yayao's compiled Tailwind css (and any
other static assets), published at /yayao-static/ by publish-yayao.
Derived from this file's own location rather than hardcoded, so it
resolves correctly in a BUILT IMAGE (where the gendl tree is not at
/projects/gendl) as well as in a source checkout.")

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

(define-object browser (base-html-page)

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
   (tailwind-css-ref (when (probe-file (merge-pathnames "css/yayao.css"
                                                        *static-directory*))
                       "/yayao-static/css/yayao.css"))

   (current-symbol nil :settable)

   (current-package (or (the package-choice value) :geom-base))

   (symbol-index (list-symbols (the current-package)))

   (current-plist (when (the current-symbol)
                    (describe-symbol (the current-symbol))))

   (current-class (and (the current-symbol)
                       (find-class (the current-symbol) nil)))

   (geometric? (let ((class (the current-class)))
                 (and class
                      (member (find-class 'geom-base:base-object)
                              (glisp:class-precedence-list class))
                      t)))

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
    (with-lhtml-string ()
      (dolist (entry (the symbol-index))
        (let ((sym (getf entry :symbol)))
          (htm (:a :class (string-append
                           "block cursor-pointer rounded px-2 py-1 text-sm hover:bg-blue-50 "
                           (if (eql sym (the current-symbol))
                               "bg-blue-100 font-medium"
                               ""))
                   :onclick (the (gdl-ajax-call
                                  :function-key :set-current-symbol!
                                  :arguments (list sym)))
                   (str (string-downcase (symbol-name sym)))))))))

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
         :sample-html
         (when (the sample-ok?)
           (with-lhtml-string ()
             (:div :class "relative h-96 w-full overflow-hidden rounded-lg border border-gray-200 bg-white shadow-inner"
                   (str (or (ignore-errors (the viewport div))
                            "<div class='p-4 text-sm text-red-600'>Sample geometry failed to render.</div>")))))
         :sample-caption
         (when (the example-sample-class)
           (format nil "from :examples (~(~a~))" (the example-sample-class)))))))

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
