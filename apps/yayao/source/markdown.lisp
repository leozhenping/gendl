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

;;
;; Markdown rendering for yayao.
;;
;; We canonicalize on 3bmd rather than cl-markdown.  cl-markdown (Gary
;; King) is effectively unmaintained and supports neither fenced code
;; blocks, tables, nor definition lists -- all three of which we need
;; for the documentation corpus.  3bmd is actively maintained, has an
;; esrap-based grammar which is tractable to extend, and ships each
;; feature as a separately loadable extension system.
;;
;; NOTE: 3bmd passes raw HTML through untouched.  This is deliberate
;; and load-bearing: it lets the legacy docstrings (which contain
;; <tt>, <pre>, <ul> etc.) keep rendering correctly while we migrate
;; to markdown incrementally, rather than requiring a big-bang cutover.
;;

;;
;; ONE SHIM, RENDER time -- interim, pending upstream fix in colorize:
;; the clhs-lookup case mismatch, which only bites on fenced code
;; blocks tagged as lisp. Handled by ENSURE-MARKDOWN-SHIMS below.
;;
;; (A second, LOAD-time shim for 3bmd's uppercase-NIL bug formerly
;; lived in source/prepare-markdown.lisp. Retired 2026-08-03: we now
;; carry a patched 3bmd in quicklisp/local-projects/3bmd-20260626-git/
;; -- see LOCAL-PATCHES.md there -- so :3bmd is a normal member of
;; depends-on.isc. Remove the vendored copy once fixed upstream and
;; the quicklisp dist is refreshed.)
;;
;; Verified cold on genworks-gdl-enterprise-non-smp (Allegro,
;; :case-sensitive-lower). Not needed on CCL or SBCL, whose
;; readtable-case is :upcase.
;;

(defparameter *markdown-extensions*
  '(:code-blocks :tables :definition-lists)
  "List of keywords. The 3bmd extensions enabled by RENDER-MARKDOWN.")


(defun ensure-markdown-shims ()
  "Void. Applies workarounds for two upstream case-sensitivity bugs which
prevent 3bmd (and its colorize/clhs-lookup dependency) from loading
cleanly under modern-mode Allegro CL, where the readtable-case is
:preserve and therefore an uppercase NIL in source does not read as
CL:NIL.

Both are genuine upstream bugs and both are one-liners upstream; these
shims should be removed once fixed upstream and our quicklisp snapshot
is bumped.

  1. 3bmd/printer.lisp binds *GENERATE-HEADER-IDS* to an uppercase NIL,
     which reads as the unbound symbol 3BMD::|NIL|.  Loading aborts
     partway, leaving the package present but its functions undefined.

  2. colorize refers to CLHS-LOOKUP::|SYMBOL-LOOKUP| in uppercase while
     the definition is interned in lowercase.  This only bites when
     rendering a fenced code block tagged as lisp."

  (declare (ignorable))
  #+allegro
  (progn
    (let ((pkg (find-package :3bmd)))
      (when pkg
        (let ((sym (intern "NIL" pkg)))
          (unless (boundp sym) (set sym nil)))))
    (let ((pkg (find-package :clhs-lookup)))
      (when pkg
        (let ((upper (intern "SYMBOL-LOOKUP" pkg))
              (lower (find-symbol "symbol-lookup" pkg)))
          (when (and lower (fboundp lower) (not (fboundp upper)))
            (setf (fdefinition upper) (fdefinition lower)))))))
  (values))


(defun render-markdown (string &key (extensions *markdown-extensions*))
  "String of valid HTML. Renders STRING, interpreted as Markdown, into HTML.

:arguments (string \"String. The Markdown source to render.\")

:&key ((extensions *markdown-extensions*) \"List of keywords. Which 3bmd
extensions to enable for this rendering. Defaults to *markdown-extensions*.\")"

  (ensure-markdown-shims)
  (let ((3bmd-code-blocks:*code-blocks* (and (member :code-blocks extensions) t))
        (3bmd-tables:*tables* (and (member :tables extensions) t))
        (3bmd-definition-lists:*definition-lists*
          (and (member :definition-lists extensions) t)))
    (with-output-to-string (stream)
      (3bmd:parse-string-and-print-to-stream string stream))))
