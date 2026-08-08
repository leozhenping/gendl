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

(in-package :gwl)

;;
;; Markdown rendering for GWL: gwl:render-markdown, the engine behind the gwl:wmd macro.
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
;; No shims. Both upstream case-sensitivity bugs that formerly needed
;; workarounds here (3bmd uppercase-NIL at load; colorize hardcoded
;; "SYMBOL-LOOKUP" intern at render) are fixed in patched copies
;; vendored under quicklisp/local-projects/ (3bmd-20260626-git,
;; colorize-20241109-git -- see LOCAL-PATCHES.md in each). PRs lodged
;; upstream 2026-08-03; the vendored copies retire when merged and the
;; quicklisp dist is refreshed past them.
;;

(defparameter *markdown-extensions*
  '(:code-blocks :tables :definition-lists)
  "List of keywords. The 3bmd extensions enabled by RENDER-MARKDOWN.")


(defun render-markdown (string &key (extensions *markdown-extensions*))
  "String of valid HTML. Renders STRING, interpreted as Markdown, into HTML.

:arguments (string \"String. The Markdown source to render.\")

:&key ((extensions *markdown-extensions*) \"List of keywords. Which 3bmd
extensions to enable for this rendering. Defaults to *markdown-extensions*.\")"

  (let ((3bmd-code-blocks:*code-blocks* (and (member :code-blocks extensions) t))
        (3bmd-tables:*tables* (and (member :tables extensions) t))
        (3bmd-definition-lists:*definition-lists*
          (and (member :definition-lists extensions) t)))
    (with-output-to-string (stream)
      (3bmd:parse-string-and-print-to-stream string stream))))
