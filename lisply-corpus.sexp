;;; lisply-corpus.sexp - what of Gendl the lisply_search corpus indexes
;;; -*- mode: lisp-data; -*-
;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
;;
;; This source file is free software: you can redistribute it and/or
;; modify it under the terms of the GNU Affero General Public License
;; as published by the Free Software Foundation, either version 3 of
;; the License, or (at your option) any later version.  Distributed
;; WITHOUT ANY WARRANTY; see <http://www.gnu.org/licenses/>.

;;; The Lisply corpus declaration (lisply-mcp CORPUS.md): docker/build
;;; runs the reference indexer over this checkout with it and the
;;; images carry the result at /opt/gendl/lisply-corpus/gendl.sexp
;;; under the `lisply.corpus' label, so a console aboard the same
;;; deployment searches the Gendl that is actually running.  Content
;;; lives with the project; the format lives with the protocol.

(:lisply-corpus
 (:name "gendl"
  :distribution :public
  ;; the engine's source and documentation; the vendored static trees
  ;; (gwl/static/3rdpty: jquery, x_ite, font-awesome...) and every
  ;; minified asset are excluded by the reference defaults
  :exclude-paths ("**/*.min.js" "**/*.min.css" "**/3rdpty/**" "**/static/plugins/**")
  :max-lines 24
  :max-chars 1200))
