;;;; -*- coding: utf-8 -*-

(asdf:defsystem #:gwl-graphics :description
 "The Gendl® GWL embedded graphics support" :author
 "Genworks International" :license
 "Affero Gnu Public License (http://www.gnu.org/licenses/)" :serial t
 :version "20251002" :depends-on (:geom-base :gwl) :components
 ((:file "gwl/source/viewport-renderer-mixin")
  (:file "gwl/source/viewport-renderer-svg")
  (:file "gwl/source/viewport-renderer-x3dom")
  (:file "gwl/source/3d-renderer-mixin")
  (:file "gwl/source/application-mixin")
  (:file "gwl/source/base-ajax-graphics-sheet")
  (:file "gwl/source/base-html-graphics-sheet")
  (:file "gwl/source/layout-mixin")
  (:file "gwl/source/process-graphics-fields")
  (:file "gwl/source/viewport-html-div")
  (:file "gwl/source/viewport-javascript-support")
  (:file "gwl/source/web-drawing")
  (:file "gwl/source/lisply-render-tool") (:file "gwl/source/x3d-try")
  (:file "source/parameters") (:file "svg/source/package")
  (:file "svg/source/lenses") (:file "zzinit/source/initialize")
  (:file "zzinit/source/zzinit")))
