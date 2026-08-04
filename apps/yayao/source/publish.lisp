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

;;;
;;; Build-time publishing, exactly as yadd does it (see
;;; apps/yadd/source/publish.lisp): define a publisher taking a server,
;;; pushnew it onto gwl:*publishers* at load time, and let
;;; gwl:publish-uris -- called from gwl:start-gwl and again from
;;; gdl::start-gendl! -- run it against every server.  Because :yayao is
;;; a component of the gendl system, this makes /yayao live in every
;;; built image, with no session-time quickload or hand publishing.
;;;
;;; NOTE there is deliberately no publish-directory here for yayao's
;;; compiled Tailwind css.  It lives in the gendl static tree
;;; (gwl/static/yayao/ in source, <gdl-home>/static/yayao/ in a built
;;; image) and is therefore already served at /static/yayao/ by
;;; gwl::publish-statics.  See the tailwind-css-ref comment in ui.lisp.
;;;

(defun publish-yayao (server)
  (publish-gwl-app "/yayao" 'browser :server server))

(pushnew 'publish-yayao *publishers*)

(defun publish-browser! (&key (path "/yayao"))
  "Publish the yayao documentation browser at PATH on all servers.
Normally UNNECESSARY -- publish-yayao is on gwl:*publishers* and runs
at startup.  Retained for interactive use: re-publishing after a hot
reload, or publishing at a non-default PATH."
  (with-all-servers (server)
    (publish-gwl-app path 'browser :server server))
  path)
