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

(defun publish-yayao (server)
  (publish-gwl-app "/yayao" 'browser :server server)
  (let ((static (probe-file *static-directory*)))
    (when static
      (publish-directory :prefix "/yayao-static/"
                         :server server
                         :destination (namestring static)))))

(pushnew 'publish-yayao *publishers*)

(defun publish-browser! (&key (path "/yayao"))
  "Publish the yayao documentation browser at PATH on all servers,
along with the yayao static directory (compiled Tailwind css) at
/yayao-static/ when present.  Normally UNNECESSARY -- publish-yayao is
on gwl:*publishers* and runs at startup.  Retained for interactive use:
re-publishing after a hot reload, or publishing at a non-default PATH."
  (with-all-servers (server)
    (if (string= path "/yayao")
        (publish-yayao server)
        (progn
          (publish-gwl-app path 'browser :server server)
          (let ((static (probe-file *static-directory*)))
            (when static
              (publish-directory :prefix "/yayao-static/"
                                 :server server
                                 :destination (namestring static)))))))
  path)
