;;;; -*- coding: utf-8 -*-
;;
;; Copyright 2020 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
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

(defun gwl-clean-helper/script ()
  "Defines window.GWL_CLEAN {regSvg, regX3d} once and cleans on pagehide/visibilitychange."
  (ps:ps*
   '((lambda ()
       (when (not (ps:getprop window "GWL_CLEAN"))
         (ps:var svg-keys (array))
         (ps:var x3d-ids  (array))

         ;; use hyphenated Lisp names → JS camelCase (regSvg/regX3d)
         (defun reg-svg (key)
           (ps:chain svg-keys (push key))
           (return null))

         (defun reg-x3d (id)
           (ps:chain x3d-ids (push id))
           (return null))

         (defun lose-ctx-by-id (id)
           (ps:var el (ps:chain document (get-element-by-id id)))
           (when el
             (ps:var canvas (ps:chain el (query-selector "canvas")))
             (when canvas
               (ps:try
                 (progn
                   (ps:var gl ((ps:getprop canvas "getContext") "webgl"))
                   (when (not gl)
                     (setf gl ((ps:getprop canvas "getContext") "experimental-webgl")))
                   (when gl
                     (ps:var ext ((ps:getprop gl "getExtension") "WEBGL_lose_context"))
                     (when (and ext (ps:getprop ext "loseContext"))
                       ((ps:getprop ext "loseContext")))))
                 (:catch (e) nil)))
             (when (ps:getprop el "parentNode")
               (ps:chain (ps:getprop el "parentNode") (remove-child el))))
           (return null))

         (ps:var cleaner
           (lambda (e)
             ;; SVG: destroy instances and clear globals
             (let ((len (ps:getprop svg-keys "length")))
               (dotimes (i len)
                 (let ((key (ps:aref svg-keys i))
                       (inst (ps:getprop window (ps:aref svg-keys i))))
                   (when (and inst (ps:getprop inst "destroy"))
                     (ps:chain inst (destroy)))
                   (setf (ps:getprop window key) nil))))
             ;; X3D: lose context and remove nodes
             (let ((len (ps:getprop x3d-ids "length")))
               (dotimes (i len)
                 (lose-ctx-by-id (ps:aref x3d-ids i))))))

         ;; modern, BFCache-friendly signals
         (ps:chain window   (add-event-listener "pagehide" cleaner))
         (ps:chain document (add-event-listener "visibilitychange"
           (lambda (e)
             (when (string= (ps:getprop document "visibilityState") "hidden")
               (cleaner e)))))

         ;; expose with exact camelCase keys
         (setf (ps:getprop window "GWL_CLEAN")
               (ps:create "regSvg" reg-svg "regX3d" reg-x3d)))))))


