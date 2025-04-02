;;;; -*- coding: utf-8 -*-

(asdf:defsystem #:skel :description
 "The Gendl® skel Subsystem" :author "Genworks International"
 :license "Affero Gnu Public License (http://www.gnu.org/licenses/)"
 :serial t :version "20250331" :depends-on nil :components
 ((:file "source/package") (:file "source/assembly")
  (:file "source/file-base")))
