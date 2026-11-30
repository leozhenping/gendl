;;;; -*- Mode: LISP; Syntax: COMMON-LISP; coding: utf-8 -*-
;;;;
;;;; What Gendl needs from Quicklisp beyond a stock dist: the one list.
;;;; README.md here says who reads it and how to change it.
;;;;
;;;; An entry is a project and how to build the copy Gendl uses:
;;;;
;;;;   :archive :md5 :base   a Quicklisp release, with a checksum
;;;;   :source :commit       a git repository, pinned
;;;;   :patch                a file in patches/ applied over either
;;;;
;;;; :dir and :in say where the copy sits in genworks/quicklisp, in
;;;; local-projects/ or, with :in :dist, in dists/quicklisp/software/.
;;;; :except names the lisps whose own polyfill or vendor dist provides
;;;; the project, so that a run there leaves this one out.  :tree-only
;;;; keeps an entry out of runs beside Gendl: it is checked against the
;;;; tree and placed nowhere else.  :ignore names files the check skips.
;;;; :retire-when is the condition under which the entry goes away.

(:library "gendl"
 :base-dist "quicklisp 2026-01-01"
 :entries
 (;; --- Gendl's own forks, public ---
  (:project "zacl" :dir "zacl-20230618-git"
   :source "https://gitlab.common-lisp.net/dcooper/zacl.git"
   :commit "bc795a5074e92c5cfbaf13ba23d239ed3a76b1e9"
   :why "AllegroServe's Allegro compatibility layer; the dist's 20230618 release predates the ECL, EGCL and dotcl ports and the socket timeouts"
   :retire-when "Quicklisp's zacl source points at the live fork")
  (:project "zaserve" :dir "zaserve-20261015-git"
   :source "https://gitlab.common-lisp.net/dcooper/zaserve.git"
   :commit "339feebe5b423c4cc1f9accd6fce4bc8014f0c48"
   :why "the web server; the dist's aserve 20230618 predates the ports"
   :retire-when "Quicklisp's aserve source points at the live fork")
  (:project "trivial-mimes" :dir "trivial-mimes-20261025-git"
   :source "https://github.com/genworks/trivial-mimes.git"
   :commit "a4386aaeb7c2e82f371dcc31b193111633f3798c"
   :why "modern-mode fixes; a fork we maintain"
   :retire-when "a Quicklisp release carries them")
  (:project "batten" :dir "batten-20261026-git"
   :source "https://github.com/genworks/batten.git"
   :commit "f289931f1d73fbcfde42fd45b4993a2825e6506a"
   :why "Gendl's document and test companion; not in Quicklisp yet"
   :retire-when "batten is in Quicklisp")
  ;; --- releases with fixes sent upstream ---
  (:project "quri" :dir "quri-20260101-git" :base "quri-20260101-git"
   :archive "https://beta.quicklisp.org/archive/quri/2026-01-01/quri-20260101-git.tgz"
   :md5 "47eae171fde92c6dad63dbb048e78d5a" :patch "quri.diff"
   :except (:egcl)
   :why "a case-sensitive reader (Allegro modern mode); quri c82313c, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "fast-http" :dir "fast-http-20241012-git" :base "fast-http-20241012-git"
   :archive "https://beta.quicklisp.org/archive/fast-http/2024-10-12/fast-http-20241012-git.tgz"
   :md5 "1c5712c1a6f0354befaea34a687951a7" :patch "fast-http.diff"
   :why "a case-sensitive reader; fast-http 22da243, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "dexador" :dir "dexador-20260101-git" :base "dexador-20260101-git"
   :archive "https://beta.quicklisp.org/archive/dexador/2026-01-01/dexador-20260101-git.tgz"
   :md5 "8485928671d5559fa67d6ab2b37cb541" :patch "dexador.diff"
   :except (:dotcl)
   :why "a case-sensitive reader; dexador b32aabe and 961faa7, sent upstream"
   :retire-when "a Quicklisp release carries the fixes")
  (:project "cl+ssl" :dir "cl+ssl-20260101-git" :base "cl+ssl-20260101-git"
   :archive "https://beta.quicklisp.org/archive/cl+ssl/2026-01-01/cl+ssl-20260101-git.tgz"
   :md5 "1e9a00edc1179f70c2d7578d2092041f" :patch "cl+ssl.diff"
   :except (:dotcl)
   :why "a case-sensitive reader; cl-plus-ssl 6bd5d37, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "usocket" :dir "usocket-0.8.9" :base "usocket-0.8.9"
   :archive "https://beta.quicklisp.org/archive/usocket/2026-01-01/usocket-0.8.9.tgz"
   :md5 "186cd46a3baa9c40bb7be23464deca13" :patch "usocket.diff"
   :except (:dotcl :egcl)
   :why "the bare-image load, and the Allegro timeout fix (usocket f3c68cb, sent upstream)"
   :retire-when "a Quicklisp release carries the fixes and names no asdf symbol")
  ;; --- releases with patches kept here ---
  (:project "cffi" :dir "cffi-20260101-git" :base "cffi-20260101-git"
   :archive "https://beta.quicklisp.org/archive/cffi/2026-01-01/cffi-20260101-git.tgz"
   :md5 "46e6e20269f4bba0a0cc793af9273a5b" :patch "cffi.diff"
   :except (:dotcl :egcl)
   :why "the load-cffi-libffi restart named asdf symbols, which fail a bare-image load; uffi-compat's uffi.asd renamed so it does not shadow the real uffi; uffi-compat's deref-array given the name of a def-array-pointer type, which the smlib system needs"
   :retire-when "a Quicklisp release names no asdf symbol in its compiled code and expands deref-array on a def-array-pointer name")
  (:project "named-readtables" :dir "named-readtables-20260101-git" :base "named-readtables-20260101-git"
   :archive "https://beta.quicklisp.org/archive/named-readtables/2026-01-01/named-readtables-20260101-git.tgz"
   :md5 "c1173e9ce043db7c72e847b814d2109d" :patch "named-readtables.diff"
   :except (:egcl)
   :why "the mgl-pax-bootstrap dependency removed for the bare-image load; a readtable iterator for EGCL"
   :retire-when "a Quicklisp release loads without mgl-pax-bootstrap")
  (:project "cl-store" :dir "cl-store-20230214-git" :base "cl-store-20230214-git"
   :archive "https://beta.quicklisp.org/archive/cl-store/2023-02-14/cl-store-20230214-git.tgz"
   :md5 "e87dc10e9af66da44ae297ce44858eb5" :patch "cl-store.diff"
   :except (:dotcl)
   :why "an EGCL backend (slot introspection, structures, floats); zacl needs it there"
   :retire-when "a Quicklisp release loads on EGCL")
  (:project "3bmd" :dir "3bmd-20260626-git" :base "3bmd-20250622-git"
   :archive "https://beta.quicklisp.org/archive/3bmd/2025-06-22/3bmd-20250622-git.tgz"
   :md5 "913ab664ce39f93ffe67b84ca18f1a74" :patch "3bmd.diff"
   :why "upstream 41262d9 (2026-06-26) and the NIL fix, which the dist's release lacks"
   :retire-when "a Quicklisp release carries the NIL fix")
  (:project "colorize" :dir "colorize-20241109-git" :base "colorize-20250622-git"
   :archive "https://beta.quicklisp.org/archive/colorize/2025-06-22/colorize-20250622-git.tgz"
   :md5 "86113d644a63fcbe35d6eac0f7c12e6a" :patch "colorize.diff"
   :why "the case fix and *debug* nil, which the dist's release lacks"
   :retire-when "a Quicklisp release carries them")
  (:project "uiop" :dir "uiop" :base "uiop-3.3.7"
   :archive "https://beta.quicklisp.org/archive/uiop/2024-10-12/uiop-3.3.7.tgz"
   :md5 "85a0895b5225100fec3a56646ad066ce" :patch "uiop.diff"
   :why "the version the tree has carried since 2023; the patch is the difference from the dist's release, not a change of ours"
   :retire-when "Gendl is proven on the dist's uiop")
  (:project "declt" :dir "declt-4.0b2"
   :source "https://github.com/didierverna/declt.git"
   :commit "2d35048b2537a02ef2f93f1e1f018f998e850de7" :patch "declt.diff"
   :ignore ("pipeline.png")
   :why "yayao's declt-bridge reaches into the internals of 4.0b2, tag version-4.0b2"
   :retire-when "yayao moves to the dist's declt")
  ;; --- patched in place in the tree's dist ---
  (:project "cl-pdf" :dir "cl-pdf-20231021-git" :base "cl-pdf-20231021-git" :in :dist
   :archive "https://beta.quicklisp.org/archive/cl-pdf/2023-10-21/cl-pdf-20231021-git.tgz"
   :md5 "41bfa8a0623c728a59607898f1d76fb1" :patch "cl-pdf.diff"
   :why "the external format is :latin-1 on EGCL, as on every other host"
   :retire-when "a Quicklisp release has the line")
  (:project "aserve" :dir "aserve-20230618-git" :base "aserve-20230618-git" :in :dist
   :archive "https://beta.quicklisp.org/archive/aserve/2023-06-18/aserve-20230618-git.tgz"
   :md5 "2c8c7f8e5ac0f13d04c5779b44ee5790" :patch "aserve.diff"
   :tree-only t
   :why "a caller's Host header is not sent twice; kept for the tree, where zaserve in local-projects is what loads"
   :retire-when "the tree's dist drops aserve")))
