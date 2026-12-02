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
 :base-dist "quicklisp 2026-11-29"
 :entries
 (;; --- Gendl's own forks, public ---
  ;; zacl, zaserve (Quicklisp's aserve) and batten left this list with
  ;; the 2026-11-29 dist: its zacl-20261129-git and aserve-20261129-git
  ;; are the forks at the commits pinned here before (bc795a5, 339feeb),
  ;; file for file, and batten-20261129-git is batten f289931 plus a CI
  ;; file.  A fork commit Gendl needs before the next dist comes back
  ;; here as an entry.
  (:project "zaserve" :dir "zaserve-20261202-git"
   :source "https://gitlab.common-lisp.net/dcooper/zaserve.git"
   :commit "3446da8de1d83ac467d62dc4c209061f5ab49bdb"
   :why "the client sends one Host header when the caller gives one (3446da8), past the dist's aserve at 339feeb"
   :retire-when "a Quicklisp aserve release is at 3446da8 or later")
  (:project "trivial-mimes" :dir "trivial-mimes-20261025-git"
   :source "https://github.com/genworks/trivial-mimes.git"
   :commit "a4386aaeb7c2e82f371dcc31b193111633f3798c"
   :why "modern-mode fixes; a fork we maintain"
   :retire-when "a Quicklisp release carries them")
  ;; --- releases with fixes sent upstream ---
  (:project "quri" :dir "quri-20260101-git" :base "quri-20260101-git"
   :archive "https://beta.quicklisp.org/archive/quri/2026-01-01/quri-20260101-git.tgz"
   :md5 "47eae171fde92c6dad63dbb048e78d5a" :patch "quri.diff"
   :except (:egcl)
   :why "a case-sensitive reader (Allegro modern mode); quri c82313c, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "fast-http" :dir "fast-http-20261129-git" :base "fast-http-20261129-git"
   :archive "https://beta.quicklisp.org/archive/fast-http/2026-11-29/fast-http-20261129-git.tgz"
   :md5 "ec073a8ee16abb453699968427320b7e" :patch "fast-http.diff"
   :why "a case-sensitive reader; fast-http 22da243, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "dexador" :dir "dexador-20261129-git" :base "dexador-20261129-git"
   :archive "https://beta.quicklisp.org/archive/dexador/2026-11-29/dexador-20261129-git.tgz"
   :md5 "439be91ccd3140833dda0a1a2adeb931" :patch "dexador.diff"
   :except (:dotcl)
   :why "a case-sensitive reader; dexador b32aabe and 961faa7, sent upstream"
   :retire-when "a Quicklisp release carries the fixes")
  (:project "cl+ssl" :dir "cl+ssl-20261129-git" :base "cl+ssl-20261129-git"
   :archive "https://beta.quicklisp.org/archive/cl+ssl/2026-11-29/cl+ssl-20261129-git.tgz"
   :md5 "81b6469ec076e1087023449b3c1b9728" :patch "cl+ssl.diff"
   :except (:dotcl)
   :why "a case-sensitive reader; cl-plus-ssl 6bd5d37, sent upstream"
   :retire-when "a Quicklisp release carries the fix")
  (:project "usocket" :dir "usocket-0.9.0" :base "usocket-0.9.0"
   :archive "https://beta.quicklisp.org/archive/usocket/2026-11-29/usocket-0.9.0.tgz"
   :md5 "eecf77a5ea949842a296067c40e7f569" :patch "usocket.diff"
   :except (:dotcl :egcl)
   :why "the bare-image load (*version* over asdf); the Allegro timeout fix is upstream in 0.9.0 (usocket#146)"
   :retire-when "a Quicklisp release names no asdf symbol")
  ;; --- releases with patches kept here ---
  (:project "cffi" :dir "cffi-20261129-git" :base "cffi-20261129-git"
   :archive "https://beta.quicklisp.org/archive/cffi/2026-11-29/cffi-20261129-git.tgz"
   :md5 "f8cf639e5d4a4186448780746ca7cf14" :patch "cffi.diff"
   :except (:dotcl :egcl)
   :why "the load-cffi-libffi restart named asdf symbols, which fail a bare-image load; uffi-compat's uffi.asd renamed so it does not shadow the real uffi; uffi-compat's deref-array given the name of a def-array-pointer type, which the smlib system needs"
   :retire-when "a Quicklisp release names no asdf symbol in its compiled code and expands deref-array on a def-array-pointer name")
  (:project "named-readtables" :dir "named-readtables-20261129-git" :base "named-readtables-20261129-git"
   :archive "https://beta.quicklisp.org/archive/named-readtables/2026-11-29/named-readtables-20261129-git.tgz"
   :md5 "374f19a01c215ae45747abee4995bcea" :patch "named-readtables.diff"
   :except (:egcl)
   :why "the mgl-pax-bootstrap dependency removed for the bare-image load; a readtable iterator for EGCL"
   :retire-when "a Quicklisp release loads without mgl-pax-bootstrap")
  (:project "cl-store" :dir "cl-store-20230214-git" :base "cl-store-20230214-git"
   :archive "https://beta.quicklisp.org/archive/cl-store/2023-02-14/cl-store-20230214-git.tgz"
   :md5 "e87dc10e9af66da44ae297ce44858eb5" :patch "cl-store.diff"
   :except (:dotcl)
   :why "an EGCL backend (slot introspection, structures, floats); zacl needs it there"
   :retire-when "a Quicklisp release loads on EGCL")
  ;; 3bmd left with the 2026-11-29 dist: 3bmd-20261129-git carries the
  ;; NIL fix (3b/3bmd#82) and is newer than the snapshot kept here.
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
  ;; aserve left with the 2026-11-29 dist, whose aserve-20261129-git is
  ;; zaserve.  Its in-place Host-header patch lived only in the
  ;; aserve-20230618-git copy, which zaserve always shadowed; the fix
  ;; is now zaserve 3446da8, the entry above.
  ))
