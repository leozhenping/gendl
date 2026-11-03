# Attic

Mothballed source kept for reference, preserved at its original
relative paths.  Nothing here is part of any build.

## VRML [2026-08-05]

`geom-base/lenses/source/vrml.lisp` and
`surf/lenses/source/vrml.lisp` were already excluded from the build
by ignore-list.sexp entries ("vrml"), and the running images carry no
`vrml` format class -- every VRML code path errored at runtime if
reached.  Moved here outright; the dead runtime branches in
gwl-graphics (application-mixin :vrml dispatch, base-html-graphics-sheet
vrml-url slot and embedded-vrml-world writers, layout-mixin :vrml
image-format default) were removed at the same time.  The x3d format
and lenses are VRML's successor and are unaffected.  yadd retains an
inert, hardwired-off vrml-sheet apparatus (show-vrml? nil); yadd is
slated for replacement by yayao.

## yadd [2026-08-05]

`apps/yadd/` (the legacy documentation browser) moved here whole;
yayao is its successor and is stable enough to iterate on going
forward.  yayao's sources reference yadd only in comments.  Moved
alongside it: `regression/yayao/source/yadd-parser-regression.lisp`
(it exercised yadd::doc-string-parser-mixin directly; the live
yayao-regression harness is unaffected).  References pruned from
gendl.asd / depends-on.sexp / regression.asd, start.lisp
*features-to-initialize*, parameters.lisp *packages-to-lock* (:yadd
-> :yayao), gwl defparameters.lisp *keys-to-preserve* (:/yadd ->
:/yayao), and emacs/glime.lisp *internal-packages* (:yadd ->
:yayao).  STILL DEPENDING ON YADD (not in any image build; will not
build until ported or moved here): `apps/dom/` (yadd:assy lens,
yadd::all child) and `documentation/training/` (training.asd), plus
`documentation/tutorial/` via dom.  All three have since moved here
(below).

## documentation/tutorial and documentation/training [2026-08-05]

Moved here whole to avoid confusing newcomers: both exhibit outdated
standards and their important content has been distilled into
gornschool and the new Concepts page on tw-site-2025 (whose
concepts.gendl notes its tutorial provenance).  The primi-plane
example (training/g102-tud) can be reconstituted into gornschool
from here in due course.  tutorial depended on apps/dom (still in
the main tree, itself yadd-dependent and dormant); training depended
on :yadd directly.  documentation/historical/ and
documentation/output-formats.md remain in the main tree.  The
legacy site apps (/projects/apps/modern-site, /projects/apps/newsite
-- superseded by tw-site-2025) carry GitHub links into
documentation/training paths that will 404 once this lands on
master; harmless, those sites are retired.

## apps/dom, and the attic's .asd files [2026-11-03]

`apps/dom/` (the document model and its html, latex and plain-text
writers) moved here whole.  It was built on yadd (its `yadd::all`
child, the `yadd:assy` lens, yadd's `pretty-definition`), and its one
dependent was `documentation/tutorial/`, already here; no image build
loaded it.

Every `.asd` file under `attic/` is now `NAME.asd.retired`.  Code moved
here was still found by any tree scan of the checkout -- ASDF's `:tree`
source registry, and the system list Quicklisp builds for a Gendl
release -- so yadd, dom, training and tutorial were offered as Gendl
systems and failed to load on every implementation: yadd stops at its
own `function-documentation` (no arm for any Lisp outside its list) or
at devo's reserved-word check on its `url` message.  To work on one of
them again, rename its `.asd.retired` back to `.asd` (or load the file
by its path) and port it.
