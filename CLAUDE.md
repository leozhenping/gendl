# GDL/Gendl Development Guidelines for Claude

## cl-who LHTML Format

When working with GDL web applications (GWL - Generative Web Language), use **cl-who native format** for HTML generation.

### Native Format (Preferred)
```lisp
(:tag-name :attr1 value1 :attr2 value2 "content" more-content)
```

### Old htmlgen Format (Avoid)
```lisp
((:tag-name :attr1 value1 :attr2 value2) "content" more-content)
```

### Examples

**Link tags:**
```lisp
;; GOOD - cl-who native
(:a :href "/path" :class "style" "Link Text")

;; BAD - htmlgen compat (extra parens)
((:a :href "/path" :class "style") "Link Text")
```

**Div tags:**
```lisp
;; GOOD
(:div :class "container"
  (:p "Paragraph text")
  (:p "More text"))

;; BAD
((:div :class "container")
  ((:p) "Paragraph text")
  ((:p) "More text"))
```

## GDL Structural Editing

Always reference `/mnt/project/gendl-editing-SKILL.md` for detailed guidance on editing `define-object` forms.

### Key Principle: Sections Are Lists
Each section keyword (`:input-slots`, `:computed-slots`, `:objects`, `:hidden-objects`) is followed by ONE list containing multiple specifications:

```lisp
:hidden-objects
((spec1 ...) (spec2 ...) (spec3 ...))
```

NOT:
```lisp
:hidden-objects
(spec1 ...)    ;; WRONG
(spec2 ...)    ;; These are outside the section!
```

### Safe Editing Workflow
1. Enable paredit: `(paredit-mode 1)`
2. Find section: `(search-forward ":hidden-objects")`
3. Enter outer list: `(down-list)`
4. Navigate past specs: `(forward-sexp)` repeatedly
5. Insert new spec as sibling
6. Verify balance: `(check-parens)`
7. Save: `(save-buffer)`

## Common Pitfalls

1. **Don't use wholesale file replacement** for complex define-object forms
2. **Always check-parens** before saving
3. **Use incremental edits** with search/kill-sexp/insert pattern
4. **When stuck**: Ask the user to create a placeholder comment for balanced insertion
5. **Never reload `gwl/source/defparameters.lisp` or the whole
   `base-ajax-sheet.lisp` into a running server**: it resets `*server*`
   and friends and KILLS SESSION MINTING (every `/sessions/` URL 302s to
   `/`). Restart the backend, then eval only the changed `define-object`
   form (read the file form by form, eval the one you mean). Reloading a
   whole app system with `ql:quickload` is fine.
6. **App code never names an asdf symbol** (`asdf:system-source-directory`
   and the like): built images carry no asdf (uiop only), and a compiled
   reference fails the bare-image load with "no package named
   ASDF/SYSTEM" (gendl pipeline 15933). Go through `glisp:system-home`,
   or `(when (find-package :asdf) (funcall (read-from-string ...)))`.
7. **A new static tree an app ships needs a template-maps line**, not
   only a `gdl-app` staging rule: the built images' `gdl/` folder is
   assembled by the build manager from `template-maps/*-genworks-map.sexp`
   (`("gendl/apps/<app>/static/" "gdl/<app>-static/")`). Sluice shipped
   without its stylesheets until that line existed (2026-09-09).


## PDF output: in memory, then bytes (2026-09-21)

`with-format` for `pdf` and `pdf-multipage`
(geom-base/formats/source/macro-redefs.lisp) renders the document
into an in-memory bivalent latin-1 flexi-stream (exact
`file-position`, takes cl-pdf's characters on CCL/SBCL and its bytes
under Allegro's `:pdf-binary`), then `write-pdf-octets` hands the
octets to the target: bytes to a binary, bivalent or Allegro
simple-stream (an HTTP reply published `:format :binary`, a file on
Allegro), characters to a character-only stream, which must be
single-byte -- the pdf format's `external-format` slot makes the
file case so on every platform (latin-1; :octets on Allegro/Windows
for the CRLF), and a stream declaring utf-8 is refused with an
error.  No temporary file; the old round trip through one, read
back as text, is what doubled every byte above 127 of an embedded
font and broke the xref.  Proven 2026-09-21 on the bridge (CCL),
engine room (SBCL) and guild workshop (Allegro): the same two-page
document with an embedded TrueType, identical size, every xref
offset checked byte-for-byte (`tmp-shots/pdf/`, the checker was a
node script), the HTTP body on CCL equal to the file.  A publisher
that streams a PDF says `:format :binary` (base-html-graphics-sheet
does; apps/invoices did not, fixed the same day).  Reloading
macro-redefs.lisp on a warm image does not recompile callers: their
old expansion stands until they are recompiled.  On Allegro the
gendl package is locked: `excl:without-package-locks` around the
load.

## Reader controls in gwl (2026-09-21)

`gwl/source/reader-controls.lisp` holds the page-side scripts a
reading site wants, generated with Parenscript (`ps:ps*` on a
backquoted form, Lisp values spliced with `,` -- the idiom of
gwl-graphics' viewport-javascript-support.lisp): `reader-controls-mixin`
(the light/dark switch and the A-/A+ text-size pill, `<html
data-theme>` / `<html data-size>`, classes PREFIX-theme-toggle etc.,
`reader-controls-css` as a default look), and
`remembered-switches-script` (buttons with `data-PREFIX-set="key:value"`
stamping `<html data-PREFIX-key>` before first paint, remembered in
localStorage, presettable by URL).  Elevated from krishna-iast and
davecooper, which both use them; krishna-iast keeps its own css for
the controls (prefix `k`).  Generated JavaScript can be syntax-checked
with `node --check` on a saved copy; the ready room has node.

## The lisply_search corpus rides in the image

`lisply-corpus.sexp` at the repository root declares what of Gendl
the `lisply_search` index covers; `docker/build` runs the reference
indexer (lisply-mcp `CORPUS.md`, via the `gornskew/readymax:devo-lite`
image) over the checkout and the Gendl images carry the result at
`/opt/gendl/lisply-corpus/gendl.sexp` under the `lisply.corpus` label.
A deployment copies that one file out for its console, so the Gendl
an agent searches is the Gendl actually running.  Content lives here;
the format lives with the protocol.  Nothing to do when adding source
files; adjust the declaration only to exclude a tree.

## Geometry & Image Output Channels

Two distinct channels exist for getting pictures out of a running
Gendl / Genworks GDL session.  Guidance applies identically to free
Gendl and enterprise GDL images.

### 1. Native emitters (runtime / API channel -- no browser involved)

**`render_png` MCP tool** -- fastest feedback while modeling.  Renders
any expression yielding GDL object(s) as a wireframe technical drawing
and returns it inline as an MCP image block, so vision-capable agents
see geometry immediately.  Arguments: `expression` (required),
`projection` (top/bottom/left/right/front/rear/trimetric), `layout`
(multi-view presets: orthographic-3view, standard-4view,
isometric-plus-ortho, six-view-standard, comparison-views), `leaves`,
`package`, `page-width`/`page-length`.  Implementation:
`gwl-graphics/gwl/source/lisply-render-tool.lisp`.

**Standalone drawing system** -- image/drawing FILES on disk; the
original "drawings inline in academic papers" tool.  In `gdl-user`:
`generate-single-view-drawing`, `generate-two-view-drawing`,
`generate-multi-view-drawing`, each taking `:format :pdf`, `:png`,
`:jpeg`, or `:svg` (SVG is a complete standalone document via the
`(svg base-drawing)` lens), and `:hidden-lines :draw | :remove |
:dashed` (base-view's hidden-line remover,
`geom-base/drawing/source/hidden-line.lisp`: solid primitives and
breps hide what lies behind them; :dashed draws the hidden edges
dashed).  `render_png` takes the same as `hidden-lines`.  Full API,
multi-view presets, and status:
`geom-base/drawing/README-drawing-system.md`.  Raster formats shell
out to Ghostscript (`gdl:*gs-path*`, auto-detected in the images).

```lisp
;; verified 2026-08-09 (CCL)
(generate-single-view-drawing
 :objects (list (make-object 'box :width 4 :length 6 :height 2))
 :format :svg :projection-vector :trimetric
 :output-file "/tmp/box.svg")
```

**`with-format` lens layer** -- the general mechanism underneath, for
custom sheets and streaming:

```lisp
(gdl:with-format (pdf "/tmp/drawing.pdf")
  (gdl:write-the my-drawing cad-output))
```

2D file formats: `pdf`, `pdf-multipage`, `dxf`, `svg`, `png`, `jpeg`
(raster renders PDF then converts via Ghostscript).  3D/scene formats:
`x3d`, `obj`, `scad`, `a-frame`.  Document formats (`apps/dom`):
`html-write`, `plain-text`, `latex`.

### 2. Chromium page snapshots (web-app development channel)

For captures of full running GWL pages -- styling, layout, live
x3dom/WebGL viewport state -- use `webshot` (whole page) and
`webshot-clip` (single CSS-selected element) in the skewed-emacs
container; see skewed-emacs/CLAUDE.md.  That channel is
framework-agnostic: it snapshots ANY web page, not just Gendl's.

Rule of thumb: iterating on geometry or model definitions ->
`render_png` (inline, instant).  Producing deliverable image/drawing
files at runtime (reports, papers, exports) -> standalone drawing
system or `with-format`.  Iterating on web UI -> `webshot` /
`webshot-clip`.
