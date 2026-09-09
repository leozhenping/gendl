# Standalone 2D Drawing Generation System for Gendl

Programmatic API for generating 2D technical drawings (PDF, PNG, JPEG)
from 3D Gendl objects without requiring a full Geysr instance.

Loaded as part of `geom-base` (see `geom-base.asd`); available in
`gdl-user` in any running Gendl or Genworks GDL image. Raster output
(PNG/JPEG) additionally requires Gnu Ghostscript (`gdl:*gs-path*`,
auto-detected at startup; see `glisp:set-gs-path`).

## Files

- `source/standalone-drawing-system.lisp` - source (package `gdl-user`)
- `README-drawing-system.md` - this file

## API

### `generate-single-view-drawing`

One view of the given objects, from any projection.

```lisp
(generate-single-view-drawing
  :object-roots (list my-aircraft)
  :format :png                      ; :pdf, :png, :jpeg, or :svg
  :projection-vector :trimetric     ; keyword from *standard-views* or a vector
  :output-file "/tmp/aircraft.png")
```

Keyword arguments:

- `:objects` - objects to draw directly
- `:object-roots` - objects whose leaves will be drawn
- `:format` - `:pdf`, `:png`, `:jpeg` (default `:pdf`)
- `:output-file` - path; auto-generated in temp folder if nil
- `:projection-vector` - `:top`, `:front`, `:trimetric`, etc., or a custom vector (default `:trimetric`)
- `:width` / `:length` - page size in points (default 612 x 792)
- `:border-box?` - draw border around the view
- `:hidden-lines` - `:draw` (default, plain wireframe), `:remove`
  (edges hidden behind solid faces left out), or `:dashed` (hidden
  edges drawn dashed). Accepted by all three generate functions.
- `:background-color` - default `:white`

Returns the output-file pathname. Backed by the `single-view-drawing`
object (a `base-drawing` subclass) for programmatic use.

### Hidden-line removal

`:hidden-lines :remove` (or `:dashed`) turns on `base-view`'s
hidden-line remover (`source/hidden-line.lisp`, added 2026-09-09).
Every solid primitive -- box, cylinder, cone, sphere, torus,
spherical-cap, polygon projections, anything with `polygons-for-ifs`,
and breps through their tessellation -- is meshed; its crease,
silhouette and boundary edges are the candidate lines; everything is
projected along the view's projection-vector, the lines are split
where they cross projected triangle edges or pierce triangles, and
each piece is kept or dropped by casting its midpoint toward the eye
against the nearer triangles. Curve-only objects are clipped but never
hide anything. The output is ordinary segment and bezier objects drawn
through the view's object-caches, so SVG, PDF and DXF all get it; no
lens knows the difference.

The full analytic primitives (cylinder, cone, sphere, torus) are exact
on top of that: their meshes only bracket the transitions, the point
tests intersect the ray toward the eye with the analytic solid, every
transition is refined by bisection on the true edge or curve, the
silhouettes are the true generators or limb circle, and cap circles
and standalone curves are clipped as curves and emitted as exact
sub-beziers, so the drawing keeps smooth circles. Tuning:
`*hidden-line-sections*` (facets per turn, 36), `*hidden-line-crease-angle*`
(30 degrees; ifs objects use their own `crease-angle`),
`*hidden-line-curve-chords*`, `*hidden-line-bisections*`,
`*hidden-line-dash-pattern*`. Roughly a second for a 50-part, 700-
triangle assembly in CCL.

### `generate-two-view-drawing`

Two hardcoded views (front and top) stacked on one sheet. Same
arguments as above minus `:projection-vector`. Backed by
`two-view-drawing`.

### `generate-multi-view-drawing`

Multiple views arranged in a grid on a single sheet.

```lisp
(generate-multi-view-drawing
  :object-roots (list my-box)
  :views-config :standard-4view
  :format :pdf
  :output-file "/tmp/multi.pdf")
```

`:views-config` is either a preset keyword or a custom list of plists
like `((:projection-vector :front :title "Front") ...)`. Presets
(see `get-preset-views-config`): `:orthographic-3view`,
`:isometric-plus-ortho`, `:standard-4view`, `:six-view-standard`,
`:comparison-views`. Additional keys: `:view-spacing`, `:margin`,
`:border-box?`. Backed by `multi-view-drawing`.

## Status (verified 2026-07-17, CCL/SBCL/Allegro)

- Single-view: working end-to-end in PDF, PNG, JPEG, and SVG.
- Two-view: loads; same machinery as multi-view.
- Multi-view: working. Grid layout, per-view geometry, `:title`
  captions (rendered below each view via `general-note` annotation
  objects), and uniform scaling verified visually. Axis-aligned views
  share the smallest of their auto-computed scales by default
  (`:uniform-scale?`, default t; pictorial views fit independently).
  Additional inputs: `:title-character-size` (default 10),
  `:title-font` (default helvetica). All presets generate cleanly in
  PDF and PNG.

## Notes

- SVG output (:svg) produces a complete standalone <svg> document
  via the (svg base-drawing) lens in gwl-graphics/svg/source/lenses.lisp
  (no web-application dependencies; requires gwl-graphics to be
  loaded, which is standard in gendl images). Text renders via the
  (svg text-line) lens (implemented 2026-07-17; was previously a
  stub, which is why dimension labels and notes were missing from
  SVG output). Dimensions verified: leaders, arrowheads, witness
  lines, and labels render correctly and match PDF output.
- Raster output works by rendering PDF then shelling out to
  ghostscript. The `raster` format (geom-base/formats/source/raster.lisp)
  opens its output stream with `:element-type '(unsigned-byte 8)` --
  required for the byte-copy step. (Fixed 2026-07-17; previously
  raster output failed with a character-stream type error.)
