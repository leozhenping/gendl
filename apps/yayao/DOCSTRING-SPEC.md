# Gendl/GDL Docstring Specification

Status: adopted 2026-08-04 (yayao step 2).  Canonicalization pass of
the same date converted 247 corpus strings across 63 files in `base/`,
`gwl/`, `gwl-graphics/`, `geom-base/`, `surf/` to this form (tooling:
`tmp/canonicalize-docstrings.lisp`, gated on render-equivalence with
before/after read verification).

## The leading type sentence

Every message, function, and object-description docstring begins with a
**type sentence**: the first sentence, terminated by the first period,
names the type of the value (or `Void.` for pure side-effect
procedures).  This convention is load-bearing across ~450 docstrings
and is retained deliberately (it roughly parallels the elisp docstring
standard's first-line rule).

- The type phrase is capitalized prose, not Lisp syntax: `Number.`,
  `String.`, `Boolean.`, `List of 3D Points.`, `3D Vector.`, `Void.`
- Digits are permitted anywhere in the phrase (`3D Point.`); parsers
  must not assume the phrase starts with a letter.
- A docstring whose first line contains no period, or whose first word
  is ALL-CAPS longer than 3 characters, has **no** type sentence; the
  whole text is description (pinned by parser fixtures).
- The remainder of the docstring after the type sentence is the
  **description**, in markdown.

## Markdown body rules

- The body is markdown as rendered by `yayao:render-markdown` (3bmd
  with code-blocks, tables, and definition-lists extensions; colorize
  for `lisp`-tagged fences).
- Code references -- message names, slot names, Lisp symbols, and
  especially earmuffed special variables like `*color-table*` -- are
  backticked inline code.  (Bare earmuffed names are markdown emphasis
  and silently lose their asterisks.)
- Code examples are fenced blocks, tagged `lisp` when they are Lisp:

      ```lisp
      (the box volume)
      ```

- Bulleted lists use `-` markers; definition lists use the 3bmd
  definition-list extension:

      term
      : definition of term

- **No raw HTML in new docstrings.**  Legacy HTML still renders via
  3bmd passthrough, but the corpus is canonical markdown as of the
  2026-08-04 pass; do not add new `<tt>`, `<pre>`, `<ul>`, `<dl>`.
- **No TeX residue**: quote with straight ASCII quotes, never
  ``TeX-style`` pairs (they collide with markdown inline-code syntax).
- Beware the accidental-code-block hazard: a blank line followed by a
  4-space-indented line becomes a code block when rendered.  Do not
  indent prose continuation lines 4+ spaces after a blank line.
- Inline code spans are single-line; multi-line code belongs in fences.

## Section headers

- **Legacy (recognized, being migrated away from):** a line starting
  with a keyword (`:arguments`, `:&optional`, `:&key`, `:&rest`,
  `:examples`) or an ALL-CAPS word opens a section.  The
  `:arguments`-family section values are read back as Lisp data when
  they validate (see `yadd::%valid-key-arg-plist?`); malformed values
  fall back to the raw string.
- Section detection is suppressed inside `<pre>` blocks **and inside
  markdown code fences** (parser patched 2026-08-04; canonicalized
  `:examples` blocks contain column-0 keyword lines like `:objects`).
- **Canonical (planned, renderer support pending):** markdown `##`
  headers -- `## Arguments`, `## Keyword Arguments`, `## Examples` --
  with argument names backticked and defaults stated in prose or
  definition lists, parsed as markdown and **never** re-read as Lisp.
  This kills the embedded-quote misparse bug class structurally.
  Migration of DSL sections to this form should not begin until the
  yayao section parser understands both forms.

## Regression guards

- `regression/yayao/source/yayao-regression.lisp` -- data layer (16).
- `regression/yayao/source/yadd-parser-regression.lisp` -- docstring
  parser fixtures (14), including the five seed fixtures, the
  validator's garble rejection, fence/section interaction, and the
  accidental-code-block hazard.
