# Gendl Documentation

The former `tutorial/` and `training/` trees have been retired to
[`../attic/documentation/`](../attic/documentation/) -- they showed
their age and no longer reflect current Gendl style.  Current
documentation lives in three places:

## 1. Built-in reference: yayao (in every running Gendl)

Every Gendl image publishes the yayao documentation browser at
**`/yayao`** -- e.g. <http://localhost:9080/yayao> on a default
local installation.  It offers package and symbol navigation over
the live image, rendered docstrings, and live sample geometry in an
interactive 3D viewport for instantiable geometric objects.
Because it reads the running image, it always matches the exact
Gendl you are using, including your own loaded objects that carry
docstrings.

## 2. Online reference: genworks.com/reference

A static dump of the same reference material is published at
<https://genworks.com/reference/> -- browsable and indexable without
a running Gendl, and the version search engines are pointed at.
(It is regenerated from yayao via `yayao:render-static-site`.)

## 3. Tutorial-style training: gornschool.com

For learning Gendl from the ground up -- tutorial-style lessons and
worked examples in current Gendl style -- see
<https://gornschool.com>.  The distilled successor to the retired
tutorial and training materials, alongside the Concepts page at
<https://genworks.com>.

Also in this directory: `output-formats.md` (current notes on output
formats) and `historical/` (older material kept for reference).
