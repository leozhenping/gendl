# GWL Graphics - Viewport Modularization Project

## Overview

This document summarizes the ongoing work to modularize Gendl's
viewport functionality for easier reuse in custom web UIs. The goal is
to extract the sophisticated viewport capabilities from Geysr into
reusable components.

## Project Context

**Original Problem**: Geysr's viewport (in `/projects/gendl/apps/geysr/source/viewport.gdl`) is a complex, feature-rich component that handles:
- Multiple rendering formats (SVG, X3DOM, PNG, JPEG, A-Frame)
- Display list management via hash tables
- Interactive features (zoom, pan, selection)
- JavaScript integration for client-side behavior

**Goal**: Create modular viewport components that can be easily
          embedded in any custom web UI using modern naming
          conventions.

## Architecture - New Web UI Components

### Base Components (Implemented)

1. **`base-html-page`** - Modern replacement for `base-ajax-sheet`
   - Located in `/projects/gendl/gwl/ajax/source/base-ajax-sheet.lisp` (line 498+)
   - Cleaner API with sensible defaults
   - Integrated CSS/JS library management

2. **`base-html-div`** - Modern replacement for `sheet-section`
   - Simple wrapper with `div` computed-slot

3. **`viewport-html-div`** - Modular viewport component
   - Located in `/projects/gendl/gwl-graphics/gwl/source/viewport-html-div.lisp`
   - Inherits from `base-html-div`
   - Accepts `display-list-objects`, `display-list-object-roots`, `width`, `height`
   - Creates internal `web-drawing` object for rendering

### Usage Pattern

```lisp
(define-object my-page (base-html-page)
  :input-slots ((object-roots nil))
  :computed-slots
  ((body (with-lhtml-string ()
          ;; page headings content, static content
          (str (the view-1 div))
          ;; page footer content, static content)))
  :objects 
  ((view-1 :type 'viewport-html-div
           :display-list-object-roots (the object-roots))))
```

## Current Implementation Status

### o Completed

- `viewport-html-div` class with basic structure
- Internal `web-drawing` object creation and configuration
- Proper HTML div generation with unique IDs
- Test page demonstrating usage pattern
- re-ran `(cl-lite "/projects/gendl/gwl-graphics/" :create-asd-file? t)` to update gwl-graphics/gwl-graphics.asd with any new source files. 

### o Current State -

**SVG and X3Dom renderings nominally complete**

**Resizing logic in place** for SVG and possibly other vector-based
  formats (cough pdf cough), this involves a possible server call to
  update drawings (the `base-drawing` object definition, found in
  `geom-base/drawing/source/base-view.lisp`), which need to know at
  least an aspect ratio to work with. The interactive resizing is
  ostensibly "working" for the test-view endpoint (discussed
  later).

**Began work on persistent user-imposed client-side viewport changes**

For SVG, we now send a "quiet" call to the server to set the pan/zoom
state when the user pans or zooms using the svgpanzoom controls. And
upon reinstantiation of the svg element (which can happen on a page
reload, resize, or other gdlAjax call), we re-apply the pan/zoom state
(hiding the svg element until said state is re-applied, so the user
doesn't see things jumping around). This SVG implementation of
"remembering client-side viewport view state" seems to be working
acceptably.


### Next Steps

1. An issue with the svg viewport renderer: the saved pan/zoom state
   gets re-applied when the page reloads or resizes, but not when its
   visibility changes to "visible" from "hidden." Something is
   apparently broken in whatever listeners are attached to the
   visibilityState.

2. The "Reset SVG View" button is currently not effective - it doesn't
   look like it's effectively restoring defaults on those svg-pan-x,
   svg-pan-y, and svg-zoom slots.

3. The built-in SVGPanZoom's "RESET" icon button is not effective -
   likely for the same reason, it's not causing slot defaults to be
   restored on the svg renderer's svg-pan-x, svg-pan-y, and svg-zoom.


Both these issues are likely addressed in
    /projects/gendl/gwl-graphics/gwl/source/renderers.lisp. 

## Development Patterns Learned

### 1. Build System Management
- **Never edit .asd files manually**
- Use `(cl-lite "/path/to/directory/" :create-asd-file? t)` to regenerate
- Control via .isc files: `depends-on.isc`, `file-ordering.isc`, `ignore-list.isc`, etc.

### 2. Package Usage for Testing
- Use `:gwl-user` package for test/scratch code
- Reference with double-colon: `'gwl-user::test-class`
- No need to export test symbols
- Can switch packages mid-file with `(in-package :different-package)`

### 3. Incremental Development
- Start with minimal incremental changes to current implementation to verify flow
- Build incrementally on solid foundation rather than attempting everything at once

## File Organization

```
/projects/gendl/gwl-graphics/gwl/
source/
viewport-html-div.lisp     # New modular viewport (implemented)
renderers.lisp  # format-specific code for the viewport-html-div (e.g. for svg, x3dom, ... )
viewport-javascript-support.lisp     # Parenscript sources (implemented)
base-ajax-graphics-sheet.lisp  # Original graphics base class
web-drawing.lisp           # Core rendering engine
...
CLAUDE.md                      # This documentation file
```

## Testing

```lisp
;; Load the system if we've accumulated changes in dev.lisp:
(when (probe-file "/projects/gendl/dev.lisp") (load "/projects/gendl/dev.lisp"))

;; Create test instance
(setq *test-page* (make-object 'gwl-user::test-viewport-page))

;; Check output
(the-object *test-page* body)
(theo *test-page* main-sheet) ;; theo is synonym for the-object

;; Test with geometry
(setq *box* (make-object 'box :width 10 :height 5 :length 15))
(setq *test-with-geom* (make-object 'gwl-user::test-viewport-page 
                                    :object-roots (list *box*)))
```

## MCP Integration Notes

This project leverages both Gendl and Emacs MCP services:

- **Gendl MCP** (`mcp__genworks-gdl-non-smp__*` or `mcp__gendl-ccl` or
    `mcp_gendl-sbcl` etc.) for Lisp evaluation and system management

- **Emacs MCP** (`mcp__skewed-emacs__*`) for file editing and manipulation

**When starting a fresh session**, read the MCP documentation:

- `mcp__gendl__gendl__get_docs` with doc_id "claude-md" and "main-claude-md"

- `mcp__skewed-emacs__skewed-emacs__get_docs` with doc_id "claude-md" and "main-claude-md"

The MCP docs for the genworks-gdl variants should (for now) be
substantially identical to those for the gendl- variants.

This provides comprehensive context for development workflow and available tools.

