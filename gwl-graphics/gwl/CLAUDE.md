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
          conventions (eventually retro-porting this new modular one
          into geysr itself).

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
- viewport-html-div.lisp contains a /test-view endpoint with a shared viewport switchable between x3dom and svg (note the trick with using a base-html-div for actual rendering, passing its dom-id into view-svg and view-x3dom which are used just as content generators here)
- Internal `web-drawing` object creation and configuration


### o Current State -

**SVG and X3Dom renderings nominally complete**

**Server-persistent user positioning/resizing logic in place** sends
"quiet" calls to the server to POST the pan/zoom or viewpoint state on
user changes.

The remembered view, per renderer (2026-09-09): svg posts pan/zoom
(`set-view-transform-quietly!`), x3dom posts the viewpoint from x3dom's
`viewpointChanged` event (`sync-x3dom-viewpoint-quietly!`), and X_ITE
posts the navigated pose read through the SAI after each canvas
gesture settles (`sync-x-ite-viewpoint-quietly!`; X_ITE raises no
viewpoint event, and the user offsets live on the internal node behind
`browser.activeViewpoint`, reached by `getValue()`).  A nil component
in any of the three posts FORGETS that component (the svg reset posts
nils).  The x3dom and X_ITE poses are stamped with the viewport's
`projection-key` at sync time and are ignored under any other
projection, so View > Top after a remembered pose shows Top.  Since
2026-11-30 the 3D eye lives on the viewport, not the renderer child
(whose `:type` follows `image-format`, so a switch made a new child and
forgot it): `viewport-html-div`'s `x3d-pose`, in the z-up model frame.
x3dom reads and posts it as it stands; X_ITE, whose document is y-up,
through `geom-base::z-up->y-up` and `z-up->y-up-orientation` and their
inverses.  So x3dom and X_ITE switch either way and keep the eye; what
the x3dom page does not capture (center of rotation, field of view) is
kept from X_ITE's.  The svg pane's pan and zoom are 2D and still the
svg child's own.

The reset, per renderer (2026-09-29): the pane's ↺ button restores
the container size and then calls the renderer's `reset-callback`,
which each renderer sets before it calls `observe-reset` (the mixin's
`observe-reset` passes the VALUE, so set it first).  svg's is
`reset-view` (forget the pan and zoom, quiet post of nils, refit);
x3dom's and X_ITE's post to their `reset-*-viewpoint!` function NOT
quietly, so the section re-renders on the projection's eye.  The svg
pane also owns its touch and wheel gestures (`customEventsHandler`
over pointer events, `preventMouseEventsDefault`, `touch-action:
none`); see "Viewport panes" in the repository CLAUDE.md.

**Menu placeholder proof of concept added** - Simple "Test Menu" div successfully implemented and appears in both SVG and X3DOM rendering modes

### Next Steps

#### Application to naca-nurbs UI
- Instantiate new viewport(s) as :objects or :hidden-objects in /projects/naca-nurbs/source/ui.lisp.


## Development Patterns Learned

### MCP Emacs File Editing Workflow
**Critical for Lisp file editing:** Always use proper MCP Emacs workflow to avoid syntax errors:

1. **Read MCP Documentation First:** `mcp__skewed-emacs__skewed-emacs__get_docs` with doc_id "claude-md"
2. **Use find-file correctly:** `(find-file "/path/to/file.lisp")` works perfectly via MCP
3. **Enable paredit-mode:** `(paredit-mode 1)` before any structural editing
4. **Verify buffer state:** Check `(buffer-size)` to ensure file loaded properly
5. **Test compilation:** Always verify Lisp syntax after editing

### Incremental Development
- Start with minimal incremental changes to current implementation to verify flow
- Build incrementally on solid foundation rather than attempting everything at once
- Test each small change before proceeding to next feature

## File Organization

```
/projects/gendl/gwl-graphics/gwl/
source/
viewport-html-div.lisp     # New modular viewport 
viewport-renderer-*.lisp  # format-specific code for the viewport-html-div (e.g. for svg, x3dom, ... )
viewport-javascript-support.lisp     # Parenscript sources 
base-ajax-graphics-sheet.lisp  # Original graphics base class
web-drawing.lisp           # Core rendering engine
...
CLAUDE.md                      # This documentation file
```

## Testing

```lisp
;; Load the system (assuming we've accumulated changes in dev.lisp using generate-dev-lisp defined at bottom of skewed-emacs:.emacs.d/init.el):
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

;; Test thru http call

Use the http_request tool of genworks-gdl-non-smp to request the
"/test-view" endpoint and inspect the returned HTML/JS.

;; Similar for naca-nurbs ui. 

```

## Fresh Session Startup Guide

**When starting a new Claude Code session for this project**, follow this workflow:

### 1. Read MCP Documentation
```python
# Get comprehensive Emacs MCP workflow documentation (essential for file editing)
mcp__skewed_emacs__skewed_emacs__get_docs(id="claude-md")

# Get Gendl MCP documentation (for Lisp evaluation and testing)
mcp__genworks_gdl_non_smp__genworks_gdl_non_smp__get_docs(id="claude-md")
```

### 2. Test Current Implementation
```python
# Test the /test-view endpoint to see current state
mcp__genworks_gdl_non_smp__genworks_gdl_non_smp__http_request(
    path="/test-view",
    method="GET"
)
```

### 3. File Editing Setup
When editing Lisp files, **always use this MCP Emacs pattern**:
```python
# 1. Open file
mcp__skewed_emacs__skewed_emacs__lisp_eval(
    code='(find-file "/projects/gendl/gwl-graphics/gwl/source/viewport-html-div.lisp")'
)

# 2. Enable paredit for safe structural editing
mcp__skewed_emacs__skewed_emacs__lisp_eval(code='(paredit-mode 1)')

# 3. Verify buffer loaded correctly
mcp__skewed_emacs__skewed_emacs__lisp_eval(code='(buffer-size)')  # Should be ~5800+ bytes

# 4. Make changes using paredit commands, then save
mcp__skewed_emacs__skewed_emacs__lisp_eval(code='(save-buffer)')
```

### 4. Testing Changes
```python
# Load changes into Gendl
mcp__genworks_gdl_non_smp__genworks_gdl_non_smp__lisp_eval(
    code='(when (probe-file "/projects/gendl/dev.lisp") (load "/projects/gendl/dev.lisp"))'
)

# Test viewport instance
mcp__genworks_gdl_non_smp__genworks_gdl_non_smp__lisp_eval(
    code='(setq *test-page* (make-object \'gwl-user::test-viewport-page))'
)

# Verify test endpoint works
mcp__genworks_gdl_non_smp__genworks_gdl_non_smp__http_request(
    path="/test-view",
    method="GET"
)
```

## Current Architecture Details

### Test Page Structure
The test page uses a clever architecture:
- `viewport-area` is a `base-html-div` that gets its content from either SVG or X3DOM viewports
- `view-svg` and `view-x3dom` are `viewport-html-div` instances used only for content generation
- Both viewports share the same `dom-id` from `viewport-area` for seamless switching
- The menu appears in both modes because it's part of each viewport's `inner-html`

### Current Menu Implementation
Location: `/projects/gendl/gwl-graphics/gwl/source/viewport-html-div.lisp` lines 75-77
```lisp
;; Simple test menu
(:div :class "absolute top-2 left-2 z-20 bg-white/90 backdrop-blur rounded shadow-sm p-2"
      "Test Menu")
```

This simple proof-of-concept successfully demonstrates:
- Menu appears in both SVG and X3DOM modes
- Proper positioning and styling
- Ready for expansion into dropdown functionality

## MCP Services Available

- **Gendl MCP**: `mcp__genworks_gdl_non_smp__*` for Lisp evaluation and HTTP testing
- **Emacs MCP**: `mcp__skewed_emacs__*` for file editing with paredit-mode support
- **Alternative Gendl services**: `mcp__gendl_ccl__*` or `mcp__gendl_sbcl__*` depending on environment

