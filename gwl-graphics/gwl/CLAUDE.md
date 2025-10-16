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
- viewport-html-div.lisp contains a /test-view endpoint with a shared viewport switchable between x3dom and svg (note the trick with using a base-html-div for actual rendering, passing its dom-id into view-svg and view-x3dom which are used just as content generators here)
- Internal `web-drawing` object creation and configuration


### o Current State -

**SVG and X3Dom renderings nominally complete**

**Server-persistent user positioning/resizing logic in place** sends
"quiet" calls to the server to POST the pan/zoom or viewpoint state on
user changes.

**Menu placeholder proof of concept added** - Simple "Test Menu" div successfully implemented and appears in both SVG and X3DOM rendering modes

### Next Steps - Menu System Development

**Immediate Priority**: Transform the current simple "Test Menu" into a functional MacOS-style dropdown menu system

#### 1. Dropdown Menu Structure
- Replace current simple div with proper dropdown HTML structure
- Add CSS for hover-triggered visibility (using group-hover in Tailwind)
- Reference `/projects/gendl/apps/geysr/source/menu.gdl` and `menu-node.gdl` for MacOS-style architecture

#### 2. View Menu Implementation
**Graphics Format Section:**
- Replace explicit `menu-form-control` in test page with menu-driven format switching
- Options: "Wireframe (SVG)" and "Shaded (X3DOM)"
- Show current selection with checkmark (✓)
- Implement server callbacks to update `(the image-format)` slot

**Perspective Section:**
- Add perspective/viewpoint options: Trimetric, Top, Front, Left, Right, Bottom
- Connect to `(the projection-key)` and `(the projection-vector)` slots
- Reference `*standard-views*` hash table for projection vectors

#### 3. Server Integration
- Implement gdl-ajax-call handlers for menu selections
- Update viewport state server-side (image-format, projection-key)
- Ensure smooth transitions between formats and viewpoints
- Maintain pan/zoom state during format/perspective changes

#### 4. Menu Modularity
- Extract menu logic into reusable computed-slots or functions
- Allow easy addition of new menu items and sections
- Consider menu configuration via input-slots for customization

#### 5. Advanced Features (Future)
- File menu (Export, Save View, etc.)
- Tools menu (Measurements, Annotations)
- Help menu (Shortcuts, About)
- Context-sensitive menu items based on viewport state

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

