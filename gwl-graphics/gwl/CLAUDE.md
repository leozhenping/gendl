# GWL Graphics - Viewport Modularization Project

## Overview

This document summarizes the ongoing work to modularize Gendl's viewport functionality for easier reuse in custom web UIs. The goal is to extract the sophisticated viewport capabilities from Geysr into reusable components.

## Project Context

**Original Problem**: Geysr's viewport (in `/projects/gendl/apps/geysr/source/viewport.gdl`) is a complex, feature-rich component that handles:
- Multiple rendering formats (SVG, X3DOM, PNG, JPEG, A-Frame)
- Display list management via hash tables
- Interactive features (zoom, pan, selection)
- JavaScript integration for client-side behavior

**Goal**: Create modular viewport components that can be easily embedded in any custom web UI using modern naming conventions.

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
          ;; header content
          (str (the view-1 div))
          ;; footer content)))
  :objects 
  ((view-1 :type 'viewport-html-div
           :display-list-object-roots (the object-roots))))
```

## Current Implementation Status

### â Completed
- `viewport-html-div` class with basic structure
- Internal `web-drawing` object creation and configuration
- Proper HTML div generation with unique IDs
- Test page demonstrating usage pattern
- Integration with cl-lite build system

### ð§ Current State
- **Placeholder rendering**: `svg-content` returns "Graphics not implemented yet"
- **Ready for SVG implementation**: All plumbing in place for next development phase

### ð¯ Next Steps
1. Implement `svg-content` computed-slot to render actual SVG from `web-drawing`
2. Add CSS styling and JavaScript integration for interactivity
3. Gradually expose more customization options (view controls, formats, etc.)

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
- Start with minimal working implementation
- Use placeholder content ("Graphics not implemented yet")
- Build on solid foundation rather than attempting everything at once

## File Organization

```
/projects/gendl/gwl-graphics/gwl/
âââ source/
â   âââ viewport-html-div.lisp     # New modular viewport (â implemented)
â   âââ base-ajax-graphics-sheet.lisp  # Original graphics base class
â   âââ web-drawing.lisp           # Core rendering engine
â   âââ ...
âââ CLAUDE.md                      # This documentation file
```

## Testing

```lisp
;; Load the system
(cl-lite "/projects/gendl/gwl-graphics/" :create-asd-file? t)

;; Create test instance
(setq *test-page* (make-object 'gwl-user::test-viewport-page))

;; Check output
(the-object *test-page* body)
(the-object *test-page* main-sheet)

;; Test with geometry
(setq *box* (make-object 'box :width 10 :height 5 :length 15))
(setq *test-with-geom* (make-object 'gwl-user::test-viewport-page 
                                    :object-roots (list *box*)))
```

## MCP Integration Notes

This project leverages both Gendl and Emacs MCP services:

- **Gendl MCP** (`mcp__gendl__*`) for Lisp evaluation and system management
- **Emacs MCP** (`mcp__skewed-emacs__*`) for file editing and manipulation

**When starting a fresh session**, read the MCP documentation:
- `mcp__gendl__gendl__get_docs` with doc_id "claude-md" and "main-claude-md"
- `mcp__skewed-emacs__skewed-emacs__get_docs` with doc_id "claude-md" and "main-claude-md"

This provides comprehensive context for development workflow and available tools.

## Future Modularization Targets

1. **Display List Management**: Extract hash table operations from Geysr
2. **Multi-format Rendering**: Modular format selection (SVG, X3DOM, etc.)
3. **Interactive Controls**: Zoom, pan, view direction controls
4. **JavaScript Integration**: Client-side viewport behavior
5. **Theme/Styling System**: CSS customization capabilities

The current `viewport-html-div` provides the foundation for these future enhancements.
