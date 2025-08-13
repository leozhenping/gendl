# Standalone 2D Drawing Generation System for Gendl

This system provides a clean, programmatic API for generating 2D technical drawings from 3D Gendl objects **without requiring a full Geysr instance**.

## Files

- `standalone-drawing-system.lisp` - Complete source code with all functions and objects
- `README-drawing-system.md` - This documentation file

## Key Components

### 1. `flexible-drawing` Object
A configurable `base-drawing` subclass with:
- Flexible view dimensions and positioning  
- Multiple projection vector support
- Border box options
- Web compatibility for future SVG work

### 2. `generate-drawing` Function
Main API function with full format support:

```lisp
(generate-drawing :object-roots (list my-aircraft) 
                  :format :pdf
                  :projection-vector :trimetric
                  :output-file "/path/to/aircraft.pdf")
```

**Parameters:**
- `:objects` - Direct objects to draw
- `:object-roots` - Objects whose leaves will be drawn  
- `:format` - `:pdf`, `:png`, `:jpeg` (SVG has web dependencies)
- `:projection-vector` - `:top`, `:front`, `:trimetric`, etc. or custom vector
- `:page-width/:page-length` - Canvas size in points
- `:view-width/:view-length` - View dimensions (auto-computed if nil)
- `:border-box?` - Draw border around view
- `:background-color` - Background color

### 3. `generate-technical-drawing` Function  
Simplified interface using existing `sample-drawing` pattern:

```lisp
(generate-technical-drawing :object-roots (list my-box)
                            :format :pdf  
                            :projection-direction :front)
```

### 4. `generate-multi-view-drawing` Function
Creates multiple views on a single sheet with automatic layout:

```lisp
(generate-multi-view-drawing :object-roots (list my-aircraft)
                            :views-config :orthographic-3view
                            :format :pdf
                            :output-file "/path/to/multi-view.pdf")
```

**Parameters:**
- `:views-config` - Preset layout (`:orthographic-3view`, `:standard-4view`, `:isometric-plus-ortho`, `:six-view-standard`, `:comparison-views`) or custom list
- `:page-width/:page-length` - Canvas size (defaults to 792x612 landscape)
- `:view-spacing` - Space between views in points (default 20)
- `:margin` - Page margins (default 30)
- `:view-border?` - Draw borders around each view (default true)

**Preset Layouts:**
- `:orthographic-3view` - Front, Top, Right views (arranged in row)
- `:standard-4view` - Top, Front, Right, Left views (2x2 grid)
- `:isometric-plus-ortho` - Trimetric, Front, Top views  
- `:six-view-standard` - All 6 orthographic projections (2x3 grid)
- `:comparison-views` - Multiple trimetric variations

## Usage Examples

### Basic Single Object
```lisp
(let ((box (make-object 'box :width 10 :height 5 :length 8)))
  (generate-drawing :object-roots (list box)
                    :format :pdf
                    :projection-vector :trimetric
                    :output-file "/projects/tmp/my-box.pdf"))
```

### Multi-View Technical Drawing
```lisp
(let ((part (make-object 'cylinder :radius 3 :length 12)))
  (list
   (generate-drawing :object-roots (list part) :format :pdf 
                     :projection-vector :top :output-file "/tmp/part-top.pdf")
   (generate-drawing :object-roots (list part) :format :pdf
                     :projection-vector :front :output-file "/tmp/part-front.pdf")  
   (generate-drawing :object-roots (list part) :format :pdf
                     :projection-vector :trimetric :output-file "/tmp/part-iso.pdf")))
```

### Multi-View Drawings
```lisp
;; Standard 3-view orthographic
(let ((part (make-object 'cylinder :radius 3 :length 12)))
  (generate-multi-view-drawing :object-roots (list part)
                               :views-config :orthographic-3view
                               :format :pdf
                               :output-file "/tmp/part-3view.pdf"))

;; Standard 4-view technical drawing (2x2 grid)
(let ((part (make-object 'cylinder :radius 4 :length 12)))
  (generate-multi-view-drawing :object-roots (list part)
                               :views-config :standard-4view
                               :format :pdf
                               :output-file "/tmp/part-4view.pdf"))

;; Six-view technical drawing
(let ((assembly (make-object 'box :width 10 :height 5 :length 8)))
  (generate-multi-view-drawing :object-roots (list assembly)
                               :views-config :six-view-standard
                               :format :pdf
                               :view-border? t
                               :output-file "/tmp/assembly-6view.pdf"))

;; Custom view arrangement
(let ((my-sphere (make-object 'sphere :radius 5)))
  (generate-multi-view-drawing :object-roots (list my-sphere)
                               :views-config '((:projection-vector :front :title "Front")
                                               (:projection-vector :top :title "Top")
                                               (:projection-vector :trimetric :title "3D"))
                               :format :pdf
                               :output-file "/tmp/sphere-custom.pdf"))
```

### Custom View Parameters
```lisp
(generate-drawing :object-roots (list complex-assembly)
                  :format :pdf
                  :projection-vector (make-vector 1 -1 0.5) ; custom view direction
                  :page-width 1200 :page-length 800         ; large format
                  :border-box? t                            ; show view bounds  
                  :background-color :lightgray              ; custom background
                  :output-file "/projects/drawings/assembly-custom.pdf")
```

## Architecture

Built on Gendl's proven drawing system:
- **`base-drawing`** - Page/paper container with dimensions
- **`base-view`** - 3D→2D projection using `view-transform`
- **`view-object-cache`** - Per-object 2D coordinate computation  
- **Format/lens system** - Output generation via `(with-format (pdf file) (write-the cad-output))`

## Advantages over Geysr Extraction

✅ **Clean API** - Direct function calls, no web interface dependencies  
✅ **Lightweight** - No full Geysr instance required  
✅ **Scriptable** - Easy to integrate into automated workflows  
✅ **Multi-format** - PDF, PNG, JPEG support built-in  
✅ **Production Ready** - Uses Gendl's mature drawing engine  

## Current Status

- ✅ **PDF generation** - Publication quality, vector graphics
- ✅ **PNG/JPEG** - High-quality raster output via PDF→bitmap
- ✅ **All standard views** - Top, front, rear, left, right, trimetric, etc.
- ✅ **Custom projections** - Any 3D vector supported
- ✅ **Multi-view layouts** - Multiple views on single sheet with automatic positioning
- ✅ **Preset configurations** - Standard technical drawing layouts
- ⚠️ **SVG** - Has web dependencies, needs custom lens for standalone use

## Loading the System

```lisp
(load "/projects/tmp/standalone-drawing-system.lisp")
```

The functions and objects will be available in the `:gdl-user` package.

## Integration Notes

This system can be easily integrated into:
- Automated CAD workflows  
- Report generation systems
- Web applications (with additional web-drawing integration)
- Batch processing scripts
- Design optimization loops

The clean functional API makes it ideal for programmatic use while the underlying Gendl drawing engine ensures professional-quality output.