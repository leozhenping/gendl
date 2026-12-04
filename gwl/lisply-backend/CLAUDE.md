# Lisply Backend Access Guide

## About This Documentation

This documentation covers access to the Gendl lisply-backend service across different environments. The core Lisp workflows documented here work universally - whether you're using direct HTTP access, MCP-enabled environments, or other interfaces to the backend.

## Related Documentation
- **Main Gendl Guide**: See `../../CLAUDE.md` for complete Gendl development workflow
- **Emacs Lisply Backend**: See `skewed-emacs` repository: `dot-files/emacs.d/sideloaded/lisply-backend/CLAUDE.md` for Emacs HTTP API
- Both Gendl (port 9081) and Emacs (port 7080) lisply services can run simultaneously

**For MCP-capable environments** (like Claude Desktop): Consider using the **lisply-mcp** package, which provides structured tool integration through the Model Context Protocol.

**For non-MCP environments** (like Claude Code): Use the direct HTTP access methods documented here.

## Core Lisp Workflows

*These Lisp expressions work in any environment that can evaluate Lisp against the backend*

### Bootstrap Development Environment

```lisp
;; Load Quicklisp package manager
(load-quicklisp)

;; Add your project directories (adjust path as needed)
(pushnew "~/projects/demos/" ql:*local-project-directories* :test #'equalp)

;; Enable development features for web applications
(setq gwl:*developing?* t)
```

> **Warning:** development mode opens doors that run code a request
> names (the object browsers, `/make`, gdlAjax) to any web page open in
> the same browser, not only to you.  While it is on, gwl refuses
> cross-site requests and requests whose Host is a dotted name (other
> than `*.localhost`) not on `gwl:*developing-allowed-hosts*`, so reaching the engine by such a name
> needs that list.  Never turn it on in an engine other machines can
> reach.

### Load Demo Systems

```lisp
;; Load example systems

;; Modern demo (NURBS airfoil geometry):
(ql:quickload :naca-nurbs)

;; Legacy demos (still functional):
(ql:quickload :naca-nurbs)  # Modern NURBS airfoil demo  ; Classic cellular automaton
(ql:quickload :bus)         # Legacy school bus demo         ; 2002 school bus assembly
```

### Working with Gendl Applications

**Note:** Package names, system names, and initialization function names vary by application. Common patterns:

```lisp
;; Systems are typically loaded with:
(ql:quickload :your-system-name)

;; Initialization functions may follow patterns like:
;; (your-package:initialize!)  - if such a function exists
;; (your-package:start)
;; (your-package:setup)

;; Check the source code or documentation for your specific system
```

### Development Workflow with Update! Links

When `gwl:*developing?*` is enabled, Gendl web applications include **Update!** and **SetSelf** development links for rapid iterative development.

#### Setting Up Development Mode

```lisp
;; Enable development mode (adds Update!/SetSelf links to pages)
(setq gwl:*developing?* t)
```

> **Warning:** see the development-mode warning above: never for an
> engine other machines can reach; a dotted Host other than
> `*.localhost` needs `gwl:*developing-allowed-hosts*`.

#### Setting `gdl:self` for REPL Development

Before you can use `(the update!)` in the REPL, you need to set `gdl:self` to point to the current page instance. There are two approaches:

**Method 1: Simulate SetSelf! AJAX Call (Authentic)**

This approach uses the same server-side logic as clicking the SetSelf! link in the browser:

```lisp
;; The SetSelf! link POSTs to /gdlAjax with encoded args
;; You can simulate this programmatically:

(net.aserve.client:do-http-request 
    "http://localhost:9080/gdlAjax"
  :method :post
  :content-type "application/x-www-form-urlencoded"
  :content "args=<base64-encoded-args-from-page>&x=0&y=0")

;; gdl:self is now properly set via server-side SetSelf logic
```

Note: The `args` parameter contains a base64-encoded Lisp form that can be extracted from the SetSelf! link's `onclick` attribute in the rendered HTML.

**Method 2: Manual `setq` (Direct)**

For quicker iteration during development, you can directly set `gdl:self` from the instance hash table:

```lisp
;; Find your instance in the hash table
;; Keys vary by published host - common patterns include:
;; :|localhost//|, :|genworks.com//|, :/

;; List all available keys:
(maphash (lambda (k v) (print k)) gwl:*instance-hash-table*)

;; Set self to the instance (value is a list, take first element):
(setq gdl:self (first (gethash :|localhost//| gwl:*instance-hash-table*)))

;; Verify it worked:
(list :self-type (type-of gdl:self)
      :can-use-the? (not (null gdl:self)))
```

**Understanding `gwl:*instance-hash-table*`:**

This hash table tracks published GDL web application instances:
- **Shared instances** (published with `:shared?` t): Multiple host/path keys may point to the same instance
- **Session instances** (default): Each user session gets a unique instance
- **Keys**: Typically formatted as `:|hostname/path|` (e.g., `:|localhost//|` for root on localhost)

When using `gwl:publish-shared` with multiple `:host` specifications, you may see several keys pointing to the same instance. This is expected behavior, though the key generation could be cleaner (noted for future improvement).

#### Complete Development Cycle

```lisp
;; ONE-TIME SETUP (per session or when switching pages)
(setq gdl:self (first (gethash :|localhost//| gwl:*instance-hash-table*)))

;; ITERATIVE DEVELOPMENT LOOP:

;; 1. Edit source file in your editor or via MCP tools
;;    Example: /projects/apps/modern-site/source/assembly.lisp

;; 2. Compile and load the modified file
(load (compile-file "/projects/apps/modern-site/source/assembly.lisp"))

;; 3. Update the running instance (rebuilds the page from new definition)
(the update!)

;; 4. Verify changes by fetching page or viewing in browser
(net.aserve.client:do-http-request "http://localhost:9080")
;; Or just refresh your browser

;; 5. Repeat steps 1-4 as needed!
```

### Reloading `publish-shared` Sites

For ordinary compiled/loaded code changes, do not tear down the published site. Set `gdl:self` to the live page instance, then run:

```lisp
(the update!)
```

That is normally sufficient after loading the changed definitions, and it preserves the current published instance.

If you specifically need to re-run an application's initialization function that uses `gwl:publish-shared`, clear the shared instances first with the public helper:

```lisp
(gwl:clear-all-instances)
(load "/path/to/app/dev.lisp") ; or call the app's initialize! after loading it
```

Use `gwl:clear-all-instances` instead of operating on `gwl:*instance-hash-table*` directly. Direct hash-table manipulation can leave stale published objects or miss server-specific bookkeeping.

**Development Workflow Summary:**
1. **Enable development mode**: `(setq gwl:*developing?* t)` (only for an
   engine no other machine can reach; see the warning above)
2. **Set self once**: `(setq gdl:self (first (gethash :|localhost//| ...)))`
3. **Edit → Compile → Update → View** cycle:
   - Edit source files (`.lisp`, `.gendl`)
   - Compile and load: `(load (compile-file "..."))`
   - Update instance: `(the update!)`
   - Refresh browser to see changes
4. **Iterate rapidly** without restarting the server!

**Base Classes for Web Applications:**
- **Modern**: `gwl:base-html-page` - Current HTML5 base class
- **Legacy**: `gwl:base-ajax-sheet` - Older AJAX-enabled base class  
- **Custom**: Applications often define their own base classes (e.g., `base-site-sheet` in modern-site)

### Warm/Shared Multi-Host Instances (`warm-shared-instances!`)

Some applications (e.g. per-domain marketing/content sites serving several
virtual hosts from one shared instance per page-type) use
`gwl:warm-shared-instances!` + `gwl:virtual-host-instance` instead of, or
alongside, `publish-shared`. This uses a **different key shape** in
`gwl:*instance-hash-table*` than the `:|hostname/path|` keys shown above:
the key is a keyword derived from the **object type name**, e.g.
`:name-assembly`, not a host/path string. If
`(gethash :|localhost//| gwl:*instance-hash-table*)` comes back empty for
such an app, look for the type-name key instead — enumerate all keys with
`(maphash (lambda (k v) (print k)) gwl:*instance-hash-table*)` if unsure.
(Aserve host-scoped publishes take precedence over host-nil/default
publishes for the same path, which is how these apps route different
content per hostname from one shared Lisp image.)

Otherwise the same rules from above apply:
- `(the update!)` after `setq`-ing `gdl:self` (or the type-keyed instance)
  is still the surgical fix — it unbinds all cached computed-slot content
  in that instance's whole tree so it recomputes on next demand.
- `(gwl:clear-all-instances)` remains the correct brute-force reset (not
  manual `gwl:*instance-hash-table*` manipulation) if `update!` doesn't
  take, e.g. after a major tree-topology change. Follow with a fresh
  `(gwl:warm-shared-instances! :host-map ...)` call to repopulate.

**Finding an instance-id from a live page, without a REPL:** if the page
has `use-ajax? t`, its instance-id is embedded in `<head>` as
`var gdliid = '<instance-id>';` (see `gwl/ajax/source/base-ajax-sheet.lisp`,
classes `base-ajax-sheet` and `base-html-page`). Without ajax, it's still
present via the non-ajax form fallback: hidden `<input name="iid"
value="<instance-id>">` plus `action="/answer?iid=..."` on the page's
form (`with-form-string`, same file). Either way, printing a keyword with
`~a` drops the leading colon, so e.g. `:ABC123` appears in HTML/JS as bare
`ABC123` — re-add the colon before using it as a hash-table key.

### GWL Viewport Gotcha: `display-list-object-roots`

`viewport-html-div` renders anything passed via `:display-list-objects`
as LEAVES of the scene graph — pass assembly ROOTS via
`:display-list-object-roots` instead, or the rendered scene comes out
empty even though the objects exist.

### Tailwind CSS Fallback

`gwl:base-html-page` falls back to loading the Tailwind CDN
(`<script src="https://cdn.tailwindcss.com">`) whenever `use-tailwind?`
is true and `tailwind-css-ref` is nil — fine for quick dev, but a
production app should ship its own compiled `tailwind-css-ref`
stylesheet and set `use-tailwind? nil` once it does, to avoid a
CDN-vs-static-stylesheet race/FOUC in production.

### Multi-Backend Compatibility (CCL / SBCL / Enterprise Allegro)

When developing against more than one Gendl backend flavor at once
(open-source `gendl-ccl`/`gendl-sbcl` vs. commercial Enterprise Allegro
images) — verify changes on ALL of them, not just one:

- Modern Enterprise Allegro images run in modern (lowercase) package
  mode too — e.g. package `gdl-user`, not `GDL-USER`. Write
  case-portable code (`string-equal` on symbol-names) rather than
  assuming a case convention.
- **Enterprise images have package locks.** Defining a helper that
  collides with an existing symbol in a `gendl`-owned package **errors**
  on Enterprise but **silently redefines** it on open-source CCL/SBCL —
  a bug that only surfaces on Enterprise. Before defining helpers inside
  `gdl`-family packages, check `(find-symbol "NAME" :gendl)` first.

### Building Public Web UIs: `session-control-mixin`

Any object published as a public-facing web UI (via `publish-shared`,
`warm-shared-instances!`, or similar) **must** mix in
`gwl:session-control-mixin`, or every visitor mints and leaks a new
immortal server-side instance with no expiry.

The mixin only marks instances as expirable (default: 20 idle
minutes, `session-duration`); nothing collects them unless the reaper
thread is also running.  Call `(gwl:start-session-reaper :debug? nil)`
(exported since 2026-08-06; older images need `gwl::`) once at
service-init time — the
stack init files (`*-services-init.cl` in elsie-stack/balaram-stack)
do this; a bare image does NOT start it by itself.

### Authoring "Demos"-Style Projects

Convention used across `/projects/demos/` and similar sample/demo trees:
system-per-directory layout — `name.asd` (serial), `depends-on.sexp`,
`source/` containing `package.lisp` + `.gdl` files + `file-ordering.sexp`
— with AGPL license headers, and `gwl:define-package` for any web-facing
package. See "Building Public Web UIs" above for the
`session-control-mixin` requirement that applies to any of these with a
public web front-end. Static X3DOM snapshots (pre-rendered 3D scenes, no
live server needed): `x3dom-page:write-x3dom-page`, example usage in
`/projects/demos/x3dom-page/`.

## Environment-Specific Usage

### MCP Environment (Claude Desktop, etc.)

**Advantages in MCP environments:**
- Execute Lisp expressions directly through the `lisp_eval` tool
- No need to construct JSON payloads or handle escaping
- Access to additional tools like `http_request` for testing endpoints
- The `render_png` tool renders GDL geometry to an inline wireframe PNG
  (single projections or multi-view layouts) so vision-capable agents can
  see what they are modeling -- see "Geometry & Image Output Channels" in
  the main Gendl CLAUDE.md (doc id `claude-gendl-md`) for the full picture
  of native emitters (PDF/PNG/JPEG/SVG/DXF files) vs. chromium page snapshots
- The `describe_object` tool answers what an object type takes: its
  required and optional inputs with their documentation strings, its
  documented computed slots, children and functions, and one sentence
  for what it inherits from `brep` or `base-object`
  (`source/describe-tool.lisp`; `gendl-lisply:describe-object-type`
  from Lisp).  Both are extra tools registered with
  `register-lisply-tool` and advertised on `/lisply/tools/list`; the
  wrapper forwards calls to `/lisply/tools/call`
- `gendl_messages` lists every message a type answers (or a
  define-object form not yet compiled, or the end of a reference
  chain) with category, defining class and documentation;
  `gendl_check` marks the first message of each `(the ...)` and
  `(the-child ...)` in source that the object does not answer -- Glime's
  checker without SLIME (`source/glime-tools.lisp`, doc id `glime-md`)
- Structured error handling and debugging support

**Usage:**
Simply use the `lisp_eval` tool with any of the Lisp expressions shown above. For example:
- Tool: `lisp_eval`
- Code: `(load-quicklisp)`

**Testing web applications:**
Use the `http_request` tool to test endpoints:
- Tool: `http_request` 
- Path: `/your-app-endpoint`
- Method: `GET`

### Direct HTTP Access (Claude Code, curl, etc.)

There is sometimes a Common Lisp service running on localhost that
handles eval requests. If that is not running, it can be started
with gendl/docker/run (in gendl repository) or skewed-emacs/dot-files/emacs.d/etc/gendl/docker/run in the skewed-emacs repository.  You can check for it running with `docker ps` 


#### Testing the Service

```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(+ 1 2 3)"}'
```

Expected response format:
```json
{"success":true,"result":"6","stdout":""}
```

**Note:** Do not include the `Content-Type: application/json` header - the service works without it and including it may cause issues with some tools.

**Important for Claude Code:** When using the Bash tool to call the service, the JSON response will be treated as an "error" by default. To properly capture the response, use output redirection:

```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(+ 1 2 3)"}' 2>&1 | cat
```

#### Bootstrap Workflow via HTTP

1. **Load Quicklisp:**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(load-quicklisp)"}' 2>&1 | cat
   ```

2. **Add local project directory:**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(pushnew \"~/projects/demos/\" ql:*local-project-directories* :test #'\''equalp)"}' 2>&1 | cat
   ```

3. **Load demo systems:**
   ```bash
   # Modern demo
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :naca-nurbs)"}' 2>&1 | cat
   
   # Legacy demos (optional)
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :bus)"}' 2>&1 | cat
   ```

   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :naca-nurbs)  # Modern NURBS airfoil demo"}' 2>&1 | cat
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :bus)         # Legacy school bus demo"}' 2>&1 | cat
   ```

4. **Enable development mode:**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(setq gwl:*developing?* t)"}' 2>&1 | cat
   ```

   > **Warning:** see the development-mode warning above: never for an
   > engine other machines can reach; a dotted Host other than
   > `*.localhost` needs `gwl:*developing-allowed-hosts*`.

#### Testing Web Applications via HTTP

Use curl to test any page served by your Gendl application:
```bash
curl -s http://localhost:9081/your-app-endpoint | head -20
```

**Development Notes:**
- When testing static assets with `curl -I` (HEAD requests), responses may appear as errors even when assets are serving correctly
- Use `curl -s` for content requests to properly test page functionality
- Static assets may include: CSS, JavaScript, images, and other web resources
- The specific endpoints and structure depend on your particular Gendl application

## Universal Development Patterns

### Package and System Management

Evaluate in another package by passing it as the `package` argument
of the `lisp_eval` (or `render_png`) call -- `{"code": ..., "package":
"my-work"}` over HTTP -- never with an `(in-package ...)` form in the
code: the endpoint evaluates only the first form it reads, so an
`in-package` ahead of the real expression swallows the call.  Names
follow the image's case (upper on CCL/SBCL, lower on Enterprise
Allegro); see "Building models through the lisply tools" in the main
Gendl guide.

```lisp
;; Check current package
(package-name *package*)

;; List loaded systems
(asdf:already-loaded-systems)

;; Check if a system is available
(asdf:find-system :your-system-name nil)
```


### Non-ASCII in lisp_eval code and POSTed bodies (UTF-8)

Since 2026-10-06 the lisply doors (`/lisply/lisp-eval`, `/lisply/tools/call`)
and gwl's datastar action door read the request body through
`gwl:request-body-text`, which decodes it as UTF-8, so a string literal
typed into `lisp_eval` arrives as the characters you typed: `(length
"kṛṣṇa")` is 5 and `(find-package "KṚṢṆA")` finds the package.

**On an image built before that**, and on any other AllegroServe door
that calls `get-request-body` with no `:external-format`, the body
arrives one character per UTF-8 byte: `"kṛṣṇa"` is 11 characters of
mojibake, `(find-package "KṚṢṆA")` is nil though the package exists, and
a keyword typed with non-ASCII never matches one read from a source
file.  Tell the images apart with `(length "é")`: 1 means decoded, 2
means not.  The workaround there is to find the thing by an ASCII-only
discriminator, then bind it:

```lisp
(let ((pkg (find-if (lambda (p) (and (= 5 (length (package-name p)))
                                     (char= (char (package-name p) 0) #\K)))
                    (list-all-packages))))
  (find-symbol "ASSEMBLY" pkg))
```

Compiled and loaded source files were never affected; the file reader
decodes UTF-8.  Doors of your own: read bodies with
`gwl:request-body-text`, never bare `get-request-body`.

### Common Gendl Operations

```lisp
;; Create a basic object
(make-object 'box :width 10 :height 5 :length 3)

;; Create an object instance for interactive development
(make-self 'your-package:assembly)

;; Access object properties
(the width)  ; when object is current context
(the-object object-name width)  ; for specific object

;; Development and debugging
(describe-object *my-object*)
(apropos "some-symbol")
```

### Working with Source Files and Compilation

```lisp
;; Compile and load a modified source file
(load (compile-file "~/projects/gendl/demos/your-demo/source/assembly.lisp"))

;; After modifying source, create new instance to see changes
(make-self 'your-package:assembly)
```

### 3D Output Generation

```lisp
;; Generate X3D output for web visualization
(with-format (x3d *standard-output*) (write-the cad-output-tree))

;; Generate other formats (if available)
(with-format (vrml *standard-output*) (write-the cad-output-tree))
```

### Gendl Object Definition Patterns

For iteration lean to the `do` and map families wherever they do the
job perfectly well; where they do not fit, `loop` or iterate.  The main
guide's section "Iteration: lean to the `do` and map families"
(`get_docs` id `claude-gendl-md`, `/src/gendl/CLAUDE.md`) names the
plain form for each use, and the rule that whichever form is chosen
keeps time and space of the same order.

A plain object is `(define-object name () ...)`.  Never name
`vanilla-mixin` in a mixin list: `define-object` adds it to every
object by itself.

```lisp
;; Basic object with individual instances
(define-object assembly (base-object)
  :objects
  ((my-box :type 'box
           :width 10
           :height 5
           :center (translate (the center) :right 5))
   
   ;; Object with computed parameters
   (my-sphere :type 'sphere
              :radius 3
              :display-controls (list :color :red)
              :center (translate (the center) :left 10))))

;; Using sequences for multiple objects
(define-object crowded-scene (base-object)
  :objects
  ((fence-posts :type 'cone
                :sequence (:size 8)
                :radius-1 0.5
                :length 2
                :center (translate (the center) 
                                   :right (* (the-child index) 3)
                                   :up (half (the-child length))))
   
   ;; Circular pattern with trigonometry
   (rock-circle :type 'sphere
                :sequence (:size 6)
                :radius (nth (the-child index) '(0.8 1.2 0.6 1.0 0.9 0.7))
                :display-controls (list :color (nth (the-child index)
                                                    '(:grey :brown :tan)))
                :center (translate (the center)
                                   :right (* (cos (* (the-child index) 
                                                     (/ (* 2 pi) 6))) 5)
                                   :rear (* (sin (* (the-child index) 
                                                    (/ (* 2 pi) 6))) 5)))))
```

### Refactoring `define-object` Forms

When extracting duplicated slots into a parent mixin, swapping a parent
class, or adding a new input to many child object specs, use the elisp
helper module `lisply-edit-helpers` available through the skewed-emacs
MCP. Each helper runs `check-parens` on entry and exit, so an
unbalanced file is detected before any damage is done.

```python
mcp__skewed_emacs__skewed_emacs__lisp_eval(
    code='''(progn
               (require 'lisply-edit-helpers)
               (let ((buf (find-file-noselect "/projects/apps/foo/source/cows.lisp")))
                 (lisply-replace-parent-class buf "cows" "base-site-page")
                 (lisply-kill-named-slot buf "body-class")
                 (lisply-kill-named-slot buf "additional-header-content")
                 (with-current-buffer buf (save-buffer))))'''
)
```

Adding a new keyword (e.g. `:landing-page self`, see below) to many
child object specs at once:

```python
mcp__skewed_emacs__skewed_emacs__lisp_eval(
    code='''(progn
               (require 'lisply-edit-helpers)
               (let ((buf (find-file-noselect "/projects/apps/foo/source/assembly.lisp")))
                 (dolist (child '("resources" "cows" "pronunciation"))
                   (lisply-add-keyword-to-object-spec buf child ":landing-page" "self"))
                 (with-current-buffer buf (save-buffer))))'''
)
```

#### Pseudo-Input Style-Warnings

When you add a new input-slot to a parent mixin in one file and pass
that input to child object specs in another file, GDL issues a
compile-time style-warning shaped like:

```
The following is not recognized as any category of defined input-slot
for the object type 'COWS'. This will be assumed to be a pseudo-input.

  :LANDING-PAGE

You can suppress this warning by including this name in the
:pseudo-inputs special input keyword for the child object, i.e:

  ...
  :pseudo-inputs (LANDING-PAGE)
  ...
```

**This warning is benign during incremental development.** It appears
because, at the moment the parent file is being compiled, the child
object types have not yet been defined (later in the load order), so
GDL cannot verify that the new keyword is a real input-slot on those
children. The warning clears itself in two situations:

1. After the next full recompile: the child object types have by then
   been defined and they inherit the new slot from the parent mixin.
2. If the child object types are compiled and loaded BEFORE the parent
   that passes the new input — during incremental development, compile
   the child file first, then the parent.

`:pseudo-inputs (LANDING-PAGE)` on the child object spec is only
necessary when the child genuinely does NOT have the input as a
defined slot. If the children inherit the slot from a common mixin,
the warning is informational only.

#### Prefer `(the landing-page ...)` over `(the root ...)` and `(the parent ...)`

Walking the object tree at runtime via `(the root ...)` or
`(the parent ...)` is considered bad form: it couples the child object
to its position in the tree, and references break if the same child is
ever reused under a different parent.

The idiomatic pattern is:

1. The landing-page (or other context-providing) object passes itself
   explicitly to each child:

   ```lisp
   :objects ((resources :type 'resources :landing-page self)
             (cows      :type 'cows      :landing-page self)
             ...)
   ```

2. The shared mixin defines a `landing-page` input-slot with a sensible
   fallback for cases where no value is passed:

   ```lisp
   :input-slots ((landing-page (or (the parent) self)))
   ```

3. All cross-references inside child bodies use `(the landing-page ...)`:

   ```lisp
   (:a :href (the landing-page faq url) :class "..." "Honest Questions")
   ```

The fallback `(or (the parent) self)` covers two edge cases:
instantiation of the mixin as a root (e.g. the landing page itself,
where `self` IS the landing page), and stray instantiations where
someone forgot to pass `:landing-page`. In normal operation the
fallback never fires — the slot value is always supplied explicitly
by the landing-page when it constructs its children.

### Error Handling and Debugging

```lisp
;; Check for errors in a safe way
(ignore-errors (your-potentially-failing-operation))

;; Get stack trace (implementation specific)
#+sbcl (sb-debug:print-backtrace)
#+ccl (ccl:print-call-history)

;; Return to top level from debugger
:abort  ; or :a in most implementations
```

## Note on Initialization Functions

**Important:** Not all Gendl systems have initialization functions, and those that do may not follow a standard naming convention. Common patterns include:

- `(package-name:initialize!)`
- `(package-name:start)`
- `(package-name:setup)`
- Or custom function names specific to the application

Check the source code or documentation of your specific system to determine the correct initialization approach. Many systems work immediately after loading with `ql:quickload` without requiring additional initialization.

## Service Information

The Gendl lisply backend runs with these default endpoints:
- **Lisp Evaluation**: `http://localhost:9081/lisply/lisp-eval` (POST with JSON `{"code": "lisp-expression"}`)
- **Ping**: `http://localhost:9081/lisply/ping-lisp` (GET)
- **Main HTTP**: `http://localhost:9081/` (for published web applications)

**Quick Test:**
```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(+ 1 2 3)"}' 2>&1 | cat
```

For detailed HTTP usage examples, see the "Bootstrap Workflow via HTTP" section above.

For MCP environments, these endpoints are accessed automatically through the MCP tools.
