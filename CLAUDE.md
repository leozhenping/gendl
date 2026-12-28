# GDL/Gendl Development Guidelines for Claude

## Building models through the lisply tools (start here)

For an agent building geometry through `lisp_eval` and `render_png`.
Every rule below cost earlier agents turns.

### A REPL, one expression at a time

- `lisp_eval` is a REPL.  Send ONE expression per call.  The tool reads
  and evaluates the first form in `code` and ignores the rest without
  saying so: a `define-object` sent after another form in the same call
  is simply not defined.  To evaluate several forms, wrap them in an
  explicit `progn`, or put them in a file (or an editor buffer) and
  load or compile that with one expression.
- Never start with `(in-package ...)`.  Nobody at a REPL types
  `in-package` before each expression; the prompt already says where
  they are.  Your calls evaluate in `gdl-user` (printed `GDL-USER` on
  CCL and SBCL) unless you say otherwise.
- To work in another package, pass it as the tool call's own
  `package` argument -- a top-level parameter of both `lisp_eval` and
  `render_png`, beside `code` or `expression` -- not inside the code.
  Make a package of your own with `(gdl:define-package :my-work)`, alone
  in one call, then pass `package` on every call after that.
- Package names follow the image's case.  Open-source CCL/SBCL images
  are upper case (`"MY-WORK"`); Enterprise Allegro images run in modern
  mode and are lower case (`"my-work"`).  Pass the name exactly as
  `(package-name (find-package :my-work))` prints it.  A wrong-case name
  gives baffling errors such as "undefined function LIST".
- The image is shared and live.  A `define-object` redefines that class
  for everyone using it, so define in a package of your own.

### The coordinate system: the cardboard cube

Picture every geometric object as a small cardboard cube held in your
right hand.  (The original ICAD training brought a folded cube to class
for exactly this.)

| Dimension | Axis | Positive face | Opposite face |
|---|---|---|---|
| `width`  | X | `:right` | `:left` |
| `length` | Y | `:rear` (or `:back`) | `:front` |
| `height` | Z | `:top` (or `:up`) | `:bottom` (or `:down`) |

- Right-hand rule: X cross Y is Z.  Point your index finger to
  `:right`, your middle finger to `:rear`, and your thumb is `:top`.
- `center` is the middle of the cube; `orientation` turns the cube.
  Both trickle down, so a child placed relative to `(the center)` moves
  and turns with its parent.  `length`, `width` and `height` trickle
  down too; they need not be given, but they may be passed as inputs.
- `(translate (the center) :right 10 :up 5)` moves along the object's
  own faces.  It works only inside a `define-object` (it needs `self`).
  Outside one, build points with `make-point` and move them with
  `translate-along-vector`.  `(the (face-normal-vector :top))` is the
  global direction of a face.
- `box`: `:width`, `:length`, `:height` along its own X, Y, Z.
- `cylinder` and `cone`: the axis runs from the front face to the rear
  face, along the object's length.  Place one with `:center`,
  `:length`, `:radius`, and turn the axis with
  `:orientation (alignment :rear <axis-vector>)`.  `:start` and `:end`
  are not placement inputs.

### Sequences, slots, children

- Repeated parts: `:sequence (:size n)` with `(the-child index)` in the
  child's inputs.  One dimension only; for a grid use one sequence of
  rows times columns and derive row and column with `floor` and `mod`.
  Never write out `step-0` ... `step-11` by hand.
- Members of different types: give `:type (:sequence LIST)`, where
  LIST is an expression with one type per member, beside the usual
  `:sequence (:size n)`.  A plain `:type` expression is evaluated once
  for the whole sequence, with `(the-child index)` nil, so an `ecase`
  on the index there quietly makes every member the first type.

  ```lisp
  (parts :type (:sequence (mapcar #'part-type (the part-specs)))
         :sequence (:size (length (the part-specs)))
         :spec (nth (the-child index) (the part-specs)))
  ```
- A plain object is `(define-object name () ...)`; one with geometry
  mixes in `base-object` or a type built on it.  Never name
  `vanilla-mixin` in a mixin list: `define-object` gives it to every
  object by itself.  `describe_object` leaves it out of the mixins it
  lists (since 2026-11-23); where an object's own `mixins` message
  answers `vanilla-mixin` for a plain type, that is what was added for
  you, not something to write.
- Slot specs are `(name default)` or `("doc string" name default)`.
  There are no `:type` or `:documentation` keywords inside a slot spec.
- Put parts under `:objects` (helpers under `:hidden-objects`), not
  `make-object` inside a computed slot, so they are part of the tree
  and appear in the leaves that `render_png` draws.

### Iteration: lean to the `do` and map families

- For anything the `do` and map families do perfectly well, write
  those: anyone reviewing the code reads them at a glance.  Where they
  do not fit, write `loop` or iterate (`iter:iter`, which every Gendl
  image carries), whichever says it better.  A `loop` keeps to the
  familiar patterns if possible: one or two stepping clauses and one
  clause that acts, collects, appends, finds or tests, not the rarer
  corners of its grammar.  This is a lean for new code (the user,
  2026-11-23), not a ban: a `loop` already written is left alone, and
  nothing is rewritten for the sake of it.  A site may also be written
  both ways, side by side, in one `glisp:iterating` form (optional;
  `glisp:both-iteration-styles` is its test, and
  `glisp:*iteration-arms*` and `glisp:*iteration-style*` say which arm
  is compiled and which runs); a site written one way is written
  plainly.
- Whichever form is chosen, keep its cost what the plainest loop's
  would be, time and space of the same order.  An early exit stays an
  early exit; a count is a `dotimes`, not a map over a list made for
  the purpose in a hot path; never walk a whole list to find one
  element.
- What the `do` and map families do well:

  | wanted | write |
  |---|---|
  | each element, for its effect | `dolist` |
  | a count or an index | `dotimes` |
  | a numeric range with its own step | `(do ((x start (+ x step))) ((> x end)) ...)` |
  | a new list, one value an element | `mapcar`; two lists stepped together: `(mapcar #'f xs ys)` |
  | a new list by index | `(mapcar #'(lambda (n) ...) (list-of-numbers 0 (1- count)))`, whose list costs what the result does |
  | keeping some elements | `remove-if`, `remove-if-not`; changing and keeping in one pass: `mapcan` with `(when test (list value))` |
  | a running value | `reduce` (`#'+`, `#'max`, a lambda); neighbors: `(mapcar #'f (butlast xs) (rest xs))`; anything else: `do` with one variable for each value carried |
  | the first match, or a test over a list | `find`, `find-if`, `position`, `member`, `assoc`, `some`, `every`, which stop at the match; or `do` with `(return value)` |
  | collecting where none of these fits | `do`, its accumulator reversed once at the end; or `loop` / `iter:iter` with `collect` |

- `nreverse` is destructive: it rearranges the list's own cells, and
  any other holder of that list is left with a wrecked one.  Use it
  only on a list the code has just built, as the accumulator above is;
  on a list that came from elsewhere (a slot's value, an argument, a
  quoted constant) use `reverse`.
- Over the members of a sequence use Gendl's own forms, which make no
  list of indices: `(list-elements (the parts) (the-element volume))`
  (a third argument filters), `sum-elements`, `max-of-elements`,
  `min-of-elements`, `append-elements`; `(mapsend objects :message)`
  for one message of each object in a list; `maptree` over a tree of
  objects; `plist-keys` and `plist-values` for a plist.
- Repeated parts are a `:sequence`, never a list of objects made by
  iteration (above).

### Inputs a person can change

- The object browser (sluice) puts a control on every input-slot of
  the ROOT object, and on every `:settable` slot of any object.  A
  change there sets the slot in the running model (`set-slot!`) and
  the picture follows; nothing is compiled and no agent is asked.  So
  a model's parameters belong in the root's `:input-slots`, each with
  a default, and everything else is computed from them.
- The control follows the default's type: a number field for a number,
  a checkbox for `t` (and for `nil` in a slot named as a question,
  `roof?`), a text field for a string, and a field read by the Lisp
  reader for a keyword, a list or a point.
- Say more with a computed-slot named `input-controls`, a plist from
  slot name to a plist of hints: `:choices` (a list of values: a menu),
  `:min` `:max` `:step` (bounds for a number; `:min` with `:max` adds a
  slider), `:label`, and `:kind` (`:integer`, `:number`, `:boolean`,
  `:string`, `:keyword`, `:lisp`):

  ```lisp
  :input-slots ((span 10) (posts 4) (finish :oak) (roof? t))
  :computed-slots
  ((input-controls (list :span (list :min 2 :max 40 :step 0.5)
                         :posts (list :kind :integer :min 2 :max 12)
                         :finish (list :choices (list :oak :maple :pine)))))
  ```

- Declare only bounds the model holds at: try both ends before you
  offer them.

### Solids and booleans

- Any Gendl, with no geometry kernel library: wireframe and surface
  primitives -- `box`, `cylinder`, `cone`, `sphere`, `torus`, and
  `global-polygon-projection` to extrude an outline (`:vertex-list`,
  `:projection-vector`, `:projection-depth`).  A hole is cut with the
  mesh booleans (2026-11-30): `subtracted-mesh`, `united-mesh` and
  `intersected-mesh`, each taking `:mesh` (an object) and `:other-mesh`
  (an object or a list), any of the primitives above or another
  boolean's result.  The answer is a closed mesh of facets, not exact
  faces: `(the plate volume)` of a drilled plate is the facets' volume,
  a little off the true one.  Keep the tool objects as hidden children
  and show only the result.  See "Mesh booleans" below.
- With the SMLib kernel (the Gendl images since 2026-11-30, and
  Genworks GDL): exact solids -- `box-solid`, `cylinder-solid`,
  `cone-solid`, `torus-solid`, `extruded-solid` (`:profile` curve,
  `:axis-vector`, `:distance`), and the booleans `subtracted-solid`,
  `united-solid`, `intersected-solid`, `separated-solid` (`:brep`, and
  `:other-brep` taking one brep or a list).  Keep the tool solids as
  hidden children and show only the result.  `(type-of
  surf:*geometry-kernel*)` says which kernel a process has:
  `smlib::geometry-kernel` when the kernel's library was found at
  startup.  See "Exact solids" below.

### Checking your work

- Unsure what a type takes?  `describe_object` (an MCP tool of every
  Gendl room since 2026-09-28; over HTTP, POST `/lisply/tools/call`
  with `{"name": "describe_object", "arguments": {"type": "..."}}`)
  names a type's inputs with their documentation and its documented
  slots, children and functions -- `subtracted-solid`,
  `extruded-solid`, `global-polygon-projection` -- from the message
  list, nothing evaluated.  Ask it rather than guess an input name.
- Every message a type answers, or what a reference chain reaches:
  `gendl_messages`; references to messages nothing answers:
  `gendl_check` (doc `glime-md`, `gwl/lisply-backend/GLIME.md`).
- The numbers first: `(the-object obj bounding-box)`,
  `(length (the-object obj leaves))`, and for solids `volume`, compared
  with arithmetic you do by hand.
- Then look: `render_png` with `layout` `isometric-plus-ortho`, and for
  solids `hidden-lines` `remove` or `dashed`.
- A pile of parts at the origin, or parts sliding along their own long
  axis, means placement or orientation is wrong -- see the cube above.

## A default image is a runtime: closed until opened (2026-11-23)

A Gendl image as built serves applications: certain addresses, certain
calls, and that is all.  One Lisp serves many visitors' sessions at
once, and that is sound only while nothing lets a visitor run code in
it.  The rules that keep it so, for anything added to gwl, to an app
that ships in the image, or to an application built on them:

- **Closed by default, opened on purpose.**  A new address, door or
  callable page function does nothing for a visitor until something
  says it should: an application's page by `publish-gwl-app`; a gdlAjax
  function by being rendered by the page or listed in its
  `ajax-callable-functions`; a stream action by `datastar-actions`; a
  slot a form may set by `:settable`, and forms at all by the root
  sheet's `respond-to-forms?`.  The default of every such switch is the
  closed side.
- **A developer's surface exists only in a developer's image.**  An
  object browser, a documentation or test page, and any function that
  evaluates, loads, compiles, updates, sets `self` or opens a file a
  request names is a developer's.  It is offered when the image says
  whose it is (`gwl:*developing?*`, or `GENDL_DEVELOPING=true` in the
  environment) or when the deployment names what it wants
  (`gwl:*developer-portals*`, `gwl:*make-door-types*`), and not
  otherwise.  Publish such an address with `gwl:publish-developer-app`
  (or wrap its function in `gwl:developer-portal-function`), AND have
  the function behind it refuse for itself: a page can be reached by
  more than one way.
- **A developer's image refuses other sites (2026-12-04).**  An engine
  on 127.0.0.1 is still reached by any web page open in the same
  browser: a form it posts runs code blind, and DNS rebinding lets it
  read the answers.  So while `gwl:*developing?*` is true every request
  passes the development-mode guard (`gwl/source/developing-guard.lisp`,
  an `:around` method on aserve's `process-entity`, ahead of every
  door): its Host without the port must be an IP literal, `localhost`
  or a name under it (`*.localhost`, which browsers take for loopback
  and no one can register), a one-label name (a Docker service or
  container name), or on `gwl:*developing-allowed-hosts*` (env
  `GENDL_DEVELOPING_ALLOWED_HOSTS`; an entry `*.NAME` takes the names
  under NAME); an Origin, when sent, must be the request's own, or on
  `gwl:*developing-allowed-origins*` (env
  `GENDL_DEVELOPING_ALLOWED_ORIGINS`), or come with `Sec-Fetch-Site:
  same-origin` (the browser's word, which a page cannot forge, for a
  request a proxy forwarded with the port dropped or TLS ended, as
  Cyclops does), and `null` never passes (a `*.localhost` Origin too
  must be the request's own: a page on one such name does not reach
  another's doors); and a `Sec-Fetch-Site` of
  `cross-site` or `same-site` (another port of localhost, or another
  name under it, is same-site) is refused unless the Origin is listed.  A
  request with neither header (curl, the lisply MCP wrapper) meets the
  Host check alone.  A refusal is a plain-text 403 naming the
  parameter.  Both lists default to NIL and are read from the
  environment at start when still NIL, names or origins separated by
  commas or spaces.  With `*developing?*` false the guard does nothing.
  It is no reason to turn development mode on in an engine other
  machines can reach: never do that.
- **Request text is data.**  It never reaches the Lisp reader as such,
  nor an evaluator: read it with gwl's own reader for request text
  (`gwl::read-request-data`, `read-request-plist`), find what it names
  among what already exists (`gwl::follow-request-path` for a path,
  `gwl::form-settable-key` for a slot), and decode a body with
  `gwl:request-body-text`.  A name in such text is looked up, never
  made: `gwl::request-instance-key` for a session's id,
  `gwl::request-key` for a query or field name, `gwl::request-keyword`
  for a path's step, `gwl::request-value-keyword` for a keyword a
  person typed (one the image has not seen is the field's error); a
  deployment whose visitors must type names of their own sets
  `gwl:*request-new-symbols-limit*`.
- **Each default has a test of the closed side.**  A switch of this
  kind comes with a regression test in which the public side refuses
  and the developer's side acts, over real requests where a request
  is how it would be reached: `regression/gwl/source/browser-audience.lisp`,
  `form-settable.lisp` and `ajax-allowlist.lisp` are the models.
- **Swank is the same.**  A default image starts no Swank; the
  container's start script starts one only when `START_SWANK` says so,
  and a developer's launcher (`docker/run`) is what says so.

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
   The same rule binds every LIBRARY in the image's fasl bundles: the
   dist's cffi names `asdf:load-op` inside a restart in functions.lisp,
   and that one reference failed the bare-image load of the first bundle
   on CCL (pipeline 16272, 2026-10-08) and the Allegro generate of gdl
   3916 the day genworks/quicklisp's old cffi fork, which carried a
   run-time lookup instead, was retired as 'only a uffi rename'.  The
   patched cffi lives in genworks/quicklisp `local-projects/` with a
   LOCAL-PATCHES.md; a dist move keeps that fork, or re-applies it.
7. **A new static tree an app ships needs an assemble-gdl-home line
   AND a template-maps line**, not only a `gdl-app` staging rule: the
   Gendl images' `gdl/` folder is assembled by
   `docker/build-build/assemble-gdl-home.sh` (the images are built from
   source inside the clfoundation/ccl and clfoundation/sbcl base images,
   see `docker/Dockerfile`), and the Genworks GDL distributions' by the
   build manager from `template-maps/genworks-map.sexp`
   (`("gendl/apps/<app>/static/" "gdl/<app>-static/")`).  Gendl's own
   zips, and with them the `template-maps/*-gendl-*` maps, were retired
   2026-09-28; gendl's pipeline no longer drives the build manager.
   Sluice shipped without its stylesheets until the map line existed
   (2026-09-09).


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

## A private beta's door: invite-gate (2026-11-04)

`gwl/source/invite-gate.lisp`, package `invite-gate`; its opening
comment is the reference.  One `gate` per application
(`make-gate :name :prefix :cookie`); a door's publish wrapper asks
`(invite-allowed? gate req)`, then `(ensure-invite-cookie! gate req)`
before answering, else `(refuse gate req ent)`; `publish-invite-door`
publishes `<prefix>/invite/<token>`, which sets the cookie and sends
the browser to the prefix.  The gate is OPEN until its `invites-file`
is set (nil in development and in test suites); the file is the
roster, one `("token" "name" "issued")` per line, re-read when it
changes, so a line removed by hand revokes.  `mint-invite!` answers
the link to hand out; tokens live on the server and leave it only in
that link.  First users: Stratum (gw/stratum, `source/invite.lisp`
wraps it) and Brickyard, both on the SBCL engine room.  Uses only
AllegroServe and net.uri, so an application can load the one file
into an image built before it (Stratum's dev.lisp and ci/run-tests.lisp
do, from a Gendl checkout or `INVITE_GATE_FILE`).  A refusal drops
keep-alive (`close-after-reply!`) before it answers: a kept-alive reply
first reads the whole body, as a string of four bytes a character on
SBCL, so a large POST with no invite exhausted the heap outside any
handler and held its worker in the debugger for good (2026-11-04).  The
same holds for any AllegroServe reply to a POST with an unread body,
unpublished paths included.  And `request-query-value` reads the whole
body of a form-encoded POST unless told `:post nil`, so anything that
looks at the query before a request is admitted says `:post nil`, as
the gate does.

## What visitors did, and who may see it: visitor-log (2026-11-09)

`gwl/source/visitor-log.lisp`, package `visitor-log`; its opening
comment is the reference.  For an application behind an invite-gate:
one `visitor-log` per application (`make-visitor-log :reads :worth
:upload-types`), off until `open-log!` gives it a directory (made, and
closed to all but its owner).  A door calls `(note! log gate req)`
after it has read the body and answered; a request is worth a line when
`:worth` (a function of the request) says so, by default anything but a
GET and a GET of a path on `:reads`.  One file a visitor, `<name>.log`,
one printed plist a line (`:time :who :method :door :query :body`, an
upload's `:upload` and `:bytes`), uploads kept under `<name>/`; no
invite token is written.  `lines`, `visitor-keys`, `line-mark`,
`delete-line!` (by index and mark, so a rewritten file cannot lose the
wrong line), `delete-visitor!`, `kept-file` (only a file a line names).
`(admin? gate req admins)`: ADMINS a list of invite names, t for anyone
the gate admits, nil for no one.  `query-part` reads a field of a line's
query or form body (+ a space, %xx UTF-8).  The same note as invite-gate:
a reply goes out before the line is written, so a test reading the log
right after its request waits for the line.  Uses only AllegroServe,
net.uri, bordeaux-threads and invite-gate, so it loads as a single file
into an image built before it.  Lifted from Stratum's activity log
(gw/stratum `source/activity.lisp`, which has stood on this file
since 2026-11-10, stratum 0cad020);
first user: Brickyard's admin page (gw/brickyard `source/admin.lisp`).
Since 2026-11-10 `note!` takes `:more`, a plist of what the door knows
of how the request went, which goes on the line after the rest (Tala's
`:ran` and `:failed` for forms sent by hand), and the file holds the
operator's page itself where it is the same from one application to
the next: `*admin-css*` (the look, classes `ad-...`, listed in its
docstring), `*admin-script*` (`window.visitorAdmin`: el, fill, get,
post, when, ago, count, pill, fact, more, shortId, eventRow, card,
remover; ASCII only, and everything it puts on a page goes in as text)
and `(admin-page title scripts &key css)`, the HTML that holds them.
An application serves `*admin-script*` at an address of its own, ahead
of its own script.  First user of these: Tala's admin page (gw/tala
`source/admin.lisp`, `web/admin.js`); Stratum's and Brickyard's pages
were moved onto them the same day (stratum 2b1adc9, brickyard 2f0ea85),
so a change to the look or to a helper is made here, once, and all
three are looked at after it.  Each application keeps its own script
for what only it shows, and may pass CSS of its own to `admin-page`
(Stratum's pictures).  `admin-page` being fbound is how a loader tells this
visitor-log from the first one.

## A model driving an application through its Lisp API: sexp-agent (2026-11-04)

`gwl/source/sexp-agent.lisp`, package `sexp-agent`; its opening
comment is the reference.  For an application whose operations are
functions of literal arguments in a package of their own, one agent
(`make-agent :name :package :operators :reference`) gives its users a
prompt box: `ask` sends the application's reference document as the
model's instructions, a description of the state and optionally a PNG
of it with the prompt, keeps earlier turns as history, and runs the
reply's fenced lisp block through `run-forms`, the sandbox: only the
agent's operators, only literal arguments (numbers, strings, keywords,
T, NIL and lists of those, quoted or not), read with `*read-eval*`
off; a reader error or a refused form is one failed result.  The
application supplies `:runner` (its lock and bindings, called on the
calling thread) and gets one repair round when a form fails.  An
application whose operations can show the model something passes
`:picture-of` (a function of a form's value answering PNG octets and a
caption when the value is a picture) and `:looks` (how many such
rounds a prompt may take): the pictures a round's forms made go back
with their captions and the model answers again with what remains, so
it can look closer before it acts and check what it did
(2026-11-05; Stratum's `look`).  A picture's value in the results is
its caption; `:reply` and `:assistant` hold every round's text.
`declined-words` (2026-11-06) gives the visitor words when the
response has no answer in it: `stop_reason` refusal (HTTP 200 and no
text), or silence on the first round, with `:declined` true; an empty
assistant turn in the history would also make the API refuse every
later request.  `declined-words` being fbound is how a loader tells
this sexp-agent from an earlier one an image may carry.  The
request goes through `glisp:http-request` as UTF-8 to the agent's
`messages-url`: a key-holding gate (cyclops `:llm-gate`) in
production, pinning the model and paying; the API itself with
`api-key-file` on a trusted machine (Dexador in the image for the
https handshake).  A door that calls `ask` should do so on a thread of
its own and let the page poll, since a proxy in front cuts a request
at about a hundred seconds.  Uses only gwl's own dependencies (yason,
cl-base64, glisp), so it loads cold wherever gwl does and as a single
file into an older image, as invite-gate does (`SEXP_AGENT_FILE`).
First users: Stratum's prompt box (gw/stratum `source/prompt.lisp`,
operators in `source/api.lisp`, reference `docs/api.md`) and
Brickyard's.

## Sluice: skins, and dividers that can be dragged (2026-09-29)

- How a sluice looks is a SKIN: `apps/sluice/SKIN-API.md` is the
  contract, `source/skins.gdl` the code.  The look is tokens (CSS
  custom properties, `static/tokens.css`), a skin is one file
  `static/skin-<name>.css` that redefines them, found by a glob and
  offered under Page > Skin.  `static/skinned.css` says the sluice in
  the tokens FROM OUTSIDE, by the utility classes the markup carries
  (Tailwind's utilities sit in a cascade layer, so rules outside any
  layer win at any specificity): a change to the markup's greys means
  reading that sheet again.
- `sluice:assembly` has a `skin` INPUT (a name; `"workstation"` the
  house look; `"classic"` or nil the sluice as it was), defaulting to
  `skin=` on the address, then `sluice:*default-skin*`.  A page built
  on the sluice sets it; it may override only INPUTS: `:sluice` is in
  `*packages-to-lock*`, so GDL's reserved-word check
  (`reserved-word-warning-or-error`, base/macros/source/message-utils.lisp)
  forbids a subclass in another package to name any other message of
  the assembly -- its computed slots, functions and children -- on
  every image, Gendl included (an error, or a warning with
  `*error-on-reserved-words?*` nil).  That is not the package lock,
  which in a built GDL image only stops the sluice's own symbols being
  redefined (a `defun` on one).  Anything that is not a string is read as
  classic, so a page that defined a slot of that name for itself,
  before the sluice had one, still gets what it had.
- The dividers between the aside and the panes, and between the tree
  and the inspector, are elements with `data-split` (`static/split.js`;
  its opening comment is the reference).  The script lays nothing
  out: it sets two numbers and an attribute on the panes' container
  and `static/styles.css` makes it so with `flex`.  Shares, not
  pixels, kept in the browser per divider and per axis, since the
  frame stacks under 48rem and one divider serves both layouts.  The
  frame's three parts are in order by id in `styles.css`, not by
  utility classes.
- Six dividers since 2026-10-03: `left` (a page's own column against
  the aside and the stage together), `aside`, `tree`, `under` (the
  panes against the tiles under them), and `cols` and `rows` between
  the panes.  Two things the pair of numbers needed for them.  A side
  may name SEVERAL panes (`data-b="#sluice-aside, #sluice-stage"`),
  measured as one: the column's rule is then a width in percent of the
  frame (`calc(var(--split-left-a) / 100 * 1%)`), so the aside and the
  stage go on sharing what is left by their own divider -- three
  flex-grow numbers in one row would not compose.  And a divider
  whose container is not a flex container says its axis
  (`data-split-axis`): the two between the panes are spans laid over
  the grid (the cells stay the grid's only divs, found by
  `nth-of-type`), sizing the first column and the first row in
  percent; the grid says by class which it has (`sluice-panes-cols`,
  `sluice-panes-rows`, from `panes-class`), and `send-pane-change!`
  calls `gdlSplit.refresh()` after a change of count.  Under 48rem a
  page with tiles hides every divider and the script clears what it
  set.  A drag is tested with real pointer input
  (`Input.dispatchMouseEvent`), reading the panes' rectangles after.
- A page that holds a sluice in a frame can wear the same skin and use
  the same script: the prompt lab (demos) does both.
- `#.(gendl-boot:system-description :sluice)` in `package.gdl` needs
  the system definition, which a Genworks GDL image does not carry:
  to hot-load there, export the new names by hand inside
  `excl:without-package-locks` and compile the other files in order.

## Sluice: the inspector and its inputs (2026-09-29)

`apps/sluice` is the object browser (`/sluice`, `/sluice-demo`; pages
built on `sluice:assembly` embed it).  Its inspector shows one node:
name, type and the way up to the root; the INPUTS, each with a live
control; and the slots, evaluated on request.  One moves between nodes
by the magnifier beside a tree node, the names on the way up, and any
value that is an object of the same tree (`inspect-call` on the
inspector makes the javascript).

- `source/inputs.gdl` is the inputs panel; its opening comment is the
  reference for what is offered (every input of the root object, the
  `:settable` slots of any node, nothing from `base-object` and below)
  and for the `input-controls` hints.  The user's side of it is
  "Inputs a person can change" above.
- The controls are gwl form-controls (`typein-input`, `checkbox-input`,
  `choice-input`) under `input-field-mixin`, which overrides two
  FUNCTIONS of `base-form-control`: `validate-type` reads the entry by
  the slot's kind (`parse`; an error becomes the field's message and
  the model is left alone), and `set-actual-slot!` sets the MODEL's
  slot, never the control's own `value` -- so a control always shows
  what the model holds and nothing needs unpinning after a reset.
  Each has its own `form-control` lens function, because cl-who writes
  attribute values raw (`attribute-text` escapes them) and a browser's
  number field takes neither `5/2` nor `1.0d0` (`printed-value`).
- `slot-status` is a probe that dependency tracking does not see.  A
  cached slot that reports it reads the value first (`modified?` in
  `input-control`), or is recomputed through a slot that is set by
  hand (`asked` in the inspector).
- The inspector is a `skeleton-ui-element` inside one `base-html-div`
  (`inspector-section`), so every change redraws it whole and the field
  being typed in is replaced.  `*inputs-script*` gives the focus back
  after a change made from the keyboard.
- `input-changed!` on the assembly is called after every set and
  reset (`:node`, `:slot`); it does nothing until a page built on the
  sluice overrides it.
- Define a child's type above the object that holds it (the fields,
  then `input-control`, then `input-panel`; `value-inspector`, then
  `inspector`): the compiler checks a child's inputs against the type
  as it is defined at that moment, and warns of every input a type
  defined further down has not declared yet.
- The stylesheets are static files of the IMAGE (`gwl/static/sluice/css/
  sluice.css` from `tailwind/`, `apps/sluice/static/*.css`).  A room
  that hot-loads new sluice source still serves the old sheets until
  they are copied into its `<gdl-home>/static/sluice/css/` and
  `<gdl-home>/sluice-static/`, or its image is rebuilt; new Tailwind
  classes need `npm run build:sluice` first.
- The page links its sheets at addresses that carry the file's write
  date (`versioned-ref`, `static-ref` in `parameters.gdl`:
  `/static/sluice/css/sluice.css?v=<date>`).  They are served with a
  cache lifetime of four hours, and a content network in front of the
  server keeps them as long: without the date a new sluice's page met
  the old sluice's sheets, and showed the new inspector unstyled.  Any
  static file an app changes between releases wants the same.

## Drawn objects name the model's own objects (2026-09-30)

- `gwl:root-path-reference` writes an object's place as the reference
  that reaches it, `(the (legs 1) post)`, `(the)` for the root, leaving
  out a leading `root-object-object`.  The svg lens puts it on every
  `<path>` as `data-root-path` and in the `<title>` (with the type on a
  second line); the sluice's tree puts it on every `.tree-node`.
- In a hidden-line view the lens writes the remover's
  `hidden-line-segments` bundles, which are drawing objects: the lens
  names, selects and calls the `onclick-function` of the bundle's
  `source`, the model object it stands in for.  Before this the
  tooltip read `(the view hidden-line-remover (segments 3))`.
- The sluice's `*hover-script*` (tree.gdl) lights one from the other
  through the shared attribute: over a path, the object's node, or the
  nearest ancestor shown when its branch is closed; over a node, every
  path at or under it.  The class is `sluice-lit` (styles.css,
  skinned.css), important over the stroke width the path's own
  mouseover sets inline.

## Colour names and the shaded default (2026-09-30)

- `lookup-color` on a symbol the table lacks tries `color-table-key`:
  the same words under any spelling (hyphens and case ignored, grey
  read as gray), so CSS-style `:steelblue` finds `:steel-blue`.  The
  squashed index is rebuilt when the table's size changes.
- The x3d lens (`material-properties`) shades a part with no colour,
  or one no spelling finds, in `*x3d-default-color*` (`:grey-light`):
  black made every uncoloured part a silhouette in x3dom and X_ITE.  An
  explicit `:black` is still black, and `color-decimal` still counts
  where an object computes one of its own.  Line drawings (svg, pdf)
  keep black as the default foreground.

## Datastar on gwl: sections pushed over a stream (2026-10-01)

`gwl/ajax/source/datastar.lisp`; its opening comment is the reference.
A page whose state changes on its own (a background thread, an agent)
mixes `datastar-mixin` in ahead of `base-html-page`, puts
`datastar-head-content` in its head and `datastar-stream-attribute` on
an element as `data-init`, and calls `sheet-changed!` after a
`set-slot!` made outside a request.  `/gdlStream?iid=` then sends the
stale sections -- found by gwl's own `ajax-response`, unchanged -- as
Datastar `datastar-patch-elements` events; `/gdlAction?iid=&fn=` calls
only functions named in `datastar-actions`, with the page's signals as
a hash table (`*datastar-request*` is the request).  `sheet-send!`
pushes events outside the staleness engine (signals, scripts, a token
as it streams) to every open stream of the page; `sheet-reply!`
(2026-11-28) gives events to the request in hand alone, in the answer
to its /gdlAction call (an event stream, where it would otherwise be
204), never to a stream -- for anything meant only for the browser that
made the call.  Outside an action it sends nothing.  Test:
`regression/gwl/source/datastar-reply.lisp`.

- No tree lock: the mixin sets `lock-responses?` nil.  The response
  lock was the stopgap for trees that were not thread-safe (see
  `regression/threads/`); structural thread safety is the default.
  Only emission is serialized, per sheet: one thread collects the stale
  sections and every open stream gets the same events.
- While a stream is open, gdlAjax replies send no sections and wake the
  stream instead (`respond!` in ajax.lisp), so the two never consume
  the same staleness.
- gdlAjax's client contract is kept around the morph: the section's
  `gdlCleanupFunction` before, its `jsToEval` after, with `evalCodes`
  over the section's scripts (`*datastar-client-shim*`).  Without it
  the viewport's svg stays hidden after a patch.
- `datastar-head-content` also carries the viewport renderers' baseline
  script, which `base-html-page` does not emit by itself.
- Datastar itself ships with gwl (2026-11-23): v1.0.4's bundle and its
  license in `gwl/static/3rdpty/datastar/`.  A page loads it from
  `/static/3rdpty/datastar/` when its `local-assets?` is true (the
  default) and from `*datastar-url*`, the CDN, only when it is nil
  (`datastar-script-url`), as with x3dom and X_ITE; no datastar-mixin
  page fetches a script from another origin by default.
- Behind cyclops an event stream needs its SSE relay (cyclops
  `source/sse-relay.lisp`, which keys on `Accept: text/event-stream`).
- The doors are published `:compress nil` (2026-10-02): Allegro's
  aserve compresses a reply for any client that accepts gzip (every
  browser) when the server enables compression, and sends it only when
  it is done -- an event stream never is, so on Allegro the page heard
  nothing, headers included, while curl (no gzip asked) heard every
  event.  CCL's zacl takes the keyword and never compressed.  Proven on
  the guild workshop, direct and through cyclops: a solids build on the
  prompt lab's sheet, live.
- Both doors also say `Cache-Control: no-cache, no-transform`
  (2026-10-02): through Cloudflare (the public labs) a browser's stream
  -- which asks with gzip -- got nothing at all, not even headers, while
  curl without gzip heard every keepalive; the CCL room stalled as the
  Allegro one did, and cyclops compresses nothing, which left
  Cloudflare's compression.  `no-transform` is what it honours.
- Behind cyclops a minted session's stream reaches its backend by the
  iid: the session page's `?backend=` marker (from the redirect) makes
  the record, and `/gdlStream?iid=` and `/gdlAction?iid=` follow it.
- First user: the prompt lab's sheet (demos, `prompt-lab/prompt-lab-sheet/`).
  Second: the SLUICE (2026-10-02): `sluice:assembly` mixes in
  `datastar-mixin`, opens its stream from the page, and registers
  `refresh-redefined!` on `*class-redefinition-hooks*`: a define-object
  compiled again at the REPL (the CLOS `reinitialize-instance :after` on
  `gdl-class`, batched half a second after the last one) `update!`s the
  model of every open sluice of that class or its package, and the page
  redraws with no Update! click.
- A gdlAjax call handed to the stream WAITS for it (`await-sheet-flush`):
  the reply goes when the stream has collected the change, so the call's
  end is the redraw's (the sluice's busy sign, gendl #47).
- A stale section inside another stale section is not patched on its
  own (its HTML rides in the outer one; its jsToEval still runs).  What
  still draws a console warning (PatchElementsNoTargetsFound) is a stale
  section the page is not showing at all -- a node of a folded branch;
  gdlAjax skipped those silently.
- A page that shows an object it did not make as a child (a model made
  with `make-object` beside the page) hears of that object's changes
  only through a god-parent link: dependencies are recorded within one
  tree or between trees `add-godparent` joins (`same-tree?`,
  base/source/utilities.lisp).  `(add-godparent model page)` after
  making it.  Until 2026-10-01 `same-tree?` honoured the link in one
  direction only (the object read must name the reader); either
  direction counts now.

## A /sessions/ address whose instance is gone (2026-10-03)

A page instance lives at `/sessions/<iid>/...` until it is cleared for
idleness or the server restarts; a request for a dead one lands in
`unknown-session` (ajax.lisp), the prefix fallback.  It restores from
a snapshot where the app keeps them (`*ajax-snap-restore?*`), and
otherwise redirects -- to the site's front page
(`*recovery-url-default*`) unless an application claims the request:
`gwl::*unknown-session-recoveries*` is a list of functions of the
request, each answering the address that makes a fresh instance of
what the dead one showed, or nil.  The mint redirect carries the
original query onto the instance's address (`gwl-make-object`), so an
application whose state outlives its pages and is named in the query
can find it there: the prompt lab (demos) sends `?session=`,
`?archive=` and `?d=` addresses back to its own doors.  To hot-load,
eval the three forms, not the file (pitfall 5 above).

## What gdlAjax may call: the allowlist and the sluice's audience (2026-10-02)

- gdlAjax calls whatever message the browser names, on whatever object
  it names.  `base-html-sheet` has an input `ajax-callable-functions`,
  read on the ROOT sheet.  Since 2026-10-20 its default is `:emitted`
  (`gwl:*ajax-callable-default*`): a call is admitted when the page
  itself rendered it -- every `gdl-ajax-call` registers its function
  key on the session as it is written out (`register-ajax-call!`; a
  rendered `set-slot!` registers as `(:set-slot! SLOT)`) -- or when it
  is one of `gwl:*viewport-ajax-functions*`, what every viewport pane
  posts from its own script.  A page may instead give a list of
  function keywords, or `(:fn arg1 arg2 ...)` entries admitting a call
  only when its first argument is one of those (`(:set-slot! :open?)`),
  or say `:any`, which admits everything as every page did before.
  Anything else gets a 403 and an empty `<document>`, logged to
  `*error-output*` (`ajax-call-allowed?`, ajax.lisp).  A call naming no
  function, which only sets form fields, is always admitted.  The check
  is by function name alone, not by which object is named.  A root
  whose `ajax-callable-functions` cannot be read (its expression
  signals) admits no function at all (2026-12-26).  The page's own
  script acts only on a 200, so such a page stops answering its
  controls with no word to the visitor: the line on `*error-output*`
  is the sign.  Test:
  `regression/gwl/source/ajax-allowlist-unreadable.lisp`, over real
  requests.  An app that builds its own gdlAjax calls by hand (not
  through `gdl-ajax-call` or `GWL_CALL_KV`'s pane functions) lists
  them or says `:any`; a 403 in the log with a function the page does
  render means a hot-loaded server whose pages were rendered before
  the load -- reload the page.
- Two more doors shut the same day: gdlAjax answers 400 to a session id
  of any shape but letters, digits, hyphens and underscores
  (`valid-instance-id?`; `restore-from-snap` builds a file name from
  it), and gdlAjax and gdlAction refuse a request body over
  `gwl:*ajax-max-body-bytes*` (4 MiB) with 413, or of undeclared length
  with 411, before reading any of it (`request-body-admissible?`,
  which also drops keep-alive so `with-http-body` does not read the
  body to keep the connection).
- `sluice:assembly` has an `audience` input: `:developer` (everything,
  File > Open included) or `:public`: `open-from-expression?`
  nil, no File or Develop menu (`menu-included-children`, and the
  menus' own `included-children`), and gdlAjax limited to
  `sluice::*public-ajax-functions*`.  A function the public's menus
  newly call goes on that list, or it is refused.  The prompt lab's
  viewer is `:public`; its sheet has a list of its own.
- Whose image it is: `gwl:*developing?*` (2026-11-23).  The sluice's
  `audience` and the same input on `geysr:assembly` default to
  `:developer` only in an image where it is true, and to `:public` in
  any other; a page built on either says which it is.  A public geysr
  has no File or Develop menu, no Set Self, Update or User Interface
  mode, and what is behind them does nothing whatever a request names.
  The same variable opens `/make`, which makes a page of any type its
  address names: elsewhere `/make` makes only the types on
  `gwl:*make-door-types*` (an application's own address, from
  `publish-gwl-app`, needs no entry), and a sheet's developer's
  children (its update and break pages, any child whose name begins
  with `$$`) answer as addresses that do not exist and are named by no
  request's path (`developer-page?`, `gwl::developer-step?`).  Gendl's own developer's addresses (`/sluice`,
  `/sluice-demo`, `/geysr`, `/yayao`, `/test-view`, `/color-map`,
  `/color-palette`, `/demos/robot`) are published with
  `gwl:publish-developer-app`: outside a developer's image each answers
  as an address that does not exist, unless the deployment lists it on
  `gwl:*developer-portals*`.  An application's page built on the sluice
  has its own address and is untouched.  A developer's image says
  `(setq gwl:*developing?* t)`, or has `GENDL_DEVELOPING=true` in its
  environment, which gwl's `initialize` reads at start.  Warning: that
  opens these doors to any web page in the same browser too; the
  development-mode guard refuses cross-site and foreign-Host requests
  (reaching the engine by a dotted name other than `*.localhost` needs
  `gwl:*developing-allowed-hosts*`), and no engine other machines can
  reach should ever have it on.
- A form posted to `/answer` sets the slots its page declares
  `:settable`, named by its fields, and no plain input
  (`gwl::form-settable-key`): what a page is configured with is not a
  form's to set.  A page that keeps `:settable` state of its own code's
  gives `form-settable-slots`, a list of the slots its forms may set.
  `set-slot!` from code takes any input, as since 2026-10-29.  A page that posts no forms says `respond-to-forms? nil`
  on its root sheet, as the sluice and geysr do, and `/answer` then
  answers 404 to a form naming one of its sessions.
- The sluice's tree is ONE section: `tree` (tree-mixin sheet-section) at
  the root, `tree-node` (tree-mixin) below it.  Nodes used to be
  sections, and every one the page had made but was not showing (a
  folded branch's children) was rendered at every reply.  A node's
  +/- reads `children?` (a count) and makes no children.
- A node lists its first `sluice::*tree-condense-limit*` (12) children
  and a "&hellip; N more" row; a click lists twelve more
  (`more-children!`), a shift-click all of them.  The lab sheet's own
  outline does the same, through its `:more` Datastar action.
- Hot-reloading `tree.gdl` over the old definition left the old `tree`
  class's `gdl-inputs::child-types` and `number-of-elements` methods in
  place, so its nodes were still made as `tree`.  Fixed in base the same
  day: a redefinition now removes a sequence child's quantification
  methods (`remove-quantification-methods`, expanders/inputs.lisp) when
  the child goes, and the ones it no longer needs when its sequence
  changes (`:size` to `:indices`, or no sequence at all).

## 3D browsers on demand, icons drawn inline (2026-10-02)

- A viewport pane rendering `:x3dom` or `:x-ite` loads its library the
  first time it needs it when the page did not load it in its head:
  `GDL.requireScript(url)` / `GDL.requireStyle(url)` in
  `*viewport-renderers-js-baseline*` (one promise per address per page;
  a failed load is forgotten so the next ask retries), called from the
  renderer's `start`.  x3dom is then started by `x3dom.reload()` as
  before; X_ITE's page helper is served at `/gwl-x-ite-helper.js`
  (`publish-x-ite-helper`, on `*publishers*`).  The addresses come from
  `x3dom-script-url`, `x3dom-css-url` and `x-ite-script-url` (by
  `local-assets?`), which `base-html-page`'s head uses too.
  `use-x3dom?` / `use-x-ite?` now only mean "load it eagerly".
- `sluice:assembly` loads neither (and no FontAwesome): a wireframe
  sluice page fetches about 200 KB where it fetched 2.4 MB; a pane
  turned to x3dom adds 834 KB, to X_ITE about 1.7 MB (x_ite.min.js and
  X_ITE's own fonts and icons).  The X_ITE scene says `profile=
  "Interchange"` with components Shape 2 (LineProperties) and
  Navigation 2 (Billboard), and Text 1 only when it holds a Text node
  (257 KB and a font more); under `profile="Full"` X_ITE fetched every
  component it has (CAD, DIS, HAnim, Geospatial ...), 5.5 MB for the
  demo.  What the x3d lenses of geom-base and surf write is listed in
  `scene-document` (viewport-renderer-x-ite.lisp): no NURBS node today;
  a lens that learns a node outside the profile adds its component
  there.
- The sluice's icons are inline svg (`sluice::icon`, `*icons*` in
  `parameters.gdl`, class `sluice-icon sluice-icon-NAME`, one em, in
  `currentColor`; `.sluice-spin` turns the busy sign's).  A new icon is
  one more entry in `*icons*`.
- **The x3dom pane under Datastar (fixed the same day):** a stream
  MORPHS a section where gdlAjax replaced it, so the `<x3d>` element
  survived with the canvas x3dom had put inside it stripped, and x3dom,
  seeing its element still there, never made it again: a blank pane on
  every sluice since the sluice took Datastar.  The x3dom renderer's
  cleanup now removes the element before the patch.  Any renderer or
  widget whose script builds DOM inside a section has the same hazard:
  park it and put it back (X_ITE's helper), remove it in its cleanup, or
  mark it `data-ignore-morph`.

## The sluice's panes and skin change in place (2026-10-02)

- Page > Viewports and Page > Skin (under View until 2026-10-02) no
  longer reload the page (the
  synchronous call plus `location.reload()`, and `menu-function-node`'s
  `reload-after?`, are gone).
- `set-viewport-count!` then `send-pane-change!`: a gone pane's cell
  has every cleanup inside it run (`gwlBefore`, so an X_ITE canvas is
  parked and released, an x3dom element removed) and is removed
  (`sluiceDropCell`); the grid's class is set; a new pane gets an EMPTY
  cell (`pane-cell-html :empty? t`: the section's own div, id, class and
  style, nothing inside), which the stream fills as it fills any section
  never drawn, its script run after.  The cells that stay are not
  touched.  The grid is deliberately NOT a section and NOT morphed: a
  morph would strip what each renderer built inside its pane (a canvas,
  svg-pan-zoom's viewport), which the server never sent.
- `set-skin!` sends `sluiceSwapSkin(hrefs)`: the new sheets go in
  before `<meta name="sluice-skin-end">`, the old (`link[data-sluice-skin]`)
  leave once the new have loaded.  Both scripts are `*in-place-script*`.
- Both need the page's stream; without one, the change shows at the
  next page load.  Proved by `tmp-shots/sluice/inplace-flow.sh` (a mark
  on window, on pane 1's svg and on its X_ITE canvas survive One -> Two
  -> Four -> One and three skins) and `inplace-new.sh` (a new pane
  draws, its pan and zoom live).

## A View menu on every pane; quiet calls under a stream (2026-10-02)

- Each viewport pane has its OWN View menu, in its label
  (`pane-menu-html`, viewport.gdl): Perspective, Graphics format, Hidden
  lines (wireframe only), Headset (X_ITE only), Clear.  A `<details>`,
  closed by `*pane-menu-script*`; each item calls `set-pane-view!` on the
  assembly with the key, the pane's index and the value, which sets that
  pane's slot and leaves the active pane alone.  The values are checked
  against what the menu offers (`*pane-projections*`, `image-format-plist`),
  and the public's allowlist admits the call by its key.
- The menu bar's View menu is gone.  What was the whole page's is under
  **Page**: Viewports (One, Two, Four) and Skin.  The public's bar is
  logo, Edit, Tree, Mode, Page.  The active pane (click a pane's
  "viewport N") is now only where a tree click draws.
- QUIET CALLS.  A pane reports its pan, zoom, size and viewpoint by
  gdlAjax calls named `...-quietly!`, whose reply the page throws away.
  With a stream open those calls used to wake the stream, which redrew
  the pane under the gesture: the svg's +/- zoomed once and stuck or
  snapped back, x3dom flickered on a wheel zoom and blinked after a
  reload (each redraw posting a viewpoint that caused the next).  Now
  `gdlAjax` sees a quiet call by its name (`quiet-call?`), takes up the
  staleness it made in the sections the object is or is inside
  (`take-up-staleness!`), answers an empty document and does not wake
  the stream.  A new self-reporting call of a renderer must be named
  `-quietly!` to get this.  Proved by `tmp-shots/sluice/quiet-flow.sh`
  (four zoom clicks hold, the svg never replaced; an x3dom pane made
  once and left alone for ten seconds) and `pane-menu-flow.sh`.

## A part's colour on a dark skin (2026-10-03)

- The svg lens writes a part's colour on its path as `style="--part:#..."`
  beside the `stroke` attribute, and the sluice's tree does the same on a
  node's name.  `skinned.css` then draws both as
  `oklch(from var(--part) clamp(--pl-part-l-min, l, --pl-part-l-max) c h)`:
  the part's hue, its lightness kept within what the skin allows.
- Blueprint used `--pl-viewport-filter: invert(1) hue-rotate(180deg)`,
  which turns black lines white but also turned a light part (a gold
  tread) dark blue on the blue ground, in the drawing and the tree.  It
  now sets `--pl-part-l-min: 0.86` and no filter, inside
  `@supports (color: oklch(from red l c h))`; a browser without relative
  colours keeps the filter.  The house look's bounds are 0 and 1: nothing
  changes there.
- A new lens that draws a coloured element writes `--part` too, or a
  dark skin leaves it as the model gave it.

## Tiles: a page's own sections in the sluice's layout (2026-10-02)

- `sluice:assembly` takes `tiles`, a list of plists `(:object SECTION
  :place PLACE :tab LABEL :order N)`, and `tabs`, the phone's tab labels
  in order (nil: the tiles' own, then "Model" and "Parts").  Both are
  INPUTS, which a host may override where the sluice's other messages
  are reserved words (the skin bullet above);
  a host subclasses the assembly, makes its sections (base-html-div,
  anything with a main-div) as children in its own package, and names
  them in `tiles`.  GDL keys slot messages by name, so a host in another
  package overrides `tiles`, `audience`, `skin` with its own symbols;
  nothing needs exporting.
- Places (`*tile-places*`): `:left` (a column of its own, `#sluice-left`,
  24rem wide on a desk), `:aside-top` / `:aside-bottom` (above the tree,
  under the inspector), `:under-panes` (`#sluice-under`, under the
  grid).  The panes now stand in `#sluice-stage`, a column holding
  `#sluice-panes` and `#sluice-under`; the aside divider shares the room
  between the aside and the stage (a host's CSS that addressed
  `#sluice-frame > #sluice-panes` says `#sluice-stage` now).
- A tile is a section: the stream redraws it alone (proved: a counter
  set from another thread redrew the tile with no request).
- On a phone (under 48rem) a page with tiles shows one tab at a time
  (`#sluice-tabs`, `*tabs-script*`, `sluiceTab('model')` from a page's
  own script; the tab is kept per address in sessionStorage).  The
  frame carries `data-tab`; styles.css holds the shared rules and
  `tabs-css` writes the page's own (which regions and tiles show under
  which tab).  The panes are never hidden outright, only moved off the
  screen, so a drawing keeps its size and its renderer its state.
- Layout rules for these parts are plain CSS in styles.css, not new
  Tailwind classes: the compiled sluice.css holds only the classes its
  build saw (a `md:w-96` there did nothing and the left column took the
  whole width).
- The svg renderer's resize now waits while its svg has no size (a
  squeezed stage, a hidden tab): svg-pan-zoom fitted to zero gave
  realZoom 0, an exception in zoomAtPoint and a hidden drawing -- the
  intermittent pz-flow failure of the same day.
- Proved by `tmp-shots/sluice/tiles-flow.sh` (desk and phone, every
  tab; probe.js takes PROBE_W / PROBE_H / PROBE_MOBILE).
- `head-html` and `body-html` (inputs, nil by default): what a host adds
  to the head (its scripts and stylesheets, after the sluice's) and puts
  at the top of the body above the menu bar (its own header, and the
  elements that carry page-wide state such as Datastar signals).  Both
  are written with the page and never redrawn; anything that changes
  goes in a tile.  A tile whose script builds DOM inside it (an editor)
  marks that part `data-ignore-morph`, or a stream patch strips it.
- First host: the prompt lab's sheet (demos `prompt-lab-sheet`), the
  lab as the sluice opened on a session's model.

## Viewport panes: touch, wheel and the ↺ reset (2026-09-29)

`viewport-html-div` (gwl-graphics) is the pane every sluice viewport
and every demos-common viewport is; the sluice and the prompt lab's
viewer get what follows from it, nothing of their own.

- The svg pane (`viewport-renderer-svg`) owns its gestures.  svg-pan-zoom
  is created with `preventMouseEventsDefault` on, so a wheel over the
  drawing zooms the drawing and nothing else (a trackpad pinch is a
  ctrl-wheel); the svg carries `touch-action: none`; the library's own
  touch listeners (one finger) are halted by a `customEventsHandler`
  that works from pointer events of type touch and pen -- one pointer
  drags, two pinch about their midpoint -- and cancels touchstart so a
  touch raises no synthesized mouse events.  The mouse keeps the
  library's handlers (drag pans, double-click zooms).  Before this a
  pinch zoomed the page and the drawing by turns.
- The svg-pan-zoom control icons (zoom in, reset, zoom out) show by
  default (`svgpanzoom-control-icons?` on the viewport, now t); their
  reset is the renderer's own `reset-view`.
- The ↺ button at a pane's lower right is RESET VIEW, wired by
  `viewport-renderer-mixin`'s `observe-reset`: the container's size
  back to its default, then the renderer's `reset-callback`.  svg
  forgets the remembered pan and zoom (a quiet post of nils) and
  refits; x3dom and X_ITE call their existing `reset-x3dom-viewpoint!`
  / `reset-x-ite-viewpoint!` NOT quietly, so the pane re-renders on the
  projection's eye with the scene fitted.  Until 2026-09-29 the
  callback never ran: the wiring lambda declared a parameter named
  like the one it closed over and was called with none.
- The remembered view survives a page reload and a section
  re-render (a tree click, View > Top) because it lives on the server;
  a reset is remembered the same way.  Proved with
  `tmp-shots/sluice/pz-flow.sh` (svg: wheel, pinch, drag, Top, reload,
  reset, reload) and `reset-flow.sh` (x3dom, X_ITE); both take the page
  address as their argument, so they run against the prompt lab's
  viewer as well.  The limit recorded in `gwl-graphics/gwl/CLAUDE.md`
  stands: switching format and back re-instantiates the renderer child
  and forgets its pose.

## Time limits in a web request: glisp:with-deadline (2026-10-04)

Do not put `bt:with-timeout` or `bt2:with-timeout` around anything an
AllegroServe worker may run.  Both start a thread that sleeps and then
interrupts the caller, and stop that thread only when the body ends
normally; a body left by an error leaves the sleeper alive, and it
interrupts the worker when its time is up, whatever the worker is doing
by then.  On Clozure CL a worker interrupted while it waits for its next
request can never be enabled again: `http-accept-thread` waits a day in
`process-enable` for it and the server answers nothing from the moment
that worker's turn comes round (25 workers, taken in turn).  The symptom
is a server that stops answering some seconds or minutes after a
request failed inside a timeout, with every thread asleep.

`glisp:call-with-deadline` (seconds, a function of no arguments) and
`glisp:with-deadline ((seconds) &body)` are the safe form: the sleeper
is stopped however the body ends, and it interrupts nothing once the
body has ended.  They signal `bt2:timeout`, a serious-condition, not an
error: handle it by name.

On Allegro CL without SMP the two names have a definition of their own
(2026-12-05): the limit is the Lisp's `mp:with-timeout`, and no sleeper
thread is started.  That engine changes threads only when the running
one waits, so a sleeper could not cut a body that only computes until it
next waited (a 1 s limit cut one at 4 s) and never cut a body that naps
in a loop of short sleeps.  What differs for a caller there: the body is
left by a throw, which no handler inside it sees, and `bt2:timeout` is
signaled once its cleanup forms have run.  On the thread definition
(SBCL, Clozure CL, Allegro CL with SMP) the condition is signaled inside
the body, so a body that handles `condition` or `serious-condition`
swallows the limit (measured on Allegro CL with SMP).  On Allegro CL,
with SMP and without, a cleanup form that takes time is cut short when
the limit comes due in it (measured): do not count on a slow cleanup
form finishing under a limit.  The regression test is
`deadline-short-naps`.

A sleep of 75 ms or less does not wait on Allegro CL as shipped.  That
is documented behavior, not a fault: Franz's multiprocessing document
(section "cl:sleep and minimum sleeping time") gives the minimum
effective sleep as an internal setting, initially 75 ms, read with
`(sys::thread-control :clock-event-delta)`, settable from 0 to 75 and
not kept by `dumplisp`.  Measured 2026-12-05 on Allegro CL 11.0 in the
Linux x86-64 images, with and without SMP, in the first thread and in a
second one, with `sleep` and with `mp:process-sleep`: at the shipped 75,
ten `(sleep 0.075)` in a row take no measurable time and ten
`(sleep 0.08)` take 0.8 s; with the setting at 0, ten `(sleep 0.01)`
take 0.1 s.  `mp:with-timeout` shows the same 75 ms, and a sleep longer
than that returns about 75 ms early when another thread makes short
sleeps in the meantime.  Gendl leaves the setting alone.  So both
Allegro definitions add `glisp::*deadline-early-seconds*` (0.08 s) to
the limit, and with SMP the sleeper never sleeps less than 0.1 s: a
limit there is up to 0.08 s late and never early.  A loop that polls on
a sleep that short is a busy loop there: sleep 0.1 s or more, or wait on
a gate.

The other two timeout forms in the images do NOT have the fault
(audited 2026-10-14, a body left by an error then a 2.5 s sleep on all
three rooms: nothing interrupted): Franz's `mp:with-timeout` on Allegro
scopes its clock event inside the catch, and zacl's `sys:with-timeout`
on CCL (`ccl-timers.lisp`, what `glisp:with-timeout` and
`with-error-handling :timeout` expand to) dequeues its timer request in
an unwind-protect.  Two things to know about zacl's: the timer request
takes an unsigned FIXNUM of seconds, so `(glisp:with-timeout (0.5 ...))`
is a type error on CCL at once -- whole seconds only there; and a saved
image comes up without its periodic task until
`glisp:initialize-multiprocessing` reinstalls it.

Two things that look like the fault and are not, when reading a stuck
image: every idle worker on a healthy CCL image shows whostate "Reset"
with `free` and `%%ioblock-close` on its stack (stale frames of a reset
thread); and walking such a thread's frames from another thread faults.
Read the accept thread's stack instead.

## What Gendl needs from Quicklisp: docker/quicklisp-needs (2026-11-05)

`docker/quicklisp-needs/manifest.sexp` is the one list of the libraries
Gendl needs beyond a stock dist; its README is the reference.  Each entry
is a Quicklisp release or a pinned commit, a patch from `patches/` if
any, the reason, and when it goes away.  genworks/quicklisp's
`local-projects/` is an output of that list, not a second one: to change
a library, change the entry, rebuild the copy in the tree, and run
`docker/check-quicklisp-needs TREE`, which the `quicklisp-needs` CI job
also runs.  cl-test-grid reads the list from the checkout it is testing,
so a commit carries its own needs, and the commit in a lib-world's name
(`gendl@devo ab658144`) says which list was used.  Genworks GDL takes the
same tree, on devo, so it needs no list of its own.  An entry's `:except`
names the lisps whose own polyfill or vendor dist provides that project;
the tree's `LOCAL-PATCHES.md` notes stay in the tree and are not compared.

## Quicklisp in a Gendl image: gdl:load-quicklisp, never setup.lisp (2026-10-25)

The images carry no ASDF and no Quicklisp; the systems the build
loaded (zacl's quri, usocket, cl+ssl and the rest) live in the image
as compiled code, listed in `gdl::*already-loaded-systems*`.
`(gdl:load-quicklisp)` brings Quicklisp in through
`gdl/program/load-ql.lisp`, which registers every one of those
systems IMMUTABLE (`asdf:register-immutable-system`), so a later
`ql:quickload` builds only what is new.  Loading the bundled tree's
`setup.lisp` directly skips that: ASDF then sees quri and the others as
unloaded, recompiles them over the running image, and quri's
`effective_tld_names.dat` is looked for at the build's `/src/quicklisp`
path, which does not exist -- and on SBCL the contribs are not found
either.  Proved 2026-10-25 in fresh `gornskew/gendl:devo-ccl` and
`devo-sbcl` containers: through `gdl:load-quicklisp`, quri is immutable,
Dexador quickloads and fetches over https, and `(require :sb-cltl2)`
works; through `setup.lisp`, the quickload fails as described.  Any
program or harness that wants Quicklisp in a Gendl image calls
`gdl:load-quicklisp` first.

## Gendl loaded from source moves the fasl cache: declare what came before immutable (2026-11-04)

`gdl:initialize` (base/zzinit/source/initialize.lisp) keys ASDF's
fasl cache by the structural-thread-safety variant, `kb-structural/`
or `kb-legacy/` under `uiop:*user-cache*`, so a mounted cache can
never mix flag-on and flag-off fasls.  In an image that LOADED Gendl
from source in the same session (docker/impl-tests.lisp, cl-test-grid,
a bare Lisp with `ql:quickload :gendl`), everything compiled before
that point -- alexandria through cl+ssl, 192 files -- sits where ASDF
no longer looks, and the first system loaded afterwards whose closure
reaches them has ASDF recompile and reload them all over the running
image.  Reloading aserve redefined the server's class and took its
socket with it: `hey-now` asked port NIL on test-ecl and test-dotcl
(pipeline 16664) the day `regression` began to depend on `gendl`
(213f451c), which put gendl's closure in its plan.  The images never
see it because load-ql.lisp registers every preloaded system
immutable; impl-tests.lisp does the same after `start-gdl!`
(`asdf:register-immutable-system` over
`asdf/operate:already-loaded-systems`).  Any harness that loads Gendl
from source and then loads more systems does that too.

## Outbound HTTP: glisp:http-request (2026-10-25)

`glisp:http-request` (glisp/source/http.lisp) is the one client call
for app code on every implementation: `(values body status headers)`,
the body a UTF-8 string (or octets with `:binary? t`), an error status
returned like any other, the headers an alist of lower-case names.
`:content` is a string or octets (with `:content-type`) or an alist
sent as a UTF-8 form; `:basic-auth` a cons; `:connect-timeout` 10 and
`:read-timeout` 30 by default.

- The client: Franz's AllegroServe client on Allegro CL; elsewhere
  Dexador when the program has loaded it, otherwise zaserve's
  AllegroServe client.  `glisp:*http-backend*` (`:aserve`,
  `:dexador`) forces one; `glisp:http-backend` says which the next
  call takes.  Glisp depends on neither: their symbols are looked up
  at call time, spelled through `string` so they read in either case
  mode.  An app that wants Dexador lists it in its own dependencies.
- The aserve path always asks for bytes and decodes UTF-8 itself:
  zaserve's client ignores `:external-format` and read text as
  Latin-1.  It passes `:timeout` (the read limit) to both aserve
  clients: on Allegro 11 `:read-timeout` alone did not bound the wait
  for a response, `:timeout` does; Franz's also gets
  `:connect-timeout`.  zaserve has the one limit only.
- On CCL the aserve path's read timeout needs zacl with the socket
  timeouts (dcooper/zacl ba2a6c7, in genworks/quicklisp since
  2026-10-23); images built before that hold a silent peer forever.
- Proved 2026-10-25 by a probe of ten checks (a local AllegroServe
  plus Stripe's test API: UTF-8 body, form and JSON posts, basic auth, a 404
  returned, binary, both timeouts at 3 s, https to Stripe's test API
  with a good key and a bad one): Franz on Allegro 11 modern, zaserve
  on SBCL and Dexador on CCL 10 of 10; zaserve on CCL 9 of 10 on an
  image without ba2a6c7 (the read timeout).

## Request bodies are UTF-8: gwl:request-body-text (2026-10-06)

`get-request-body` with no `:external-format` hands back the body's
bytes one character each (AllegroServe's `:octets` default; CCL and
SBCL through zacl do the same), so a non-ASCII character in a POSTed
prompt or in `lisp_eval` code arrived as two or three characters of
mojibake, and a package or keyword typed that way never matched the one
read from a file.  `gwl:request-body-text` (req) returns the body
decoded as UTF-8, "" when there is none, and the raw one-byte-a-character
text when the body is not well-formed UTF-8.  The lisply doors and the
datastar action door use it; a door of your own that reads a body as
text should too, never bare `get-request-body`.  A body that is binary
(a picture) is not text at all: read the socket as octets instead.

## The float reader default: ICAD's convention, scoped (2026-10-07)

Gendl reads and prints floats under `*read-default-float-format*` =
`double-float`, as The ICAD System shipped its Lisp image: `0.1` in a
Gendl image is a double, matching the geometry's arithmetic.  Three
things carry that convention, and only the last changes the image:

- **Compiling Gendl source:** every cl-lite-generated `.asd` carries
  `:around-compile "gendl-asdf:around-compile"` (gendl-asdf/source),
  which binds the format around each file's compilation.  A codebase's
  `around-compile.sexp` overrides the string; `nil` omits the option
  (gendl-asdf's own, whose package does not exist yet).  `base` now
  depends on `gendl-asdf`.  A hand-written `.asd` for Gendl code wants
  the same line.
- **Reading and printing at run time:** `with-format` (both
  definitions), `read-safe-string` and the lisply `lisp-eval` door bind
  it, so a lens never writes `1.5d0` into an SVG and a form field or an
  agent's `0.1` is a double, whatever the global.  Lenses that want
  single-float output (x3d, scad) rebind inside, as before.
  `glisp:with-default-float-format` is the macro for the same purpose
  in app code.
- **The image's global value:** set by the IMAGE BUILDS only
  (`docker/build-build/generate-gendl-image.lisp` and
  `build-scripts/common/generate.lisp` call
  `glisp:set-default-float-format`, global and per-thread on every
  platform, before saving), so every image Genworks ships has the
  convention and `0.1` at its REPL is a double.  Loading Gendl as a
  library (`ql:quickload`) leaves the global alone since 2026-10-08
  (the user's ruling: people load Gendl into their existing CL image);
  neither `presets.lisp` nor `gdl:initialize` touches it any more, so
  in such an image only floats in the user's own source and REPL read
  as singles, and they call `set-default-float-format` themselves if
  they want the convention image-wide.  A probe of this: load the tree
  from source in a bare Lisp of a Gendl image, PUSHING the tree onto
  `ql:*local-project-directories*` (replacing the list drops the
  image's `local-projects`, among them the named-readtables fork SBCL
  needs), and check the global after quickload and `start-gendl!`.

## Two kernels, one switch: classic and MOP

Gendl has two object kernels that read the same `define-object`
source.  The CLASSIC kernel is `base/` and is the default:
`define-object` expands into a `defclass` of metaclass `gdl-class` and
a method per message on `gdl-slots::NAME`.  The MOP kernel is
`gendl-mop/` (system `:gendl-mop`, loaded by the `gendl` system), an
alternate that uses a bit more of the MOP: the definition is held as
metaobjects and installed at load time by `ensure-object`, so a type
is composed, inspected, amended and redefined at run time as data,
with no compile of anything but the one message body that changed.
`gendl-mop/README.md` is the reference.  Gendl's own systems are
classic; nothing selects the MOP kernel unless asked to.

- **The switch is `gdl:*kernel*`** (`:classic`, the default; `:mop`;
  `:dynamic`), read at MACROEXPANSION time by the four defining macros
  only: `define-object`, `define-object-amendment`, `define-format`,
  `define-lens` (`base/macros/source/kernel.lisp`; each kernel
  registers its expanders with `gdl:register-kernel`).  So a compiled
  file is bound to the kernel it was compiled under.  `(let
  ((gdl:*kernel* :mop)) (load "app.lisp"))` for a file, a `:kernel
  :mop` clause on one definition, `GENDL_KERNEL=mop` in a container's
  environment for an image (read by `gdl:initialize`).
- **`:dynamic` is the run-time switch:** the expansion is a call that
  reads `*kernel*` again when the fasl is LOADED and runs that kernel's
  expansion (the classic one through the compiler); `:dynamic` at load
  time means `:classic`.
- **The reference macros do not switch.**  `the`, `the-object`,
  `write-the`, `write-env`, `format-slot` keep their classic expansion;
  the MOP kernel installs, once per message name, a bridge method on
  `gdl-slots::NAME` (and `gdl-format::NAME`, `gdl-output::NAME`)
  specialized on `gmop-object`.  So classic-compiled code reaches MOP
  objects and MOP bodies reach classic objects through the same
  generics; MOP slots are named in `gdl-acc`, so `slot-value` and
  `format-slot` spell the same on both.  `make-object` dispatches on
  the metaclass (`gdl::kernel-make-object`), `list-elements` asks
  `gdl::kernel-aggregate-p`, `with-format` makes its format with
  `make-object`.
- **Limits, stated:** one tree, one kernel (a MOP object's children
  must be MOP types: `cross-kernel-child`; dependency edges do not
  cross kernels); a type cannot change kernels in place (CLOS refuses
  to change a metaclass: `(setf (find-class 'x) nil)` first); the
  sluice over a MOP tree is untried, though `message-list` answers its
  classic arguments since 2026-10-13; no geometry under the MOP kernel
  yet (`base-object` is the next lane).
- **Proof:** `gendl-mop/tests/smoke.lisp`, 194 checks, run with
  `(let ((gdl:*kernel* :mop)) (load ...))`.  Test the kernel in a
  throwaway container of the image (`docker run -it
  genworks/gendl:devo-ccl` with the source tree mounted,
  `gdl:load-quicklisp` for ASDF), not in an image others are using:
  hot-compiling base files there disturbs everything running in it.
- **The MAP (2026-10-26):** Andrew K. Wolven's Meta-Attribute Protocol
  (his MAP document; the release note gives where to read it) is a
  proposed standard in this area, referenced, not copied.  Refer
  publicly to the MAP document only, never to any implementation of
  it other than Gendl's own.
  `release-notes/2026-10-26-gendl-and-the-map.org` is Gendl's account
  of it, informational and unapologetic: the vocabulary
  correspondence, where Gendl departs (the one difference of
  principle: message names are immune to package, under both
  kernels), and where the `gendl-mop` kernel stands closer than the
  classic one (a message is a slot; the attribute classes are
  slot-definition metaobjects; `remove-message`).  `gendl-mop/tests/map.lisp`
  checks the account under each kernel (45 checks classic, 53 MOP).
  Keep the note current when either kernel changes its answer to a
  MAP concept, and never put the MAP's text into the tree.

## Settable slots: refused unless settable, every input settable (2026-10-29)

- `set-slot!` on a message that is not settable signals
  `gdl:non-settable-slot`, a continuable error whose restart sets the
  slot anyway; `gdl:*override-non-settables?*` t gives the old
  behaviour, a `gdl:non-settable-slot-warning` and the set.  What is
  settable is the MAP's two supertypes: every input slot (required,
  optional, defaulting, declared `:settable` or not) and every
  `:settable` computed slot.  Until that day a plain optional input was
  set with a warning and so was anything else.
- Every attempt is counted in `gdl:*non-settable-sets*` by
  `(type . slot)` -- `(gdl:non-settable-sets)` lists it, most frequent
  first, `(gdl:clear-non-settable-sets)` empties it -- and handed to
  `gdl:*non-settable-set-hook*`, a function of the object, the slot,
  the value and `:refused` or `:overridden`, before the signal.  The
  report line keeps its old opening words for a grep over server
  logs, and ends with the time and the value's type.  An application
  being tightened sets the override to t in its init file, runs, and
  reads the counts.
- The classic kernel's table of settable messages is the CLASS's
  (`settable-table` in the metaclass, cleared with the other caches,
  read through the now uncached `%settable-slots%` slot), so an
  instance made before an amendment or redefinition sees the class as
  it stands.  `gdl:*identity-messages*` (`%name%`, `%parent%`,
  `%aggregate%`, `%index%`: inputs make-object gives, now in the
  table) are skipped by `restore-all-defaults!` and `restore-node!`:
  unbound, they recompute by asking the parent for the instance's own
  name, without end.
- Under `gendl-mop` the decision is structural: a message's effective
  slot definition is a `settable-message-effective-slot-definition` or a
  `non-settable-message-effective-slot-definition`, chosen at
  finalization, and `set-slot!` dispatches on it
  (`refuse-non-settable`); its `not-settable` is a
  `gdl:non-settable-slot`.
- Tests: `regression/gdl/source/settable-slots.lisp` (seven scenes as
  data), `gendl-mop/tests/smoke.lisp` and `map.lisp` under both
  kernels; the policy's record is the release note
  `2026-10-26-gendl-and-the-map.org`.

## A class's child names are kept with the class (2026-11-17)

`children`, `hidden-children`, `leaves` and everything built on them
read an object's child names from `%object-keywords%` and
`%hidden-object-keywords%` (base/rest/source/vanilla-mixin.lisp).
Until this date each instance found them with two `message-list`
calls, about a millisecond an object, which was 80 to 95 percent of
the time to find a model's leaves.  `class-child-keywords` now keeps
the answer in the metaclass's `objects-cache` and
`hidden-objects-cache`, inside a cons so that "none" is remembered
too, and `clear-metaclass-caches` empties them after every
define-object and amendment, as it does `settable-table`.  Only
classes whose metaclass is exactly `gdl-class` are cached, the same
test `clear-caches` is reached by; the MOP kernel has its own
`children` and never comes here.  `*sort-children?*` is applied to a
copy, per instance.  An instance still keeps the list it was first
given, as before: one asked before an amendment answers its old
children afterwards.  The generated `gdl-rule::%object-keywords%`
methods in define-object stay under `#+nil`; they were never live.
Measured: a new box's children 1454 to 27 microseconds on Allegro,
657 to 16 on CCL, 217 to 4 on SBCL; a 66-leaf model built from cold
105 to 4.4 ms, 48 to 5.5 and 19 to 0.9.

The kept list carries its generation (2026-11-18).
`clear-metaclass-caches` sets `gdl::*metaclass-cache-generation*` to a
fresh cons, and `class-child-keywords` keeps `(generation . list)` on
the class and believes it only while that generation is the current
one.  Several threads may fill a class's cache at once with no lock:
each works out the same list and the last stored stays.  What the
generation stops is a thread that began working its list out from the
old definition, was overtaken by a define-object's last clear, and
stored the old list after it: until this date every instance made
afterwards listed the old children, until the next define-object of any
class.  Such a list now arrives carrying a generation that has passed
and the next caller works it out again.  The three older class caches
cleared by the same call (`trickle-down-cache`, `settable-cache`,
`settable-table`) are filled without this guard, as they always were;
two of them are filled by code define-object expands into every
compiled file, so the form of what they keep cannot change under fasls
compiled earlier.  `glisp:with-lock-held` and `glisp:make-lock` in base
(base/source/genworks.lisp) are placeholders that lock nothing, so none
of this could lean on a lock.  Test:
`regression/threads/source/class-cache-race.lisp`, exact and without
threads: a list planted with a past generation is not believed (it was
believed before the change, on SBCL, CCL and Allegro).  The suite with
it (37 tests) passed twice on each of SBCL 2.3.3, CCL 1.13 and ANSI
Allegro CL 11.0; the guard costs nothing measurable on the hit path.
The same file keeps `class-cache-race-soak`, which is NOT part of the
test: redefining a class while other threads instantiate it failed on
the kernel with and without the guard (instances that signal on CCL, a
dead process on SBCL and on Allegro CL), so it cannot tell one from the
other.  What that is, and whether it is the probe's way of redefining
or the kernel's, was still being worked out when this was written.

## After a definition changes, an instance kept from before is stale until update! (2026-11-17)

This is the kernel's standing rule, not a fault: an instance caches a
slot until something it depends on changes, and nothing it depends on
records its class's definition.  So after a `define-object-amendment`,
or a `define-object` compiled again, an instance that had already
answered keeps its old `children`, `safe-children`, `hidden-children`,
`leaves` and every other cached slot, a plain number as much as a
child list.  What is current at once: `message-list` (a function), a
new message asked for by name, `%settable-slots%`, any instance made
afterwards, and an old one that had not been asked.  So a stale
instance can reach a child its `children` does not list, and after a
removal lists one it can no longer reach.  `(the update!)` on the
instance, or on anything above it, clears it and keeps slots set by
hand; setting an input does not (the sequence that depends on it
resizes, the new child still does not appear).  The sluice needs no
click: `reinitialize-instance :after` on `gdl-class`
(gwl/ajax/source/datastar.lisp) batches redefined classes to
`gwl:*class-redefinition-hooks*`, and the sluice's `refresh-redefined!`
calls `update!` on the model of every open sluice of that class or
package; an amendment evals a `defclass`, so it fires there too.
Anything else that outlives a redefinition is the caller's to update:
a REPL variable, and the session instances of a server that is
hot-loaded.  For those there is a switch, OFF by default:
`gwl:*refresh-pages-on-redefinition?*` (gwl/source/base-html-sheet.lisp).
With it on, `gwl:refresh-redefined-pages!` (the hook after the
sluice's, also callable by hand with a list of classes) looks at every
live page root in `gwl::*instance-hash-table*` that is of a redefined
class or whose type is of a redefined class's package; a page's tree
is not searched.  A root with a stream open is updated at once and its
stream told.  Any other root is MARKED, and brought up to date at its
next request, at the door, holding its response lock, before the
request's objects are found: the page's own addresses, publish-shared
and virtual hosts (all through `respond-with-part`), /answer, gdlAjax,
gdlStream and gdlAction.  So a child page's published address answers
from the child the root has now, not the one it was published for, and
a gdlAjax that waited on the lock acts on the tree as it is.  The
update keeps `response-lock`, `instance-id`, `%parent%` and the slots
set by hand (`update!` otherwise gives a page root a new lock).  A root
takes part only when its `refresh-on-redefinition?` says so; the
default is `lock-responses?`, so `datastar-mixin` pages, the sluice's
among them, are left alone by both modes unless their application says
t, and the sluice keeps its own hook.  Off, every door does what it
did at one special-variable read; on with nothing marked, a door's
check is two reads (under 6 ns on SBCL, CCL and Allegro); a marked
root's refresh costs 0.7 to 2.6 ms and its next requests recompute
what they ask for.  `gwl:refresh-page-root!` updates one root by hand.
A refresh that signals is reported on `*error-output*`, kept in
`gwl::*page-refresh-failures*`, and not retried until the next
redefinition; the request is answered from the root as it stands.  NOT
covered: gwl's own Update! links (`$$update`, accessories.lisp) still
call a bare `update!` and so replace the root's lock; the pdf, x3d and
image addresses of gwl-graphics' base-html-graphics-sheet and the
doors of apps/legacy/ta2 find their sheet with no check; a lockless
page that opted in can answer a second request mid-update.  The MOP
kernel's redefinitions reach none of these hooks.  Tests:
`regression/gwl/source/refresh-redefined-pages.lisp` (the hook) and
`refresh-stale-pages.lisp` (the doors, under real requests).  Proved 2026-11-17 on Allegro CL in a throwaway container,
the same with and without the class-held child names above.  The
`define-object-amendment` and `update!` doc strings say the same.

## An arc's ends come from its geometry (2026-11-17)

`arc`'s `start` and `end` (geom-base/wire/source/arc.lisp) are the
center moved one radius along `:right` turned about `:top` by the
normalized start angle, and by that plus `start-to-end-angle`: the
same `rotate-vector` `sub-arc` uses for the first and last points of
the drawing curves, which is where they used to be read from.  So
asking where an arc ends, or for `point-on-arc`, `tangent` or
`equi-spaced-points`, no longer builds the arc's Bezier curves.  An
arc of no radius still answers NIL for both and its center for a
point on it.  The ends are within 1.1e-14 of the curves' over 27 arcs
checked; `circle`, `fillet`, `constrained-arc` and `constrained-fillet`
answer as before, and `surf:arc-curve` takes its ends from `curve`.
About 1.7 times faster for an arc's end from cold on SBCL, CCL and
Allegro.

## The suite compares data with seeds strictly (2026-11-18)

`get-seed-data` (regression/utils/source/functions.lisp) reads a seed
with `*read-default-float-format*` bound to `double-float`, and every
test's data is compared with its seed by `equivalent-data`: the
structure is kept (conses, vectors and arrays element by element, NIL a
value like any other); two numbers agree when `|a-b| <= *seed-tolerance*
* max(1, |a|, |b|)`, signed, with `*seed-tolerance*` 1e-9, and two
rationals only when `=`; strings by `string=`; symbols when they are in
the same package and their names are `string-equal` (one seed serves
both case modes); anything else by `equal`.  Until this date
`equivalent-lists` and `equivalent-atoms` flattened both sides, which
dropped every NIL and all nesting, and called two numbers equal by their
absolute values within 11 below 100 and within 10 percent of the seed
above it, so a wrong sign always passed; strings were compared without
regard to case; and a Lisp that loads Gendl as a library read a seed's
doubles as singles.  Both functions are gone.  Nothing moved: read as
doubles, every seed matched its data exactly on SBCL, CCL and ANSI
Allegro, and no seed was refreshed.  Under the new comparison the whole
suite (30 tests) passed on SBCL 2.3.3, CCL 1.13 and ANSI Allegro CL 11.0,
each loading Gendl from source as a library, so with single-float as the
global reader default.  A test whose answer
legitimately varies judges itself and answers a keyword, as
constrained-arc and the thread tests do, rather than getting a looser
tolerance; bind `*seed-tolerance*` to chase a failure.  The study, its
tables and the cases it measured: `tmp-shots/gendl-316/PROPOSAL.md`.

A seed is written as it is read, and a failing test says where it
differs (also 2026-11-18).  `seed-test-data` computes the data and then
prints it with `*read-default-float-format*` bound to `double-float`.
Before, a Lisp whose default is single-float wrote a double with a `d0`
marker and a single bare; the single was then read back as a double,
1.5e-9 away from the data, and the new seed failed its own test.  The
comparing is done by `seed-difference`, which answers NIL or `(path
seed-element data-element)` for the first place the two differ, depth
first: in the path an integer is an element of a list or vector counted
from 0, `(:tail N)` is what a list holds from element N on (one list
ended first, or the two end in different atoms), and a list of integers
is an array's subscripts.  `equivalent-data` is the predicate over it
and leaves the answer in `*seed-difference*`; every test is an
`ensure-matches-seed`, so a failing test's report ends `(first difference
at (0 1 1): seed -3.0, data 3.0)`.  Proved on SBCL 2.3.3, CCL 1.13 and
ANSI Allegro CL 11.0, each loading Gendl from source: the suite (36
tests) passed before and after; all 36 seeds written again to a scratch
directory read back the same as the ones kept here, type for type; no
seed was refreshed.  Not tried: a seed written by one Lisp and read by
another (CCL marks a single `S`, the other two `f`), and modern-mode
Allegro.  lift's `run-test` takes `:name`, not the `:test-case` of the
`#+nil` `run-regression-test`.

The suite's own verdict is read from the report's words (2026-12-27).
`run-regression-tests-pass-fail` answers T when the report lift writes
is a single line that holds "all passed!", and NIL otherwise
(`regression-report-passed-p`); `run-regression-tests` returns the
report by the same rule.  The count of tests run is part of that line,
so its length says nothing: the passing line of a suite of a hundred
tests or more is 64 characters or more, the length the two functions used to
take for the start of a failing report.  The pipeline's own scripts
(`docker/impl-tests.lisp`, `docker/build-build/pipeline-tests.lisp`)
read the report the same way.  Test:
`regression/gdl/source/suite-verdict.lisp`.

## Unit vectors are unit, small angles are not zero (2026-11-18)

`unitize-vector` (geom-base/prereqs/source/utilities.lisp) returns a
vector as given only when its length is within `*unit-length-epsilon*`
(1e-12) of 1, and normalizes any other; `angle-between-vectors` and
`angle-between-vectors-d` answer zero only for an angle under
`*angle-epsilon*` (1e-7 radian), and always make their two arguments
unit length first.  The two are special variables in
geom-base/prereqs/source/parameters.lisp, exported from geom-base.
Until this date both tolerances were `*zero-epsilon*` (0.001): a vector
between 0.999 and 1.001 long counted as unit, an angle under 0.057
degree was 0, and the angle's `:epsilon` was also passed on as the
unit-length tolerance of its arguments (two vectors 1.0009 long and 3
degrees apart read 0).  Through `unitize-vector` the slack reached
`alignment` (two vectors 87.44 to 92.56 degrees apart, or one vector up
to 2.56 degrees off a global plane, gave rows short by the sine of the
angle), `orthogonal-component`, `translate-along-vector`, `translate`,
face centers and rotations; none of those was edited.  Setting both
variables to `*zero-epsilon*` brings back the old answer of every call
that does not pass `:epsilon` itself; there is no other switch.
`*zero-epsilon*` and the tolerance tests that use it are unchanged.
What moved, measured on SBCL over the demos and a catalog of models:
corrections only, the largest 0.46 mm (pod-line's cable shoes, drawn
0.06 percent long) and 0.093 mm in the catalog (a tire); the bus's right
wheel now turns for steering under 0.058 degree.  The suite could not
see any of it, its vectors being the global axes:
`regression/geom-base/source/off-axis-vectors.lisp` now normalizes a
near-unit vector, aligns two vectors 88 degrees apart and one 2 degrees
off level, translates along a near-unit vector and measures an angle of
1e-4 radian, judging each itself; with both variables bound to 0.001 it
answers six of its seven cases wrong.  The suite with it (31 tests)
passed on SBCL 2.3.3, CCL 1.13 and ANSI Allegro CL 11.0, each loading
Gendl from source; with the old values bound, the test's answer failed
against its seed on all three.  The study:
`tmp-shots/gendl-313/PROPOSAL.md`, with `override.lisp` and `NOTES.md`
beside it.

## Turning a vector without matrices (2026-11-18)

`rotate-vector` (geom-base/prereqs/source/utilities.lisp) is Rodrigues'
formula worked out in components: with k the unit normal, v + sin(a)
(k x v) + (1 - cos(a)) (k x (k x v)).  Until this date the same formula
went through the cross-product matrix of the normal, its square and
their weighted sum, three general 3x3 arrays and two matrix products for
every vector turned, 3.2 KB a call.  It is what `rotate-point`,
`rotate-vector-d`, `rotate-point-d`, an arc's points and every model
that places things by turning a direction about an axis pay per point: a
catalog gear that turns its :right once per outline point spent 37
percent of a slider move there.  Measured, old to new, microseconds a
call: 5.4 to 1.5 on CCL 1.13, 1.5 to 0.27 on SBCL 2.3.3, 6.0 to 0.81 on
Allegro CL 11.0; bytes 3,168 to 736 on CCL.  The answers are the old
ones to rounding: over 200,000 random vectors, angles and normals the
largest difference is 7.3e-16 of the vector's length, identical on the
three Lisps; the result is still a new simple-vector of three
double-floats whatever the arguments' number types, an angle given as a
single-float or a ratio still gives single-float accuracy, and a zero
normal signals as before.  A vector that is not 3D is refused by
rotate-vector itself now, where matrix*vector used to refuse it.  The
suite (36 tests) passed on all three Lisps before and after; six catalog
models' 22,186 numbers moved by at most 5.5e-12.  Still as they were,
and the next costs of the same kind: `alignment` (about 9 to 13
microseconds and 4 to 7 KB a call on CCL; it works its cross products out
twice) and `transform-numeric-point`, which multiplies through a 1x3
array.  The new function's arithmetic is not declared, so it still boxes
its doubles (about 700 bytes a call).

## A dependency is recorded once (2026-11-18)

Under structural thread safety (the default) every read of a slot from
inside another slot's computation used to push a fresh edge, 48 bytes,
onto the read slot's notify log, with no check for one already there;
a log is emptied only when its OWN cell is invalidated.  So a slot that
never changes while its readers are recomputed (an input nobody sets, a
fixed part's center, a child's parent link, a sequence's size) gained
an entry for each read at every recomputation, for as long as the
object lived: a leaf spring kept 54 KB at every slider move, a
generated gear 0.9 KB, and setting a slot whose log had grown to a
million entries took 0.41 s on CCL to walk it.  `add-notify-cons`
(base/rest/source/utilities.lisp) now looks through the newest
`*notify-log-scan-limit*` (128) entries of the log, read from the same
tail the push would go to, and records nothing when an entry for the
same object and message is among them (`%edge-in-log-head?%`).  It only
reads: an edge found is the edge, one not found is pushed as before,
and two threads that both miss both push, a duplicate the design
already allowed.  Measured on CCL 1.13 and SBCL 2.3.3, moves 1,000 to
5,000 of five catalog models: bytes kept per move 864 to 57,132 before,
0 after; 5,000 moves of the leaf spring ended 286 MB up before and 1.8
MB after, in about a fifth less time on CCL; the million-entry walk is
0.11 ms.  A dependent read costs less than before in the usual case
(CCL 560 to 450 ns, SBCL 63 to 43, 16 bytes where it was 64), since a
skipped push allocates nothing; a hit 127 entries deep or a full miss
costs about 0.25 microsecond.  WHAT STILL GROWS: a slot re-read at
every recomputation by MORE distinct slots than the limit (a parent's
slot read directly by 1,000 children) gains an entry for each of them
each time, as before; bounding that means rewriting a long log without
its duplicates and swapping it in, which is not done.  The suite (37
tests) passed on SBCL, CCL and ANSI Allegro CL 11.0 and the
thread-safety gates were green in every run, with the harness's
stress entry points at larger sizes green on CCL and SBCL.  Of the
harness, only race-d, cached-function-threads and the throughput run
exercise a skipped push under contention; the older race-b and race-c
characterizations install an instrumented copy of add-notify-cons and
test neither this code nor what it replaced.  Known and not from this:
cached-function-threads' reader-and-setter round ends inconsistent on
CCL in about 2.4 percent of rounds, before and after alike, so that
test fails about one CCL suite run in 14.  The study:
`tmp-shots/gendl-growth/RESULTS.md` and `RESULTS-347.md`.

## The shared face table is bounded (2026-11-18)

`geom-base::*standard-face-hts*` keeps one table of the six face
vectors per orientation, so that the objects of one orientation, the
few standard ones above all, share it.  Nothing ever removed an entry,
and `%face-ht%` (geom-base/wire/source/base-object.lisp) added one for
every orientation any object was ever asked a face in: a part turned by
a slider left about 1.8 KB behind at every new position (2 or 3 entries
a move for the catalog's constructive models), for the life of the
image, the model long gone.  `remember-face-ht`
(geom-base/prereqs/source/parameters.lisp) now keeps a table only while
the shared one holds fewer than `*standard-face-hts-limit*` (1,000)
entries; past that the object that asked keeps its own, which goes when
the object does.  The answers are the same: past the limit a box's six
face normals and face centers differ by exactly 0 from one made with
the limit at a million, on CCL and SBCL, and two catalog models with the
limit at 0 answer every result and every leaf's center and orientation
as with it at 1,000.  Measured: 10,000 distinct orientations leave the
table at 1,000 and the heap 1.8 MB up on CCL (17.8 MB before).  What
the shared table is worth to a model whose parts keep their
orientations: on the leaf spring 97 to 141 KB a build, and perhaps half
a millisecond of a CCL slider move.  The table is made to take stores
from several threads since 2026-11-19 (see "More tables that several
threads store into").

## A cached function's table is synchronized on ECL too (2026-11-19)

A `:cached` function keeps its answers in a hash table that several
threads read and store into at once (`cached-function`,
base/expanders/source/functions.lisp).  The table is made
`:synchronized t` on the Lisps whose tables are not safe for that by
default: SBCL, EGCL, dotcl and, since this date, ECL, which had been
left out.  On ECL 26.5.5 every reader thread but one signalled
`ext:segmentation-violation` ("Detected access to an invalid or
protected memory address") in the readers-only rounds of
`cached-function-threads`: readers minus one, in every run; the
answers stayed right and no key was lost.  A bare `make-hash-table`
with four threads storing into it does the same in plain ECL, and none
with `:synchronized t`.  The test had answered `:errors 3` on ECL since
it was written; the suite's old comparison took 3 for 0 (numbers within
11), and the strict comparison of 2026-11-18 showed it, as test-ecl's
one failure in every pipeline from then on.  With `ecl` in the list:
the test's rounds with 1 to 8 readers, with and without a setter, 35
runs, no error; the suite (37 tests) passed on ECL 26.5.5 in the Common
Lisp Foundation's image, as CI runs it.  The other Lisps' compiled code
is unchanged (the reader drops the same forms).  `ext:hash-table-
synchronized-p` answers T for every table on ECL 26.5.5, so it shows
nothing; the expansion was checked instead.  OPEN: the list is by
name, so a Lisp outside it gets a plain table.  Of the Lisps Gendl's
own pipeline builds on, CCL (tables safe by default), SBCL, ECL and
dotcl are covered.  Allegro CL is outside the list and has passed this
test in every run seen, on its SMP build; why, its tables' default, is
not established here.  Nothing is known for any other Lisp Gendl has
been loaded on (ABCL, Clasp, CLISP): none is in the pipeline.  Also
seen on ECL and not changed: a write to a socket whose client has gone
signals a stream-error whose stream slot is unbound, so zaserve's
`stream-error-stream` call in `process-connection` signals a second
error, which the worker logs before going on (two such lines in every
ECL run of the suite, for the dropped event streams of the gwl tests).

## A walk invalidates again what came back to life behind it (2026-11-19)

A `set-slot!` invalidates the slot's dependants in one walk
(`%unbind-dependent-slots--structural%`,
base/rest/source/vanilla-mixin.lisp), which keeps a list of the slots
it has done (`*unbound-slots*`) and used to visit each once.  Under
structural thread safety other threads read beside the walk.  One of
them could begin to recompute a slot the walk had just invalidated and
read, for it, a slot the walk had not reached yet: an old value, with
nothing to make the read fail.  When the walk reached that slot it
found the edge back to the slot being recomputed and skipped it as
done; the dependant was then published from an old value and nothing
was left to invalidate it.  A slot already on the list is now visited
again when, since its first visit, another thread has claimed it for
computing (the claim is taken, so that thread's publish fails and it
computes again) or has published a value in it (`%revived-in-walk?%`).
A slot still invalidated, one this thread itself holds, and one set by
hand are skipped as before, so with no other thread running the walk
does what it did.  Measured in throwaway containers, a parent's sum
over 1,000 children read by four threads during 300 sets: stale at the
end, with every thread stopped, in 4 runs of 20 on CCL 1.13 and 14 of
60 on SBCL 2.3.3 before; in 0 of 60 on both after (twelve readers: 0 of
20; 5,000 children: 0 of 10).  On Allegro CL the same run showed nothing
before or after, but its readers barely overlapped the sets, so that
says little.  The cost of a set is unchanged within the scatter of the
machine it was measured on.  Test:
`regression/threads/source/walk-revisit.lisp`, exact and without
threads: it makes the walk's first visit to a slot, puts the cell in
each of five states it can be in by the second visit, and reports what
the walk then does; before the change the first two (claimed by another
thread, published by another thread) were left as they were.  The suite
with it (38 tests) passed on SBCL, CCL and ANSI Allegro CL 11.0.

THIS IS ONE HOLE OF SEVERAL, and the others are open.  Found the same
day, in reading beside a set: a computation whose claim was taken still
writes the slot's notify log before it learns the claim is gone
(`%demand-value-structurally%`, base/source/utilities.lisp), and so can
empty the log of a value another thread has published meanwhile, whose
dependants are then never invalidated again (shown by a two-thread
probe; with a dependant behind the sum above, twelve readers left it
stale in 20 runs of 20 on SBCL with this change alone); a dependent
read re-checks the value but not the log it recorded on; the edge
`add-notify-cons` records on a sequence's `number-of-elements` is not
re-checked at all; sequences' own cells are guarded by a lock that
locks nothing; and geom-base's shared face table is a plain table that
SBCL refuses to have two threads use at once.  Until those are closed,
a tree read by one thread while another sets it can serve a stale
value, and an application that cannot have that keeps its sets and its
reads apart.  Two readers with no setter use only the claim and the
push, which the thread-safety harness has covered since July.

## The hidden-line remover on a face of many points (2026-11-19)

A flat face with a long outline (a gear's, 320 and 752 points) reaches
the hidden-line remover (geom-base/drawing/source/hidden-line.lisp) as
that many long thin triangles, ear-clipped.  Every line near the face
found some 200 of them in its box, was cut at each sliver edge it
crossed, and had each piece's midpoint tested against all of them: for
one trimetric drawing of a 19-part gear pair, 11.8 million
`triangle-contains?` calls, 2.6 million `segment-parameter` calls and
10.5 GB allocated on CCL, 9.5 s where the same model's wireframe takes
0.1 s.  What changed, all in that file, none of it in what is drawn:

- A scene triangle (`hlr-triangle`) keeps its three corners in view
  space, in typed double-float slots; `triangle-contains?` reads them
  and is declared and inlined.  `hidden-point?` asks whether a triangle
  is in front of the point before whether it covers it.
- `segment-parameter` is declared and inlined, and a triangle's edges
  are walked without consing a list of them.  The split list is put in
  order by `sorted-distinct-splits`, which keeps what
  `remove-duplicates` and `sort` kept (of two splits within 1e-9, the
  one pushed later) in n log n.
- The classification pass reads simple double-float copies of the
  scene's coordinate vectors.
- `triangulate-polygon` clips ears on vectors (`ear-clip-doubles`, and
  `ear-clip-numbers` for coordinates that are not all doubles) where it
  walked a list with `nth`, which was cubic in the outline's length.
  The same ears in the same order.
- For a straight candidate, a gathered triangle whose corners all lie
  to one side of the candidate's line, further off than the box pad, is
  left out (`triangles-reaching-line`): it can neither cut the line nor
  hide a point of it.

Measured, one drawing of the gear pair, before to after: CCL 1.14 image
9.5 to 2.5 s (1.6 GB allocated), SBCL image 5.6 to 0.5 s; with Gendl
loaded from source, CCL 1.13 21.2 to 5.4 s, SBCL 2.3.3 5.5 to 0.76 s,
Allegro CL 11.0 20.2 to 5.0 s.  With 120 teeth: CCL 46 to 10 s, SBCL 29
to 1.6 s.
The drawings are the old ones byte for byte: 34 catalog models in four
views each (trimetric removed and dashed, front, top), 136 SVG files,
old tree against new, identical on SBCL, CCL and Allegro CL, and the
same with `*hidden-line-threads*` 4 on the gear.  The suite (38 tests)
passed on all three.  A hot-load into a running image redefines the
`hlr-triangle` structure: restart the image rather than accept the
redefinition under drawings in flight.

STILL AS IT WAS, and the next cost: a line is cut at every triangle edge
it crosses, the edges inside one flat face included, where nothing can
change.  Leaving those cuts out is worth another 2 times on the gear and
2.4 on its 120-tooth form, and is exact wherever no analytic solid is
near; but near a full cylinder, cone, sphere or torus the remover
finds where the solid starts to hide a line only by sampling the pieces'
midpoints and bisecting, and those cuts were serving as samples (9 of the
136 drawings changed, by up to 23 units of line on a 612 by 792 page;
against the same models drawn at `*hidden-line-sections*` 360 neither
drawing is the closer one).  An analytic solid's transitions want cutting
at its true outline first.  CCL has no statistical profiler here: a
sampler on `process-interrupt` lands where CCL next allows the
interrupt, not where the time goes.

## Sets made from inside a computation are counted (2026-11-19)

`set-slot!`, `restore-slot-default!` and `update!` change the model; a
cached computation (the body of a computed slot, a child's input, a
cached function, or a plain function one of those calls) is working an
answer out FROM the model, and should not change it as it goes.
`*notify-cons*` is bound on a thread for exactly the time such a
computation runs there, so the three operations can tell.  `set-slot!`
has long warned of it, but a caller could decline the warning
(`:warn-on-non-toplevel? nil`) and nothing was kept.  Now every such
call is counted in `gdl:*sets-inside-computations*` by (operation, type,
slot, computing type, computing slot), whatever the caller said, and
handed to `gdl:*set-inside-computation-hook*` (operation, object, slot,
computing object, computing slot); `(gdl:sets-inside-computations)`
lists the counts, most frequent first, and
`(gdl:clear-sets-inside-computations)` empties them.  The warning is a
condition of its own, `gdl:set-inside-computation-warning`, one line,
and `gdl:*set-inside-computation-warnings*` says when it comes: `:first`
(the default) the first time each distinct case is counted, `t` every
time, `nil` never.  `restore-slot-default!` and `update!` did not warn
before and now do, by the same rule.  The kernel's own `update!` of a
child object it uses again (`instantiate-part-on-demand`) is not
counted.  The count is the survey: run an application with it on and
read the table.  It is the first step toward refusing such sets, which
is not done yet; known cases still in the tree are gwl's remote objects
(`remote-id`, `encode-for-http`, `send`'s recovery), the svg lens's
`user-scale` and the raster sheet's `view-toggle`.  The regression
suite works every test's data out in a computed slot, so a test that
sets a slot shows in the table as set from inside its own
`regression-test-data`; a test that means "from outside" binds
`gdl::*notify-cons*` to nil, as
`regression/gdl/source/set-inside-computation.lisp` does.  The MOP
kernel's `set-slot!` (gendl-mop/source/dispatch.lisp) has its own
warning and is not counted here.

## gwl's session tables are changed under one lock (2026-11-19)

gwl keeps its sessions and their published addresses in three tables
that every request thread stores into: `gwl:*instance-hash-table*` (id
to root object), `gwl::*url-hash-table*` (id to the addresses published
for it) and `gwl::*descriptive-url-hash*` (address to root path).
Nothing guarded them.  A page adds an address to its instance's entry
with `pushnew`, a read and a store with nothing between them: eight
threads adding 2,400 addresses to one entry kept about 700 of them on
CCL and on Allegro CL, and on SBCL, whose plain tables may not be stored
into by two threads at once, the same run ended with "Corrupt NEXT-chain
in #<HASH-TABLE ...>" and 666 dead sessions left in the table.  The
reaper walked the instance table while request threads stored into it,
and removed from it as it went.  `glisp:w-o-interrupts`, which two of
these places were wrapped in, does nothing on a threaded Lisp.

Every store, removal, change worked out from an entry's present value,
and walk over one of the three tables is now made holding
`gwl:*session-registries-lock*`, a recursive lock, through the macro
`gwl:with-session-registries`; a plain `gethash` takes nothing.  The
tables are made `:synchronized` on SBCL, EGCL, ECL and dotcl so that a
read beside a store is allowed there.  The reaper and
`clear-all-instances` list what they will look at under the lock and
clear each instance outside it; `flush-session-registries` swaps its
copies in under it.  An application that stores into these tables
itself wraps the store the same way.  Measured: no difference in
minting and clearing 10,000 sessions on CCL 1.14; on SBCL 2.3.3 about
3.6 microseconds more a mint and 1 a clear (the synchronized tables and
the lock).  Eight threads minting, publishing, registering and clearing
for twenty seconds beside a walker every 100 ms: no hang and no signal
on SBCL, CCL 1.14, CCL 1.13 and Allegro CL SMP.  Test:
`regression/gwl/source/session-registries.lisp`; before the change it
fails on all four.

The lock could not help with two sessions given the SAME id, which the
old ids allowed; the next section is that change.  Still unguarded: the remote-object tables (publish.lisp makes four
locks for them and every use is commented out), invite-gate's use
counts.  The list of every table several threads store
into is being worked through.

## Session ids are 128 random bits, taken with their place (2026-11-19)

A gwl session or instance id used to be `(random 999)` in hex followed
by the second it was made in (`make-new-instance-id`,
gwl/source/base-html-utils.lisp).  Sessions minted within one second
shared ids by the hundred, and a mint stored over whatever was there:
of 800 minted at once, 533 to 559 kept an id of their own on SBCL, CCL
and Allegro CL, and each of the others had been replaced by a later
session, whose tree its visitor then reached.  Anyone who knew about
when a session was made could find its id in under a thousand tries.

An id is now 128 bits from the operating system's random source,
`/dev/urandom`, written as 32 hex digits in upper case (through
`glisp:upcase`, the case `make-keyword` gives), for example
`81FDB71C01A8BBD97D99DDA7AD77B21F`.  Where that source cannot be read,
the bits come from a random state under the registries' lock, mixed
with the clock and the process id: enough not to repeat (100,000 from 8
threads, all distinct), not enough to keep a secret.  gwl mints with
`gwl:reserve-new-instance-id`, which draws an id, sees that no session
and no other mint has it, and sets it aside, all under
`*session-registries-lock*`; the session is then stored with
`gwl:register-instance!`.  Ids set aside are kept in a small table of
their own (`gwl::*reserved-instance-keys*`), so nothing that walks the
session table ever meets a place-holder; a mint whose object cannot be
made gives its id back (`release-instance-id`).
`gwl:*max-id-value*` is still there and exported and no longer does
anything.

Every store and lookup of a session, and of its addresses, makes its
key with `gwl:instance-key`: a keyword as it is, anything else as the
keyword of exactly its characters.  Until this date the mint and the
request doors kept the id's case (`make-keyword-sensitive`) while
clearing, the recovery object, snapshot restore and the address table
upcased it (`make-keyword`).  That agreed only because an id held no
lower-case letter: a page registered under an id of its own with
lower-case letters in it could be found but its addresses were filed
under another key and `clear-instance` on its id removed nothing.  An
application that stores into `gwl:*instance-hash-table*` itself uses
`gwl:register-instance!`, or `gwl:instance-key` inside
`gwl:with-session-registries`; one that makes the key with
`make-keyword` or `make-keyword-sensitive` still finds the minted ids,
since they are upper case.

Cost: an id takes about 28 microseconds to make on SBCL 2.3.3 and 64
on CCL 1.14, where it took 1 and 2, because each one opens
`/dev/urandom`; minting a session costs about 35 and 105 microseconds
more than before.  That is once for each new session.  Tests:
`regression/gwl/source/session-ids.lisp` (800 minted by 8 threads at
once, every one under its own id; a page under a mixed-case id found,
its address kept, both gone when cleared) and `session-registries.lisp`.
Session addresses are longer by about 21 characters.  Not changed: the
remote-object ids of gwl/source/publish.lisp and remote-object.lisp,
which are made from these ids and are simply longer; and
`gwl/source/cookies/`, which no system loads.

## Temporary files and uploads get names that cannot repeat (2026-11-19)

`glisp:temporary-file` named its file `(string (gensym))` and nothing
else, and gwl's multipart reader (`process-multipart-submission`,
gwl/source/answer.lisp) saved an uploaded file straight into the
temporary folder under whatever its sender called it, superseding.  So
two requests could be handed one file.  Measured before the change: of
1,600 temporary files made by 8 threads at once, 1,597 to 1,599 had
names of their own on SBCL and 1,581 to 1,595 on Allegro CL (a gensym's
number is not safe between threads there); and of two uploads sent
under one file name, one file was left, the second.

`glisp:unique-name` (glisp/source/genworks.lisp) answers a name made of
a prefix, the process id, the second, a count kept for the whole image
under a lock, and eight random characters, lower-case letters, digits
and hyphens only, such as `gdl-4711-2n8f4k3-1c-0x9qk3zp`.  It is for
files and directories and is not a secret.  `glisp:temporary-file` uses
it and makes sure the name is free; so do the raster lens's temporary
pdf and png and render_png's Ghostscript fallback.  Each uploaded file
now goes into a directory of its own, `upload-<unique name>/` under the
temporary folder, under the name its sender gave it (directories
stripped; no name, `.` and `..` become `upload`); the path put in the
query is that file's, as before, so a page that reads its upload from
the query needs no change.  Two file fields of one form that carry the
same file name are both kept.  A file field left empty saves nothing,
as before.  Nothing removes the directory afterwards: the application
that asked for the upload knows when it is done, and a page that
deletes its uploaded file now leaves an empty directory behind (nothing
in gendl cleans the temporary folder, before or after).  Test:
`regression/gwl/source/unique-names.lisp`; `answer-body-limit.lisp`
finds its upload in the new place.  Found in passing and not changed:
a multipart POST to /answer that names no session saves its file and
then signals "no applicable method for ... POSSIBLE-NILS" in the worker.

The saved name is a plain one (2026-12-26).  The name a sender gives is
text from outside, and merged as a pathname it is read by the Lisp's
namestring parser, for which a colon, a semicolon, an asterisk or a tilde
can mean something.  `gwl::upload-file-name` now makes the name the file
is saved under: what follows the last slash or backslash, with ASCII
letters, digits, dot, hyphen and underscore kept and every other
character an underscore; dots at the front go; the last 120 characters of
a long name; `upload` when nothing is left.  `process-multipart-submission`
then checks that the path is in the directory it made, and signals
otherwise.  So `my report (2).pdf` is saved as `my_report__2_.pdf`: a page
that shows the saved name shows that one, and a page that wants the
sender's own words for it asks for them in a field.  A form that cannot
be read to its end (the connection is lost, a file cannot be written) no
longer leaves its upload directories behind.  Test:
`regression/gwl/source/answer-upload-names.lisp`, over real requests to a
registered session.

## More tables that several threads store into (2026-11-19)

After gwl's session tables, the other long-lived tables in gendl that
request threads store into are being given guards one at a time; the
list is in the session's notes and what is done is here.

`geom-base::*standard-face-hts*` and `*view-transform-inverses-hash*`
are made by `geom-base::make-shared-geometry-table`
(geom-base/prereqs/source/parameters.lisp): an EQUALP table,
`:synchronized` on SBCL, EGCL, ECL and dotcl.  Whichever thread first
meets an orientation or a view stores its entry, and on SBCL two
threads doing so into a plain table signalled "Unsafe concurrent
operations on #<HASH-TABLE :TEST EQUALP ...>" or "Corrupt NEXT-chain",
after which everything that asked the table signalled too: 8 threads
making 800 boxes in orientations of their own all signalled, every run,
and 80 of a catalog's 136 drawings failed with eight hidden-line
threads (`gdl:*hidden-line-threads*`).  With the change neither
happens, and the drawings are the one-thread drawings byte for byte.
CCL 1.14 and Allegro CL showed no fault before or after.  Test:
`regression/geom-base/source/shared-face-table.lisp`.

An invite gate (gwl/source/invite-gate.lisp) counts each invite's uses
in a table of its own.  The count was found, raised and stored with no
lock: of 16,000 uses of one token by 8 threads, 6,363 to 11,441 were
counted on SBCL (where the table itself was damaged once), about 15,600
on CCL 1.14 and 13,500 on Allegro CL.  A gate now has a lock;
`invite-gate::note-invite-use!` counts under it and `invites-report`
reads under it.  The gate's structure gained a slot, so an image
carrying a gate made before this is restarted, not hot-loaded with the
new file.  Test: `regression/gwl/source/invite-gate-uses.lisp`.

`gwl::*weak-objects*` and the two tables of session-local published
directories and files are stored into, walked and emptied only inside
`gwl:with-session-registries` now (gwl/source/answer.lisp,
gwl/gwl-session/source/cleanup.lisp, the two `session-local-...-url`
functions in gwl/ajax/source/base-ajax-sheet.lisp, which look, publish
and note in one step).  No fault was measured for these three; the
change is from reading.

Still to do on that list: the remote-object tables (publish.lisp makes
four locks for them and every use is commented out), a variable
sequence's member table and the lock in sequence.lisp that locks
nothing, and the tables a define-object stores into when it is
evaluated at request time.  The MOP kernel's tables were done on
2026-12-05 (a `:cached` function's answers, a sequence's elements, a
class's instances, the bridges, the lenses, definitions and
amendments): two locks, `gendl-mop::*definitions-lock*` and
`gendl-mop::*cells-lock*`, taken in that order by a thread that holds
both; `gendl-mop/README.md` and "Tables and threads"
in `gendl-mop/source/cells.lisp` are the reference, and the eight
thread checks at the end of `gendl-mop/tests/smoke.lisp` the test.
Cached functions' tables
are synchronized on SBCL, EGCL, ECL and dotcl; on CCL they are sound
from 1.14 on (1.13 and earlier pair keys with other keys' values under
concurrent stores); on Allegro CL 11.0 SMP plain tables took 80 builds
of concurrent stores with nothing lost, and no option was found to ask
for more.

## Mesh booleans: closed meshes as objects, joined and cut by Manifold (2026-11-30)

`geom-base/mesh/source/mesh-solid.lisp`; its opening comment is the
reference.  A `mesh-solid` is a solid given by its surface: `vertices`
and `triangles` (index triples, counterclockwise from outside).  It
answers `polygons-for-ifs`, so every lens draws it and `write-mesh-stl`
writes it, and it answers `volume`, `surface-area`, `closed?`,
`shell-count` and `check` (stl-check's report).  `meshed-object` makes
one of any object Gendl can mesh, `stl-file-mesh` of a binary STL file.

```lisp
(define-object drilled-plate (base-object)
  :input-slots ((hole-radius 3))
  :objects
  ((plate :type 'subtracted-mesh
          :mesh (the blank)
          :other-mesh (list-elements (the holes))))
  :hidden-objects
  ((blank :type 'box :width 80 :length 6 :height 50)
   (holes :type 'cylinder :sequence (:size 4) :radius (the hole-radius) :length 8
          :center (translate (the center) :right (+ -30 (* 20 (the-child index)))))))
```

- `united-mesh`, `subtracted-mesh`, `intersected-mesh`: `:mesh` an
  object, `:other-mesh` an object or a list, `:sections` the facets a
  turn for operands that are not meshes already (`*stl-sections*`, 96).
  An operand is anything that meshes as a closed solid, or a
  mesh-solid; a result is a mesh-solid, so results nest with no further
  meshing.  Ordinary cached slots: set `hole-radius` and the plate is
  cut again when asked.
- Facets, not exact surfaces: flat-faced results are exact (two boxes'
  union to 1e-9), curved ones as near as their facets (a 96-facet
  sphere is 0.18 percent short).  No faces or edges to ask for, no
  fillets, no STEP: those are a B-rep kernel's.
- Refused, with `geom-base:mesh-boolean-error`: an operand that is not
  closed (an uncapped cylinder, a surface, a single face), with what
  the check found; operands of more than
  `*mesh-boolean-max-triangles*` (400,000) triangles between them; and
  any boolean where no engine is loaded.
- The engine is the `manifold-mesh` system, which the `gendl` system
  loads: CFFI calls into Manifold's C binding (Apache-2.0; release
  3.5.5, built by `docker/build-build/build-manifold.sh` into the
  images, `libmanifoldc.so.3` in `/usr/local/lib`).  Loading the system
  opens no library; the first boolean does, and where the library is
  absent (Gendl loaded as a library on a machine without it) only the
  booleans fail, saying so.  One boolean is one call: meshes copied
  out, the result copied back, every foreign object freed before it
  returns, floating-point traps off around it (the library divides by
  zero on its way to right answers, which SBCL and CCL would otherwise
  signal).  Nothing foreign is kept in an object or a saved image.
- A wireframe draws a mesh by its creases (edges turning more than
  `crease-angle`, thirty degrees) and by every edge when it has none;
  hidden lines and X3D come from the triangles.
- The images say `GENDL_MESH_BOOLEANS=manifold`, and
  `regression/geom-base/source/mesh-booleans.lisp` then fails if the
  engine is missing; elsewhere its engine cases answer :ok unasked, so
  one seed serves a Lisp with the library and one without.
- A boolean runs on the calling thread and cannot be cut short from
  Lisp; chains grow (40 holes in a 96-facet sphere leave about 127,000
  triangles), which the hidden-line remover then has to draw.

## OpenSCAD output: primitives, placements and booleans as OpenSCAD's own (2026-11-30)

`(with-format (scad "/tmp/part.scad") (write-the-object part cad-output))`;
`geom-base/lenses/source/scad.lisp` (its opening comment is the
reference) and `geom-base/mesh/source/scad-mesh.lisp`.

- A leaf is written as OpenSCAD's own primitive under a `multmatrix`
  made from the object's center and orientation, for a full turn: a box
  as `cube`, a cylinder or cone as `cylinder` (a hollow one as
  `rotate_extrude` of its wall's section), a sphere as `sphere` (a
  hollow one as the difference of two), a torus as `rotate_extrude` of a
  circle (a hollow one, of a ring), and a `global-polygon-projection`
  whose outline is flat and square to its projection as
  `linear_extrude` of the polygon.
- The mesh booleans are written as `union()`, `difference()` and
  `intersection()` over their operands, each written the same way, so
  the file is OpenSCAD's own program for the part and OpenSCAD does the
  cutting.  Writing asks no engine.
- Anything else that meshes (a partial cylinder, sphere or torus, a
  mesh-solid, a surface that tessellates) is a `polyhedron` of its mesh
  at `*stl-sections*`, its faces turned the way OpenSCAD wants them
  (clockwise from outside, the opposite of STL).  One `$fn` at the top
  of the file gives the primitives the same facets.
- Not expressible, and said so in the file: an open shell (an uncapped
  cylinder, a surface) is written as a polyhedron under a comment that
  it is not a solid; an object with no faces (a curve, a point) is a
  comment only.  The dimensions are numbers: the rules that made them
  are Lisp and are not in the file.
- A child's color is written only when it has one; the tree is nested
  groups, each under a comment with the object's place in the tree.
- `scad-to-png` runs OpenSCAD (it finds `/usr/bin/openscad` on Linux
  now); it starts a program, so it is a developer's function, not for a
  request.  Nothing in Gendl reads SCAD.
- Checked when the lens was written (not in the suite, which has no
  OpenSCAD): fourteen cases written, rendered by OpenSCAD 2021.01 to
  STL and read back with `stl-file-mesh`; each has the volume of
  Gendl's own mesh, and its intersection with that mesh is the whole of
  it, turned and offset placements included.  The suite's test
  (`regression/geom-base/source/scad-writer.lisp`) reads the text for
  the operators each case should hold.
- A hollow torus is written as the ring between two circles on one
  center, which is what the object is: OpenSCAD's solid of it and
  Gendl's mesh have the same volume (1182.66 for radii 12, 3 and 2 at 96
  facets, 1184.35 exact).

## Exact solids: the smlib system, built on NVIDIA's open-source usd-brep (2026-11-30)

`smlib/`; `smlib/NOTICE` says what is whose.  The `smlib` system is
surf's geometry-kernel protocol on SMLib 10, the kernel NVIDIA published
in usd-brep under the Apache License 2.0: NURBS curves and surfaces,
B-rep solids (`box-solid`, `cylinder-solid`, `extruded-solid` and the
rest), the exact booleans (`subtracted-solid`, `united-solid`,
`intersected-solid`, `separated-solid`), fillets, tessellation and the
kernel's native file format.  It has no IGES or STEP translator: asked
for either file, a kernel without the translator signals
`surf:no-file-translator`, an error of its own class that carries the
format and the kernel and says so in its report, the step format's
assembly output included (2026-12-04;
`regression/surf/source/file-translators.lisp`).

- Two halves.  `smlib/kernel/` builds one shared library, `smlib64.so`,
  from the kernel's source (fetched, not kept here: the head of the
  Makefile says how) and the extern-C wrappers beside it; `make check`
  compares the names the Lisp side binds with the names the library
  exports.  `smlib/source/` is the Lisp side.
- The `gendl` system does not depend on it, and loading it opens no
  library.  The images load it (`docker/build-build/build-gendl-image.lisp`)
  and carry the library, built in the image's build stage from one
  pinned usd-brep commit whose archive is checked against a recorded
  sha256 (`docker/build-build/build-smlib-kernel.sh`), at
  `/opt/gendl/gdl/geom-kernel/SMLib10.0.1/` with its notice and license
  beside it.  `start-gendl!` calls `(smlib::initialize)`, the system
  being on `gdl::*features-to-initialize*`; a process that never starts
  Gendl's services calls it itself.  It looks for the
  library (`smlib::library-path`: `smlib::*library-path*`, the
  environment variable `GENDL_SMLIB_LIBRARY`, `geom-kernel/SMLib10.0.1/`
  under the Gendl home, `smlib/kernel/out/` in a source checkout) and,
  finding it, makes this kernel `surf:*geometry-kernel*`.  Not finding
  it, it answers nil and leaves a kernel that needs no library in place:
  Batten, when `batten-kernel` is loaded.
- A kernel holds a native context of its own process.  A saved image
  calls `initialize` when it starts; a kernel made before the save is of
  no use after it.
- A kernel per object: `:geometry-kernel surf:*batten-geometry-kernel*`
  on a curve or a surface computes it on Batten whatever the global
  kernel is.
- One file is written by one kernel, and not by whichever is global:
  the IGES, STEP and native writers ask `surf:writing-kernel`, which
  answers the kernel of the objects being written when that kernel
  writes files (`surf:kernel-writes-files-p`, a list of kernel classes
  and not a method on the kernel, so that asking takes no kernel lock;
  this one does, Batten does not) and the global one otherwise.  Curves and surfaces of
  another kernel in the same file are taken across through their
  B-spline data.  Breps are not: a brep of a kernel of another class is
  refused by name, in a file and as an operand of a boolean
  (`surf:kernel-native-brep`), never handed to a kernel that did not
  make it.
- An operation asked of a kernel that lacks it (a solid on Batten)
  stops with an error that says what to do (`surf::*kernel-remedy*`).
- `GENDL_SOLIDS` in the environment says which kernel with solids a
  process is to have.  The images set `smlib`, and
  `regression/surf/source/writers-kernel.lisp` then fails if the kernel
  is missing; elsewhere its kernel cases answer :ok unasked.  An
  operator who wants a container kept on Batten though the library is
  there sets `GENDL_SOLIDS=none` (or `false`, `0`, `nil`):
  `smlib::initialize`, which is what `start-gendl!` calls, then looks for
  no library, opens none and answers nil.  The switch governs that
  function only: `(make-geometry-kernel :smlib)` still makes the kernel
  in such a process, on request.
  `regression/surf/source/solids-switch.lisp` tests it.
- `regression/surf/source/smlib-solids.lisp` tests the solids
  themselves against answers known in closed form: volumes and areas, the
  faces, edges and edge lengths of plane-faced solids, the booleans of a
  box and a cylinder, a solid written to a native file and read back.
  Each tolerance is stated there with its reason (1e-9 for plane faces,
  1e-5 where a curved face is integrated).  The suite holds no seed of
  numbers the kernel computed: such a seed pins one release's integrator
  and its way of handing out a curve, on one processor.
- The suite is also run by programs built on an earlier SMLib, with a
  kernel of the same class name.  A test here must pass there or stand
  aside there: the curved tolerance above covers that kernel too (it
  comes within 1.8e-6 where this one comes within 2.2e-7), and
  `pegasus-regions.lisp`, whose input file an earlier kernel cannot
  read, compares the format version the kernel writes with the file's
  (`pr-database-version`) and answers :ok unasked where the kernel's is
  the older.
- The bindings are written against UFFI.  On SBCL and CCL the system
  depends on `cffi-uffi-compat`, cffi's implementation of UFFI's
  interface, with the `deref-array` method carried in
  `docker/quicklisp-needs/patches/cffi.diff`; on Allegro CL it depends
  on uffi itself.
- The kernel is not thread-safe.  Every generic function with a method
  on the kernel's class runs under one recursive lock
  (`smlib::*smlib-lock*`, installed by `serialize-kernel-access`), and
  native objects are freed under it.
- Native memory goes back when the Lisp object is garbage
  (`smlib/source/acl-compat.lisp`, 2026-12-03).  On SBCL and CCL the
  finalizer of a native pointer keeps the pointer's ADDRESS, never the
  pointer (one that holds its own object keeps it alive for good: 60 MB
  a thousand box-solids until that date), and only notes the free; the
  notes are worked off under the kernel lock at the next outermost
  kernel call and by `smlib::free-pending-natives`, with no thread of
  its own.  A long-lived process that drops many solids and then stops
  calling the kernel may call that function after a collection.
  `smlib::*natives-freed*` counts the frees done.  What `finalize` is
  given must be the pointer object the caller keeps.  Test:
  `regression/surf/source/smlib-natives-freed.lisp`.
- A sewn solid is checked for being inside out (2026-12-04).  Sewing
  leaves the kernel to say which of a closed solid's two regions is the
  outside, and for some solids it says the inside: a thin ring of
  elliptic section about certain oblique axes has a volume of the right
  size and negative, and a box minus it is the ring.  After a sew that
  succeeds, a brep of exactly two regions is asked the sign of its
  volume (at `smlib::*inside-out-check-accuracy*`, 1e-2) and, when it is
  negative, the two regions change places
  (`smlib::correct-inside-out-brep`, iw-methods.lisp;
  `smlib::*correct-inside-out-solids?*` nil goes without the check,
  which costs about 5 ms on a ring of sixteen curved patches and
  nothing measurable on a box less a cylinder).  The change of places
  is a new entry of the kernel library, `IwBrep_ResetInfiniteRegion`: a
  library built before it has none, and the Lisp side then warns once
  and leaves the solid as it was.  The kernel's own validity check
  finds the outside the way the sew does, so it calls the
  uncorrected solid valid and a corrected one invalid (its
  `assert-valid` message fails); nothing in Gendl asks for that check
  unasked.  Test:
  `regression/surf/source/smlib-sewn-orientation.lisp`, which stands
  aside where the library lacks the entry.
- Like every Gendl system these files are compiled with the float
  reader default at double-float (`gendl-asdf:around-compile`).
  Compiled another way, a literal such as `0.5` reaches the kernel as a
  single-float and solids come out wrong with no error.
- Before a new batch of kernel tests, and before reporting anything
  upstream, check upstream's releases: `make -C smlib/kernel upstream`
  (`smlib/kernel/check-upstream`) compares the release named in the
  Makefile's `SMLIB_ORIGIN` with the newest tag upstream has, read-only
  over https.  When upstream is ahead, read that release's CHANGELOG and
  test on it first: a fault found on an older release may be fixed
  already (one was reported against 1.0.1 on 2026-11-30, eleven days
  after 1.0.2 had fixed it).  The check reports and never fails a build:
  a newer release upstream is not a fault in this tree.  `make check`
  and the image's kernel build run it, and the pipeline's
  `usd-brep-upstream` job, which is allowed to fail, shows a warning for
  as long as upstream is ahead.  `docker/build-build/build-smlib-kernel.sh`
  says how to move to another release.

## A circular reference is an error that names its slots (2026-12-04)

A slot whose value needs itself, directly or through other slots, used
to recurse until the stack ran out, which on SBCL can end the process;
`*compile-circular-reference-detection?*` with
`*run-with-circular-reference-detection?*` caught it only in code
compiled for it, named no slot, and refused two things that are not
circular (a slot whose body calls `call-next-method`, and a function
that calls itself).  Now, with no switch set, it signals
`gdl:circular-reference` under both kernels, with one report:

    Circular reference detected: :A of PAIR -> :B of PAIR -> :A of PAIR
    (each needs the value of the next).

`gdl:circular-reference-chain` is the list of (object message) entries
and `gdl:circular-reference-complete?` says whether it is the whole way
round.

- **Classic kernel** (`%compute-reentrantly%`, base/source/utilities.lisp).
  A demand for a slot the thread is already computing is legal and is
  computed through, as before: `call-next-method` makes one for each
  class, and base-view's center and corner default from each other.
  What is counted is a RUN of such demands, each asked for by the
  computation of the one before (`*notify-cons*` says who asks) with no
  other slot's computation begun between; past
  `gdl:*slot-reentry-limit*` (64; NIL turns the check off) it is
  circular.  The stack used is one turn of the circle and the limit,
  however long the circle is.  The slots of the run are the way round,
  so all are named when there are no more of them than the limit, and
  otherwise the slot and the one that asked.  The run is kept in conses
  on the stack, on that path only: an ordinary demand does and
  allocates what it did.  Without dependency tracking
  (`*run-with-dependency-tracking?*` nil) nothing says who asks; one
  slot's own re-entries are counted and only it is named.
- **The two switches** keep their meaning (both are needed, the first at
  compile time) and now add the FUNCTIONS on the way round to the
  chain; they also give the same error in definitions compiled without
  structural thread safety.  They refuse neither `call-next-method` nor
  a recursive function any more.
- **MOP kernel** (gendl-mop/source/dispatch.lisp).  `circular-message`
  is a `gdl:circular-reference`; every message on the way round is
  named, found by following each computing cell back to the cell that
  asked for it.  `*run-with-circular-reference-detection?*` alone adds
  the functions.  A computing cell's state is the thread computing it,
  so a second thread that asks waits for the value; until this date it
  was told the reference was circular.
- Cost, measured on SBCL 2.6.10 and CCL 1.14 with Gendl loaded from
  source: an ordinary demand runs the code it ran (cold, warm and
  after a set: the same bytes, times within the scatter of the
  machine).  A re-entrant demand, the `call-next-method` case, costs 8
  ns more on SBCL and 53 ns on CCL, and no heap.  With both switches on
  a reference no longer walks or conses (a warm read 32 bytes to 0, a
  cold slot 295 bytes to 262).  The MOP kernel with its switch off is
  unchanged; with it on, 48 bytes more for each slot computed and each
  function called.
- Tests: `regression/gdl/source/circular-reference.lisp` (both kernels,
  the switches, a circle of 200 slots, two threads on one slot) and
  `gendl-mop/tests/smoke.lisp`.
- Not covered: a circle of more slots than the stack holds in one turn
  (some thousands) still runs it out; two threads each computing a slot
  the other needs wait for each other for good, under both kernels.

## A web application as a saved image: make-gdl-app and gwl:run-app-server (2026-12-12)

An application is deployed as an executable built with
`gdl:make-gdl-app`, a dumped Lisp image, not as a Gendl image that loads
its source at start.  For a native image (SBCL, CCL, Clasp) the build
runs in a child Lisp, which reads a script `gdl-app` writes and then
saves itself.  What was added for web applications built this way:

- **`load-systems` and `system-directories`.**  ASDF systems the child
  loads from source, in order, after `pre-load-form` and before
  `application-fasls`.  The child gets ASDF from `gdl:load-quicklisp`,
  clears the ASDF configuration the image was built with (it names
  directories of the machine that built the image), declares the
  image's own systems immutable, finds the `.asd` files in
  `system-directories` (absolute, or under `application-source-home`)
  and compiles into the usual fasl cache; the directories are searched
  in the order given, ahead of any the registry held.  The Lisp that calls
  make-gdl-app loads nothing of the application, and needs no ASDF.  The
  form names ASDF only inside a string read after that call: a Gendl
  image starts without ASDF, and the child reads each form whole before
  it evaluates it.  Refused, before the destination is touched, for any
  other strategy or Lisp.  A system directory that does not exist, and a
  heap size that is not a positive integer, are refused before the
  destination is touched too: with `:overwrite? t` it is deleted next
  (2026-12-13; until then a missing directory was found only after the
  destination had been wiped).
- **`dynamic-space-megabytes`**, SBCL only: the child is started with
  `--dynamic-space-size`, and the script stops when the child did not
  take it (a child that is itself a saved image ignores the option).  An
  executable image keeps the heap size it was saved with and ignores the
  option on its own command line, so this input is the only way to set
  it.  Set it above the memory limit the process runs under: the
  operating system then ends a process that outgrows the limit, which
  whatever started it sees and acts on, where a process whose heap fills
  first stops in SBCL's low-level debugger, alive and answering nothing.
- **`support-folders`**: which of Gendl's support folders are staged
  beside the executable (`:static`, `:sluice-static`, `:geysr-static`,
  `:test-certs`, `:afm`, `:hyphen-patterns`); all six by default.  An
  image started without `afm/` and `hyphen-patterns/` warns at start
  that cl-pdf's directories are missing, and gwl's publishers warn of
  the sluice's: harmless for an application that makes no PDF and
  publishes no sluice.
- **A start function named by a string**: `restart-app-function` (and
  `restart-init-function`) may be `"package:name"`, read in the child
  after the application is loaded, for a caller that does not have the
  application's package.  It is read with `*read-eval*` off and must
  hold one name and nothing else.
- **The script is printed with CL-USER current**
  (`%with-script-syntax`).  It was printed in the caller's package and
  read in CL-USER, so a build started with GDL's package current wrote
  GDL's internal symbols with no package, `gendl::deinitialize` among
  them, and the child stopped with an error before it saved an image.
  The `:asdf-bundle` boot script is printed the same way since
  2026-12-13.
- Test: `regression/gdl/source/make-gdl-app.lisp`, its
  `:saved-image-inputs` and `:saved-image-guards` (exact, nothing built).

`gwl:run-app-server` (`gwl/source/app-server.lisp`; its opening comment
is the reference) is the start function of a web application's image:

```lisp
(defun serve ()
  (gwl:run-app-server :name "moon-shot"
                      :apps '(("/moon-shot" moon-shot:assembly))
                      :warm-up '("/moon-shot")
                      :idle-seconds 0))
```

- It listens on `HTTP_HOST` and `HTTP_PORT` (127.0.0.1 and
  `gwl:*http-port*` when unset), sets `gwl:*developing?*` nil whatever the
  image held, takes `static/` beside the executable (or under
  `GENDL_APP_DIR`) as `gwl:*static-home*`, publishes gwl's standard
  addresses, the `:apps` (`publish-gwl-app`) and whatever the `:publish`
  functions publish, and answers any other address, and a request aserve
  fails or refuses once read, with a plain 404 (a request that is not
  HTTP at all aserve answers 400 itself).  The 404 is the server's
  answer for a request no entity takes (its invalid-request entity), not
  a prefix at "/", so a prefix an application publishes at "/" answers
  there.
- With no `static/` folder (an image built without `:static` in its
  `:support-folders`) no static file is served: `*static-home*` is nil,
  and gwl's static publishers then publish nothing
  (`ensure-static-relative-pathname`).  Until 2026-12-13 they merged
  their folder with nil, which signaled at start on SBCL and published
  the process's working directory at `/static/` on CCL.
- `/_health` answers 503 until the warm-up is done and 200 after, with
  JSON (ready, requests in flight, uptime, idle seconds, each warm-up
  path's status and time); it is not counted as activity.
- The warm-up fetches each `:warm-up` path from the server itself,
  redirects followed, so the first visitor does not pay for what a
  process computes once (an SBCL image's first page took 2 to 5 s), and
  clears the session each fetch made.
- The session reaper is started (`:session-reaper-minutes`, 10).  It
  clears only roots that mix in `session-control-mixin`: a page that
  does not is never reaped, and its sessions stay until the process ends.
- It stops on SIGTERM, on `gwl:stop-app-server`, or after
  `:idle-seconds` (`GENDL_APP_IDLE_SECONDS`) with no request being
  answered and `:busy-function` false; then it runs `:on-stop`, shuts the
  server and ends the process.  On SBCL SIGTERM sets a flag the loop sees
  (exit 0); Clozure CL quits on SIGTERM, so there the shutdown runs from
  CCL's quit hook (exit 143).  Elsewhere SIGTERM keeps the Lisp's meaning.
- Requests are counted by an `:around` method on aserve's
  `process-entity` specialized on the entity class as well as the
  request, so it stands beside the development-mode guard's method
  rather than replacing it; it only passes requests on while no such
  server runs in the process.
- A package made with `gwl:define-package` uses AllegroServe's package:
  a function named `start` defined there IS `net.aserve:start`, and the
  server then cannot start.  Name the start function something else.
- Proved 2026-12-12 in throwaway containers of the Gendl images (SBCL
  2.6.10 and Clozure CL), with no network, by building a small
  application with `load-systems` from GDL's package and running the
  image: built in 6 to 9 s; the SBCL image reported the 2048 MB ceiling
  it was built with; only `static/` staged; health refused, then 503
  during a 3 s warm-up, then 200; the warm-up's session cleared; a page
  minted a session that answered a second request; the plain 404; a
  static file; an expired session cleared by the reaper; SIGTERM ended
  the process within 0.3 s (0 on SBCL, 143 on CCL); an idle image ended
  itself 4 s after its last request.  The make-gdl-app test above matched
  its seed on both.  Not covered: Allegro CL, whose image is made by
  `generate-application` and takes none of these inputs; the other
  Lisps; and no suite test runs the server's loop, since it takes the
  process's server and ends the process.  What it publishes is tested on
  a server of the test's own: `regression/gwl/source/app-server.lisp`.

## The Allegro build of make-gdl-app and its destination (2026-12-28)

- `make!` settles the destination directory (refuses it, or empties it
  under `:overwrite?`) and creates it before any build step.
  `excl:generate-application` refuses a directory that exists unless it
  is given `:allow-existing-directory`, so the Allegro native-image
  build stopped there.  `%allegro-application-options` now adds the
  argument; a caller's own value in `:generate-application-args` wins.
  (Before, a caller could get past the refusal only by passing
  `:allow-existing-directory t` there; now it is the default.)
- No Gendl image runs the Allegro build, so `make-gdl-app-test` checks
  the options list itself (`:allegro-options`), on every Lisp: the
  list, not the call.  Nothing in the suite would notice
  `build-allegro-application!` going back to a list of its own; only an
  Allegro with the application generator can check the call.
- A build that fails after this point leaves the destination half
  written (the generator's files, no image) where it used to leave an
  empty directory; the next call needs `:overwrite? t` either way.
- Run 2026-12-28 on an Allegro CL 11.0 that has the application
  generator, with this file loaded over it: before, "Directory ...
  already exists"; after, the application's files are written; a second
  call without `:overwrite?` is still refused by `make!`; a caller who
  passes `:allow-existing-directory nil` gets Allegro's refusal back.
- STILL OPEN, seen in the same run: the child Lisp that
  `generate-application` starts loads only the application's fasls.
  When those do not bring Gendl with them, the child stops reading the
  post-load form ("Package \"gendl\" not found"), no image is
  written, and `make-gdl-app` reports "nil cannot be converted to a
  pathname" instead of the cause.  A whole Allegro build through this
  object alone has not been seen to work; do not claim it does.

## A bundle application's boot script is read by a plain Lisp (2026-12-27)

For the platforms built as ASDF bundles (ECL, EGCL, dotcl, miricl by
default), `gdl-app` writes `boot.lisp` and a launcher that starts a
plain Lisp on it.  That Lisp may not have GDL's package when it reads
the script, so:

- The script is a series of top-level forms, each read only when the
  ones before it have run: Gendl itself where the Lisp has none,
  `pre-load-form`, the bundles, `post-load-form`, the runtime's start.
  A form may name symbols of a package an earlier form loads; a
  `post-load-form` may name the application's own.
- The script's own variables are CL-USER's, and so are those of the
  form a string hook is written as (`%serialize-hook-form`).
- Every symbol the script needs from UIOP, ASDF, Quicklisp or GDL is
  found at load time by `(find-symbol (string '#:name) :package)`: the
  name gets the case of the Lisp that loads the script.  A literal
  string there is right on an upper-case Lisp only.
- A Lisp that reads the script from its standard input (miricl) goes on
  to the next form when one signals.  The form that loads the bundles
  sets `cl-user::*gdl-app-bundles-loaded*` at its end, and the last form
  starts the runtime only then and only where the GDL package exists;
  otherwise it says on `*error-output*` that the application is not
  started (and leaves with exit code 1 for an application with a
  `restart-app-function`, where UIOP is loaded).  A `pre-load-form` or
  `post-load-form` that signals is not covered: those stay top-level
  forms of their own.

Test: `:boot-script-names`, `:boot-script-plain` and
`:boot-script-unloaded` in `regression/gdl/source/make-gdl-app.lisp`.
The last one evaluates a script's forms in the suite's own Lisp, so its
script has no `restart-app-function`.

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
see geometry immediately.  Since 2026-11-03 it renders IN PROCESS when
zpng is in the image: `gendl-raster` (gwl-graphics/gwl/source/
raster-package, hershey-font, raster-render) has the svg lens write the
drawing to a string, reads its paths (cubic curves flattened), filled
paths (arrowheads) and `<text>` (view titles, dimensions; drawn in the
Hershey simplex stroke font, rotation included), and draws them
anti-aliased into a grayscale PNG -- a three-view sheet in ~0.2 s where
Ghostscript took ~0.5 s and a subprocess.  `gendl-raster:drawing-png`
and `render-svg-png` / `render-svg-coverage` (`:size` for an exact
canvas) are the entry points; without zpng the tool falls back to the
raster formats below.  Regression: `regression/gwl/source/raster.lisp`.
The canvas is a double-float array and everything drawn into it is
coerced to double first: ECL's `pi` is a LONG-FLOAT, and a long-float
that reaches a compiled store into that array lands as garbage (a NaN
that trapped the test on ECL, pipeline 16661, 2026-11-04); `(float pi
1d0)` before any trigonometry that feeds the canvas.  Arguments: `expression` (required),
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
`geom-base/drawing/README-drawing-system.md`.  The raster FORMATS
(`:png`, `:jpeg` of the drawing functions and `with-format`) still
shell out to Ghostscript (`gdl:*gs-path*`, auto-detected in the
images); the in-process path is `gendl-raster` (above), which the
formats could take next.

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
`x3d`, `obj`, `scad`, `a-frame`.  The document formats `html-write`,
`plain-text` and `latex` belonged to `apps/dom`, retired to
`attic/apps/dom` on 2026-11-03 with yadd, which it was built on.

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
