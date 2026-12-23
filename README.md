
# Gendl - GENeral-purpose Declarative Language

*Unlocking the power of Knowledge-Based Engineering for the modern era*

## Overview


## 📦 Quick Start with Docker

Get up and running with Gendl in minutes:

1. Clone this repository: `git clone https://gitlab.common-lisp.net/gendl/gendl.git`
2. Navigate to the repository: `cd gendl`
3. Start the Gendl container: `./docker/run`
4. Connect with Emacs: `M-x slime-connect RET 5200 RET` (or whatever swank host port is printed)
5. Start Gendl services: Enter `(gendl:start-gendl!)` in the REPL
6. Open your browser to [http://localhost:9081/geysr](http://localhost:9081/geysr)

That's it! You're ready to start exploring Gendl's capabilities.

See the [Docker section](#docker-continuous-integration-builds) below for more details on running Gendl in Docker.


Gendl™ is a Generative Programming and Knowledge Based Engineering
framework, implementing concepts which date back to the 1980s and
which cutting-edge companies have been quietly using to gain
competitive advantage with mission-critical engineering
applications. These concepts required hundreds of thousands of dollars
investment in hardware and software just a couple decades ago. They
are now at your fingertips as an integral part of the Open-Source
ecosystem, running on commodity consumer-grade hardware.

Gendl allows for high-level declarative, object-oriented problem
solving and application development, including but not limited to the
ability to generate and manipulate 3D geometry. To solve a problem in
Gendl, you formulate it using the `define-object` operator, which
allows you to specify inputs, outputs (`computed-slots`), and child
objects, which then gives the ability to generate a "tree" of objects,
useful for decomposing complexity.

A graphical web-based interface, *geysr*, is available for interacting
with your system as it is developed.

The web-based GUI framework used to make geysr (GWL) is also available
for creating your own custom web-based user interfaces. 

### ✨ Fundamental KBE Features

- **Declarative (non-procedural) Syntax** - Express WHAT you want, not HOW to get it
- **Object and Value Caching** - Automatic runtime memorization for performance
- **Dependency-Tracking** - Values get recomputed only when their inputs change
- **Object-Oriented Design** - Model complex systems as hierarchies of objects
- **Automatic UI Generation** - Create interactive interfaces from your object models

Gendl ships with a full set of wireframe 3D and 2D geometry primitives
along with output *lenses* for standard browser-based viewing and
exchange formats: PDF, SVG, X3D, PNG and DXF, STL for 3D printing,
OpenSCAD, and OpenUSD (`.usda` and `.usdz`).  IGES and STEP are not
among them: those translators are not part of open-source Gendl (see
[Geometry kernels](#geometry-kernels-exact-solids-and-mesh-booleans)
below).

Surfaces and solids come in three layers, described under
[Geometry kernels](#geometry-kernels-exact-solids-and-mesh-booleans)
below:

- **NURBS curves and surfaces** in portable Common Lisp, with no
  native library (the `batten-kernel` system).
- **Booleans on closed meshes**, through the open-source Manifold
  library (the `manifold-mesh` system).
- **Exact solids**: B-rep solids, exact booleans and fillets, through
  the `smlib` system, which is built on NVIDIA's open-source usd-brep
  and its SMLib geometry kernel.

The Gendl Docker images include all three.  IGES and STEP translators
are not part of open-source Gendl; they come with the commercial
Genworks® GDL product.


### Basic Requirements:

 1. Common Lisp: CCL (Clozure CL) or SBCL (the Docker images), or
    Allegro CL (Genworks GDL).  ECL and Evergreen Common Lisp (EGCL)
    load the whole web stack and serve pages as of October 2026, but
    are not yet in the regression runs or shipped as images; the
    LispWorks arms are kept but untested, and the old non-web ports to
    ABCL and CLISP remain as they were.

 2. Quicklisp (available from http://www.quicklisp.org)

 3. Gnu Emacs (recommended Editor/IDE -- native CL Editor/IDEs can
    also be used)

 4. Standard Web Browser. Pick one with WebGL support if possible
    (check [here](http://www.x3dom.org/?page_id=9) and
    [here](http://www.x3dom.org/check/) to check for WebGL browser
    support)

 5. Curiosity, Creativity, and Courage


### Installation

 Gendl ships as Docker images (see
 [Docker Continuous Integration Builds](#docker-continuous-integration-builds))
 or as this source tree.  The prebuilt zip archives and Windows
 installers were retired in September 2026; the last ones remain on
 downloads.genworks.com unchanged.  To run from source, clone this
 repository where Quicklisp finds local projects and load the entire
 system with:

```common-lisp
  (ql:quickload :gendl)
  (gendl:start-gendl!)
  (gwl:announce-server-port) ;; if unsure of port numbers
```

Loading Gendl this way leaves the image's `*read-default-float-format*`
alone: Gendl's own code compiles, reads and prints under its
`double-float` convention (the one The ICAD System shipped with: `0.1`
reads as a double, as Gendl's geometry computes) whatever the global
value is.  The Gendl images Genworks builds set the global to
`double-float` image-wide, so `0.1` at their REPL is a double; to have
the same in an image of your own call `(glisp:set-default-float-format)`,
or bind it around code written for Gendl with
`glisp:with-default-float-format`.

Now you can do a quick sanity check by visiting:

  [http://localhost:9080/geysr](http://localhost:9080/geysr)

in your browser, and trying to instantiate the default assembly tree
(robot) with File -> New  [robot:assembly].

  (adjust port numbers based on output from
  `(gwl:announce-server-port)`)

### Emacs Editor/IDE Support

Slime (Superior Lisp Interaction Mode for Emacs) is recommended 
for developing Gendl applications with Emacs.  

Slime is available by doing `M-x load-file [ret]` in emacs, and
selecting the file `gdl/emacs/gdl.el`. 

`Glime' is our Gendl-specific customizations to Slime (still
experimental). This is implemented both on the swank (Common Lisp)
side of things, and on the slime (emacs) side of things, and can be
loaded with

 ```common-lisp
  (load (compile-file ".../gendl/emacs/glime.lisp"))
 ```

in CL, and

```

  M-x load-file [Ret]  .../gendl/emacs/glime.el
  
```

on the emacs side. 

Although not strictly necessary, the file `.../gendl/emacs/gdl.el` is
also provided and can be used as a starting point or reference for
loading Glime and Gendl into an emacs environment.


### Docker Continuous Integration Builds

 The Continuous Integration for this repository at
 [the common-lisp.net gitlab](https://gitlab.common-lisp.net/gendl/gendl.git) is building 
 docker images for each branch whenever code is pushed. These images are published as
 [genworks/gendl](https://hub.docker.com/r/genworks/gendl) on Docker Hub, tagged
 `<branch>-ccl` and `<branch>-sbcl` (`latest` is `devo-ccl`).  Each tag is
 multi-arch, `linux/amd64` and `linux/arm64`, so a pull gets the native image
 on either kind of host; the per-architecture images are also tagged
 `<branch>-<lisp>-amd64` and `-arm64`.  The arm64 CCL runs on CCL master's
 Linux/arm64 port, which has no CCL release yet; reports of what breaks on it
 are welcome.

 Each image is built from source inside the Common Lisp Foundation's
 implementation image for its Lisp -- `clfoundation/ccl` or
 `clfoundation/sbcl`, from
 [cl-docker-images](https://gitlab.common-lisp.net/cl-docker-images) -- so the
 Lisp in the image is the base image's, named by the
 `org.opencontainers.image.base.name` label.  `docker/Dockerfile` describes
 the build and `docker/build` drives it; a local build needs a checkout of
 the bundled Quicklisp tree beside this one (`GENDL_QUICKLISP_DIR`), and
 `GENDL_IMAGE_PUSH=false` builds without pushing.

 The images also carry two native libraries, each compiled from source
 in the image's build stage from a pinned release whose archive is
 checked against a recorded SHA-256: the geometry kernel library of the
 `smlib` system (built on NVIDIA's open-source usd-brep) and Manifold
 (for the mesh booleans).  See
 [Geometry kernels](#geometry-kernels-exact-solids-and-mesh-booleans).


  Here are instructions which assume you have emacs but not yet Slime:

 1. Install Gnu emacs on your host if it's not already.

 2. In Emacs, do `M-x load-file [Enter]` and specify
    `gendl/emacs/gdl.el` to be loaded. This should set up your emacs
    with Slime (needed to connect to the Gendl swank listener coming
    in the next step). (if you already have Slime loaded into your
    emacs environment, then this step may not be needed).

 3. Invoke the `gendl/docker/run` script in this repository. This will
    spin up a pre-built Gendl image based on CCL (Clozure CL), with
    Swank listening on port 5200 mapped to port 4200 on your docker
    host. At this point, you can do `M-x slime-connect` and connect to
    `localhost` on port `5200`, and you'll be connected and ready to
    start developing with Gendl! (do `(gendl:start-gendl!)` to
    initiate services). 
    
    If you have a ~/genworks/ on your host, this will be mounted and
    linked as /home/gendl-user/genworks/ in the container. You can
    further make symbolic links in the container to your liking, for
    example if you have a `/home/samiam` on your host you might do:
    
       `docker exec -d $cid ln -s /home/gendl-user /home/samiam`

    and then your host emacs and the Gendl container will both see the
    same files under `/home/samiam` so for example `C-c C-k` will work
    as expected in Slime..


### Further Documentation

Also, more detail on operating the emacs environment can be found
in `gdl/emacs/README.txt`.


### Support/Community

* Issues list at https://gitlab.common-lisp.net/gendl/gendl/-/issues (preferred)
* #gendl on libera.chat (irc://irc.libera.chat/gendl)
* @gendl and @genworks on X
* (common-lisp.net mailing list hopefully/possibly coming soon)
* #commonlisp, #common-lisp.net, #quicklisp, #emacs channels on irc.libera.chat

### Training/Coaching

* Genworks would like to begin hosting free Gendl/GDL training
  seminars in Metro Detroit and possibly other locations. Please
  contact [Genworks](http://gen.works) if you are interested in
  being notified of any upcoming seminars.


### Gendl source code Architecture:

Gendl is separated into layered components, some of which depend on
others. Some components also depend on third-party external libraries,
which are currently handled with the Quicklisp system.

At the core "kernel" is the `:gendl` (nickname `:gdl`) package,
implemented with files in the folder `gendl/base/`. This includes the
compiler/expanders for `define-object` and related macros as well as
core primitives such as `vanilla-mixin`.

Including the base, these are the main modules of Gendl:


* `:base` - (gendl/base/) Gendl language kernel for compiling
     declarative object definitions and working with them at runtime.

* `:cl-lite` - (gendl/cl-lite/) For compiling and loading directory
     trees as projects. This can also generate ASDF files, and
     supplements the standard use of asdf and quicklisp.

* `:geom-base` - (gendl/geom-base/) Built-in Gendl 3D and 2D wireframe
      primitives and cartesian coordinate system for basic geometry
      generation and manipulation.  Also closed meshes as objects
      (`mesh-solid`, `meshed-object`, `stl-file-mesh`) and the STL,
      OpenSCAD and OpenUSD output lenses.

* `:manifold-mesh` - (gendl/manifold-mesh/) Mesh booleans by Manifold:
      `united-mesh`, `subtracted-mesh` and `intersected-mesh` on closed
      meshes.  Loaded by the `:gendl` system; it opens the Manifold
      library only when a boolean is asked for.


* `:gwl` - (gendl/gwl/) Generative Web Language, for representing web pages
       using GDL objects, includes Ajax-based web interaction with
       your model.


* `:gwl-graphics` - (gendl/gwl-graphics/) for including graphics
     rendered from geometry object in GWL web pages.

* `:surf` - (gendl/surf/) NURBS curve and surface and brep/boolean
      solids primitives, and the protocol a geometry kernel implements
      for them.

* `:batten-kernel` - (gendl/batten-kernel/) a geometry kernel for
      `:surf` in portable Common Lisp: NURBS curves and surfaces, no
      solids.  Not loaded by the `:gendl` system; the Docker images
      load it.

* `:smlib` - (gendl/smlib/) a geometry kernel for `:surf` with exact
      solids, built on NVIDIA's open-source usd-brep.  Not loaded by
      the `:gendl` system; the Docker images load it and include its
      library.  See
      [Geometry kernels](#geometry-kernels-exact-solids-and-mesh-booleans).

* `:geysr` - (gendl/apps/geysr/) web-based testing, tracking, and
   debugging utility.  In critical-bugfix-only mode since 2026-09:
   new work goes into sluice.

* `:sluice` - (gendl/apps/sluice/) the object browser that succeeds
   geysr, on the modern page machinery (base-html-page,
   viewport-html-div): one to four viewport panes per page, each
   rendering as SVG wireframe, x3dom, or X_ITE -- the latter with a
   WebXR headset seat.  Visit http://localhost:9080/sluice (or
   /sluice-demo for a sample part).

* `:yadd` - (gendl/apps/yadd/) for self auto-documentation.

* `:regression` - (gdl/regression) regression test utilities and tests.


### Geometry kernels: exact solids and mesh booleans

The Surface (`:surf`) package (in the `surf/` folder) holds the
high-level curve, surface and solid primitives.  They define a
protocol (what messages the objects answer), and a *geometry kernel*
does the computing behind it.  `(type-of surf:*geometry-kernel*)` says
which one a running Gendl has.  Open-source Gendl has three sources of
such geometry, and the Docker images include all of them.

**Curves and surfaces with no native library: `batten-kernel`.**
NURBS curves and surfaces computed in portable Common Lisp by Batten,
a Common Lisp port of the NURBS library in NVIDIA's open-source
usd-brep (`licenses/open-source/batten.txt`).  It has no solids.  Load
it with `(ql:quickload :batten-kernel)`; the images have it loaded.

**Booleans on closed meshes: `manifold-mesh`.**  Any closed solid Gendl
can mesh (a box, a cylinder, a cone, a sphere, a torus, an extruded
outline, a solid from the exact kernel, a binary STL file, or another
boolean's result) can be an operand of `united-mesh`, `subtracted-mesh`
or `intersected-mesh`.  The results are closed meshes of facets, not
exact surfaces: flat faces come out exact, and curved ones as close as
their facets (96 a turn by default).

```common-lisp
(define-object plate (base-object)
  :objects
  ((plate :type 'subtracted-mesh
          :mesh (the blank)
          :other-mesh (list-elements (the holes))))
  :hidden-objects
  ((blank :type 'box :width 100 :length 10 :height 60)
   (holes :type 'cylinder :sequence (:size 4)
          :radius 2 :length 12
          :center (translate (the center) :right (+ -30 (* 20 (the-child index)))))))

(the-object (make-object 'plate) plate volume)   ; about 59497.7
```

The booleans are computed by [Manifold](https://github.com/elalish/manifold)
(Apache License 2.0; `licenses/open-source/manifold.txt`).  No Manifold
binary is in this repository.  The images build release 3.5.5 from
source: `docker/build-build/build-manifold.sh` downloads the source
archive, checks its SHA-256 and compiles the library and its C binding
unmodified.  To build it yourself, run
`sh docker/build-build/build-manifold.sh /opt/manifold` (it needs a
C++17 compiler, cmake, make, curl and sha256sum) and put the two
libraries where the system loader finds them, or set
`manifold-mesh:*library-path*`.  The library is opened the first time
a boolean is asked for; without it the booleans signal an error that
says so (`mesh-boolean-available?` tells you beforehand) and
everything else works.

**Exact solids: `smlib`.**  B-rep solids (`box-solid`,
`cylinder-solid`, `cone-solid`, `torus-solid`, `extruded-solid` and the
rest), the exact booleans (`subtracted-solid`, `united-solid`,
`intersected-solid`, `separated-solid`), fillets, NURBS curves and
surfaces, tessellation, and the kernel's native file format.

```common-lisp
(define-object drilled-block (base-object)
  :objects
  ((drilled :type 'subtracted-solid
            :brep (the block)
            :other-brep (the pin)))
  :hidden-objects
  ((block :type 'box-solid :width 20 :length 20 :height 10)
   (pin :type 'cylinder-solid :radius 3 :length 12
        :orientation (alignment :top (the (face-normal-vector :rear))))))

(the-object (make-object 'drilled-block) drilled volume)
;; 3717.2566618..., where the formula 4000 - 90 pi gives 3717.2566611...
```

The `smlib` system is built on NVIDIA's open-source
[usd-brep](https://github.com/NVIDIA-Omniverse/usd-brep), which
includes the SMLib geometry kernel under the Apache License 2.0.
"SMLib" and "USD BRep" are NVIDIA's names; Gendl is not affiliated
with or endorsed by NVIDIA.  `smlib/NOTICE` says which files here hold
adapted parts of NVIDIA's work, and the license text is in
`licenses/open-source/usd-brep.txt`.

- **How the kernel library is obtained.**  No kernel binary and no
  kernel source is in this repository.  The Docker images build one
  shared library, `smlib64.so`, in their build stage:
  `docker/build-build/build-smlib-kernel.sh` downloads the source of
  one pinned usd-brep release (2.0.0 as this is written), checks the
  archive against a recorded SHA-256, and compiles the kernel as
  NVIDIA published it together with the wrappers in `smlib/kernel/`.
  To build it yourself, get that release of usd-brep and run
  `make SMLIB_SRC=<usd-brep>/source/SMLib` in `smlib/kernel/` (the head
  of that Makefile says more; it needs a C++17 compiler, make and
  binutils).  `make check` then compares the names the Lisp side binds
  with the names the library exports.
- **How Gendl finds it.**  `(ql:quickload :smlib)` loads the Lisp side
  and opens no library.  `(gendl:start-gendl!)` then looks for the
  library: in the directory the images install it in, in
  `smlib/kernel/out/` of a source checkout, or wherever the environment
  variable `GENDL_SMLIB_LIBRARY` points.  When it is found, this kernel
  becomes `surf:*geometry-kernel*`; when it is not, Gendl stays on the
  kernel it had and solids signal an error that says what is missing.
  `GENDL_SOLIDS=none` in the environment keeps a process off this
  kernel even where the library is present.
- **Keeping up with upstream.**  `make upstream` in `smlib/kernel/`
  (`smlib/kernel/check-upstream`) says whether usd-brep has a release
  newer than the one this tree builds.  It reads upstream's tags over
  https, reports, and never fails a build; the pipeline runs it as a
  job that shows a warning while upstream is ahead.  Check it before
  reporting a kernel fault upstream: the fault may already be fixed.
- **What it does not have.**  IGES and STEP: asked for either file, a
  kernel without a translator signals `surf:no-file-translator`.  The
  translators come with the commercial Genworks® GDL product from
  [Genworks® International](http://gen.works).

**What is tested, and what is not.**  The exact kernel and the mesh
booleans run in the regression suite on SBCL and CCL in the `amd64`
Docker images on every push, the exact solids against answers known in
closed form.  The `arm64` images are built with both libraries, and no
tests run on them yet.  The booleans and the exact kernel have not
been tried on other Lisps in the open-source pipeline, and the macOS
and Windows library names are declared but untested.  The mesh
booleans refuse an operand that is not a closed solid, and operands of
more than 400,000 triangles between them
(`*mesh-boolean-max-triangles*`).  Their results are meshes, so they
go out as STL, OpenSCAD and the viewing lenses, not as B-rep solids.

**STL and OpenSCAD output** need no kernel library:

```common-lisp
;; binary STL in millimeters; units-scale is how many millimeters one
;; model unit is (25.4 for inches)
(write-mesh-stl (list my-part) "/tmp/part.stl" :units-scale 25.4)

;; what a slicer would want to know: closed shells, open and
;; non-manifold edges, size against a build volume, thin walls
(stl-report-text (stl-check (read-stl "/tmp/part.stl")))

;; the model as an OpenSCAD program: primitives as OpenSCAD's own, the
;; mesh booleans as union(), difference() and intersection()
(with-format (scad "/tmp/part.scad") (write-the-object my-part cad-output))
```

STL covers boxes, cylinders, cones, spheres, tori, anything answering
`polygons-for-ifs`, and breps and surfaces where the geometry kernel
meshes them.  `read-stl` reads binary STL only.  In OpenSCAD output,
shapes with no OpenSCAD primitive of their own (a partial cylinder, a
mesh, a tessellated surface) are written as a `polyhedron`; there is no
OpenSCAD reader.

If you have a different favorite solid modeling kernel, an interesting
project would be to interface the Surface package to it by
implementing the methods in `surf/source/methods.lisp`.


### AI Integration with Claude

Gendl now offers integration with AI assistants such as Claude Desktop
through the **Lisply MCP adapter**. This powerful connection allows you
to:

- Leverage AI to help solve complex engineering problems
- Have Claude write and test GDL code for you
- Have Claude compile & load GDL code for you
- Query the Gendl knowledge base for documentation and examples
- Create a seamless workflow between natural language and generative design

The Lisply MCP adapter is available at
[github.com/genworks/lisply-mcp](https://github.com/genworks/lisply-mcp/)
replete with instructions for integrating with e.g. Claude Desktop.

For reference, the Gendl Lisply backend is by default built into Gendl
as of this version, and its implementation can be found
[here](./gwl/lisply-backend/).



### License

[Affero Gnu General Public License](http://www.gnu.org/licenses/agpl.txt).

The AGPL, has the requirement that you release any derivatives and any
applications compiled with Gendl under AGPL-compatible license (if
distributed at all).

The licenses of the third-party work that Gendl and its Docker images
include are kept in `licenses/open-source/` (`sources.txt` lists
them).  Among them are the Apache License 2.0 texts for Manifold and
for NVIDIA's usd-brep; `smlib/NOTICE` says which files of the `smlib`
system hold adapted parts of usd-brep.


### Proprietary Distribution

For proprietary (closed-source) development and distribution, the commercial Genworks® GDL system (including Gendl™ technology, commercial CL engines, technical support, and IGES and STEP translators) is available from [Genworks](http://genworks.com).

Genworks offers an "AGPL escape clause" for applications which need to keep closed-source code, in the form of a 5% self-reported quarterly royalty. More information and payment gateway for this option will be available at [payments.genworks.com](https://payments.genworks.com).



### Contributing

Genworks may offer AGPL license exception credits or other incentives
as consideration for code contributions (e.g. bugfixes, ports) made
via gitlab merge requests, under the terms of our Contributor's
Agreement. Please contact [Genworks](http://gen.works) for details.


