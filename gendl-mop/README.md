# gendl-mop: Gendl's metaobject kernel

An alternate object kernel for Gendl.  The classic kernel already
rests on the CLOS Metaobject Protocol (MOP): a type is a class of
metaclass `gdl-class`, its messages are slots named in `gdl-acc`, and
its behavior is methods on generic functions.  This kernel takes the
MOP a step further: an object definition is held as metaobjects --
data the running Lisp composes, inspects, amends and replaces -- with
no expansion into `defclass` and `defmethod` and no compile cycle to
change one message.  The `define-object` surface is the same, so
Gendl source reads the same under either kernel.

The classic kernel is the default and nothing in Gendl's own systems
uses this one.  It is system `:gendl-mop`, loaded by the `gendl`
system, and selected per image, file or definition by the kernel
switch `gdl:*kernel*` (below).  `tests/smoke.lisp` passes on Clozure
CL, SBCL and Allegro CL.  The clause vocabulary of the open-source
Gendl is carried, formats and lenses included; no geometry, no web
layer yet.

Written independently, from Rideau's published definitions and the
MOP as specified in *The Art of the Metaobject Protocol*, with the
classic kernel's `base/` read to match its semantics.  No code from
any other object system was consulted or used.

Contents: the thesis · what is where · how the clauses map ·
redefinition at run time · the run-time surface · the kernel switch ·
the bridge · the MAP · trying it · what is not there yet · what the
book changed · sources.

## The thesis: from a second-class object system to a first-class one

François-René Rideau's book *Lambda: the Ultimate Object* (in
progress; see Sources) rebuilds object orientation from two functions
and names the parts precisely.  The vocabulary this kernel is designed
against:

- A **specification** is a partial, modular, extensible description of
  a computation: a function of `self` (the final, late-bound whole)
  and `super` (what the inherited specifications computed so far).
  A **target** is what a complete specification computes once the
  fixpoint over `self` is taken.
- **Mixin inheritance** composes specifications: child over parent.
  Multiple inheritance is mixin inheritance over a linearization of
  the ancestry.  Flavors and CLOS are the "flavorful" lineage, where
  methods cooperate (`call-next-method`) instead of colliding.
- A **prototype** is the *conflation* of a specification with its
  target: one entity that is extended when inherited from and queried
  when a field is read.  A **class** is a prototype for a type.
- Entities are **first-class** when the running program manipulates
  them, **second-class** when only the compiler does.  "Class OO" in
  static languages is second-class; in reflective dynamic languages
  (Lisp, Smalltalk) the line blurs.  Laziness, the book argues, is
  essential to OO, especially with side effects: a target is computed
  at most once, on demand.

Read through this vocabulary, the classic kernel keeps the class
first-class through the MOP and compiles the messages into generated
code.  A `define-object` form is a specification; the macro
(`base/macros/source/define-object.lisp`) expands it into a `defclass`
of metaclass `gdl-class`, one slot per message in the `gdl-acc`
package, and a method per message on a generic function
`gdl-slots::name`, each body wrapped in `with-dependency-tracking`; a
child's inputs become methods on `gdl-inputs::name` specialized on the
parent's class and the child's name.  The body *form* is kept too, in
the class's `message-source` table, so `slot-source` can show it, but
nothing dispatches on it: the behavior is the compiled methods.  To
change one message you re-expand the whole form; `define-object-amendment`
redefines the class with the union of the messages and defines
methods for the new ones, so the defining files of a type are known
only from its methods' source locations.
Laziness and dependency tracking are there, and they are the right
idea; they are just implemented per message by generated code.

Here the specification stays.  Each message of a type is a
`message-spec` metaobject holding its category, its body *as a form*,
and the function derived from that form.  A type's direct slot
definitions **are** its message specs (the metaclass's
`direct-slot-definition-class` says so), so CLOS's own `compute-slots`
gathers, for every message name, the specs along the class precedence
list, most specific first: that list is the message's mixin chain, and
it is all the dispatch a message needs.  An instance's per-message
cells are the target.  `call-next-message` is `super`; `self` is the
fixpoint; an instance can carry specs of its own (`override-message`),
which makes it a prototype in the book's sense; `mix-objects` composes
types at run time without a `define-object`; `ensure-object`,
`amend-object`, `define-message`, `remove-message` edit a live type as
data; `message-source` answers where each contribution to a message
came from.  A lens is a set of specs keyed by two types, and an output
function's chain is collected over two precedence lists.  Even the
linearization is a knob: `*linearization*` picks CLOS's algorithm or
C3, through `compute-class-precedence-list`.

## What is where

| file | holds | MOP hooks used |
|---|---|---|
| `source/package.lisp` | the package: the run-time surface's exports; the surface syntax is gdl's, imported | -- |
| `source/cells.lisp` | the memo of one message on one instance; dependency edges; invalidation | -- |
| `source/specs.lisp` | `message-spec`: category, body form, derived function, flags, origin, documentation; the equivalence test redefinition relies on | -- |
| `source/metaclass.lisp` | `gmop-class`, `message-direct-slot-definition`, `message-effective-slot-definition`, the root class `gmop-object` | `direct-slot-definition-class`, `effective-slot-definition-class`, `compute-effective-slot-definition`, `finalize-inheritance :after`, `slot-value-using-class` and its setf, `slot-boundp-using-class`, `slot-makunbound-using-class`, `validate-superclass` |
| `source/c3.lisp` | C3 linearization as an option | `compute-class-precedence-list` |
| `source/dispatch.lisp` | `send`; input resolution (supplied, `:parameters`, default, trickle-down); cached functions; `set-slot!`, `restore-slot-default!`, `update!`, `slot-status`; conditions | -- |
| `source/bridge.lisp` | the methods on the classic kernel's generic functions (`gdl-slots::`, `gdl-format::`, `gdl-output::`) that make `the`, `write-env` and `write-the-object` reach MOP objects | `ensure-generic-function` |
| `source/children.lisp` | `:objects` as nested specifications; `sequence-aggregate` (`:size`) and `variable-sequence-aggregate` (`:indices`) | -- |
| `source/define-object.lisp` | clause parsing; `ensure-object` over `ensure-class`; reconciliation of live instances; amendments; composition; introspection; the kernel's `define-object` expanders | `ensure-class`, `class-direct-slots`, `class-direct-subclasses` |
| `source/builtins.lisp` | the messages every object answers (the classic kernel's `vanilla-mixin`) and the sequences', attached with `define-object-amendment` | -- |
| `source/lenses.lisp` | `ensure-format`, `ensure-lens`; output functions as specs on (format, type); the kernel's `define-format` and `define-lens` expanders; this kernel's `base-format` | -- |
| `tests/smoke.lisp` | 194 checks of the above, the switch, the bridge and the classic `message-list` included | -- |
| `base/macros/source/kernel.lisp` (in `base/`) | the switch itself: `gdl:*kernel*`, `gdl:register-kernel`, the `:dynamic` deferral, `kernel-make-object`, `kernel-aggregate-p` | -- |

`(slot-value obj 'gdl-acc::foo)` and `(the foo)` are the same call: a
message is a slot whose value is computed on demand through
`slot-value-using-class`.  `slot-boundp` means "memoized",
`slot-makunbound` is a forced `restore-slot-default!`, and `(setf
slot-value)` is `set-slot!`.  Inspectors therefore evaluate what they
show.  The slot is named in `gdl-acc`, where the classic kernel names
its slots, so `format-slot` and `slot-value` spell the same on an
object of either kernel; a keyword will not do, since a slot name may
not be a constant on SBCL.  The message itself is named by the keyword.

## How the clauses map

The grammar is the classic kernel's, read in `base/macros/source/` and
`base/expanders/`; every item may start with a documentation string,
and in `:input-slots` a string may also precede a bare symbol.

| clause | category | behavior |
|---|---|---|
| `:input-slots` `name`, `(name default)`, `... :settable`, `... :defaulting` | `:input` | the value the parent's clause (or `make-object`) supplies, else the parent's `:parameters` plist, else the default; with `:defaulting`, a trickle-down from the nearest ancestor that lists the name wins over the default; with no default, trickle-down then `required-input`.  An input with no default is settable without `:settable` |
| `:computed-slots` `(name expr)`, `... :settable`, `... :uncached` | `:computed` | memoized with dependency tracking; `:uncached` recomputes on every read, its reads charged to the caller |
| `:functions`, `:methods` `(name (lambda-list) body...)`, `(name :cached (lambda-list) body...)` | `:function` | applied, never cached, unless `:cached` (`-eql`, `-eq`, `-=`, `-equal`, `-equalp`): then memoized per argument key in a table that empties when anything the body read changes; `call-next-message` reaches the inherited definition with new arguments |
| `:objects`, `:hidden-objects` `(name :type form :sequence (:size n) / (:indices list) :parameters plist :pass-down (names) :pseudo-inputs (names) :key form ...)` | `:object`, `:hidden-object` | the child (or an aggregate of children) is the memoized value; `:type` defaults to a type named like the child, and must name a MOP type (`cross-kernel-child` otherwise); each `:key form` is a thunk evaluated with `self` the parent and `child` the child, memoized in the child's own cell, so dependencies cross the boundary with no special case and the child survives a change to its inputs; the size or index list is evaluated in the aggregate's own cell, so a change keeps the aggregate and the elements already made; `:pseudo-inputs` become inputs of that instance alone; every object message trickles down |
| `:trickle-down-slots (names)` | class option | union over the precedence list, with the object messages; a name a descendant's type does not define at all is answered by the nearest ancestor that lists it (part/whole defaulting), as in the classic kernel |
| `:documentation plist` | class option | kept on the class, answered by `documentation` |
| `:kernel keyword` | the switch | read by the macro, not by this kernel: which kernel the definition is for (below) |

`:query-slots`, `:sequence (:matrix ...)` and `(:radial ...)` are
refused, as the open-source Gendl refuses them.  The classic kernel's
`define-object-macro-toplevel` extensions are not read.

Message paths read as in the classic kernel, because they ARE the
classic macros: `(the foo)`, `(the (foo 1 2))`, `(the child foo)`,
`(the (segments 2) start)`, `(the (pegs :b))`, `(the-child index)`,
`(the-object obj foo)`, `(the (evaluate key))`, `(the (fn (:apply
args)))`; `list-elements`, `append-elements`, `sum-elements`,
`max-of-elements`, `min-of-elements` take `(the-element ...)`
expressions.  Sequences answer `number-of-elements`, `list-elements`,
`first`, `last`, `(element i)`; `:indices` sequences also `insert!`,
`delete!`, `exists?`, `reset!`.  Elements answer `index`, `aggregate`,
`first?`, `last?`, `next`, `previous`.  Every object answers `parent`,
`root`, `root?`, `name`, `type`, `root-path`, `follow-root-path`,
`children`, `hidden-children`, `leaf?`, `leaves`, `message-list`,
`mixins`, `documentation`, `slot-documentation`, `slot-source`,
`slot-status`, `set-slot!`, `set-slots!`, `toggle-slot!`,
`restore-slot-default!`, `restore-slot-defaults!`, `update!`,
`evaluate`.  `message-list` takes the classic arguments, argument
for argument -- `:category` under the classic names and their
aliases, `:message-type` `:global` or `:local`, `:base-part-type`,
`:return-category?`, `:sort-order`, `:filter` -- so the sluice's
inspector and `describe_object` ask a MOP node what they ask a classic
one (`classic-message-list`, `define-object.lisp`); the instance's own
messages (`override-message`, pseudo-inputs) lead the list as the most
specific.  `slot-documentation` answers in the classic flat shape,
class, string, class, string.

Formats and lenses: `define-format` makes a type whose slots are
inputs and whose functions write to `*stream*`; `define-lens (format
type)` gives `:output-functions`; `with-format (format stream-or-file
. inputs)`, `write-the`, `write-the-object`, `write-env` and
`format-slot` are the classic macros.  An output function is dispatched
on the format's precedence list first and the object's second, as the
classic three-argument methods are, and `call-next-message` reaches
the next lens in that order.  A MOP object may be given a lens under a
CLASSIC format (the test does, under `gdl:base-format`); a classic
object under a MOP format is not supported.  Skins are not carried.

Deliberate differences from the classic kernel:

- `set-slot!` on a message that is not settable is refused with
  `not-settable` (a `gdl:non-settable-slot`), as in the classic kernel
  since 2026-10-29; `gdl:*override-non-settables?*` t warns and sets
  instead, and every attempt is counted in `gdl:*non-settable-sets*`
  and handed to `gdl:*non-settable-set-hook*`.  Here the decision is
  structural: a message's effective slot definition is a
  `settable-message-effective-slot-definition` or a
  `non-settable-message-effective-slot-definition` (metaclass.lisp),
  chosen from its most specific spec at finalization -- every input and
  every `:settable` slot is settable, nothing else -- and `set-slot!`
  dispatches on it (`refuse-non-settable`, dispatch.lisp).
- `children` lists every child in definition order, sequences
  flattened in place; the classic kernel lists singular objects before
  sequences.
- Circular dependencies signal `circular-message` at once: a cell
  being computed has for its state the thread that computes it, and a
  demand for it from that thread is circular.  It is a
  `gdl:circular-reference`, the error the classic kernel signals, with
  the same report, and its `gdl:circular-reference-chain` names every
  message on the way round.  With
  `gdl:*run-with-circular-reference-detection?*` true the functions on
  the way round are named too (the classic kernel wants
  `gdl:*compile-circular-reference-detection?*` at compile time as
  well; nothing is compiled in here).  Without it a `:cached` function
  on the way ends the chain, which then says it is not complete.  The
  classic kernel signals the error only after a run of
  `gdl:*slot-reentry-limit*` demands for slots already being computed,
  since two slots may default from each other there, a special variable
  sending the second pass the other way; here that is circular.
- A demand for a cell another thread is computing waits for that
  thread's value.  Until 2026-12-04 it was signalled as circular.
- A cell is computed by one thread at a time (2026-12-05).  Every
  change of a cell is made holding one lock, `*cells-lock*`: making it,
  taking it to compute it, giving it its value, setting it,
  invalidating it, adding a dependency edge (cells.lisp, "Cells and
  threads").  A read takes no lock: the value sits in the cell's state
  together with the word that says it is a value, so one read has both.
  A value whose cell was invalidated or set while it was being computed
  is not kept as the cell's; the demand asks again.
- The kernel's other tables are changed under a lock too (2026-12-05;
  cells.lisp, "Tables and threads").  What belongs to instances is
  stored into holding `*cells-lock*`: a `:cached` function's table of
  answers, a sequence's elements, a class's table of its instances, an
  instance's own specs (`override-message`).  What belongs to
  definitions is changed holding a second lock, `*definitions-lock*`:
  a definition, an amendment, the removal of a message, a class's
  message table when it is first worked out, the table of bridged
  generic functions, the lenses.  There are two because a definition
  compiles, and under the cells' lock that would stop every thread that
  takes or gives a cell for as long as the compiler ran.  A thread that
  holds both took the definitions' lock first; nothing takes them the
  other way round.  No message body runs with either held: a `:cached`
  answer and a sequence's element are worked out with no lock and
  stored after a second look, so two threads that ask for a new key at
  the same moment may both work it out, and both get the one that was
  stored first.  A single read takes no lock on the Lisps whose tables
  allow a read beside a store (synchronized tables on SBCL, EGCL, ECL
  and dotcl, plain ones on CCL and Allegro CL) and takes the lock on
  any other.  `insert!` and `delete!` on a variable sequence work the
  new index list out from the list as it stands and set it only if no
  other thread has set one meanwhile.  That is what there is: see "What
  is not there yet".
- `update!` keeps a set value and invalidates its dependents; the
  classic kernel unbinds it and sets it again from the root's version
  tree.  The observable result is the same; there is no version tree
  here, so no `write-snapshot`.
- A change of a sequence's size keeps the elements already made (the
  element table is the aggregate's own); the classic kernel keeps the
  aggregate but remakes its elements unless `remember-children?` is
  on, because `standard-sequence`'s `array` slot is recomputed.
- A root's inputs given to `make-object` report `:toplevel` from
  `slot-status` as there, but `restore-slot-default!` on one returns
  to the given value, since the thunk is the supply; the classic
  kernel stores them as set values, so a restore unbinds the slot and
  the next demand runs the default, or fails for a required input.
- Dependency tracking is always on; the `*run-with-dependency-tracking?*`
  and `*root-checking-enabled?*` switches have no counterpart.

## Redefinition at run time

`ensure-object` is the whole of `define-object`: parse the clauses to
spec plists, derive the functions, and call `ensure-class` with the
specs as `:direct-slots` and the existing ordinary slots (the root's
`%cells%` and friends) carried along; `gmop-object` is appended to the
mixins unless one of them brings it, as the classic kernel appends
`vanilla-mixin`.  CLOS reinitializes the class, refinalizes it and its
subclasses, and `compute-slots` rebuilds every message chain.

Then `reconcile-instances` visits every live instance of the class and
of each subclass (held weakly, per class) and, cell by cell, compares
the chain the value was computed under with the new chain by
*source*: same categories, same body forms, same flags.  Unchanged
messages keep their values; changed or removed ones are invalidated
with their dependents.  Reloading a file whose definitions did not
change disturbs nothing; changing one computed slot recomputes exactly
that slot and what read it, across every instance, with no compile of
anything but that one body.  Values given by `set-slot!` survive a
redefinition of their message's formula.

This is the "versioned" strategy among the three Rideau's chapter 6
leaves as an exercise (eager, lazy, versioned), chosen because it
gives interactive development exact answers: what you changed is what
recomputes.  The book notes there is no one-size-fits-all answer; the
comparison function `spec-equivalent-p` is the one place to change the
policy.

An amendment merges clauses: a message the amendment defines leaves
every clause kind it was in, so a computed slot can become a function;
mixins named in the amendment are added to the type's superclasses,
as the classic kernel adds them, with the root kept last so the
precedence list stays consistent (the classic `defclass` fails on that
case).

Message bodies become functions through `*message-compiler*`, by
default `compile`.  The structure of the system never goes through the
compiler: no class, no method, no dispatch is generated as code.  Bind
`*message-compiler*` to an interpreter's lambda coercer and no native
compiler is in the loop at all, which matters for an agent that
defines objects over lisply as data.  (The one exception is the bridge
method a message name gets the first time any MOP definition uses it,
made once through the compiler; see "The bridge".)

A type cannot change kernels in place: CLOS refuses to change a
class's metaclass, so `ensure-object` on a name that is a classic class
signals an error saying so (`(setf (find-class 'name) nil)` first, or
use another name), and a classic `define-object` on a MOP type fails in
`defclass`.

## The run-time surface

```lisp
(ensure-object 'orbit '(base-object)
               '(:input-slots ((semi-major-axis 6778))
                 :computed-slots ((period (orbital-period (the semi-major-axis))))))
(define-message 'orbit :computed-slots 'period-minutes '(/ (the period) 60))
(amend-object 'orbit :functions '((at (anomaly) ...)))     ; define-object-amendment, as a function
(amend-object 'orbit :mixins '(painted))                   ; with a mixin added
(remove-message 'orbit 'period-minutes)
(override-message *this-orbit* :computed-slots :period 5400)  ; this instance only
(make-object (mix-objects 'orbit 'painted) :color :cyan)      ; an anonymous composition
(message-list 'orbit) (message-spec 'orbit :period) (message-source 'orbit :period)
(message-documentation 'orbit :period)                       ; (orbit "doc" ...), the classic flat shape
(describe-messages 'orbit)
(send obj :period) (send obj :at 1.2)                         ; the macros' substrate; reaches classic objects too
(ensure-lens 'svg 'orbit :output-functions '((cad-output () ...)))
(send-output format obj :cad-output)                          ; write-the-object, as a function
```

Everything a macro does here, a function does with quoted data; every
one of these calls is a single `lisp_eval` from an agent, and a spec is
printable, comparable and reconstructible.  `gdl:make-object` makes a
MOP root as it makes a classic one (it dispatches on the metaclass).

## The kernel switch

`base/macros/source/kernel.lisp`; its opening comment is the
reference.  `gdl:*kernel*` names the kernel the four DEFINING macros
expand for -- `define-object`, `define-object-amendment`,
`define-format`, `define-lens` -- and is read at macroexpansion time:

| value | the macros expand to |
|---|---|
| `:classic` (default) | the classic expansion, `%define-object%` and friends |
| `:mop` | one call of `ensure-object`, `amend-object`, `ensure-format` or `ensure-lens` with the clauses quoted as data |
| `:dynamic` | a call of `gdl::define-dynamically` that reads `*kernel*` again when the fasl is LOADED and runs that kernel's expansion then (the classic one through the compiler); `:dynamic` at load time means `:classic` |

Each kernel registers its expanders with `gdl:register-kernel`
(`:classic` at the end of kernel.lisp, `:mop` in `define-object.lisp`
and `lenses.lisp` here); naming a kernel that is not loaded is an
error that says which are.

Three ways to choose, from coarse to fine:

- **an image:** the environment variable `GENDL_KERNEL` (`classic`,
  `mop` or `dynamic`), read by `gdl:initialize` into `*kernel*`; a
  value naming a kernel the image lacks is refused with a warning;
- **a session, a file or a system:** bind or set `*kernel*` around the
  compile or load: `(let ((gdl:*kernel* :mop)) (load "app.lisp"))`,
  or `(setq gdl:*kernel* :mop)` before `(ql:quickload :my-app)`;
- **one definition:** the `:kernel` clause, `(define-object foo (bar)
  :kernel :mop ...)` or `(define-format f () :kernel :mop ...)`, which
  wins over `*kernel*`.

Because the switch is read at macroexpansion, a compiled file is bound
to the kernel it was compiled under; `:dynamic` is the way to compile
once and choose at load time, the run-time switch.  Gendl's own
systems never name a kernel, so they are classic whatever the image's
default; an image built with `GENDL_KERNEL=mop` has classic Gendl
underneath and MOP applications on top.

## The bridge

The reference macros do not switch.  `(the foo)` compiled under either
kernel is `(gdl-slots::foo self)`, a call of the classic generic
function; `write-env` calls `gdl-format::a`, `write-the-object` calls
`gdl-output::cad-output` on `(format object skin)`.  The MOP kernel
gives each of those generics, the first time a MOP definition names
the message, ONE method specialized on `gmop-object` (or, for an
output function, on a `gmop-object` under any format) that forwards to
`send` or `send-output` (`source/bridge.lisp`).  So:

- classic-compiled code reaches MOP objects: the sluice, every lens,
  the REPL, `the-object` from anywhere;
- MOP message bodies are compiled with the classic expansions and
  reach classic objects through the same generics, and `send` on a
  classic object calls its generic function;
- `make-object` dispatches on the metaclass (`gdl::kernel-make-object`),
  `list-elements` and its kin ask `gdl::kernel-aggregate-p`, and
  `with-format` makes its format with `make-object`, so the classic
  macros serve both kernels unchanged.

What does not cross: a MOP object's children must be MOP types
(`cross-kernel-child`, signaled when the child is made), and
dependency edges are recorded within a kernel only -- one tree, one
kernel.

## The MAP

Andrew K. Wolven's Meta-Attribute Protocol (his MAP document,
https://github.com/awolven/adhoc/blob/master/docs/ADHOC-and-MAP.pdf)
is a proposed list of attribute classes for CLOS -- inputs,
attributes, components and their declarations -- implemented, as the
document recommends, on the Metaobject Protocol with attribute classes
as slot-definition classes.  `release-notes/2026-10-26-gendl-and-the-map.org`
is Gendl's account of it: the vocabulary correspondence, where Gendl
departs and why, and where this kernel stands closer than the classic
one.  In short, this kernel's mechanics are the MAP's own -- a message
is a slot (`slot-value`, `(setf slot-value)`, `slot-boundp` mean
what the document says they mean), the attribute classes are
`message-spec` metaobjects, a definition can lose a message -- while
on the one difference of principle, message names that are immune to
package, it stands with the classic kernel.  `tests/map.lisp` checks
the account under each kernel.

## Trying it

A Gendl image carries the kernel (the `gendl` system loads it).  At
the REPL, with the source tree at hand:

```lisp
(let ((gdl:*kernel* :mop))
  (load "<gendl>/gendl-mop/tests/smoke.lisp"))
```

The test prints each check and ends with a tally, and signals if any
failed; it refuses to run under another kernel.  `tests/map.lisp` is
the second test, the MAP account above, and loads under either kernel
(bind `gdl:*kernel*` to `:classic` or `:mop`).  `tests/run.lisp` loads
all three runs and leaves the Lisp with a verdict; the pipeline's
`test-mop-kernel` job runs it in the CCL and SBCL images
(`docker/mop-tests`).  `bench/kernel-costs.lisp` times the two kernels
on one non-geometric source (message sends cold and cached, a deep
chain, a wide tree, invalidation, object creation, memory); its opening
comment says how to run it.  To develop the
kernel itself, hot-load it into a private image of your own
(`(gdl:load-quicklisp)` brings ASDF; `(asdf:load-system :gendl-mop
:force t)` after the base files the switch lives in) rather than one
other people are using.  `source/package.lisp` names the MOP package per
implementation (`ccl`, `sb-mop`, `aclmop`, `clos` for ECL) and
`source/metaclass.lisp` the weak-table keyword; nothing else is
implementation-specific.

## What is not there yet

In the order it would be worth doing:

1. A `base-object` with the geometric messages (center, orientation,
   length/width/height, the local/global transforms), as plain
   `define-object` source in this dialect, with `:defaulting` on the
   dimensions as `geom-base/wire/source/base-object.lisp` has it.
2. The first lane of Gendl's own source ported and run under both kernels on the same
   source (`:dynamic` is made for it).
3. The sluice over a MOP tree, exercised for real: `message-list`
   answers it, the rest of what the inspector asks
   (`slot-source`'s flat shape, `message-list :category :settable-slots`
   if it is asked) is untried.
4. Skins on lenses; `*skin*` as a third dispatch position.
5. Child identity across a change of `:type`, as the classic kernel's
   `*retain-object-identity-on-type-change?*` keeps it with
   `change-class`.
6. Performance: `send` does a hash lookup and a closure chain per
   message, and the bridge adds a generic dispatch and an `apply`.
   The book's chapter 10 gives the plan: a first-class record runs
   fast as a second-class record plus a first-class descriptor, with
   guarded per-call-site caches that a redefinition invalidates.
   `the` could expand, under `:mop`, to an inline cache keyed on the
   class and the message chain identity.
7. Threads: the classic kernel's structural thread safety
   (compute-once claims and an append-only notify log) has no
   counterpart; cells are plain structures whose changes are made under
   one lock for the image, and the kernel's other tables are changed
   under that lock or the definitions' (above).  Handled: a second
   thread that asks for a cell while the first computes it waits; of
   several that ask for a cell with no value in the same instant one
   computes it; and a `:cached` function's answers, a sequence's
   elements and index list, a class's instances, the bridges, the lenses
   and a type's amendments lose nothing to two threads at once.  Not
   guarded: a redefinition beside running demands (definitions wait for
   one another, but a demand that began under the old definition
   finishes under it, and may leave its value in a cell the
   redefinition has just looked at); and two threads each computing a
   cell the other needs wait for each other for good.  The locks and
   the synchronized tables cost time: about twice the time on SBCL for
   a slot that adds two numbers, from the cells' lock; the tables'
   guards added to that, on SBCL, 17 percent to a
   `:cached` call that finds its answer (108 to 126 ns), 43 percent to
   one that does not (308 to 442 ns), and 7 and 13 percent to an
   element of a sequence read and made (239 to 255 ns, 1.50 to 1.69
   microseconds), and nothing measurable to a warm read (80 ns) or a
   set; on Clozure CL only the `:cached` call that does not find its
   answer moved beyond the scatter (2.03 to 2.28 microseconds).  A lock
   for each object, or a compare-and-swap claim as in the classic
   kernel, would cost less; these numbers are the baseline for that.
8. Specs over lisply: `ensure-object` takes plain lists, so an agent
   can define, read back, diff and amend object types over
   `lisp_eval`; a JSON spelling of a spec is a small step.
9. C3 as the default, once Gendl's own source is tried under it.
10. The MAP's attribute classes this kernel lacks (release note
    above): noticers on settable slots, as a flag on a settable
    message's spec run by `set-slot!`; a `:slots` clause for ordinary
    CLOS slots, which `ensure-object` already carries through a
    redefinition, and a `:metaclass` option; multi-dimensional
    `:size` and an `indices` message on elements.

## What the book changed in the design

- The split of specification from target is the whole architecture:
  specs are metaobjects, targets are cells.  Without the split, "make
  it first-class" collapses into "keep the source around", which is
  what the classic kernel's `message-source` table already does.
- `call-next-message` is the `super` argument, not a method-combination
  afterthought; inputs with no default are specs with no function,
  which the chain skips, so a required input is just an empty `super`.
- Nested specifications are the `:objects` clause, read literally: the
  parent's clause is a partial specification of the child, mixed over
  the child's class by instance.  Pseudo-inputs fall out as
  instance-level specs.
- Conflation on purpose: an instance both answers messages and can be
  extended (`override-message`), because the book argues conflation
  increases modularity in first-class OO, while naming it so the two
  roles are never confused in the code.
- Multiple dispatch (chapter 9) as a fold over two linearizations: a
  lens's output function is a chain collected over the format's
  precedence list crossed with the object's.
- Linearization as policy, not fact: the book's case for C3 over the
  CLOS algorithm is one variable away from being tested on real Gendl
  source.
- Invalidation under redefinition treated as code upgrade, with the
  versioned strategy chosen explicitly and the policy isolated.

## Sources

- F.-R. Rideau, *Lambda: the Ultimate Object. Object-Orientation
  Elucidated*, draft, https://fare.tunes.org/files/cs/poof/ltuo.html;
  sources at https://github.com/metareflection/poof (Apache-2.0),
  chapters 2, 5, 6, 7, 9 and 10.
- F.-R. Rideau, A. Knauth, N. Amin, "Prototypes: Object-Orientation,
  Functionally", Scheme and Functional Programming Workshop 2021, same
  repository.
- G. Kiczales, J. des Rivières, D. G. Bobrow, *The Art of the
  Metaobject Protocol*, 1991, for the class-definition and slot-access
  protocols used.
- Gendl's classic kernel, `base/macros/source/`, `base/expanders/source/`,
  `base/source/`, `base/rest/source/`, for the semantics matched here
  and for the switch and the bridge.
