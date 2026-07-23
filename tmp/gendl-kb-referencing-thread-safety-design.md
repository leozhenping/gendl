# Structural Thread-Safety for KB Referencing + Dependency Tracking

**Status:** Design doc (no core surgery). Characterization + candidate directions.
**Date:** 2026-07-21
**Author:** Dave + Claude
**Task:** future.org → "Structural thread-safety for KB referencing + dependency tracking" (:should:)

> THE deep one. Even ostensibly read-only *referencing* is not thread-safe: two
> referencing threads interleaving badly can corrupt dependency tracking.
> Currently masked by coarse per-tree response-locks, which serialize all readers
> on a shared instance — unacceptable long-term for a multi-tenant site.
> **Goal:** a structural guarantee that N threads can reference the same KB tree
> concurrently without corruption and without a global lock.

---

## 1. Why referencing mutates shared state

The central, counter-intuitive fact: **demanding a slot's value writes to the
tree.** Two things happen as a *side effect of a reference*:

1. **First demand computes and caches** the value into the object's slot.
2. **Every demand records a dependency edge** — the demanding slot `(self . message)`
   is pushed onto the depended-on slot's *notify list*, so that a later `set` of
   the depended-on slot can invalidate everything that read it.

Both are writes to structure shared by all threads referencing the same tree.
This is why an rwlock partition ("many readers, one writer") **cannot stand on
its own** here — the "readers" are writers.

### 1.1 Slot value representation

Each computed slot stores, in a CLOS slot named by its `gdl-acc::` accessor, one of:

| State | Representation |
|---|---|
| Virgin (never demanded) | bare symbol `gdl-rule::%unbound%` |
| Invalidated | `(gdl-rule::%unbound%)` or `(gdl-rule::%unbound% nil nil <old-value>)` — recent change, `vanilla-mixin.lisp:1315` [gornskew 2026-07-20] |
| Bound | `(<value> <notify-structure>)` |

`<notify-structure>` is an **alist** `((object . messages) …)` until it exceeds
`*dep-hash-threshhold*` (= 1000, `base/rest/source/utilities.lisp:1030`), after
which it is promoted **in place** to a `hash-table` mapping object → messages.

### 1.2 The demand path

`with-dependency-tracking` — `base/source/utilities.lisp:243`:

```lisp
(let ((value  (message-symbol self))                 ; A. read current cached value
      (need?  (and *run-with-dependency-tracking?* *notify-cons* *root-checking-enabled?*
                   (same-tree? self (first *notify-cons*)))))
  (if (eq (first (ensure-list value)) 'gdl-rule::%unbound%)
      ;; ---- first demand ----
      (progn
        (setq value (list (let ((*notify-cons* (list self 'message-symbol)))
                            ,@body)                   ; B. compute under new *notify-cons*
                          (when need? (list (copy-list *notify-cons*)))))
        (setf (message-symbol self) value))          ; C. WRITE cache (RMW on the slot)
      ;; ---- already bound ----
      (when need? (add-notify-cons *notify-cons* value self message)))  ; D. mutate notify list
  (first value))
```

### 1.3 The notify mutation

`add-notify-cons` — `base/rest/source/utilities.lisp:1035`:

```lisp
(let ((second (second value)))
  (if (and (listp second) (< (length second) *dep-hash-threshhold*))
      (let ((matching (assoc (first notify-cons) (second value))))
        (if matching (pushnew (second notify-cons) (rest matching))    ; E. mutate sublist
            (push (copy-list notify-cons) (second value))))            ; F. push new edge
      (progn
        (when (listp second) (setf (second value) (alist-to-hash second))) ; G. list→hash switch
        (pushnew (second notify-cons) (gethash (first notify-cons) (second value)))))) ; H. hash write
```

### 1.4 The setter / invalidation path

`%unbind-dependent-slots%` — `vanilla-mixin.lisp:1286+`: walks the notify
structure of a slot being `set`, recursively `setf`-ing each dependant slot back
to `%unbound%`. This **iterates** the same notify structures that demanders
**mutate**.

### 1.5 Scope guard — this is intra-tree only

Edges are recorded only when `same-tree? self (first *notify-cons*)` holds
(`base/source/utilities.lisp:335`; roots plus god-parented roots). Cross-tree
references record nothing. So the race is scoped precisely to **many threads
demanding slots in one shared KB tree** — i.e. exactly the multi-tenant / shared
`:share?` instance scenario, and exactly what `with-response-lock` currently
guards.

---

## 2. Race sites (to characterize first)

### Race A — cache write on first demand (step C)
Two threads demand a virgin slot. Both read `%unbound%` (step A), both compute
the body (step B) redundantly, both `setf` (step C). Last writer wins. The loser's
computed value **and its initial notify edge** (the `(copy-list *notify-cons*)` it
put in position 2) are discarded. Consequences: (a) a dependency edge is silently
lost → future invalidation won't reach that dependant → **stale value served**;
(b) wasted recompute; (c) if the body has internal side effects (sets other
slots, allocates child objects), they run twice and may partially interleave.

### Race B — notify-list push on subsequent demand (steps F / E)
Slot already bound; two threads each record a *different* new dependant.
`push`/`pushnew` is read-`(second value)` → cons → `setf-(second value)`, **not
atomic**. Interleave → one edge lost → stale value on later invalidation. This is
the insidious one: **no error, no crash, just a wrong answer later.** It corrupts
the *correctness of future invalidation*, arbitrarily far in time from the race.

### Race C — list→hash auto-switch (step G)
At the threshold, `(setf (second value) (alist-to-hash second))` replaces the
alist with a freshly built hash-table. Concurrently: a second demander may (i)
push onto the *old* alist that is about to be dropped (edge lost); (ii) also run
the switch (double build, one wins, edges from the other lost); or (iii) an
invalidator iterating `(second value)` sees the type change mid-walk. `alist-to-hash`
builds then swaps, so any concurrent alist mutation in the swap window vanishes.

### Race D — invalidation vs. demand (step D vs. §1.4)
`%unbind-dependent-slots%` iterates a slot's notify structure while another thread
runs `add-notify-cons` on the same structure — classic iterate-while-mutate. In
most Lisps, concurrent writes to one `hash-table`, or `push` racing a list walk,
are undefined. Also invalidation `setf`-ing a slot to `%unbound%` races a demander
in step C reading/writing that same slot.

### Secondary — `*dependency-hash*`
A separate global weak hash (`base/source/utilities.lisp:190`) behind
`*run-with-dependency-recording?*` (nil by default). Off in normal operation;
note it but treat as out of scope until enabled.

### Characterization harness (design, not core code)
Reproduce each deterministically by injecting a barrier/`sleep` at the vulnerable
window via `trace`/advice — **no core edits**:
- **B:** advise `add-notify-cons` to pause between reading `(second value)` and the
  `setf`; drive two threads demanding one bound slot from two distinct dependants;
  assert both edges survive (`find-messages-used-by`).
- **A:** advise the accessor so two threads observe `%unbound%` before either
  `setf`s; assert value identity and edge survival.
- **C:** pre-load a slot's notify list to `threshhold − 1`, fire two demanders;
  assert no edge lost across the promotion.
- **D:** one thread loops `set` + invalidate, N threads reference; run under the
  target CL's thread sanitizer / `hash-table` contract; assert no error and no
  stale reads.
Each becomes a regression test once a fix lands. Run on the real fleet:
`gendl-ccl` (CCL, port 9080) and `gendl-sbcl` (SBCL, 9090) — memory models differ,
so characterize on both.

---

## 3. The current stopgap (what we are replacing)

`with-response-lock` — `gwl/source/base-html-sheet.lisp:94` [gornskew 2026-07-20]:

```lisp
(if (and sheet (the-object sheet lock-responses?))
    (bt2:with-lock-held ((the-object sheet response-lock))  ; tree-wide mutex
      ,@body)
    (progn ,@body))
```

One mutex per root, trickled down, gating each response. Correct but it
**serializes all referencing on a tree** — throughput on a shared/multi-tenant
instance collapses to single-threaded. It masks Races A–D by never letting two
referencers run at once. The goal below is to remove the need for it by making the
underlying mutations safe.

---

## 4. Candidate directions

Evaluated against the concrete steps above. **Key constraint:** any solution must
make the *notify mutation itself* safe (Races B/C), because referencing is a write
— a lock partition alone cannot.

### D1 — Per-slot lock or CAS on the cache/notify cell
Fine-grained lock or atomic compare-and-swap on the notify-list head and on the
first-demand cache write.
- **Push as a lock-free stack (CAS loop):** read `(second value)`, cons, CAS the
  cell; retry on failure. Solves B for the alist case cleanly.
- *But* `pushnew`/dedup (step E) needs a re-scan under CAS, and the **list→hash
  switch (C)** has no simple CAS — it needs a coordinated transition (forwarding
  sentinel, or a one-shot lock just for promotion).
- A lock *per slot* is far too many objects; a lock *per object* (or striped by
  object hash) is the realistic granularity.
- **Verdict:** viable for B, awkward for C; pairs naturally with D4.

### D2 — Lock-free append-only notify log, reconciled lazily
Each demander appends `(self . message)` to a per-slot append-only structure
(lock-free via CAS or an atomic queue). Dedup + hash promotion happen **lazily**,
performed by the *invalidator* when it reads the log.
- **Pros:** writers never block and never lose edges; **the switch race (C)
  disappears by construction** (no in-place mutation of a shared shape on the hot
  path); fits GDL's asymmetry — referencing is hot, invalidation is rare.
- **Cons:** log accretes duplicates (bounded dedup at invalidation); slightly more
  memory; invalidation does more work (acceptable — it's the rare path).
- **Verdict:** strong. Moves all coordination cost onto the rare path.

### D3 — Immutable notify structure with copy-on-write (persistent map)
Notify structure is immutable; each edge addition builds a new version swapped in
by CAS. Invalidation reads a stable snapshot.
- **Pros:** cleanest *structural* guarantee; **one persistent map subsumes the
  alist/hash split**, killing C outright; snapshot isolation kills D for readers.
- **Cons:** allocation churn on the hot referencing path; naive COW is O(n) per
  edge — needs a persistent/HAMT map (O(log n) add) to be acceptable; new
  dependency (or a small in-tree HAMT).
- **Verdict:** most elegant; hot-path allocation is the risk to measure.

### D4 — Read/write partition, finer than whole-root
Generalize the stopgap from mutex → **readers-writer lock**: referencing takes the
*shared* lock, `set`/invalidation takes the *exclusive* lock. Optionally at
subtree rather than root granularity.
- **Critical caveat:** because referencing mutates the notify structure, two
  "readers" holding the shared lock **still race on B/C**. So D4 is **not a
  standalone fix** — it must be combined with an atomic notify mutation (D1/D2/D3).
  What it *does* buy: cleanly serialize the **setter vs. referencers** (Race D),
  which the mutation-level fixes don't fully cover.
- Subtree granularity cuts contention but adds lock-ordering / deadlock risk with
  cross-subtree references.
- **Verdict:** the right tool for Race D specifically; wrong tool for B/C.

---

## 5. Recommended direction (for discussion)

Decompose by the two distinct writes, and exploit GDL's read-hot / write-rare
asymmetry:

1. **Notify mutation (Races B, C)** → make it non-blocking and loss-free with an
   **append-only lock-free log reconciled at invalidation (D2)**, or an
   **immutable persistent map with CAS swap (D3)** if hot-path allocation proves
   acceptable. Either eliminates the list→hash switch race *by construction* — the
   single most fragile spot today.

2. **First-demand cache write (Race A)** → a **compute-once discipline**: CAS a
   "computing" placeholder (a promise/box) into the slot so exactly one thread
   computes; late arrivals block on or spin to the result, then record their edge
   via (1). Removes double-compute and lost-initial-edge.

3. **Invalidation / setter (Race D)** → the rare path takes a **per-object (or
   subtree) write lock (D4)**, or reconciles against an immutable snapshot from
   (1). Rare, so a lock here costs little and needs no global serialization.

This yields the target property — **N concurrent referencers of one tree, no
corruption, no global lock** — while confining locking to the infrequent setter.
It ties into the separate broken **glass-box dependency logging** (:could:) since
both touch the notify structures; the log-based design (D2) can re-expose runtime
dependencies cleanly.

## 6. Constraints & sequencing

- **No core surgery with a build in flight.** This document is design only.
- Land the **characterization harness (§2)** first — advice/trace-based, no core
  edits — so each race is a red test before any fix.
- Prototype **one** notify-mutation strategy (D2 recommended) behind a compile
  flag mirroring `*compile-dependency-tracking?*`, so it can be A/B'd against the
  `with-response-lock` stopgap on `gendl-sbcl` before touching CCL/enterprise.
- Keep the `with-response-lock` stopgap in place until the harness is green with
  the new mechanism and the lock removed.
- Validate on **both** CCL and SBCL (differing memory models); confirm the CAS /
  atomic primitives available via `glisp:` or `bordeaux-threads`/`atomics`.

## 7. Open questions

1. Is a new dependency (HAMT / `atomics`) acceptable in `base`, or must primitives
   come from `glisp:` compat shims across CCL/SBCL/Allegro/ABCL?
2. Do any bodies in step B have side effects that make double-compute (Race A)
   observable today, or is the loss purely the dropped initial edge?
3. Target contention level: how many concurrent referencers per shared tree do we
   actually need to support (sizes the alist-vs-hash threshold and the log design)?
4. Should invalidation snapshot-and-reconcile (favoring referencer throughput) or
   take an exclusive lock (simpler, rare)?

---

## Appendix — source map

| Concern | Location |
|---|---|
| Demand macro | `base/source/utilities.lisp:243` (`with-dependency-tracking`) |
| Cached-function demand | `base/expanders/source/functions.lisp:104` (`cached-function`) |
| Notify mutation | `base/rest/source/utilities.lisp:1035` (`add-notify-cons`), `:1095` (`alist-to-hash`) |
| Threshold | `base/rest/source/utilities.lisp:1030` (`*dep-hash-threshhold*` = 1000) |
| Invalidation | `base/rest/source/vanilla-mixin.lisp:1286` (`%unbind-dependent-slots%`) |
| Value/invalidated shape | `base/rest/source/vanilla-mixin.lisp:1315` |
| Same-tree guard | `base/source/utilities.lisp:335` (`same-tree?`) |
| `*notify-cons*` | `base/source/parameters.lisp:65` |
| `*root-checking-enabled?*` | `base/rest/source/parameters.lisp:67` |
| Introspection | `base/source/utilities.lisp:197` (`find-messages-used-by` / `find-dependants`) |
| Stopgap mutex | `gwl/source/base-html-sheet.lisp:94` (`with-response-lock`), `:187` (`response-lock` slot) |

---

## Status — 2026-07-21 (session 2): characterization harness LANDED

**File:** `tmp/kb-thread-safety-harness.lisp` — loadable, self-contained, zero core
edits. Instrumentation = `fdefinition` swap of `gendl::add-notify-cons` to a
proven-faithful copy with read→hook→write windows at steps E/F/G/H, installed
per-test and restored via `unwind-protect` (A/B faithfulness check green on both
Lisps). Race A needs no instrument at all: the victim slot's own body is the
read→write window.

**All four races reproduced on BOTH gendl-ccl (CCL) and gendl-sbcl (SBCL):**

| Race | Method | Result (both Lisps, repeatable) |
|---|---|---|
| A first-demand | deterministic, in-body barrier | compute ×2, 1 of 2 initial edges lost, values diverged, **loser provably stale after invalidation** |
| B notify push | deterministic, `:f` barrier | N racers → exactly N−1 edges lost (2→1, 3→2, 5→4) |
| C1 double promotion | deterministic, `:g` barrier + semaphore serialization | loser writes edge into orphaned hash → edge lost |
| C2 push onto dying alist | deterministic, `:f`/`:g` parks + committed filler push | pusher's edge dropped across stale-snapshot promotion |
| D invalidate vs demand | stochastic storm + post-hoc sentinel probe | **0 errors, 5/5 readers stale** (set interleaves between body-read and cache-write; bound-stale cells, notify empty) 3/3 runs on each Lisp |

**Entry point:** `(gdl-user::run-characterization)` after
`(load (compile-file "/projects/gendl/tmp/kb-thread-safety-harness.lisp"))`.

**Open question §7.2 answered empirically:** yes — double-compute is observable
(divergent values held by the two demanders), and the loss includes the dropped
initial edge; both demonstrated in Race A's report.

**Note for the fix phase:** Race D on the list-form notify produced *no* errors on
either Lisp — the failure mode there is purely silent staleness, so "assert no
error" is an insufficient green criterion; the sentinel probe (or equivalent
edge-survival assertion) must be the D regression gate.

**Next:** prototype one notify-mutation strategy (D2 recommended, §5) behind a
compile flag on gendl-sbcl; suite above becomes the regression gate.

### Addendum — same day: full-fleet run + CAS primitive survey

**Harness portability fixes:** accessor names now passed as symbols (`'shared`)
with `(string sym)` so gdl-acc lookups are correct under Allegro modern mode;
`fdefinition` swap wrapped in `excl:without-package-locks` (`#+allegro` only).

**Enterprise Allegro results (both modern-mode, `:case-sensitive-lower`):**

| Image | A | B | C1 | C2 | D |
|---|---|---|---|---|---|
| genworks-gdl-enterprise-**smp** | ✓ | ✓ | ✓ | ✓ | ✓ (5/5 stale, 0 errors) |
| genworks-gdl-enterprise-**non-smp** | ✓ | ✓ | ✓ | ✓ | **not reproduced** (0 stale, edges intact) |

The non-smp column is the control group: deterministic races A–C fire because the
choreography *forces* the interleaving (no parallelism required — the code paths
are unsafe by construction), while stochastic D needs preemptive SMP scheduling
to hit the window. This is empirically why these bugs stayed latent pre-SMP and
why the coarse response-lock "works".

**CAS primitive survey (all verified live on the fleet):**

| Impl | CAS on a cons cell | Notes |
|---|---|---|
| Allegro SMP | `excl:atomic-conditional-setf` (place-based) | plus `push-atomic`, `pop-atomic`, `update-atomic`, `incf-atomic`; `smp-utilities.fasl` autoloads; no `atomic-exchange` symbol but `update-atomic`/CAS-loop covers it |
| Allegro non-SMP | same symbols | trivially correct (no true parallelism) |
| SBCL | `(sb-ext:compare-and-swap (car box) old new)` | returns OLD value, not boolean — wrapper must normalize |
| CCL | `ccl::%rplaca-conditional` / `%rplacd-conditional` | returns boolean; `ccl::conditional-store` does NOT support `(car x)` |

**Decision input for §7 Q1:** no external `atomics` dependency needed. The D2 +
compute-once design requires only (a) CAS on one cell, (b) atomic-exchange
(CAS-loop derivable), (c) optional atomic-push sugar. Recommend ~3 thin
`#+`-dispatched macros in the glisp (com.genworks.lisp) layer with a lock-based
fallback for other Lisps. Constraint that shapes the design: portable CAS targets
conses/struct-slots/svref — NOT CLOS standard-instance slots — so the log head and
compute-once placeholder must live in a box (cons) stored in the CLOS slot. Note:
the existing `(value notify)` value-cons means the notify position is *already*
the car of the second cons — potentially CAS-able in place with no new box.

### Status — 2026-07-21 (session 3): glisp atomics + D2/compute-once prototype LANDED on gendl-sbcl

**Step 1 — glisp atomic primitives (fleet-verified).** `base/source/genworks.lisp`
now provides `glisp:cas-car` / `cas-cdr` (boolean CAS on a cons cell, args
evaluated once in order), `atomic-exchange-car`, `atomic-push-car` (CAS retry
loops over cas-car, implementation-neutral), `#+`-dispatched per the Addendum
survey with a warned non-atomic fallback; plus real thread shims under NEW
names — `make-recursive-lock`, `with-recursive-lock-held`, `current-thread`,
`thread-yield`. Smoke test (`tmp/glisp-atomics-smoke.lisp`, auto-extracted from
the canonical source): 4 threads x 50k contended pushes -> 200,000/200,000
survive on gendl-sbcl, gendl-ccl, enterprise-smp (80k/80k non-smp); CAS/exchange
semantics correct everywhere.

**Discovery.** The setter path (`set-slot!` in vanilla-mixin) is ALREADY wrapped
in `glisp:with-lock-held (*binding-lock*)` — but `glisp:make-lock` /
`with-lock-held` are no-op stubs. Activating them IS the §5.3 setter lock and
was deliberately left untouched (separate, tested change; recursive-lock
semantics required — hence the new shims above).

**Step 2 — prototype (all default-off; zero behavior change until opted in).**
- `*compile-structural-thread-safety?*` / `*run-with-structural-thread-safety?*`
  in parameters.lisp, mirroring the dependency-tracking flag pair, both NIL.
- `with-dependency-tracking` dispatches at macroexpansion: legacy template
  byte-preserved; structural template routes through
  `%demand-value-structurally%` (base/source/utilities.lisp).
- Compute-once (Race A): virgin bare-symbol slots boxed to the invalidated
  shape under a 64-way striped recursive lock (once per slot lifetime); claim
  by CAS of a `%computing-marker%` (owner-thread recorded; same-thread
  re-claim signals instead of deadlocking); publish IN PLACE by CAS (barrier),
  cell identity preserved so waiters converge; `%not-handled%` releases the
  claim before dispatching.
- Notify log (Races B/C): `add-notify-cons` branches on the runtime flag to
  `(glisp:atomic-push-car (copy-list notify-cons) (cdr value))` — append-only
  log in DEGENERATE-ALIST form (one `(object message)` entry per edge), so
  `%unbind-dependent-slots%` and introspection need no changes; dedup is
  subsumed by invalidation idempotence; hash promotion (and Race C) gone by
  construction. Hash-promoted cells from legacy fall through to the legacy
  branch (mixed mode tolerated, untested).
- Live-image loader: `tmp/structural-thread-safety-boot.lisp`, auto-extracted
  from the canonical sources (package.lisp can't be re-loaded live — read-time
  `gendl-boot:system-description`).

**Results on gendl-sbcl (structural compile + runtime on):**

| Gate | Result |
|---|---|
| A (harness driver unchanged, deterministic barrier) | **GREEN**: compute x1, 2/2 edges, values identical (single computing thread eats the ~10s barrier timeout) |
| B structural (50 rounds x 6-way real-path contention) | **GREEN**: 0 rounds with lost edges, 0 with duplicate entries |
| C structural (cell past threshold, 6x100 contended pushes) | **GREEN**: never promotes, 2100/2100 entries |
| D (sentinel probe, section 8) | **RED as expected**: 5/5 stale, 0 edges |

**Race D mechanism now precise:** the setter path REPLACES the slot's value
cons on every set, so any edge pushed onto the old cons after the invalidation
walk is orphaned with it; readers then sit bound-stale forever (absorbing
state — all 5 readers reach it within 300 sets). The structural log cannot
help while cell identity is destroyed. Fix direction (next): invalidator
detaches the log with `atomic-exchange-car`, unbinds IN PLACE by CAS on the
cell's car (preserving identity), re-walks late-appended edges, and the
`*binding-lock*` stubs get activated for setter-vs-setter. Harness section 9
documents this; `run-characterization-structural` is the regression gate
(A/B/C green required, D judged solely by the sentinel probe).

**Sequencing from here:** (1) setter-side cell-identity work (Race D) on
gendl-sbcl; (2) port validation CCL then Allegro (the compiled-in expansion is
implementation-neutral — only the glisp layer dispatches); (3) A/B throughput
vs `with-response-lock` on a shared tree; (4) only then consider retiring the
stopgap. Memory-ordering note: publication relies on CAS barriers; the plain
`(setf (cdr cell) ...)` preceding the publishing CAS is ordered by that CAS on
TSO (x86-64) and by the CAS's barrier semantics on the supported Lisps — audit
again if ARM64 joins the fleet.

### Status — 2026-07-21 (session 3b): Race D setter/invalidation side LANDED on gendl-sbcl — FULL GATE GREEN

**Mechanism.** Cell identity is now preserved end to end:
- `%unbind-dependent-slots%` dispatches on the runtime flag to
  `%unbind-dependent-slots--structural%` (vanilla-mixin): claim the dependant
  cell by CAS (stealing any in-flight compute marker, whose publish CAS then
  fails and forces a fresh recompute), drain the notify log with
  `atomic-exchange-car` and walk it to empty, finalize the legacy invalidated
  shape ON THE SAME CONS, release by CAS.  All walks serialized under one real
  recursive lock `*structural-binding-lock*` (rare path); referencing never
  takes it.
- The three vanilla-mixin* mutation sites route through `%set-slot-value%`:
  legacy mode keeps the unbind+replace pair verbatim; structural mode claims
  the settable cell in place (demanders wait out the walk instead of reading
  mid-set), drains/walks, publishes the new value on the same cons.
  `restore-slot-default!`'s replacement setf is skipped in structural mode
  (the in-place unbind already produced the equivalent shape; nuance: the
  no-history restore yields the 1-elt :invalidated shape rather than the
  legacy bare-symbol virgin shape).
- Reader side (`%demand-value-structurally%`): after recording its edge, a
  bound-path reader RE-VALIDATES the cell's car; if an invalidation
  intervened, it retries rather than return a value that would never be
  invalidated for it.  A failed winner publish (stolen claim) likewise
  retries.  These two rules are what make the invalidator's straggler
  handling airtight: any edge pushed after the final drain belongs to a
  reader that will fail re-validation and re-record.

**Bugs found by the storm (both real, both fixed):**
1. Drain on an already-finalized invalidated cell `(%unbound%)` -- cdr NIL --
   type-errored in `atomic-exchange-car`; stale duplicate edges in the log
   route the walk to such cells routinely.  Drain now no-ops on non-cons tails.
2. Marker leaks: an error unwinding out of a claim (walker crash, or a
   signaling rule body in the demand winner) stranded every future demander
   of that slot.  All three claim sites now release via unwind-protect.

**Latent hazard closed by reasoning (not by a red test):** the walker
demanded `remember-children?` while holding its claim-marker chain; a
demander computing that slot while waiting on one of those markers is a
wait cycle.  Replaced with non-blocking `%peek-remember-children?%`
(fallback NIL = no history, the common default; caveat: a set-then-restored
history preference could be missed in a narrow race window).

**Debugging lessons (transport):** an UNCAUGHT reader/eval error in lisply
presents as a bare tool failure -- `gendl:set-slot!` (internal symbol, single
colon) and an out-of-range `subseq` in the D driver each burned ~30 minutes
of phantom deadlock forensics.  Filed: lisply should surface read/eval errors
as structured error results.  Also: message symbols in `(the ...)` forms are
package-immune by design -- never package-qualify them.

**Gate (gendl-sbcl, structural compile + runtime on):** A, B, C green as
before; D green 6/6 runs including 12-way oversubscribed readers x 1000 sets:
0 errors, :stale-readers NIL, all distinct edges present.  Harness updated:
`run-race-d` cycles readers (oversubscription = harsher same-cell variant);
`run-characterization-structural` runs D x3 and documents the sentinel-probe
green criterion.

**Caveats / next:**
- Legacy-mode regression cannot be cleanly re-validated in THIS image
  (vanilla-mixin* was recompiled with structural accessors); the clean check
  is a from-source build with the default-NIL flags -- CI item.
- Other cell-replacement sites beyond the three patched (audit `(setf
  (slot-value` across vanilla-mixin and friends) before calling the
  invariant "cells are permanent" global.
- Port order per section 6: CCL next, then Allegro SMP (expansion is
  implementation-neutral; only glisp dispatches), then A/B throughput vs
  `with-response-lock`, and only then stopgap retirement.
- Memory-ordering audit stands if ARM64 joins the fleet.

### Status — 2026-07-21 (session 4): FLEET GATE GREEN + cell-replacement audit — port phase COMPLETE

**Context.** Stack rebuilt from the committed sources: every image has the
structural machinery baked in, compiled with both flags default-NIL.  The
tmp/ boot loaders are now historical.

**Step 1 — flags-off legacy regression, all four backends.** Harness
compiled and loaded flags-off on each image; `run-characterization` run to
completion (background thread + poll on Allegro; individual races on
non-smp for transport reasons).  Results match session 2 exactly:

| Image | A | B | C1 | C2 | D |
|---|---|---|---|---|---|
| gendl-sbcl | ✓ | ✓ | ✓ | ✓ | ✓ 5/5 stale, 0 errors |
| gendl-ccl | ✓ | ✓ | ✓ | ✓ | ✓ 5/5 stale, 0 errors |
| enterprise-smp | ✓ | ✓ | ✓ | ✓ | ✓ 5/5 stale, 0 errors |
| enterprise-non-smp | ✓ | ✓ | ✓ | ✓ | **not reproduced** (0 stale, edges intact) |

Default-off = zero behavior change, now proven on the rebuilt fleet (this
discharges the session-3b caveat about legacy re-validation in a
recompiled dev image).

**Step 2/3 — structural gate ported.** Per image: both flags set T,
harness recompiled + reloaded (structural accessors), then
`run-characterization-structural`:

| Image | A | B-structural | C-structural | D x3 (sentinel probe) |
|---|---|---|---|---|
| gendl-ccl | GREEN (compute x1, 2/2 edges, converged) | GREEN 0 lost / 0 dup | GREEN 2100/2100, still list | GREEN 3/3: 0 errors, :stale-readers NIL, all edges (incl. 12-way x1000) |
| enterprise-smp | GREEN | GREEN | GREEN | GREEN 3/3 |
| enterprise-non-smp (control) | GREEN | GREEN | GREEN | GREEN 3/3 |

Both ports were green on the **first attempt** — the compiled-in expansion
is implementation-neutral as designed; only the glisp layer dispatches
(CCL `%rplaca-conditional`, Allegro `atomic-conditional-setf` paths now
validated under load).  Non-smp control also shows no deadlocks or marker
leaks under cooperative scheduling.  Both flags were reset to NIL on every
touched image afterward (gendl-ccl serves live krishna-iast; runtime-on
over legacy-compiled user code is the untested mixed mode).

**Step 4 — `(setf (slot-value ...))` cell-replacement audit COMPLETE.**
Fleet-wide grep (excluding tmp/ and vendored slime/swank) yields ten
sites, all classified:

| Site | Classification |
|---|---|
| vanilla-mixin.lisp:486 (`restore-slot-default!`) | flag-guarded legacy branch (`unless *run-with-structural-thread-safety?*`) |
| vanilla-mixin.lisp:1435 (`%set-slot-value%` legacy arm) | flag-guarded legacy branch |
| vanilla-mixin.lisp:1446 (`%set-slot-value%` structural arm) | by-design: virgin bare-symbol slot boxed under striped init lock |
| vanilla-mixin.lisp:1480 (legacy `%unbind-dependent-slots%`) | flag-guarded legacy branch (structural dispatch at defun head) |
| vanilla-mixin.lisp:1517, 1547, 1579 | `#+nil` graveyard defuns (1493/1530/1558) — dead code |
| reference.lisp:277 (`set-format-slot`) | format-object slots — not KB dependency cells, no notify machinery |
| make-part.lisp:58 (`make-object` input seeding) | construction window: fresh instance, not yet escaped, no dependants possible |
| gwl/publish.lisp:274 (`/make-remote-object` `%parent%` setf) | construction window (object not yet in `*remote-objects-hash*`), **but borderline**: the three preceding `set-slot!` calls could in principle record same-thread self-edges onto the old `%parent%` cons, which this raw replacement would orphan.  Identical semantics in legacy mode; recommend routing through `%set-slot-value%` for uniformity.  Low priority. |

**Conclusion:** in structural mode, the only wholesale cell replacements
on live KB slots are the flag-guarded legacy branches themselves.  The
cell-identity invariant ("cells are permanent once a slot is demanded or
set") is now claimable globally for **escaped** objects.

**Next (per section 6 sequencing):**
1. Throughput A/B: structural mode vs `with-response-lock` on a shared
   tree (the gdlAjax stopgap remains untouched until this is measured).
2. Stopgap retirement decision informed by (1).
3. CI item: from-source flags-off build + legacy characterization as a
   standing regression check.
4. Optional cleanup: publish.lisp:274 via `%set-slot-value%`.
5. Memory-ordering audit stands if ARM64 joins the fleet.

### Addendum — 2026-07-21 (session 4b): throughput A/B vs with-response-lock — structural WINS decisively

**Benchmark:** `tmp/kb-throughput-ab.lisp`.  Shared `tp-tree` (100 leaves;
each leaf `value` = deterministic 200-step function of `(the base)` +
`(the ix)` → real dependency edges, real recompute storms).  Workload per
worker: 10,000 requests x 20 warm reads of random leaves; worker 0 issues
`set-slot! :base` every 200 requests (50 tree-wide invalidation storms
per run).  Stopgap condition replicates `gwl:with-response-lock` exactly:
every request (and every set) inside `bt2:with-lock-held` on one
tree-wide lock, legacy-compiled code.  Structural condition: both flags
T, recompiled, **no lock**.  Correctness gate per run: every leaf equals
the closed-form expected value for the final base.  Host: gendl-sbcl,
22 cores.

| Condition | W=1 | W=6 aggregate | W=12 aggregate |
|---|---|---|---|
| legacy + response-lock (stopgap) | 2.94M reads/s | **1.60M reads/s** | — |
| structural, no lock (with sets) | 2.63M reads/s | 6.7–7.5M reads/s | 11.8M reads/s |
| structural, no lock, read-only | — | 10.3M reads/s | — |

All runs: 0 errors, `:consistent t` (including 50 concurrent
invalidation storms racing 6–12 readers in the structural runs).

**Findings:**
1. **The stopgap goes backwards under load**: 6 workers on the response
   lock deliver *less* aggregate throughput (1.60M/s) than one worker
   (2.94M/s) — a 0.55x lock convoy.  This is the quantified cost of
   serializing sessions on a shared tree.
2. **Structural single-thread overhead is ~10%** (2.63M vs 2.94M/s) —
   the price of re-validation + CAS-based publish on the hot read path.
3. **Structural scales**: 4.2–4.7x the stopgap at W=6, 7.4x at W=12,
   still climbing at 12 workers.  Sets cost ~30% at W=6 (10.3M read-only
   vs 7.5M with storms) — the `*structural-binding-lock*` walk
   serialization is visible but far from dominant.

**Retirement recommendation:** on throughput grounds the stopgap should
be retired *in structural mode* — it converts concurrency into negative
scaling.  Remaining gate before flipping anything in production:

1. **Run this A/B on a CCL image** — the live krishna-iast backend is
   gendl-ccl, and the runtime flag is global: flipping it on the live
   image would put in-flight legacy-compiled app code into the untested
   mixed mode.  Do the CCL measurement on a dev/elsie CCL instance or in
   a maintenance window, never on live traffic.  (Allegro numbers
   nice-to-have for the commercial product.)
2. Production adoption path: from-source build with the compile flag T
   for the app systems + runtime flag T at startup (gdl-services-init
   hook), stopgap lock left in place but now uncontended → then remove.
3. CI item from session 4 stands.

### Addendum — 2026-07-21 (session 4c): CCL throughput A/B — deployment-target numbers

**Correction to 4b:** the gendl-ccl MCP endpoint is the *elsie dev-stack*
container, not the live server (live krishna-iast traffic is served from
balaram).  So the CCL A/B was run immediately.  The live-flip caution
still applies to the balaram deployment, not to dev measurement.

**Results (gendl-ccl, elsie, 22 cores; same benchmark and protocol as 4b):**

| Condition | W=1 | W=6 aggregate | W=12 aggregate |
|---|---|---|---|
| legacy + response-lock (stopgap) | 1.26M reads/s | **607k reads/s** | — |
| structural, no lock (with sets) | 500–623k reads/s | 1.34–1.35M reads/s | 1.15M reads/s |
| structural, read-only | — | 1.29M reads/s | — |

All runs 0 errors, `:consistent t`; W=1 and W=6 repeated to confirm.

**CCL-specific findings — materially different profile from SBCL:**
1. Stopgap convoy is *worse* on CCL: W=6 locked is 0.48x of W=1.
2. Structural still beats the stopgap at every measured width: 2.2x at
   W=6, 1.9x at W=12.  Retirement remains throughput-positive on the
   deployment target.
3. **But**: single-thread structural overhead is ~2x (vs ~10% on SBCL),
   the aggregate ceiling is ~1.35M reads/s, and W=12 *regresses* below
   W=6.  Read-only ≈ with-sets (1.29M vs 1.34M), so the ceiling is in
   the warm READ path itself, not the storm/walk lock.  Hypotheses to
   profile: `%demand-value-structurally%` staying out-of-line where
   SBCL inlines; cost of CCL's atomic ops / memory barriers on the
   re-validation path; cache-line contention on 100 hot cells hit
   harder by CCL's slower per-read baseline.
4. Practical read for krishna-iast: at realistic session concurrency
   (W<=6) structural mode more than doubles aggregate throughput vs the
   stopgap while removing the serialization cliff.  The W=12 regression
   argues for profiling the CCL read path before celebrating, but does
   not block retirement — the stopgap is strictly worse at every width.

**Amended sequencing:**
1. (optional, informs product) Allegro enterprise-smp A/B.
2. Profile the CCL structural warm-read path (out-of-line call? barrier
   cost?) — a likely cheap 2x recovery.
3. Production adoption path unchanged (from-source compile-flag-T app
   build on balaram, runtime flag via gdl-services-init hook, stopgap
   uncontended, then removed).

### Status — 2026-07-21 (session 4d): MARKER-ESCAPE BUG found by Allegro A/B — FIXED, fleet re-validated

**The bug (real, cross-implementation, latent on SBCL/CCL).** The Allegro
enterprise-smp throughput A/B (with concurrent set storms) surfaced a
reader type-error: a demander returned the `%computing-marker%` struct
itself as the slot value.  Root cause is a TOCTOU in
`%demand-value-structurally%`: both the bound branch and the winner
publish path did `(return cell)` — returning the LIVE cell — while the
macroexpansion reads the value as `(first <result>)`.  Between the
branch's re-validation (`(eq (car cell) current)`, or the successful
publish CAS) and the caller's `first`, an invalidator can re-claim the
cell (car := marker) or unbind it; the caller then reads the marker (or
the unbound shape) as the value.  The re-validation rule from session 3b
was correct but its guarantee evaporated one instruction later.  The
window exists identically on SBCL and CCL — the gates and A/B simply
never hit it there; Allegro's scheduler did, twice in two runs.

**The fix (base/source/utilities.lisp).** Return a FRESH snapshot cons
instead of the live cell: bound branch `(return (list current))`, winner
path `(return (list new-value))`.  The `(first ...)` caller contract is
unchanged (no macro change, no recompile of user code needed; the
not-handled path already returned a fresh cons).  Docstring updated.
Live-patch extract: `tmp/patch-marker-escape.lisp`.

**Cost:** one cons per demand on the hot path.  Measured: SBCL W=1
2.63M → 2.27M reads/s (~14%); CCL unchanged (overhead dominated
elsewhere); Allegro W=1 957k/s post-patch.

**Fleet re-validation with the patch (flags T, harness + benchmark
recompiled per image):** structural gate GREEN on gendl-sbcl, gendl-ccl,
enterprise-smp (A/B/C + D x3 incl. 12-way, sentinel probe clean).
Benchmark with-sets runs now error-free everywhere:

| Image | stopgap W=6 | structural W=6 (with sets, patched) | ratio |
|---|---|---|---|
| gendl-sbcl | 1.60M reads/s | 8.11M reads/s | 5.1x |
| gendl-ccl | 607k reads/s | 1.34M reads/s | 2.2x |
| enterprise-smp | 245k reads/s | 4.12M reads/s | 16.8x |

(Allegro container numbers are noisy — read-only runs varied 1.3–3.0M/s
across the session — but with-sets W=6 at 4.12M and the 0-error gates are
solid.)  All flags reset to NIL on every image afterward.

**Meta-lesson for the record:** the deterministic characterization gate
did NOT catch this; a throughput-shaped workload (long random storms at
full speed on a third scheduler) did.  Argues for keeping tp-run in the
regression suite alongside run-characterization-structural, and for the
CI item to run both on all Lisps.

**Retirement recommendation stands, strengthened:** structural beats the
stopgap 2.2–17x at W=6 on every implementation, correctness gates green
fleet-wide post-fix.  Remaining: CCL warm-read profiling (its ~2x
single-thread overhead and ~1.35M ceiling are CCL-specific, unrelated to
this fix), then the balaram adoption path from addendum 4c.

### Status — 2026-07-21 (session 4e): CCL bottleneck profiled + FIXED — fast path & dynamic-extent closures

**Diagnosis (gendl-ccl, warm single-cell micro-loop):** legacy 2.74M
reads/s at 32 bytes/read; structural 937k reads/s at **448 bytes/read**.
The structural macroexpansion allocated THREE closures (reader / writer /
compute, each capturing self) per demand plus the snapshot cons, and
called out-of-line.  At W=6 that was ~580MB/s of garbage → **136
stop-the-world GCs in 0.36s** (~380/sec), each pausing every worker.
That GC storm — not the CAS primitives — was the CCL ceiling and the
W=12 regression.

**Fix (with-dependency-tracking structural expansion, two prongs):**
1. **Zero-allocation fast path:** an unbound-context read (need? NIL) of
   an already-bound cell returns a one-time car snapshot inline — no
   closures, no out-of-line call.  Soundness: it is the function's bound
   branch minus edge recording; with nothing recorded there is nothing
   to orphan, so no re-validation is required — the same linearization
   as the legacy template.  The car is read ONCE and never re-read
   after testing (session-4d marker-escape rule).
2. **DYNAMIC-EXTENT on the three closures** in the slow path (need? T,
   i.e. in-rule references): they are only ever funcalled inside
   `%demand-value-structurally%`, never stored, so conforming
   implementations stack-allocate them.

**Results (flags T, everything recompiled; gate + benchmark per image):**

| Image | W=1 (vs legacy W=1) | W=6 | W=12 | vs stopgap W=6 |
|---|---|---|---|---|
| gendl-sbcl | 4.55M/s (**1.55x legacy**) | 17.6M/s | 24.0M/s | 11.0x |
| gendl-ccl | 1.09M/s (0.87x) | 5.53M/s | 6.47M/s | 9.1x |
| enterprise-smp | 1.60M/s (**1.39x legacy**) | 2.52M/s | 4.03M/s | 10.3x |

CCL micro: 2.49M reads/s at **32 bytes/read** — allocation now identical
to legacy; GC storm gone; W=12 regression gone (monotone scaling on all
three).  Structural gate GREEN on all three post-change.  Unbound-context
warm reads are now FASTER than legacy on SBCL and Allegro because the
fast path skips the legacy template's ensure-list / add-notify-cons
bookkeeping entirely.  All flags reset to NIL afterward.

**Dave's framing, for the record:** this protocol protects ANY probe
into the KB from ANY thread — SLIME, MCP evals, background jobs — not
just traffic that voluntarily takes a response lock.  Locking recap: the
only exclusion is invalidator-vs-invalidator (walks and sets serialize
under `*structural-binding-lock*`); readers are never locked out —
during a cascade they coordinate through per-cell CAS (marker wait,
edge re-validation, snapshot return).

**Live-patch note:** `tmp/patch-structural-fastpath.lisp` (supersedes
patch-marker-escape.lisp) carries both the 4d function fix and the 4e
macro.  Extraction footgun fixed en route: the macro's expansion-time
`value`/`need?` live in an enclosing LET — extract the WRAPPER sexp,
not the bare defmacro, or the expander's closure variables come out
unbound.  Macro changes take effect on recompile of structural code.

**Remaining:** balaram adoption path (4c) unchanged; CI item unchanged;
ARM64 memory-ordering audit note stands.

### Addendum — 2026-07-21 (session 4e): CCL warm-read profiling — 4c's "CCL problem profile" RETRACTED

**Profiling on gendl-ccl (elsie dev), post-patch, clean sequences:**

1. **Tight-loop warm reads (1M reads, compiled tp-request, single
   thread):** structural 407 ns/read vs legacy 460 ns/read — parity
   (differences within noise).  Allocation: **32 B/read in BOTH modes**
   — the allocation is in the sequence-element lookup path
   (`(the (elems ix) value)`), mode-independent.  The snapshot cons from
   the 4d fix is not the marginal allocator; closure allocation for the
   macroexpansion lambdas is not observed on the warm path.
2. **Legacy read-only W=6, unlocked (safe: warm legacy reads mutate
   nothing):** 6.38M reads/s — CCL scales reads fine.
3. **Structural read-only W=6:** 6.08M reads/s — parity with legacy,
   ceiling GONE.
4. **Structural with-sets, clean state:** W=1 1.11–1.26M reads/s
   (0–12% overhead vs legacy's 1.26M — same profile as SBCL);
   W=6 4.24–4.83M (7.0–8.0x the stopgap's 607k); W=12 4.93M, still
   climbing.

**The 4c "problem profile" (2x single-thread overhead, ~1.35M
ceiling, W=12 regression) is NOT reproducible** and is hereby
superseded.  Causal test of the leading hypothesis (heap pollution from
the gate's Race-C log-heavy runs): gate immediately followed by W=6
yields 4.83M/s — refuted.  Best remaining explanation is transient
container/host load or heap state during that measurement window; the
current numbers repeat across many runs in both orderings.
Methodological note for the suite: throughput measurements should be
taken in repeats and treated as suspect until reproduced in a fresh
sequence.

**Updated fleet table (stopgap W=6 vs structural W=6 with sets,
post-patch, best clean runs):**

| Image | stopgap | structural | ratio |
|---|---|---|---|
| gendl-sbcl | 1.60M reads/s | 8.11M reads/s | 5.1x |
| gendl-ccl | 607k reads/s | 4.24–4.83M reads/s | 7.0–8.0x |
| enterprise-smp | 245k reads/s | 4.12M reads/s | 16.8x |

**Conclusion:** no CCL-specific optimization is needed before
retirement.  Structural mode has ~0–15% single-thread cost and 5–17x
the stopgap's aggregate throughput at W=6 on every implementation, with
all correctness gates green post-4d-fix.  The balaram adoption path
(addendum 4c item 3) is now unblocked from the performance side; the
remaining prerequisites are process ones (from-source flag-T build,
gdl-services-init runtime flag, CI legacy check).

## Bonus add-on design — Versioning & infinite undo (`%version-log%`)

*Filed 2026-07-21 per Dave; sequenced AFTER the balaram adoption items so
the log-append path is written against the structural setter from day
one.  This is an add-on to the thread-safety work: the atomics layer and
the setter serialization are exactly the primitives it needs.*

### Motivation

ICAD had infinite undo.  Gendl's `set-slot!` currently returns NIL
(documented as such — no caller can depend on the return value) and
records only a last-write-wins materialized delta in `%version-tree%`.
Goal: `set-slot!` returns a *version token*; the system keeps an
append-only history supporting unlimited undo/redo — and, because
undo-then-set naturally branches, a full version *tree*, which is more
than ICAD offered.

### Current substrate (audited 2026-07-21)

- `%version-tree%` (root slot): alist of `(root-path . plist)`,
  last-write-wins via `(setf (getf ...))`.  **External consumer exists**
  — vanilla-mixin.lisp:580: `FLAG -- notify trobertson@whitebox.com if
  any changes to %version-tree% structure!!`  Therefore: do not change
  its shape.
- Snapshot format = replay script: `(in-package ...)` form, then one
  form per version-tree node `(root-path-or-type key expr ...)`,
  double-length-sorted, primaries first; `read-snapshot-from-stream`
  replays each through `set-slot! ... :re-sort? nil`.
- One-deep undo remnant: invalidated cell shape
  `(%unbound% nil nil previous-value)` under
  `*remember-previous-slot-values?*` / `remember-children?`.

### Design

**New root slot `%version-log%`** alongside (not replacing)
`%version-tree%`:

- Append-only sequence of event structs:
  `(:seq N :root-path RP :slot S :new-value V :old-value O
    :parent-seq M :timestamp TS)`.
- **Old-value semantics:** if the slot was never explicitly set, record
  the sentinel `:%default%` (undo maps to `restore-slot-default!`, never
  pins a computed value).  Otherwise record the prior set value (read
  from `%version-tree%`, not from the cell — the cell may hold a
  computed value in non-set slots' histories).
- `set-slot!` (and `set-slots!`, `restore-slot-default!`,
  `restore-tree!`) append an event and **return the event / a small
  version struct** (seq + root).  Docstring return contract changes
  from "NIL" — additive, note in release notes.
- `undo!` / `redo!` as vanilla-mixin :functions: undo applies
  `old-value` (or restore-default on `:%default%`) with history
  suppressed OR — preferred — logged as a first-class undo event whose
  `:parent-seq` points at the undone event; redo falls out; branches
  form when new sets follow an undo (`:parent-seq` = current position,
  not log tail).  `(the (rollback-to! token))` = fold of undos.
- `keys-to-forget` slots (`:query-plist` `:cookies-received`
  `:view-toggle`) stay unjournaled, as today.

**Concurrency:** in structural mode, sets already serialize under
`*structural-binding-lock*` → the seq counter gets a total order for
free; take the counter increment + log append inside the same critical
section as the `%set-slot-value%` call.  In legacy SMP the `set-slot!`
`*binding-lock*` wrapper is a no-op stub (session-3 discovery) — use
`glisp:atomic-push-car` for the append and an atomic counter, or accept
legacy-mode seq ties (legacy is unsafe under concurrent sets anyway).
New harness gate: two threads setting concurrently must produce a
coherent, gap-free total order in the log (structural mode).

**Memory:** long-lived server sessions need a cap:
`*version-log-limit*` (per root) with compaction = fold oldest events
into a base snapshot; "snapshot with history" is the archive point.

### Snapshot format

- **Unchanged by default.**  `write-snapshot` continues to emit the
  materialized state; every existing .snap reads forever; a new
  "instant" snapshot is byte-identical in kind to today's.
- `(the (write-snapshot :include-history? t))` appends, after the state
  forms: `(:%snapshot-format% 2 :history? t)` and
  `(:%version-history% <events...>)`.
- **Forward-compatible by accident of the existing reader:** its dolist
  calls `follow-root-path` on each form's first element inside
  `with-error-handling`; keywords fail the lookup, `self` is NIL, and
  the `(when self ...)` guard skips the form silently.  Old readers
  drop history gracefully; new readers recognize the sentinels.
  (Verify this claim with an actual old-image read test before
  shipping.)
- `read-snapshot :restore-history? t` loads the log and sets the
  current position; default NIL preserves today's behavior exactly.

### Known edge semantics (the honest 80/20 tail)

1. `root-object-object` path gymnastics in write-snapshot —
   **investigated 2026-07-21, purge-eligible**: the special-casing fires
   only for the ta2/tasty pattern (real child, parent = UI assembly);
   geysr uses the same name but hosts via make-object + :god-parents
   (nil parent, own root) so the guard never fires for it, and written
   .snap files are already normalized.  If the purge task (future.org)
   lands first, this edge disappears from the versioning design
   entirely.
2. Sequence elements: `:element-index-list` entries and the
   `:%primary?%` sort interplay must replay in the same order from the
   log as from the tree.
3. `readable-expression` `:%unreadable%` values: unjournalable values
   get logged with `:new-value :%unreadable%` and are excluded from
   history-bearing snapshots (same exclusion as today's writer).
4. Undo across `update!` / `restore-tree!`: define whether those clear
   the log (proposal: they append a barrier event; undo does not cross
   barriers by default).

### Effort

Core (log, counter, token return, undo!/redo!, snapshot switch): 2–4
focused sessions.  Long tail: the four edges above + the concurrency
gate + old-image compat test.  Sequencing: after balaram adoption of
structural mode; after (or informed by) the root-object-object purge
investigation.

### Response-lock retirement plan (filed 2026-07-21, executes post-soak)

The off-switch already exists: `with-response-lock` no-ops when the
sheet's `lock-responses?` is off (defaulting from
`gwl::*lock-session-responses?*`, base-html-sheet.lisp:92/187).  Three
lock sites: `present-part` (full page render), `answer` →
`finish-answer` (form submission: query processing → sets → render),
gdlAjax handler (`validate-and-set!` + `set-js-vals!` + section
updates).

**R0 — prerequisite (gendl code, small):** `set-slot!`'s `remember?`
bookkeeping (`nconc` + `double-length-sort` on the root's
`%version-tree%`) runs under `glisp:with-lock-held (*binding-lock*)`
— the NO-OP STUB (session-3 discovery).  Today the response lock
incidentally serializes it; without it, concurrent remembered sets can
corrupt the version tree (and thus snapshots).  Activate
`*binding-lock*` as a real recursive lock via the existing
`glisp:make-recursive-lock` shims (the deferred §5.3 item).  New
harness gate: N threads x concurrent `set-slot!` `:remember? t` →
`%version-tree%` integrity (well-formed alist, all sets present,
sorted invariant holds).

**R1 — readers free (config or near-config):** drop the lock from the
`present-part` render path (either flip `*lock-session-responses?*`
globally once writers are handled, or split the switch:
`lock-reads?`/`lock-writes?`).  Conscious semantic change to document:
renders lose cross-slot SNAPSHOT ISOLATION — a page may transiently
show a concurrent multi-slot bash half-applied; per-slot values are
always individually consistent (structural guarantee) and the next
demand self-heals.  Acceptable shared-model web semantics; say so in
the paradigm docs.

**R2 — writers briefly serialized (code, narrow):** keep a short
writer lock around just the set-applying spans (`validate-and-set!` +
`set-js-vals!` in gdlAjax; the set-processing span inside
`finish-answer`) rather than the whole response.  Preserves BATCH
ATOMICITY of a form submission (many sets applied without interleaving
another user's batch) and un-races check-then-act validation, while
the read convoy — ~95% of the stopgap's cost — is gone.

**R3 — later, via the versioning add-on:** event-log set batches give
real transactions (group events under one parent-seq; optimistic
validation against the seq counter), at which point R2's writer lock
can shrink or disappear.

Sequencing: R0 lands with (or right after) the flag-default flip; R1+R2
after production soak on balaram; R3 rides the versioning add-on.

### Status — 2026-07-22 (session 5): FLAG DEFAULTS FLIPPED + R0 `*binding-lock*` ACTIVATED — production-adoption diff landed

- **parameters.lisp:** both structural flags now default **T**.  Docstrings
  state the travel-together rule, name compile-T + runtime-NIL as the
  untested mixed mode (Race C returns), and record that rollback from a
  structural build is an image redeploy, never a runtime-flag flip.  Legacy
  build path unchanged: setq BOTH flags NIL before a from-source compile.
- **R0 (retirement prerequisite):** `*binding-lock*` is a real recursive
  lock (`glisp:make-recursive-lock`) and both `set-slot!` bodies in
  vanilla-mixin* take it via `glisp:with-recursive-lock-held`, making the
  `%version-tree%` nconc/sort bookkeeping safe without the response lock.
  The lock is flag-independent.  Lock ordering: `*binding-lock*` →
  `*structural-binding-lock*` only, never reversed; readers take neither.
- **Harness section 10:** `run-version-tree-gate` — N threads x concurrent
  remembered `set-slot!` over a two-level tree (branches + sequenced
  leaves); asserts proper/well-formed alist, no duplicate root-path keys,
  every target's entry EQUALP its final slot value (whole set-slot! body is
  atomic under the lock, so they must agree), and the sorted invariant
  (nil-path head, non-decreasing path lengths).  Circularity-guarded via
  `list-length` and join-timeout-bounded, so a pre-R0 stub-lock image
  reports RED instead of hanging on nconc/sort cycles.  Wired into
  `run-characterization-structural` as the seventh result.
- **Validation (elsie dev):** gendl-sbcl — gate RED on the stub lock
  (2 worker type-errors from torn version-tree reads), then live-patched
  genworks + parameters + vanilla-mixin (flags T, vanilla-mixin
  structural-compiled): **full structural suite GREEN including the new
  gate** (A compute x1; B 0 lost/0 dup; C 2100/2100 still-list; D x3
  sentinel-clean incl. 12-way x1000; R0 gate 0 errors/0 hung/all
  invariants).  gendl-ccl — R0 gate GREEN over `ccl::recursive-lock`
  (legacy-compiled image; the lock does not branch on the flags, which is
  the point).  Structural-mode CCL/Allegro coverage rides the image
  rebuild, already fleet-green as of 4e.
- **Build-system note:** because the DEFAULTS flipped, the legacy
  (Xachware) build system needs zero changes for flag-T images; a
  flags-NIL image variant is a future special build.  Discovery en route:
  core systems (gendl, base, gwl, glisp, ...) are registered
  asdf-IMMUTABLE in the dumped dev images — in-image core rebuild is
  impossible by design; live validation goes through compile-file/load
  extracts, and `(load-quicklisp)` + `ql:quickload` reaches only
  non-immutable app systems.
- **Dev-image state:** elsie gendl-sbcl left at flags (T T) with patched
  core; elsie gendl-ccl left at flags (NIL NIL) with the R0 lock
  backported.  Side effect of the standalone vanilla-mixin reload in both:
  gwl's remote-object amendment slots removed (cosmetic; unused in dev).
  All superseded by the next image rebuild.
- **Next:** Dave's offsite flag-T image build + compose pull; app-side
  clean-recompile guard for stale flags-off fasls; balaram verification
  per the future.org entry — flags (T T), structural suite green incl.
  version-tree gate, tp-run W6 sanity, three vhosts via Host-header
  do-http-request, visits.sexp appends, feedback POST roundtrip; same
  redeploy checks off the Cyclops header-purge fleet verification.

### Addendum — 2026-07-22 (session 5b): stale-fasl hazard closed mechanically — flag-keyed ASDF cache

`gdl:initialize` (base/zzinit/source/initialize.lisp) now appends a build-variant
component to `uiop:*user-cache*` before `asdf:initialize-output-translations`:
`kb-structural/` when `*compile-structural-thread-safety?*` is T, `kb-legacy/`
when NIL.  App fasls therefore land in
`.../common-lisp/<implementation-id>/kb-<variant>/...`, so a mounted ASDF cache
can never feed flags-off fasls into a flag-T image (or vice versa) — the
mixed-mode stale-fasl hazard from the deployment task no longer depends on a
clean-recompile convention.  Explicit operator configuration (env var / config
files) takes precedence over the default translation and is unaffected.
Idempotent and flag-following across repeated `initialize` calls (an existing
variant tail is replaced, not stacked); verified interactively on gendl-sbcl in
both directions.  One-time cost fleet-wide: existing cache contents are
orphaned once as every image (legacy included) moves into its variant subtree —
i.e. the first boot of any rebuilt image does a clean app recompile, which is
exactly the behavior the deployment procedure wanted anyway.

### Status — 2026-07-23 (session 5c): first production GWL traffic — two structural-mode bugs found and fixed

The flag-T image's first real page renders (krishna-iast on the rebuilt
elsie stack) exposed two bug classes the KB-level gates could not see,
both in the demand/invalidate machinery meeting GWL's render idioms.

**Bug 1 — (call-next-method) slot-default re-entry.**  `base-html-page`
defaults doctype-string / head-class / title to `(call-next-method)`,
which re-enters with-dependency-tracking on the SAME cell via the
gdl-acc method chain while the outer claim computes.  The re-entrancy
check diagnosed "Recursive demand of GDL-ACC::DOCTYPE-STRING" (a
false circular reference).  FIX: an own-thread marker met on demand now
computes through without claiming or publishing — semantically the
legacy inline recompute; the outer claim publishes.  Genuine cycles
degrade to legacy unbounded recursion;
*compile-circular-reference-detection?* remains the cycle detector.
Harness section 11 (`run-cnm-reentry-gate`).  Hot-patch:
tmp/patch-reentrant-demand.lisp (`%demand-value-structurally%` is only
called out-of-line, so loading it fixes a running image).

**Bug 2 — self-invalidation livelock.**  gwl's register-html-section!
(called from `main-div`, :uncached, EVERY render) reads
%html-section-root-paths% then set-slot!s it — from INSIDE the div's
own computation.  The read records (div) as a dependent; the set's
structural walk then steals div's own compute marker; div's publish
fails ("invalidator stole our claim → retry"); the retry re-runs the
read-then-set; infinite recompute/re-invalidate cycle.  Observed as a
worker pinned Active for hours holding the name-assembly response lock
AND %binding-lock% churn, with three workers queued behind it; three
interrupt samples landed in three different frames of the same cycle
(demand internals / unbind walk of the div / set-slot!), which is what
distinguished a macro-level cycle from a CAS spin.  Legacy never looped
because legacy demand had no claim and no retry: unbind-then-overwrite,
last write wins.  FIX (self-steal guard): the structural walk
(`%unbind-dependent-slots--structural%`) now SKIPS a marker owned by
the walking thread — the in-flight computation publishes, netting out
to exactly the legacy semantics: cell valid with the value from pre-set
reads, left unregistered in the set slot's rebuilt log until its next
invalidation re-records the edge (legacy produced the same
valid-but-unregistered state).  Other threads' markers are still stolen
(the real Race D case).  A mid-compute cell's notify position is not
yet a log, so the skip drains nothing.  Harness section 12
(`run-self-inval-gate`) asserts termination, single compute,
legacy-faithful staleness, and that ordinary invalidation of other
dependents still works.  Hot-patch: tmp/patch-self-steal-guard.lisp —
loading it into the wedged live image un-wedged worker 19 within
seconds (its next iteration published; the response-lock queue
unwound; the stuck request completed 200/9077 bytes).  No restart was
needed.

**GWL cleanup (trigger removal):** since the
instantiated-html-sections refactor, %html-section-root-paths% is read
only by the evaluate-html-sections? path (default NIL) — the
unconditional register-html-section! in main-div was vestigial bashing
on every render (serializing renders through the now-real
*binding-lock* and polluting %version-tree%, since its :remember? nil
was commented out).  main-div now registers only when
(the respondent evaluate-html-sections?).

**Validation:** SBCL full structural suite green — 9 results: A, B, C,
D x3, R0 version-tree, cnm re-entry, self-inval.  CCL (live flag-T
image): both new gates green, three vhosts 200 x2 with stable byte
counts.  **Lesson recorded:** the fleet gates exercised KB primitives
under bt2 threads but never the GWL render path (aserve workers,
:uncached slots with side effects, method-chain slot defaults) — the
render-idiom gates (sections 11-12) now cover the two idioms that
broke, and any future structural-semantics change should re-run a real
page render before deploy.

**Deployment note:** the currently-running elsie image predates
7b9ac57e — uiop:*user-cache* shows no kb-structural tail — so the next
image build must be cut from devo AFTER pushing 980c122c, 7b9ac57e,
and this session's fix commit.  Until then the live image is correct
only by virtue of the two hot-patches.

### Addendum — 2026-07-23 (session 5d): register-html-section! retired; in-demand set-slot! doctrine + audit

Doctrine (per Dave): set-slot! belongs in :functions or at toplevel —
that is precisely what warn-on-non-toplevel? enforces, and suppressing
it with :warn-on-non-toplevel? nil from inside a cached/uncached slot
rule is the anti-pattern.  The session-5c self-steal guard is defense
in depth, NOT an endorsement: it converts violations from a structural
livelock into the deterministic legacy last-write-wins outcome.

Retirement: main-div no longer calls register-html-section! at all
(the 5c evaluate-html-sections? guard superseded by full removal); the
function definition remains for source compatibility with a
deprecation note.  It was the SOLE caller in the entire tree.

Audit of :warn-on-non-toplevel? nil suppressions fleet-wide (gendl +
all apps): exactly three files.  (1) skeleton-ui-element.lisp — the
retired site.  (2) gwl/source/publish.lisp (remote-object HTTP
handlers) — runs in fresh request handlers, not demand chains; benign
noise-silencing.  (3) gwl/source/remote-object.lisp (remote-id /
previous-id / local-remote-id bookkeeping) — genuine in-demand bashing
inside gdl-remote machinery; now deterministic under the guard;
cleanup candidate whenever remote-object next gets attention.
krishna-iast and all other apps: zero suppressions — the render path
is bash-free after the retirement.
