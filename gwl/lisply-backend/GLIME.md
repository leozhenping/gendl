# Glime for Lisply: message lookup and reference checking

Glime is Gendl's extension of SLIME (`emacs/glime.el`, `emacs/glime.lisp`):
in Emacs it completes and documents the messages an object answers and
marks references to messages it does not answer.  The same knowledge is
offered here to a program that has only a Lisp evaluator: two extra
Lisply tools on every Gendl backend, and the Lisp functions behind them
in package `gendl-lisply` (`gwl/lisply-backend/source/glime-tools.lisp`).
No swank is needed, and both object kernels (classic and gendl-mop) are
answered.

## gendl_messages: what an object answers

Every message an object of a type answers -- inputs, computed slots,
children, functions, inherited ones included -- each with its category,
the class that defines it and its documentation.  Messages Gendl's own
classes define (`base-object`, `vanilla-mixin*` ...) are listed by name
only unless `verbose` is true.

- `type`: a type name as written in a define-object (`box`,
  `surf:extruded-solid`, `my-assembly`).
- `form`: instead of `type`, the text of a define-object form.  Its own
  messages are read from the text, its mixins' from the image, so it
  works on a definition not yet compiled.
- `chain`: a reference chain to follow first, messages separated by
  spaces: `"wheel hub"` answers what `(the wheel hub ...)` can be sent
  next.  Each step must be a child whose `:type` is a quoted type name.
- `package`: where names are read (default `GDL-USER`; lower case on
  Enterprise Allegro images).

From Lisp: `(gendl-lisply:gendl-messages :type "box")` answers a list of
plists `(:name :category :defined-in :documentation)`;
`gendl-messages-text` answers the tool's text.

`describe_object` stays the short summary of what a type takes;
`gendl_messages` is the complete list.

## gendl_check: references to messages nobody answers

For every define-object and define-object-amendment in the source, the
first message of each `(the ...)` and `(the-child ...)` is looked up:

- `(the m ...)`: in the object as written (its own sections, and any
  other definition of the same name in the text) and in its mixins as
  this image knows them;
- `(the-child m ...)` inside a child spec: in the child's type and its
  `:pseudo-inputs`.

A finding gives line, column, level and a note.  The level is `info`
unless asked otherwise, because a slot reaching an object by trickling
down from its parent cannot be seen from a definition: a finding is a
hint to look, not an error.  Not checked, and said so: a form whose
mixins the image does not know.  Skipped silently: a child whose
`:type` is computed, quoted forms, comments and strings, and
`(the (evaluate ...))`.

- `text`: the source, or `file`: a path the backend can read.
- `package`: where names are read until an `in-package` in the text says
  otherwise.
- `level`: `info` (default), `warning` or `error`.

From Lisp: `(gendl-lisply:gendl-check text)` answers the findings as
plists `(:line :column :start :end :operator :message :object :level
:note)`, then the forms not checked, then the number of references
checked; `gendl-check-text` answers the tool's text.

## A typical loop

1. Before writing a reference, ask `gendl_messages` for the type (or for
   the form being written, with the chain so far).
2. After writing or loading a file, run `gendl_check` on it and read each
   finding: a misspelled message, a slot that belongs on another object,
   or a value that really does trickle down from a parent (then leave it).
