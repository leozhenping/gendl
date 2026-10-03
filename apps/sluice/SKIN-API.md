# Sluice -- Skin API 1

How a sluice looks is a skin's business, and a skin is one CSS file.
This document is the contract: what a skin may rely on, and what the
sluice promises not to break without a new version number.

It holds for the sluice on its own (`/sluice`, `/sluice-demo`), for any
page built on `sluice:assembly`, and for a page that holds a sluice in
a frame and lays itself out in the same tokens, as the prompt lab does
(`prompt-lab/` in the demos repository): one skin dresses them all.

## 1. What a skin is

A skin is one stylesheet, `static/skin-<name>.css`.  It is CSS only: no
JavaScript, no markup, nothing on the server.  Drop the file into
`apps/sluice/static/` and it is on the Page menu, under Skin, at the
next page; nothing else is edited.  `skin-blueprint.css` and
`skin-plain.css` are two to read and copy.

A skin's whole job is to redefine **tokens**, CSS custom properties
named `--pl-...` (after the page they were first drawn for):

```css
:root {
  --pl-skin-api: 1;
  --pl-skin-label: "Amber";
  color-scheme: dark;

  --pl-bg: #1a1200;
  --pl-panel: #1f1600;
  --pl-ink: #ffb000;
  --pl-line: #ffb000;
  --pl-label-bg: #ffb000;
  --pl-label-ink: #1a1200;
}
```

That is a complete skin.  Every token has a default, so a skin defines
as few as it likes and inherits the rest.

A sluice that wears a skin loads three sheets after its own, in this
order:

| order | sheet | what it is |
|---|---|---|
| 1 | `tokens.css` | the tokens, each with its default |
| 2 | `skinned.css` | the sluice, said in the tokens |
| 3 | `skin-<name>.css` | the skin |

The look with no third sheet is the **house look**, called
`workstation`: the tokens' own defaults.  It is drawn from the Lisp
workstations of the 1980s -- black ink on a near-white ground, panes
tiled edge to edge and ruled off in single pixels, labels in reverse
video, the thing under the pointer boxed.

The look with none of the three is **`classic`**: the sluice as it was
before it had skins.  It is not a skin and has no tokens.

## 2. Versioning

A skin declares the contract it was written against:

```css
:root { --pl-skin-api: 1; }
```

- **Additive within a version.**  New tokens may appear; the ones
  listed here will not be renamed, removed or change their meaning.
- **Renames and removals only at a new version**, with the old names
  kept working for one version wherever that can be done mechanically.
- A skin that declares no version, or one the sluice does not know, is
  loaded anyway and read as version 1.

## 3. The tokens

`static/tokens.css` is the list, with each default; this section says
what each one promises.

### Surface

| token | meaning |
|---|---|
| `--pl-bg` | the ground behind everything |
| `--pl-panel` | a pane's interior |
| `--pl-panel-alt` | a second surface inside a pane: wells, headings |
| `--pl-line` | rules between and around panes; borders of fields and buttons |
| `--pl-line-soft` | rules inside a pane, between rows |
| `--pl-ink` | text |
| `--pl-ink-dim` | secondary text |
| `--pl-ink-dimmer` | a step dimmer: times, counts, placeholders |

### Labels

| token | meaning |
|---|---|
| `--pl-label-bg` | the ground of a label strip: pane titles, a title block, a documentation line |
| `--pl-label-ink` | text on it |

### Action

| token | meaning |
|---|---|
| `--pl-accent` | the ground of a primary button, and of what is selected |
| `--pl-accent-ink` | text on it |
| `--pl-link` | a link, and a value that can be followed |
| `--pl-hover-bg` | the fill under the pointer; `transparent` for none |
| `--pl-hover-line` | the box drawn around what is under the pointer; `transparent` for none |
| `--pl-focus` | the focus ring, and the second rule of the pane that has the keyboard |

### Status

These carry meaning, not appearance: a skin says what "stopped" looks
like here, it does not pick a red.

| token | meaning |
|---|---|
| `--pl-status-pass` | done, and well |
| `--pl-status-warn` | a complaint; the work carried on |
| `--pl-status-fail` | stopped; an error |
| `--pl-status-busy` | working |

### Type

| token | meaning |
|---|---|
| `--pl-font` | the text face |
| `--pl-font-mono` | the face of code and of values |
| `--pl-font-label` | the face of labels, commands and menus |
| `--pl-size` | the text size of a page laid out in the tokens |
| `--pl-label-weight` | the weight of labels |
| `--pl-label-case` | their `text-transform`: `none`, `uppercase` |
| `--pl-label-tracking` | their `letter-spacing` |

### Shape

| token | meaning |
|---|---|
| `--pl-rule` | the weight of a rule |
| `--pl-gap` | the distance between panes |
| `--pl-seam` | what shows in that distance |
| `--pl-radius` | corners of panes, fields and buttons |
| `--pl-radius-pill` | corners of tags, pills and grips |
| `--pl-shadow` | under a pane; `none` for none |
| `--pl-shadow-raised` | under what floats: a menu, a dialog |

`--pl-gap` and `--pl-seam` between them decide whether panes **tile**
or **float**.  Tiled (the house look): the gap is one rule wide and the
seam is the rule's colour, so neighbours share a single line.  Floating
(`plain`): the gap is wider and the seam is the ground, so each pane
stands alone.

### The viewport

| token | meaning |
|---|---|
| `--pl-viewport-bg` | the ground the model is drawn on |
| `--pl-viewport-filter` | a CSS `filter` over the line drawing, and over a part's name in the tree where the part has a colour of its own |
| `--pl-part-l-min`, `--pl-part-l-max` | the lightness (OKLCH, 0 to 1) a part's own colour is kept within, in the drawing and on its name in the tree; the hue stays.  A dark skin raises the minimum instead of inverting with the filter, which turned light parts dark.  Honoured where the browser computes a colour from another (`oklch(from ...)`); a skin that relies on it sets it inside the same `@supports`, as `skin-blueprint.css` does, and keeps the filter for the rest |
| `--pl-viewport-image` | a `background-image` on that ground: a drawing sheet's grid |
| `--pl-viewport-image-size` | its `background-size` |

The drawing's lines come from the model, black unless the model says
otherwise, so a dark skin turns them with a filter rather than a
colour: `invert(1) hue-rotate(180deg)` makes black lines white and
leaves hues about where they were.  It turns light colours dark as
well; a model drawn in pale colours reads poorly on a dark skin.

### What a skin says about itself

| token | meaning |
|---|---|
| `--pl-skin-api` | the version of this contract the skin was written for |
| `--pl-skin-label` | its name on the Skin menu, a quoted string; without one the menu shows the file's name |

A skin also sets the standard `color-scheme` property (`light` or
`dark`), which is what gives the browser's own controls -- scroll
bars, the fields' insides -- the right ground.

## 4. Rules beyond tokens

A skin *may* also write ordinary rules.  They name classes and ids of
the sluice's markup, or of the page that holds it, and **those carry no
promise**: they change as the markup changes.  A skin made of tokens
alone outlives every such change.

## 5. Choosing a skin

- **Page > Skin** in the sluice's menu bar: the house look, every skin
  found, and Classic.  The page changes its stylesheets in place.
- **`?skin=<name>`** on the address a sluice is opened at.
- **`sluice:*default-skin*`**, what a sluice wears when nothing says
  otherwise: `"workstation"` as shipped; `"classic"` for the sluice as
  it was.
- **The `skin` input of `sluice:assembly`**, for a page built on the
  sluice: a skin's name, `"workstation"`, or `"classic"` (`nil` is the
  same).

A name that is no skin's gives the default, never an error.
`sluice:*skin-aliases*` leads retired names to their successors.

From Lisp: `(sluice:skins)` lists the skins found, as plists of
`:name`, `:label` and `:href`; `(sluice:skin-links skin)` is the three
addresses, in order, for what a `skin` input holds.

## 6. Rules for a skin

1. **Names.**  Lower-case letters, digits, hyphen and underscore.  A
   skin from outside this repository is `skin-<vendor>.<name>.css`;
   names without a vendor are kept for the skins that ship here.
   `workstation` and `classic` are taken.
2. **Tokens are the contract; class names are not.**  See section 4.
3. **No `@import`, no remote addresses.**  Fonts and images a skin
   needs go into the file as `data:` URIs.
4. **ASCII.**  Write characters beyond it as CSS escapes
   (`content: "\2026"`).
5. **What has gone wrong must show.**  `--pl-status-fail` may not be
   set to a value that cannot be told from `--pl-status-pass` or from
   the ground it is drawn on.
6. **The names of other people's products stay out** of a skin's name
   and label.  A skin may be drawn from a period or a genre; it is
   named for what it is.

## 7. What a skin cannot reach (yet)

Candidates for a later version, left out of this one because each
means changing what is drawn rather than naming a colour:

- **The shaded views.**  The X3D scenes behind a pane's *View >
  Graphics format > Shaded* draw their own ground inside the canvas.
- **Colours a model gives its own parts.**  No token sets them; a skin
  bounds their lightness (`--pl-part-l-min`, `-max`) or turns them with
  the filter.
- **The sluice's own markup.**  `skinned.css` says the sluice in the
  tokens from outside, by the utility classes its markup carries
  today.  Tokens in the markup itself would let that sheet go.
