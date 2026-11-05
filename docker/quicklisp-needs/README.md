# What Gendl needs from Quicklisp

`manifest.sexp` is the one list of the libraries Gendl needs that a stock
Quicklisp dist does not give it: each project's source, pinned, and the
patch over it if there is one, with the reason and the condition under
which the entry goes away.  `patches/` holds the patches.

## Who reads it

- **cl-test-grid.**  When it tests Gendl from a branch it reads this
  list from that same checkout and places the entries beside Gendl.  The
  commit in the grid's lib-world name (`gendl@devo ab658144`) therefore
  says which list was used, and a branch can change its needs in the
  commit that needs them.
- **genworks/quicklisp.**  The tree Gendl's images and Genworks GDL's
  builds use carries the same libraries.  `docker/check-quicklisp-needs`
  compares the tree with this list and reports any difference, so the
  tree is an output of the list and cannot drift from it unseen.

## Changing a library

1. Change the entry here: a new `:commit`, or a new `patches/*.diff`.
2. Rebuild that library into a `genworks/quicklisp` checkout and commit
   it there.
3. Run the check; it must say the tree agrees.

```bash
docker/check-quicklisp-needs /path/to/genworks/quicklisp
```

An entry is made for leaving: when its `:retire-when` holds, delete it,
its patch and the copy in the tree.

## Making a patch

A patch is against the release or commit the entry names, with `a/` and
`b/` prefixes, so `patch -p1` applies it inside the directory:

```bash
diff -ruN --exclude=system-index.txt --exclude=LOCAL-PATCHES.md a b > patches/NAME.diff
```

The tree's `LOCAL-PATCHES.md` files are notes for the tree.  They are not
part of an entry and the check does not compare them.

## What it does not cover

The check covers the entries and every directory in `local-projects/`.
It does not compare the rest of the tree's dist with stock Quicklisp; the
tree's dist is a chosen subset, and a patch made in place there must be
listed here by hand with `:in :dist`.
