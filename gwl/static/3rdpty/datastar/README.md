# Datastar, vendored

`datastar-1.0.4.js` is Datastar v1.0.4's browser bundle, unchanged, as
published at
`https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.4/bundles/datastar.js`
(sha256 `727844adfc825ee651fb93c544a2a739986f9a21820a94524b35f0cac470cf91`,
33,553 bytes).  `LICENSE.md` is the project's license (MIT, Copyright (c)
Star Federation) from the same tag.

A `datastar-mixin` page (gwl/ajax/source/datastar.lisp) loads this copy,
at `/static/3rdpty/datastar/datastar-1.0.4.js`, when its `local-assets?`
is true, which is the default, so it fetches no script from another
origin.  With `local-assets?` nil it loads `gwl:*datastar-url*` instead,
the same release from the CDN, as the other libraries under
`static/3rdpty/` do.

To move to a newer Datastar: add its bundle and license here under the
new version's name, change `datastar-script-url` in datastar.lisp and the
CDN address in `*datastar-url*`, and prove the sluice and a streaming
page on it.
