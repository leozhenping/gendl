# Tailwind CSS builds for the browser apps that ship with Gendl

Gendl's browser apps (sluice, the object browser; yayao, the
documentation browser) lay themselves out with [Tailwind
CSS](https://tailwindcss.com/) utility classes.  This directory holds
the build that turns the classes actually used in their sources into
one small stylesheet per app, so the apps never depend on the Tailwind
CDN.

The compiled stylesheets are committed, under `gwl/static/<app>/css/`,
because that tree is what every built Gendl image carries at
`<gdl-home>/static/` and serves at `/static/` -- an image needs no
Node to run the apps, and a clone needs Node only to *change* their
styling.  Each app links its stylesheet when the file exists beside
`gwl:*static-home*` and falls back to the Tailwind CDN when it does
not, so a fresh checkout works before the first build too.

## Building

Needs Node 20 or later and npm (the current Tailwind CLI refuses
Node 18; aboard a Basilisk ship the ready room carries a current
Node, so `docker exec` into it and run the same commands there).

    cd tailwind
    npm install            # once; node_modules/ is ignored by git
    npm run build:sluice   # one minified build
    npm run dev:sluice     # rebuild on every source change, while you work
    npm run build:all      # every app

Commit the regenerated `gwl/static/<app>/css/<app>.css` with the
source change that needed it.

## Adding an app

1. Copy `sluice-input.css` to `<app>-input.css` and point its `@source`
   lines at the files whose classes should be scanned -- the app's own
   sources, plus any core files whose markup it embeds (sluice scans
   the gwl-graphics viewport sources for that reason).
2. Add `build:<app>` and `dev:<app>` scripts to `package.json` writing
   to `../gwl/static/<app>/css/<app>.css`.
3. Have the app's page compute `tailwind-css-ref` the way sluice's
   assembly does: the `/static/<app>/css/<app>.css` URL when
   `(probe-file (merge-pathnames "<app>/css/<app>.css" gwl:*static-home*))`,
   else nil.

Tailwind v4 is configured in the input CSS itself (`@source`,
`@theme`, `@plugin`); there is no tailwind.config.js.
