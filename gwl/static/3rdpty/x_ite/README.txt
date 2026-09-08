X_ITE 16.2.0 (https://create3000.github.io/x_ite/), vendored 2026-09-08 from the npm package x_ite@16.2.0:
dist/x_ite.min.js, dist/x_ite.css, dist/LICENSE.md and the whole dist/assets/ tree, which X_ITE loads
on demand relative to the script (components, fonts, shaders, decoders).  base-html-page loads this copy
when local-assets? is true; gwl::*x-ite-url* names the CDN build used otherwise.
