# Bundled Defuddle

This directory builds `extract.mjs`, a small command around the pinned Defuddle
library and its dependencies, into
`inst/defuddle/defuddle.cjs`. The bundle runs with Node.js 18+ or Deno 2+,
including the Deno runtime supplied by Posit Connect Cloud. No npm downloads
occur while articles are being read or prepared.

Rebuild from this directory:

```sh
npm ci --ignore-scripts --no-audit --no-fund
npm run build
```

Commit the bundle, version, licenses, and updated Connect manifest checksums
alongside any dependency change. The build collects licenses from every
package included by esbuild. Canvas is optional in linkedom and is not needed
for article extraction.

Rill fetches the page itself, so that every connection goes to a public address
it checked beforehand, and hands the extractor a file and the page's URL.
Defuddle's site-specific extractors may still ask a few fixed services, such as
YouTube, for transcripts and comments. The extractor does not receive reader
credentials or an authenticated browser session.
