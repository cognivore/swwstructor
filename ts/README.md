# swwstructor (TypeScript client)

This standalone SDK lets TypeScript clients author a `SiteSpec` and preview
responsive pages using the `stickywebwm` solver. The Studio application lives
in [admin](../admin).

## Install

Use Node 24 and sibling checkouts of `swwstructor` and `stickywebwm`. From the
`swwstructor` root, build the linked layout SDK before compiling this package.

```sh
(cd ../stickywebwm/ts && npm ci && npm run build)
cd ts
npm ci
npm run build
```

## Content model

SDK 0.1 targets the unversioned site JSON read by
[`Webmonad.Contrib.Content`](../webmonad-contrib/src/Webmonad/Contrib/Content.hs).
Use `emptySite()` for a mutable draft or `satisfies SiteSpec` to check a literal.
For example, define the ticket catalogue once and reuse it on two pages.

```ts
import type { IncludeSection, SiteSpec } from "swwstructor";

const tickets: IncludeSection = { section: "include", partial: "tickets" };
const site = {
  title: "Weekend workshops",
  nav: [{ label: "Redeem", href: "/classes" }],
  partials: [{
    name: "tickets",
    sections: [{ section: "stripeCatalog", title: "Workshop tickets" }],
  }],
  pages: [
    { path: "/", title: "Home", sections: [tickets] },
    {
      path: "/classes",
      title: "Bookings",
      sections: [
        {
          section: "scheduleClass",
          maxWeekly: 2,
          slots: [{ date: "2030-05-11", start: "10:00", end: "12:00", area: "Riverside" }],
        },
        tickets,
      ],
    },
  ],
} satisfies SiteSpec;
```

Narrow [`SectionSpec`](src/content.ts) by its `section` tag. `SectionTag` derives
the supported tags from that union.

- A `PartialSpec` can include other partials. The server wraps each page with
  `header` and `footer` when present. Older sites may omit `partials`.
- The optional `frames` map shares a `PhotoFrame` across every use of a local
  `/assets/` or `/media/` photo. See the [framing example](../webmonad-contrib/README.md#frame-a-photo-across-the-site)
  for focus coordinates, zoom and fit. Each `ImageRef` keeps its own caption
  and dimensions.
- `scheduleClass` describes ticket redemption. Slot times use the site's local
  clock. The default capacity is six. Omit `maxWeekly` or set it to zero for
  unlimited weekly sessions.
- `upcomingClasses` takes permitted `priceIds` and optional `areaFilters` for
  dated checkout. `stripeCatalog` takes optional display copy. The server
  supplies live offers, availability and Stripe products.

`isSiteSpec()` checks only for a string title and a pages array. Use the
Haskell codec to decode incoming JSON and apply defaults.

## Embedding the preview (admin page, browser)

The constructor server exposes `GET /admin/preview.json?path=<pagePath>`, which
returns the `stickywebwm` wire `Document` for that page's layout. In the browser,
drive it with the GHC-JS solver bundle:

```ts
import { loadBundle, mountPreview } from "swwstructor";

// 1. Load the GHC-JS solver bundle (the Nix `solver-js` output) — it attaches
//    the solveJSON/wfJSON/... string functions to a global.
await import("/static/stickywebwm-solver.js");

// 2. Wrap it as a Solver (BundleSolver).
const solver = loadBundle(globalThis);

// 3. Mount a live, responsive, sticky preview of a page.
const app = await mountPreview(document.getElementById("preview")!, {
  path: "/",       // page path to preview
  solver,          // the BundleSolver
  // baseUrl: "",  // defaults to same origin
});

// After an edit changes the page's layout:
await app.refresh();

// Tear down:
app.destroy();
```

`mountPreview` fetches the page's `Document`, then calls the SDK's `mount` with a
`render` callback that labels each placed box with its window id + type, so the
preview is readable without real content. Width changes are re-solved by the SDK
runtime automatically; `refresh()` re-fetches and re-mounts (use it after an
edit). `loadBundle`, `BundleSolver`, and `NativeSolver` are re-exported from
`swwstructor`, so the admin page can import everything from one place.

### Node / SSR / tests

Use `NativeSolver` (spawns the native `stickywebwm-solve` CLI) instead of the
bundle, and the DOM-free `solvePreview(doc, solver, width, viewport)` helper to
get placements without mounting:

```ts
import { NativeSolver, solvePreview } from "swwstructor";

const solver = new NativeSolver("/path/to/stickywebwm-solve");
const placements = await solvePreview(doc, solver, 1180, { w: 1180, h: 820 });
solver.close();
```

## Develop

```sh
npm run typecheck   # check SDK and test fixtures without emitting files
npm run build       # emit the SDK into dist/
npm test            # typecheck and run Node tests
```

The optional integration tests use `SWW_RUN_GHC` to round-trip authored
fixtures through the Haskell codec and `SWW_SOLVE` to check wide and narrow
preview layouts with the native solver. Each test skips if its tool is unset.

```sh
SWW_RUN_GHC=runghc SWW_SOLVE=/path/to/stickywebwm-solve npm test
```
