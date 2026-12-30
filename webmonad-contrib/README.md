# webmonad-contrib

Build a page from measured windows, then use the same tree for native
rectangles or responsive HTML. The layout engine is
[stickywebwm](https://github.com/cognivore/stickywebwm). This package adds
combinators, content blocks, reusable sections and browser rendering.

## Try it

Run these commands in this directory with the repository's Cabal project,
which pins the engine revision.

```sh
cabal build webmonad-contrib
cabal exec -- runghc -package=webmonad-contrib -package=stickywebwm examples/FrontPage.hs > front-page.html
```

Open `front-page.html` and resize the window. [FrontPage.hs](examples/FrontPage.hs)
writes an offline journal to stdout and two native height estimates to stderr.
The lead story shares a row with a rail on wide screens. Below the engine
breakpoint, stories follow each other in reading order.

## Compose a layout

```haskell
import qualified StickyWM as WM
import Webmonad.Contrib.Layout

news :: Layout String
news = stack [menu, stories]
  where
    stories = tall 1 0.625 24
      [ window (WM.prose "lead" 800) "Lead"
      , window (WM.prose "travel" 240) "Travel"
      , window (WM.prose "arts" 180) "Arts"
      ]
    menu = window (pinTo 0 stories (WM.chrome WM.Nav "menu" 36)) "Sections"

place :: Either LayoutError [WM.Placement]
place = do
  plan <- prepare news
  resize plan (WM.ctx0 (WM.Viewport 1280 800)) 1100
```

- `window` pairs a measured window with any payload. Combine windows with
  `stack`, `beside`, `columns`, `row`, `tall` or `grid`. Use `namespace` to
  reuse a group and keep its sticky references local.
- Call `prepare` once per layout change. Reuse the `Plan` across `resize`
  calls. The viewport controls the breakpoint and the final argument is
  the available parent width in pixels. Pass `WM.Ctx viewport heights` for
  measured heights keyed by window ID. Look up content in `payloads plan`.
- For HTML, use `Layout Block`, `Templates.fromLayout` and `Site.renderFullPage`.
  CSS Grid responds to the actual viewport and intrinsic content height.
  `renderPreviewPage` omits scripts. `renderStaticPageWith` uses explicit
  placements and optional height overrides.

## Shared content

`Content.SiteSpec` holds page and partial definitions. `Templates.resolvedSection`
expands includes, including optional `header` and `footer` partials. Repeated
instances get distinct window IDs. `Partials.resolveWithOrigins` keeps their
shared source name and zero-based local index for editing.

Use `includeIssues` for missing, duplicate or cyclic definitions, and
`dependentPages` to find pages affected by an edit. `Projection.projectSite`
fills catalogue and schedule sections from a host-supplied snapshot. Save
the authored site and recompute this view when availability changes.

## Checks

```sh
cabal test webmonad-contrib:contrib-test
node test/sticky.mjs
cabal bench webmonad-contrib:resize
```

The Node test uses a simulated DOM and needs no npm packages. The benchmark
reports CPU time per resize for three layout sizes. Each step changes the
viewport and a measured height, then consumes every rectangle in a checksum.
