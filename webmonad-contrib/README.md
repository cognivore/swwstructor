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

## Publish a page

Use `Site.renderPublication` with the resolved sections, theme and a
`Publication` record. Set `publicationPath` for active navigation,
`publicationDescription` for the page description and optionally
`publicationStyle` for a same-origin stylesheet. Every top-level template
has a stable `data-section` attribute. Style `[data-section="hero"]` or
`.sww-win-headline` independently of position. The renderer assigns one
leading title and gives the first photo fetch priority after expanding
shared content.

With `NavStrip links True`, the navigation row scrolls with the masthead
until it reaches the top of the viewport. The browser then holds that row
in place, including in a script-free preview. Keep the page stack free of
intermediate scroll containers. The client measures the menu height for
focus and anchor scrolling and leaves positioning to CSS. Custom pins
with a release boundary still follow their referenced windows.

`Public` enables the interactive clients and any host-supplied analytics.
`Preview` is script-free for a sandboxed editor. `Showcase` uses a
browser-only review dialog and omits analytics. The host must still reject
external effects server-side and supply sample data.

`Edit` provides pure changes to pages, sections and shared definitions.
`makeShared` can reuse all identical copies. `Partials` supplies the
dependency index used to review the impact of a change, and to reject
cycles. The publishing host owns authentication, concurrency, storage,
side effects and provider-specific adapters.

## Checks

```sh
cabal test webmonad-contrib:contrib-test
node test/sticky.mjs
cabal bench webmonad-contrib:resize
```

The Node test uses a simulated DOM and needs no npm packages. The benchmark
reports CPU time per resize for three layout sizes. Each step changes the
viewport and a measured height, then consumes every rectangle in a checksum.
