# swwstructor

A **single-tenant website constructor** built on the
[`stickywebwm`](../stickywebwm) layout engine. Owners author content as data
(sections) and a theme, enable plugins (Stripe checkout, Shopify catalogue), and
the engine places everything *algorithmically* — the owner makes **zero layout
decisions**. One NixOS box runs **several** of these single-tenant sites.

It is the *content + template + theme + multipage + plugin* layer described in
the engine's `CONSTRUCTOR.md`. It depends on the engine; it never reimplements
layout, measurement, or stickiness, and it keeps the engine's type discipline:
final tagless throughout, strong newtypes, and the engine's proofs stay green.

---

## What it does

- **Content is data.** A site is a single `site.json`/`site.yaml`: a theme, a
  nav, and pages of typed *sections* (`masthead`, `navStrip`, `ribbon`, `hero`,
  `featureSplit`, `storyRow`, `productGrid`, `richColumns`, `gallery`, `ctaBand`,
  `contact`, `prose`, `footer`). Adding a product or a section is a content edit,
  never a code edit.
- **The engine lays it out.** Each section becomes a `(layout term, content map)`
  pair; the engine solves geometry, re-homes columns to one on a phone, and
  drives stickiness (a pinned figure rides along inside its story). No media
  queries, no CSS authored by the owner.
- **Themes are values.** Palette, fonts, density and geometry live in a `Theme`;
  its single CSS interpreter is the only place branding exists. The same engine
  renders a black-on-white newspaper and a colourful storefront from data.
- **Stripe via the admin WebUI.** The owner signs in at `/admin` and pastes their
  Stripe keys (publishable / secret / webhook). Keys are **encrypted at rest**
  with AES-256-GCM under a per-instance master key — never in logs, the Nix
  store, git, or the JS bundle. Buy buttons drive Stripe-hosted Checkout; the
  amount is always resolved server-side from the owner's content.
- **The New York Times benchmark.** `test/Spec.hs` builds an NYT-style front page
  *entirely from content data* and proves it is well-formed at desktop and phone,
  re-homes to one column, conserves windows, pins its lead figure, and matches
  the engine's `nytFront` archetype. 55/55 green.

---

## Layout

```
src/Swwstructor/            the PURE constructor core (base+containers+text only)
  Html.hs                   safe HTML fragments
  Money.hs                  Cents / Currency / Price
  Block.hs                  the content DSL (BlockSym) + HTML/Plain interpreters + JSON codec
  Theme.hs                  Theme value + CSS interpreter + JSON codec
  Content.hs                section/page/site schema + JSON codec ("content is data")
  Templates.hs              SectionSpec -> Section (layout term x block map) — reproduces NYT
  Site.hs                   the SSR pipeline + two-pass client + sticky automaton
  Checkout.hs               Stripe form-encoding (pure) + MockCheckoutT
  Plugins/Shopify.hs        Storefront products -> productGrid (section provider)
  Plugins/Stripe.hs         site -> buy registry; checkout section
  Adapter/UAL.hs            universal-art-link content -> SiteSpec (content-source adapter)
app/                        the server (scotty): SSR host + admin WebUI + secret store
  Main.hs                   boot from the environment
  Swwstructor/Server/       SecretStore (AES-GCM), Stripe (live), Loader (JSON+YAML), Admin, App
test/Spec.hs                acceptance tests incl. the NYT benchmark (hand-rolled, offline)
ts/                         the admin live-preview client (consumes the stickywebwm TS SDK)
automation/                 rust-script automation: provision.rs, ship.rs, site.rs (NOT shell)
nix/                        flake packaging + the multi-instance NixOS module
deploy/                     a NixOS EC2 host (multi-instance ready)
sites/{nyt,hello}/          example content (a JSON site + a YAML site)
```

---

## Download and run

Two tools needed: **`nix`** (flakes enabled) and **`rageveil`** (the secret store)
on your `PATH`. Then:

```sh
git clone git@github.com:cognivore/swwstructor.git && cd swwstructor
nix run .#run            #  → http://localhost:3000  (admin at /admin)
```

`nix run .#run` (a thin launcher; engine + everything else is pinned in the flake)
sources its secrets from **rageveil** and boots the server. Put these in rageveil
(all optional — anything absent falls back, see below):

| rageveil path | becomes | used for |
|---|---|---|
| `swwstructor/master` | `SWW_MASTER_KEY` (64 hex) | the at-rest secret-store key |
| `swwstructor/admin` | `SWW_ADMIN_PASSWORD` | admin login |
| `swwstructor/stripe/sk` | `SWW_STRIPE_SK` | Stripe secret key |
| `swwstructor/stripe/pk` | `SWW_STRIPE_PK` | Stripe publishable key |
| `swwstructor/stripe/webhook` | `SWW_STRIPE_WEBHOOK` | webhook signing secret |

With those set, it just works — including checkout (the Stripe keys are seeded
into the encrypted store at boot, never echoed, never written in plaintext). With
**none** set it still runs: an ephemeral master key + a generated admin password
(logged once), and you enter Stripe keys via `/admin`. rageveil values are never
printed — only which variables were found.

Pick a different site or port with env: `SWW_SITE_DIR=sites/hello PORT=8080 nix
run .#run` (bundled sites: `nyt`, `hello`). `just run` is the same thing.

## Dev

```sh
nix develop                       # ghc, cabal, node/tsc, rust-script, age, just, aws
just test                         # acceptance tests incl. the NYT benchmark (offline)
just ts-check                     # tsc --noEmit + node --test
nix build .#swwstructor-server    # the server package (runs the test-suite inside)
```

---

## Media library (uploads: multi-file + auto-compression)

`/admin/media` is the owner's photo library. Drop any number of photos onto the
page (or pick several at once): each is **compressed in the browser** before it
travels (canvas re-encode capped at 2000px, JPEG q0.82; PNGs only ever shrink,
so transparency survives; GIF/SVG pass through), then stored under
`<data dir>/uploads/` as `<slug>-<sha256-prefix>.<ext>` — content-addressed, so
re-uploading the same photo is idempotent and `/media/*` is served with
immutable caching. The server sniffs magic bytes (images only, 15 MB cap) and
never trusts the client's file name or MIME. "Copy URL" on any photo gives the
`/media/…` URL to paste into a section's "Image URL" field. Uploads are state,
not content template: they live next to `site.json` and survive redeploys.

## Stripe (admin WebUI + secrets)

**How products flow (the part owners never guess right):** products live in the
*site content* — a `productGrid` section edited at `/admin` — not in the Stripe
dashboard. You never create Products or Prices in Stripe. At purchase time the
site mirrors the product to Stripe: the buy button `POST`s its stable buy id,
the server resolves name + price from the owner's content and creates a hosted
Checkout Session with inline `price_data`. Content is the single source of
truth; Stripe is the payment rail. The `/admin/stripe` tab shows every product
currently wired to checkout (with the page/partial it is defined in) and
whether checkout is ready.

The owner never edits a config file for keys. They sign in at `/admin` and paste:

- **Publishable key** (`pk_…`, browser-safe),
- **Secret key** (`sk_…`, backend only — drives `POST /v1/checkout/sessions`),
- **Webhook signing secret** (`whsec_…`, verifies `POST /stripe/webhook`).

Submitting a blank field leaves that key unchanged (rotate one at a time). Keys
are encrypted at rest in `<data dir>/secrets.enc`. Use **test** keys for demos
(`4242 4242 4242 4242`). The buy flow: a buy button `POST`s to `/buy/:id`, the
server resolves the priced line item from the owner's content, creates a hosted
Checkout session, and `303`-redirects to `checkout.stripe.com`. The webhook fails
**closed**: it returns non-2xx unless a webhook secret is configured *and* the
`Stripe-Signature` HMAC verifies. Request bodies are size-capped before parsing,
and the admin session token is master-key-HMAC'd, constant-time-compared, and
revoked on logout.

**Gifts and printable vouchers.** A buy button for a Stripe catalogue price
buys a gift: a transferable ticket, held and confirmed exactly like a booked
class (`/buy/:id` → held checkout → Stripe → `/gift/:code`). The return page,
the webhook and the minute reconciler each confirm the payment with Stripe, and
Stripe's receipt carries the same `/gift/:code` link. With the instance's
`giftVoucher` option set to an SVG template, that page shows the voucher, lets
the buyer write *For*, *From* and a message, and returns a PDF of the
template's printed size. What the buyer writes is never stored. The template's
root `<svg>` declares its width and height in millimetres and its text holds
`{{for}}`, `{{from}}`, `{{note}}` and `{{code}}`; each line is designed to
hold 33 average letters and shrinks to fit up to twice that. Content-defined
products keep the plain payment flow above. A gift checkout is saved as a
transferable hold without an invitation, which earlier engines refuse to load:
once one exists, roll back only to a build that understands it.

*AI-assisted update (the gifts paragraph above): model claude-opus-5-5;
reasoning effort unavailable (not exposed by the harness).*

The per-instance **master key** (the one operator secret) is supplied at boot via
`SWW_MASTER_KEY` (age-decrypted by the NixOS unit). Everything else is
owner-entered.

---

## Deploy (boot an AWS box; several sites on one machine)

Automation is **rust-script**, not shell (`automation/*.rs`, driven by `just`):

```sh
just site-new times nyt.example.com 4001     # scaffold a site + age secrets + a Nix snippet
just provision                               # idempotently boot an EC2 NixOS box, write state
# point DNS A-records for each domain at the box's IP
just ship-boot                               # build the closure elsewhere, copy it, activate
just ship                                    # subsequent updates (switch)
```

`deploy/flake.nix` is a NixOS EC2 host that runs the **nyt** instance via
`services.swwstructor.instances` (add as many as you like) — each its own systemd unit,
port, content dir and age-decrypted secrets, fronted by Caddy + ACME. The box
never compiles (`nix.settings.max-jobs = 0`); closures are built on a builder and
`nix copy`'d over. See `automation/README.md` for the full runbook.

---

## Verification matrix

| Check | Command | Expect |
|---|---|---|
| Constructor tests (incl. NYT benchmark) | `just test` | `55/55 PASS` |
| Server builds (tests run inside) | `nix build .#swwstructor-server` | builds green |
| SSR | run server, `curl /health` then `curl /` | `ok`; positioned boxes |
| Responsive re-home | `curl '/layout?w=390&path=/'` vs `?w=1280` | all `left:0px` vs multiple columns |
| TS types + unit | `just ts-check` | 0 errors; tests pass |
| Secret hygiene | grep store/bundle/logs for `sk_`, admin tokens | no matches |
| Engine proofs unchanged | (in ../stickywebwm) `cabal test`; `StickyProof.hs` | `94/94`; `11/11` |

---

## Reservation notification emails

Open **Admin → Bookings → Reservation notifications**. Add up to 20 bare
email addresses and enable the hook. Each successful paid-ticket redemption
queues a separate email for each recipient, normally sent within a minute via
the configured Google account (which must grant Gmail send and profile-read
permission). The message uses the booking site's name as its sender display
name and the authenticated Google mailbox (or verified alias) as its address. The account's own
display name is not changed. Subject and body state the number of places;
the Bookings table uses seat totals, including double and private tickets.

**Notification sending account** accepts a separate authorised refresh token
from the same Google OAuth client, so school emails can use the school's
mailbox without moving the staff calendar. It is saved in the encrypted secret
bundle; a missing override retains the existing shared account.
The optional **From address** must be a verified send-as alias in that Google
account. Before each send the server checks Gmail's accepted aliases; it fails
without sending if the alias is absent or pending, rather than falling back to
another identity. Blank selects the account's primary address. Configure the
alias's incoming delivery separately so replies reach the intended inbox.
The prominent ON/OFF status confirms whether future notifications are enabled.
Changes apply to future reservations; existing bookings are not emailed automatically.
For a missed reservation, use **Send missing notifications** beside its ticket.
This queues only recipients without a delivery record for that ticket and does
not alter the reservation. Failed or uncertain existing deliveries still use
the separate retry control.

**Send test notification** uses the same outbox and sender, labels the message
`[TEST]`, and consumes no ticket or class capacity. Delivery history reports
Gmail acceptance, rejection or an uncertain result. Retry failures from this
screen; check the sender's Sent folder before retrying an uncertain delivery.
Provider acceptance is not proof of inbox delivery.

Reservations, recipient snapshots and the outbox share an atomic write in
`bookings.json`. Missing configuration defaults to disabled. A send interrupted
by restart becomes uncertain and is not automatically repeated. Keep a backup
before rolling back to an engine predating this feature: that engine does not
preserve the new outbox fields when it rewrites bookings.

## Invariants (inherited from the engine, enforced here)

1. **Final tagless, strong newtypes.** New capabilities are typeclasses; new
   behaviours are interpreters; domain concepts are newtypes, never bare
   `String`/`Int`/`Text`.
2. **One source of layout truth = the Haskell engine.** TypeScript adds content,
   rendering glue, and a preview — never a second solver.
3. **Sticky only within a container; sticky overlay reserves its space.**
4. **Conservation + determinism**: the placement id set is identical at every
   viewport.
5. **Secrets never touch the layout pipeline, the Nix store (plaintext), the JS
   bundle, logs, or git.** Test-mode keys for demos.
