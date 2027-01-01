# swwstructor

Build a responsive site from typed sections, then edit its content in Studio.
The reusable layout and publishing package is
[webmonad-contrib](webmonad-contrib/README.md). The server here hosts it,
manages revisions, and connects external services. One process owns each
site's writable directory.

## Choose an entry point

- **Library authors** can [compose a layout](webmonad-contrib/examples/FrontPage.hs)
  with master and stack areas, weighted columns and sticky windows. The
  [engine](https://github.com/cognivore/stickywebwm) supplies the layout
  algebra, breakpoint, spacing and geometry. A prepared plan can be resized
  without rebuilding the content map.
- **Site builders** can author a JSON or YAML site with shared blocks,
  catalogues, workshop listings, reusable stories and calendars. The
  browser uses a CSS Grid interpretation of the same tree. Text, fonts and
  viewport changes reflow locally. The native rectangle API remains available
  at `/layout`.
- **Editors and operators** can use [Studio](admin/README.md) at `/admin`.
  Search with ⌘ K or Ctrl K. Select content in the live preview, write
  collaboratively, publish and restore versions, or manage classes,
  bookings, invitations and venues.

## Packages and sources

```
webmonad-contrib/           Cabal library, browser interpreters, tests and benchmark
src/Swwstructor/            compatible imports, host adapters and checkout
app/Swwstructor/Server/     HTTP service, content store and provider integrations
admin/                      Studio sources, bundled browser assets and browser tests
ts/                         standalone TypeScript client for the rectangle API
test/                       constructor and server acceptance tests
automation/                 provisioning, deployment and new-site tools
nix/                        package definitions and multi-instance NixOS module
sites/{nyt,hello}/          sample JSON and YAML sites
```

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

## Development and verification

```sh
nix develop
just test
node webmonad-contrib/test/sticky.mjs
nix build .#swwstructor-server
cd admin
npm ci
SWW_SERVER="$PWD/../result/bin/swwstructor-server" npm test
```

The browser tests start temporary local servers and use Chromium from
`PATH` or `CHROMIUM`. To change Studio, rebuild its checked-in JS and notices
before building the server. See the [Studio guide](admin/README.md) for
the editing protocol, deployment options and an isolated rehearsal.

## Photos

Upload images at `/admin/media` or choose an existing photo in the editor.
Galleries can follow each photo's proportions or keep a custom frame.
Use [Studio's framing controls](admin/README.md#frame-a-photo) to preview
the crops on each page and share one focus point across the site.
Optional browser compression fits supported images inside 2000 pixels,
using WebP for transparency-capable formats. The server checks each image,
limits it to 15 MiB, and stores it under `uploads/` by name and content hash.
HEIC conversion needs ImageMagick with HEIC support on the service path.
Back up uploads with the rest of the writable site.

## Products and checkout

Use a `productGrid` for products priced in the site's own content. A
`stripeCatalog` uses the provider's active one-time prices. The same feed
can supply `upcomingClasses` through an explicit list of price identifiers.
The server checks the current ticket and available capacity again at
checkout. The catalogue, location labels and remaining places in rendered
pages are projections. Editing a page saves its definitions only.

On a connected site, sign in at `/admin` and open **Shop & Stripe** to set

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
