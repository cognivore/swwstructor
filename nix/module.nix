# The swwstructor NixOS module — MULTI-INSTANCE. One NixOS box runs several
# single-tenant sites: each `services.swwstructor.instances.<name>` becomes a
# systemd unit (with its own port, content dir, and age-decrypted secrets) plus
# a Caddy virtual host. Imported from the flake as `nixosModules.swwstructor`,
# parameterised by `self` so it can reach the built server package.
self:
{ config, lib, pkgs, ... }:

let
  cfg = config.services.swwstructor;
  defaultPkg = self.packages.${pkgs.stdenv.hostPlatform.system}.swwstructor-server;
  invitationFonts = pkgs.google-fonts.override {
    fonts = [ "Cormorant Garamond" "Inter" "Noto Serif JP" ];
  };
  invitationFontConfig = pkgs.makeFontsConf { fontDirectories = [ invitationFonts ]; };
  invitationsEnabled = inst: inst.invitations.friendPriceId != null && inst.invitations.partnerPriceId != null;
  # Invitation cards and gift vouchers share the local SVG converter and fonts.
  artworkEnabled = inst: invitationsEnabled inst || inst.giftVoucher != null;

  instanceModule =
    { name, ... }:
    {
      options = {
        package = lib.mkOption {
          type = lib.types.package;
          default = cfg.package;
          description = "The server package for this instance; defaults to the shared package.";
        };
        domain = lib.mkOption {
          type = lib.types.str;
          description = "Public domain for this site (Caddy serves it, ACME issues a cert).";
        };
        port = lib.mkOption {
          type = lib.types.port;
          description = "Loopback port this instance listens on (Caddy reverse-proxies to it).";
        };
        siteDir = lib.mkOption {
          type = lib.types.path;
          description = "Content directory holding site.json/site.yaml (copied into the store).";
        };
        dataDir = lib.mkOption {
          type = lib.types.str;
          default = "/var/lib/swwstructor/${name}";
          description = "Writable directory for the encrypted secret store (secrets.enc).";
        };
        masterKeyFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file (encrypted to the host ssh key) holding the 32-byte hex master key. If null, an ephemeral key is used (secrets won't persist).";
        };
        adminPasswordFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the admin password. If null, a random one is generated at boot and logged.";
        };
        stripePkFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Stripe publishable key. Seeds the encrypted store at boot ONLY while the store has no keys yet; once the owner saves keys via /admin, the store wins.";
        };
        stripeSkFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Stripe secret key (seed-only, see stripePkFile).";
        };
        stripeWebhookFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Stripe webhook signing secret (seed-only, see stripePkFile).";
        };
        stage = lib.mkOption {
          type = lib.types.enum [ "test" "prod" ];
          default = "test";
          description = "Stripe stage label (test|prod).";
        };
        invitations = {
          friendPriceId = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = "Private Stripe one-person friend invitation price ID. Configure both invitation prices to enable invitation rendering.";
          };
          partnerPriceId = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = "Private Stripe one-person partner invitation price ID. Referral fees are recorded for settlement, without automatic payouts.";
          };
        };
        googleClientIdFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Google OAuth client id (seed-only, like stripePkFile). Powers class-booking calendar invites + Gmail mail.";
        };
        googleClientSecretFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Google OAuth client secret (seed-only).";
        };
        googleRefreshTokenFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "age file holding the Google refresh token for the account the site acts as (seed-only).";
        };
        booking = {
          calendarEnabled = lib.mkOption {
            type = lib.types.bool;
            default = true;
            description = "Create and update staff Google Calendar events. Independent of reservation email notifications and downloadable calendar files.";
          };
          staff = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = "Addresses invited to class-booking calendar events when calendarEnabled is true. Reservation email recipients are configured separately in the admin dashboard.";
          };
          replyTo = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = "Reply-To on outgoing booking mail (e.g. the school's public address).";
          };
          name = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = "Short brand name used in booking mail copy (default: the site title).";
          };
          timeZone = lib.mkOption {
            type = lib.types.str;
            default = "Europe/London";
            description = "IANA time zone the classes run in.";
          };
          tzOffset = lib.mkOption {
            type = lib.types.str;
            default = "+01:00";
            description = "UTC offset of the class dates in that zone (no tz database in-process).";
          };
          venueNoun = lib.mkOption {
            type = lib.types.str;
            default = "venue";
            description = "What this site calls a venue in student-facing copy (e.g. \"kitchen\" for a pastry school).";
          };
        };
        analyticsScript = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "https://plausible.example.com/js/plausible.js";
          description = ''
            Analytics tracker script for every PUBLIC page (the admin and its
            previews never carry it), with `data-domain` set to this instance's
            domain — the shape a self-hosted Plausible expects. null = no
            analytics.
          '';
        };
        analyticsScriptHash = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "sha256-AAAA....";
          description = ''
            SRI hash of `analyticsScript`. Setting it INLINES the tracker: the
            script is fetched once at build time, pinned to this hash, and
            served inside the page instead of loaded from the tracker's host.
            Content blockers filter the well-known script URL, not the bytes, so
            inlining is what makes the counter actually count. The cost is that
            upstream changes to the tracker arrive only when this hash is
            refreshed. null = load it from the URL at run time.
          '';
        };
        insights = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = ''
            Record what visitors do on PUBLIC pages for the admin's Insights
            page: which parts of each page hold attention, what people press,
            clicks that do nothing, and where visits end. First-party and
            anonymous by construction: no visitor ids, cookies, IP addresses,
            browser details or typed values are kept, dates are by day, and
            browsers sending Do Not Track or Global Privacy Control record
            nothing. Records stay 90 days in `dataDir/insights`. Mention it
            in the site's privacy notice before enabling it.
          '';
        };
        giftVoucher = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = ''
            SVG template of the printable gift voucher. A gift bought from the
            site's catalogue then lands, after payment, on a page where the
            buyer writes For, From and a message and downloads the voucher as
            a PDF of the template's printed size; Stripe's receipt links to
            the same page. The root <svg> declares width and height in
            millimetres, and its text holds {{for}}, {{from}}, {{note}} and
            {{code}}, each line designed to hold 33 average letters. An
            optional {{qr}} becomes the voucher's own QR code (the site's
            /redeem page with its code filled in), one path filling the unit
            square, placed by the template's transform. Nothing
            the buyer types is stored. null = a paid gift lands on its plain
            ticket page.
          '';
        };
        giftTestPriceId = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = ''
            Stripe price of the owner's test of the gift checkout: a private
            product (metadata sww_visibility=private, sww_purpose=gift-test,
            sww_seats=0) with one active £1 GBP price. The admin's Shop &
            Stripe tab then shows a secret link that buys it through the real
            gift checkout and voucher page; each link works once. The voucher
            it gives is recorded and never valid for a class.
          '';
        };
        enableCaddy = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Whether to add a Caddy virtual host for this instance's domain.";
        };
      };
    };
in
{
  options.services.swwstructor = {
    package = lib.mkOption {
      type = lib.types.package;
      default = defaultPkg;
      description = "The swwstructor-server package to run.";
    };
    acmeEmail = lib.mkOption {
      type = lib.types.str;
      default = "admin@example.com";
      description = "Contact e-mail for Caddy/ACME certificate issuance.";
    };
    instances = lib.mkOption {
      type = lib.types.attrsOf (lib.types.submodule instanceModule);
      default = { };
      description = "The single-tenant sites to run on this host.";
    };
  };

  config = lib.mkIf (cfg.instances != { }) {
    assertions = lib.mapAttrsToList (name: inst: {
      assertion = (inst.invitations.friendPriceId == null) == (inst.invitations.partnerPriceId == null);
      message = "swwstructor instance ${name}: configure both invitation price IDs, or leave both unset.";
    }) cfg.instances;
    systemd.services = lib.mapAttrs' (
      name: inst:
      lib.nameValuePair "swwstructor-${name}" {
        description = "swwstructor site: ${inst.domain}";
        wantedBy = [ "multi-user.target" ];
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        # age: secret decryption at start. imagemagick: HEIC -> JPEG for the
        # media library (iPhone uploads from browsers that cannot decode HEIC).
        path = [ pkgs.age pkgs.imagemagick ]
          ++ lib.optionals (artworkEnabled inst) [ pkgs.qrencode pkgs.librsvg ];
        serviceConfig = {
          Restart = "always";
          RestartSec = 3;
          User = "root";
          StateDirectory = "swwstructor/${name}";
        };
        environment = {
          PORT = toString inst.port;
          BASE_URL = "https://${inst.domain}";
          SWW_SITE_DIR = "${inst.siteDir}";
          SWW_DATA_DIR = inst.dataDir;
          SWW_STAGE = inst.stage;
          # CA bundle for the outbound Stripe/Google API TLS calls.
          SYSTEM_CERTIFICATE_PATH = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          SWW_BOOKING_TZ = inst.booking.timeZone;
          SWW_BOOKING_CALENDAR_ENABLED = lib.boolToString inst.booking.calendarEnabled;
          SWW_BOOKING_TZ_OFFSET = inst.booking.tzOffset;
          SWW_BOOKING_VENUE_NOUN = inst.booking.venueNoun;
        }
        // lib.optionalAttrs (invitationsEnabled inst) {
          SWW_INVITATION_FRIEND_PRICE_ID = inst.invitations.friendPriceId;
          SWW_INVITATION_PARTNER_PRICE_ID = inst.invitations.partnerPriceId;
        }
        // lib.optionalAttrs (artworkEnabled inst) {
          FONTCONFIG_FILE = invitationFontConfig;
          PANGOCAIRO_BACKEND = "fc";
          XDG_CACHE_HOME = "${inst.dataDir}/.cache";
        }
        // lib.optionalAttrs (inst.giftVoucher != null) {
          SWW_GIFT_VOUCHER = "${inst.giftVoucher}";
        }
        // lib.optionalAttrs (inst.giftTestPriceId != null) {
          SWW_GIFT_TEST_PRICE_ID = inst.giftTestPriceId;
        }
        // lib.optionalAttrs (inst.booking.staff != [ ]) {
          SWW_BOOKING_STAFF = lib.concatStringsSep "," inst.booking.staff;
        }
        // lib.optionalAttrs (inst.booking.replyTo != null) {
          SWW_BOOKING_REPLY_TO = inst.booking.replyTo;
        }
        // lib.optionalAttrs (inst.booking.name != null) {
          SWW_BOOKING_NAME = inst.booking.name;
        }
        // lib.optionalAttrs inst.insights {
          SWW_INSIGHTS = "on";
        }
        // lib.optionalAttrs (inst.analyticsScript != null) (
          {
            SWW_ANALYTICS_SRC = inst.analyticsScript;
            SWW_ANALYTICS_DOMAIN = inst.domain;
          }
          // lib.optionalAttrs (inst.analyticsScriptHash != null) {
            SWW_ANALYTICS_INLINE = "${
              pkgs.fetchurl {
                url = inst.analyticsScript;
                hash = inst.analyticsScriptHash;
              }
            }";
          }
        );
        # Secrets are age-decrypted with THIS host's ssh key at start — never in
        # the Nix store in plaintext, never in the unit's static environment.
        script = ''
          set -eu
          umask 077
          mkdir -p ${inst.dataDir}
          hostkey=/etc/ssh/ssh_host_ed25519_key
        ''
        + lib.optionalString (inst.masterKeyFile != null) ''
          SWW_MASTER_KEY="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.masterKeyFile})"
          export SWW_MASTER_KEY
        ''
        + lib.optionalString (inst.adminPasswordFile != null) ''
          SWW_ADMIN_PASSWORD="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.adminPasswordFile})"
          export SWW_ADMIN_PASSWORD
        ''
        + lib.optionalString (inst.stripePkFile != null) ''
          SWW_STRIPE_PK="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.stripePkFile})"
          export SWW_STRIPE_PK
        ''
        + lib.optionalString (inst.stripeSkFile != null) ''
          SWW_STRIPE_SK="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.stripeSkFile})"
          export SWW_STRIPE_SK
        ''
        + lib.optionalString (inst.stripeWebhookFile != null) ''
          SWW_STRIPE_WEBHOOK="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.stripeWebhookFile})"
          export SWW_STRIPE_WEBHOOK
        ''
        + lib.optionalString (inst.googleClientIdFile != null) ''
          SWW_GOOGLE_CLIENT_ID="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.googleClientIdFile})"
          export SWW_GOOGLE_CLIENT_ID
        ''
        + lib.optionalString (inst.googleClientSecretFile != null) ''
          SWW_GOOGLE_CLIENT_SECRET="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.googleClientSecretFile})"
          export SWW_GOOGLE_CLIENT_SECRET
        ''
        + lib.optionalString (inst.googleRefreshTokenFile != null) ''
          SWW_GOOGLE_REFRESH_TOKEN="$(${pkgs.age}/bin/age -d -i "$hostkey" ${inst.googleRefreshTokenFile})"
          export SWW_GOOGLE_REFRESH_TOKEN
        ''
        + ''
          exec ${inst.package}/bin/swwstructor-server
        '';
      }
    ) cfg.instances;

    services.caddy = lib.mkIf (lib.any (i: i.enableCaddy) (lib.attrValues cfg.instances)) {
      enable = true;
      email = cfg.acmeEmail;
      virtualHosts = lib.mapAttrs' (
        name: inst:
        lib.nameValuePair inst.domain {
          extraConfig = "reverse_proxy localhost:${toString inst.port}";
        }
      ) (lib.filterAttrs (_: i: i.enableCaddy) cfg.instances);
    };

    networking.firewall.allowedTCPPorts = [ 80 443 ];
  };
}
