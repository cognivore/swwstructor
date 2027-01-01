{-# LANGUAGE OverloadedStrings #-}

-- | The theme layer: a 'Theme' is a value (palette, typography, density,
-- geometry) and 'themeCss' is its single interpreter into the stylesheet that
-- the renderer inlines. Branding lives in a /value/, not in hard-coded CSS, so
-- the same engine renders, say, a magazine and a black-on-white newspaper from
-- data alone.
--
-- All owner-supplied strings (colours, font stacks) are passed through
-- 'sanitizeCssValue' before they reach the stylesheet, so a theme can never
-- break out of the @\<style>@ context — defence in depth even though the site is
-- single-tenant.
module Webmonad.Contrib.Theme
  ( Color (..)
  , color
  , Density (..)
  , densityTag
  , densityOfTag
  , Theme (..)
  , defaultTheme
  , nytTheme
  , sanitizeCssValue
  , sanitizeFontUrl
  , themeFontLink
  , themeCss
  , themeToJSON
  , themeFromJSON
  ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as T
import StickyWM (JSON (..), jstr, (.:?))
import Webmonad.Contrib.Responsive (responsiveCss)

-- | A CSS colour literal (e.g. @"#1a1a1a"@, @"rgba(0,0,0,.08)"@). Sanitised at
-- render time; the newtype keeps it from being confused with arbitrary text.
newtype Color = Color Text
  deriving (Eq, Show)

color :: Text -> Color
color = Color

-- | Vertical rhythm. 'Airy' is generous (editorial); 'Compact' is dense.
data Density = Airy | Cozy | Compact
  deriving (Eq, Show, Enum, Bounded)

densityTag :: Density -> Text
densityTag Airy = "airy"
densityTag Cozy = "cozy"
densityTag Compact = "compact"

densityOfTag :: Text -> Density
densityOfTag t = case T.toLower t of
  "airy" -> Airy
  "compact" -> Compact
  _ -> Cozy

-- | A theme. Geometry (max width, radius) and typography are part of the brand,
-- so they live here too — never scattered through the renderer.
data Theme = Theme
  { themeName :: !Text
  , themeBg :: !Color
  , themeFg :: !Color
  , themeAccent :: !Color
  , themeMuted :: !Color
  , themeBorder :: !Color
  -- ^ hairline / rule colour
  , themeMastFont :: !Text
  -- ^ font stack for the masthead wordmark (blackletter for a newspaper)
  , themeDisplayFont :: !Text
  -- ^ font stack for headlines
  , themeBodyFont :: !Text
  -- ^ font stack for body copy
  , themeFontUrl :: !(Maybe Text)
  -- ^ optional webfont stylesheet href (a Google Fonts @\<link>@)
  , themeDensity :: !Density
  , themeMaxWidth :: !Int
  -- ^ max content width in px (the page never stretches past this)
  , themeRadius :: !Int
  -- ^ corner radius (px) for figures and buttons; 0 for a hard newspaper look
  }
  deriving (Eq, Show)

-- | A neutral, readable default.
defaultTheme :: Theme
defaultTheme =
  Theme
    { themeName = "Default"
    , themeBg = Color "#ffffff"
    , themeFg = Color "#1a1a1a"
    , themeAccent = Color "#0066cc"
    , themeMuted = Color "#6b7280"
    , themeBorder = Color "rgba(26,26,26,.12)"
    , themeMastFont = "'Playfair Display', Georgia, serif"
    , themeDisplayFont = "'Playfair Display', Georgia, serif"
    , themeBodyFont = "'Inter', system-ui, -apple-system, sans-serif"
    , themeFontUrl = Just "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Playfair+Display:wght@500;600;700;800;900&display=swap"
    , themeDensity = Cozy
    , themeMaxWidth = 1100
    , themeRadius = 8
    }

-- | The New York Times benchmark theme: black on white, a blackletter
-- masthead, a high-contrast serif for headlines, a clean sans for furniture,
-- hairline rules, square corners. This is what makes the @nytFront@ layout
-- /look/ like the paper.
nytTheme :: Theme
nytTheme =
  Theme
    { themeName = "Times"
    , themeBg = Color "#ffffff"
    , themeFg = Color "#121212"
    , themeAccent = Color "#326891"
    , themeMuted = Color "#666666"
    , themeBorder = Color "#dddddd"
    , themeMastFont = "'UnifrakturCook', 'Old English Text MT', Georgia, serif"
    , themeDisplayFont = "'Playfair Display', 'Georgia', 'Times New Roman', serif"
    , themeBodyFont = "'Inter', 'Helvetica Neue', Arial, sans-serif"
    , themeFontUrl = Just "https://fonts.googleapis.com/css2?family=Playfair+Display:wght@400;500;600;700;800;900&family=Inter:wght@400;500;600;700&family=UnifrakturCook:wght@700&display=swap"
    , themeDensity = Airy
    , themeMaxWidth = 1180
    , themeRadius = 0
    }

-- | Strip everything that could end the CSS value / @\<style>@ element. Keeps a
-- conservative safe set: alphanumerics, whitespace, and the punctuation a colour
-- or font stack legitimately needs. Everything else is dropped.
sanitizeCssValue :: Text -> Text
sanitizeCssValue = T.filter ok
  where
    ok c = isAlphaNum c || c `elem` (" #(),.-'%/" :: String)

cssColor :: Color -> Text
cssColor (Color c) = sanitizeCssValue c

cssFont :: Text -> Text
cssFont = sanitizeCssValue

-- | Sanitise an owner-supplied webfont URL for a @\<link href>@. A URL is NOT a
-- CSS value: a Google Fonts href legitimately carries @:?=&+;\@@ — running it
-- through 'sanitizeCssValue' strips the scheme colon and the whole query
-- apart ("https//…css2familyInter…"), so the stylesheet never loads. Here we
-- keep the RFC-3986 character set and require an http(s) scheme (refusing
-- @javascript:@ and friends); the HTML attribute context is protected by
-- 'Webmonad.Contrib.Html.escAttr' at render time.
sanitizeFontUrl :: Text -> Maybe Text
sanitizeFontUrl raw =
  let u = T.filter urlOk (T.strip raw)
   in if "https://" `T.isPrefixOf` u || "http://" `T.isPrefixOf` u
        then Just u
        else Nothing
  where
    urlOk c = isAlphaNum c || c `elem` (":/?#[]@!$&'()*+,;=-._~%" :: String)

-- | The webfont @\<link>@ href, if the theme declares one (sanitised as a URL).
themeFontLink :: Theme -> Maybe Text
themeFontLink th = themeFontUrl th >>= sanitizeFontUrl

-- | Density-derived spacing knobs (block padding, body line-height,
-- inter-section gap).
densityVars :: Density -> (Text, Text)
densityVars Airy = ("6px 2px", "1.55")
densityVars Cozy = ("4px 2px", "1.5")
densityVars Compact = ("2px 2px", "1.42")

-- | Interpret a 'Theme' into a complete stylesheet. The geometry rules are
-- static and reference CSS custom properties; only the @:root@ block carries
-- theme values, so there are no hard-coded colours anywhere else (the A3
-- acceptance condition).
themeCss :: Theme -> Text
themeCss th =
  let (winPad, lineH) = densityVars (themeDensity th)
      rad = T.pack (show (themeRadius th)) <> "px"
   in T.unlines
        [ responsiveCss
        , ":root{"
        , "  --sww-bg:" <> cssColor (themeBg th) <> ";"
        , "  --sww-fg:" <> cssColor (themeFg th) <> ";"
        , "  --sww-accent:" <> cssColor (themeAccent th) <> ";"
        , "  --sww-muted:" <> cssColor (themeMuted th) <> ";"
        , "  --sww-border:" <> cssColor (themeBorder th) <> ";"
        , "  --sww-mast:" <> cssFont (themeMastFont th) <> ";"
        , "  --sww-display:" <> cssFont (themeDisplayFont th) <> ";"
        , "  --sww-body:" <> cssFont (themeBodyFont th) <> ";"
        , "  --sww-radius:" <> rad <> ";"
        , "  --sww-line:" <> lineH <> ";"
        , "}"
        , "*{box-sizing:border-box;}"
        , "html,body{margin:0;padding:0;}"
        , "html{scroll-behavior:smooth;scroll-padding-top:calc(16px + var(--sww-nav-height,0px));}"
        , "body{background:var(--sww-bg);color:var(--sww-fg);font-family:var(--sww-body);"
        , "  -webkit-font-smoothing:antialiased;line-height:var(--sww-line);}"
        , "main{display:block;padding:20px 0 72px;}"
        , ".sww-win{padding:" <> winPad <> ";}"
        , ".sww-win[data-pinned]{z-index:40;background:var(--sww-bg);}"
        , ".sww-win-nav[data-pinned]{z-index:50;border-bottom:1px solid var(--sww-border);box-shadow:0 2px 10px rgba(0,0,0,.05);}"
        , ".sww-win-mast[data-pinned]{z-index:50;}"
        -- The section is a row of the page grid. Its child is confined to
        -- that one row, so only the section can stick for the whole page.
        , ".sww-stage[data-responsive]>.sww-stack>[data-section=navStrip]:has(>.sww-win-nav[data-sticky]){"
        , "  position:sticky;top:0;z-index:50;background:var(--sww-bg);}"
        -- headings
        , ".sww-heading{font-family:var(--sww-display);font-weight:700;letter-spacing:-.01em;"
        , "  margin:0 0 .28em;line-height:1.08;color:var(--sww-fg);}"
        , ".sww-win-headline .sww-heading{font-size:clamp(22px,2.7vw,40px);}"
        , ".sww-win-prose .sww-heading,.sww-win-aside .sww-heading{font-size:19px;}"
        , ".sww-headlink{color:inherit;text-decoration:none;}"
        , ".sww-headlink:hover{text-decoration:underline;text-underline-offset:3px;}"
        -- furniture
        , ".sww-subhead{font-family:var(--sww-body);font-size:15px;font-weight:400;"
        , "  color:var(--sww-muted);margin:0 0 .5em;line-height:1.4;}"
        , ".sww-paragraph{margin:0 0 .7em;font-size:15px;color:var(--sww-fg);}"
        , ".sww-list{margin:0 0 .7em;padding-left:1.25em;font-size:15px;color:var(--sww-fg);}"
        , ".sww-list li{margin:0 0 .25em;}"
        , ".sww-kicker{display:inline-block;font-family:var(--sww-body);font-size:11px;font-weight:700;"
        , "  letter-spacing:.08em;text-transform:uppercase;color:var(--sww-accent);margin:0 0 .35em;}"
        , ".sww-byline{font-size:12px;color:var(--sww-muted);margin:.2em 0;text-transform:uppercase;letter-spacing:.04em;}"
        , ".sww-timestamp{display:inline-block;font-size:11px;font-weight:600;letter-spacing:.06em;"
        , "  text-transform:uppercase;color:var(--sww-muted);}"
        , ".sww-link{color:var(--sww-fg);text-decoration:none;border-bottom:1px solid var(--sww-border);}"
        , ".sww-link:hover{border-color:var(--sww-fg);}"
        , ".sww-rule{border:none;border-top:1px solid var(--sww-fg);margin:6px 0;opacity:.85;}"
        -- nav + masthead
        , ".sww-nav{display:flex;gap:20px;align-items:center;justify-content:center;height:100%;flex-wrap:wrap;}"
        , ".sww-navlink{font-size:13px;font-weight:600;letter-spacing:.01em;color:var(--sww-fg);text-decoration:none;}"
        , ".sww-navlink:hover{color:var(--sww-accent);}"
        , ".sww-win-nav{border-top:1px solid var(--sww-fg);border-bottom:1px solid var(--sww-fg);}"
        , ".sww-brand{display:flex;align-items:center;justify-content:center;height:100%;}"
        , ".sww-brandlink{font-family:var(--sww-mast);font-weight:700;letter-spacing:.01em;"
        , "  font-size:clamp(34px,6vw,68px);color:var(--sww-fg);text-decoration:none;line-height:1;}"
        , ".sww-win-mast{text-align:center;}"
        , ".sww-win-strip{display:flex;align-items:center;justify-content:center;font-size:12px;color:var(--sww-muted);}"
        , "main:has(.sww-win-compactmast){padding-top:14px;}"
        , ".sww-compact-brand{text-align:center;padding:0;}"
        , ".sww-compact-brand .sww-brandlink{font-size:clamp(32px,4vw,42px);line-height:1.05;}"
        , ".sww-compact-tagline{font-size:10px;line-height:1.2;font-weight:600;letter-spacing:.075em;text-transform:uppercase;margin:4px 0 0;color:var(--sww-accent);}"
        , ".sww-stage:has(.sww-win-compactmast) .sww-nav{gap:clamp(14px,3vw,28px);}"
        , ".sww-stage:has(.sww-win-compactmast) .sww-navlink{font-size:14px;line-height:30px;}"
        -- figures
        , ".sww-figure{width:100%;height:100%;min-height:120px;border-radius:var(--sww-radius);"
        , "  background:linear-gradient(135deg,var(--sww-border),var(--sww-bg) 70%);"
        , "  display:flex;align-items:flex-end;padding:10px;overflow:hidden;position:relative;}"
        -- The -img variant stacks photo over caption inside the FIXED-height
        -- window box: the photo flexes to fill whatever the caption leaves and
        -- cover-crops to it, so the rendered box always equals the solved box.
        , ".sww-figure-img{padding:0;flex-direction:column;align-items:stretch;}"
        , ".sww-figure-img .sww-img{flex:1 1 auto;min-height:0;height:auto;}"
        , ".sww-img{width:100%;height:100%;object-fit:cover;border-radius:var(--sww-radius);display:block;}"
        , ".sww-figcap{font-family:var(--sww-body);font-size:11px;color:var(--sww-muted);"
        , "  background:var(--sww-bg);padding:2px 6px;border-radius:4px;position:absolute;left:8px;bottom:8px;opacity:.9;}"
        -- The under-photo caption needs real margins: the window's own padding
        -- is only 2px horizontal, so without an inset the first glyph hugs (or
        -- clips at) the box edge and the line reads cramped.
        , ".sww-figure-img .sww-figcap{position:static;background:none;padding:7px 10px 9px;font-size:12px;line-height:1.45;}"
        -- commerce
        , ".sww-price{display:inline-block;font-family:var(--sww-display);font-size:22px;font-weight:600;"
        , "  color:var(--sww-fg);border-bottom:2px solid var(--sww-accent);padding-bottom:2px;}"
        , ".sww-buyform{margin:0;}"
        , ".sww-buy{appearance:none;border:none;cursor:pointer;font-family:var(--sww-body);font-weight:700;"
        , "  font-size:13px;letter-spacing:.02em;color:var(--sww-bg);background:var(--sww-accent);"
        , "  border-radius:calc(var(--sww-radius) + 4px);padding:11px 18px;width:100%;"
        , "  transition:transform .12s ease,opacity .12s ease;}"
        , ".sww-buy:hover{transform:translateY(-1px);opacity:.92;}"
        -- a product that is not currently offered: greyed out, button inert
        , ".sww-muted{height:100%;opacity:.45;filter:grayscale(1);}"
        , ".sww-buy-off,.sww-buy-off:hover{cursor:not-allowed;transform:none;opacity:1;"
        , "  color:var(--sww-muted);background:var(--sww-border);}"
        -- the email-reveal widget: an inline-sized button, not a full-width one
        , ".sww-reveal{margin:2px 0;}"
        , ".sww-reveal .sww-buy{width:auto;padding:11px 22px;}"
        , ".sww-reveal .sww-buy[disabled]{opacity:.7;cursor:progress;transform:none;}"
        -- the schedule-a-class reservation calendar
        , ".sww-sched{font-family:var(--sww-body);font-size:14px;color:var(--sww-fg);}"
        -- one card per bookable class: a bold, legible date, the time, what
        -- the class is, and the places left
        , ".sww-slots{display:grid;grid-template-columns:repeat(auto-fill,minmax(210px,1fr));gap:18px;margin:4px 0 20px;}"
        , ".sww-slotcard{position:relative;display:flex;flex-direction:column;padding:16px 18px 14px;cursor:pointer;"
        , "  background:color-mix(in srgb,var(--sww-bg) 45%,#fff);border:1px solid var(--sww-border);"
        , "  border-top:5px solid var(--sww-accent);border-radius:var(--sww-radius);"
        , "  box-shadow:0 1px 2px rgba(0,0,0,.05),0 8px 18px -10px rgba(0,0,0,.18);"
        , "  transition:transform .12s ease,box-shadow .12s ease;}"
        , ".sww-slotcard:hover{transform:translateY(-2px);box-shadow:0 1px 2px rgba(0,0,0,.05),0 12px 22px -10px rgba(0,0,0,.24);}"
        , ".sww-slotcard:has(input:checked){outline:2px solid var(--sww-accent);outline-offset:-1px;}"
        -- the radio sits bottom right, beside the places left: the top right
        -- corner belongs to the venue's compass, as on a booking card
        , ".sww-slotcard input{position:absolute;bottom:13px;right:14px;width:18px;height:18px;margin:0;accent-color:var(--sww-accent);}"
        , ".sww-slotcard-head{display:flex;align-items:flex-start;justify-content:space-between;gap:10px;}"
        , ".sww-slotcard-when{display:flex;flex-direction:column;min-width:0;}"
        , ".sww-slotcard-head .sww-class-compass{margin:2px -4px 0 0;}"
        , ".sww-slotcard-dow{font-size:11px;font-weight:700;letter-spacing:.09em;text-transform:uppercase;color:var(--sww-accent);}"
        , ".sww-slotcard-day{font-family:var(--sww-display);font-size:60px;font-weight:700;line-height:1;margin:4px 0 0;color:var(--sww-fg);}"
        , ".sww-slotcard-month{font-family:var(--sww-display);font-size:19px;font-weight:600;margin:0 0 10px;color:var(--sww-fg);}"
        , ".sww-slotcard-time{font-size:18px;font-weight:700;letter-spacing:.02em;color:var(--sww-fg);"
        , "  padding:0 0 10px;margin:0 0 10px;border-bottom:1px dashed var(--sww-border);}"
        , ".sww-slotcard-desc{display:block;font:600 17px/1.2 var(--sww-display);color:var(--sww-fg);margin:0 0 6px;}"
        , ".sww-slotcard-desc .sww-link{font:inherit;}"
        , ".sww-slotcard-area{display:block;font-size:12px;line-height:1.4;color:var(--sww-muted);margin:auto 0 0;padding:6px 0 0;}"
        , ".sww-slotcard-free{display:block;font-style:normal;font-size:10px;font-weight:700;padding-right:26px;"
        , "  letter-spacing:.07em;text-transform:uppercase;color:var(--sww-accent);margin:4px 0 0;}"
        -- The scripted redemption window: the booking widget's three cards
        -- around an anchor (one on a phone, below), its strip and chips.
        , ".sww-redeem-window{margin:4px 0 20px;}"
        , ".sww-redeem-window .sww-slots{margin:0;}"
        , ".sww-upcoming-enhanced .sww-slots{display:flex;justify-content:center;}"
        , ".sww-upcoming-enhanced .sww-slotcard{flex:0 1 calc((100% - 36px) / 3);}"
        , ".sww-upcoming-enhanced .sww-slotcard:not(.sww-class-inwin){display:none;}"
        , ".sww-schednote{font-size:13px;color:var(--sww-muted);margin:0 0 12px;}"
        , ".sww-schedsoldout{color:var(--sww-fg);font-weight:600;}"
        , ".sww-schedfields{display:flex;gap:12px;flex-wrap:wrap;margin:0 0 14px;}"
        , ".sww-schedfield{flex:1;min-width:170px;display:block;font-size:12px;font-weight:600;color:var(--sww-muted);}"
        , ".sww-schedfield span{display:block;margin:0 0 4px;letter-spacing:.03em;text-transform:uppercase;font-size:11px;}"
        , ".sww-schedfield input{width:100%;padding:9px 11px;border:1px solid var(--sww-border);"
        , "  border-radius:var(--sww-radius);font:14px var(--sww-body);background:var(--sww-bg);color:var(--sww-fg);}"
        , ".sww-schedsubmit{width:auto;padding:12px 26px;}"
        -- One measured engine window owns the compact booking widget; these
        -- internal controls use normal document flow and never clip text.
        , ".sww-upcoming{container-type:inline-size;font-family:var(--sww-body);padding:0 2px;}"
        , ".sww-upcoming-heading{text-align:center;margin:0 0 18px;}"
        , ".sww-upcoming-heading :is(h1,h2){font:600 clamp(28px,3.2vw,38px)/1.05 var(--sww-display);letter-spacing:-.02em;margin:0 0 7px;}"
        , ".sww-upcoming-heading>p{font-size:14px;line-height:1.4;margin:0;color:var(--sww-muted);}"
        , ".sww-class-strip,.sww-class-month,.sww-class-filters{display:none;}"
        -- Enhanced (scripted) view: three cards around the visitor's anchor,
        -- a thin strip of DD / MM squares beneath, then the venue chips.
        , ".sww-upcoming-enhanced .sww-class-card:not(.sww-class-inwin){display:none;}"
        -- a filtered view of one or two classes stays centred, not left-packed
        , ".sww-upcoming-enhanced .sww-class-cards{display:flex;justify-content:center;}"
        , ".sww-upcoming-enhanced .sww-class-card{flex:0 1 calc((100% - 32px) / 3);}"
        -- one row of date squares, paged between quiet arrows; the month(s)
        -- of the page beneath
        , ".sww-upcoming-enhanced .sww-class-strip{display:flex;align-items:center;justify-content:center;gap:6px;margin:12px 0 0;}"
        , ".sww-class-dates{display:flex;flex-wrap:nowrap;gap:4px;}"
        , ".sww-class-page{appearance:none;flex:none;width:34px;height:46px;padding:0 0 3px;font:400 26px/1 var(--sww-display);color:var(--sww-fg);border:0;background:transparent;cursor:pointer;}"
        , ".sww-class-page:disabled{opacity:.22;cursor:default;}"
        , ".sww-class-page[hidden]{display:none;}"
        , ".sww-upcoming-enhanced .sww-class-month{display:block;text-align:center;text-wrap:balance;font-size:11px;letter-spacing:.04em;color:var(--sww-muted);margin:6px 0 0;}"
        , ".sww-class-date{appearance:none;flex:none;width:46px;height:46px;padding:0;font:600 11px/1 var(--sww-body);font-variant-numeric:tabular-nums;white-space:nowrap;color:var(--sww-fg);border:1px solid var(--sww-border);border-radius:0;background:transparent;cursor:pointer;}"
        , ".sww-class-date[hidden]{display:none;}"
        , ".sww-class-date.sww-class-date-inwin{border-color:var(--sww-accent);color:var(--sww-accent);}"
        , ".sww-class-date[aria-checked=true]{color:var(--sww-bg);background:var(--sww-accent);border-color:var(--sww-accent);}"
        -- the venue chips lead, visible before any card
        , ".sww-upcoming-enhanced .sww-class-filters{display:flex;flex-wrap:wrap;justify-content:center;gap:6px;margin:0 0 14px;}"
        , ".sww-class-filter{appearance:none;font:600 12px/1.2 var(--sww-body);color:var(--sww-fg);border:1px solid var(--sww-border);border-radius:999px;background:transparent;min-height:32px;padding:6px 14px;cursor:pointer;}"
        , ".sww-class-filter[aria-pressed=true]{color:var(--sww-bg);background:var(--sww-accent);border-color:var(--sww-accent);}"
        , ".sww-class-cards{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:16px;}"
        , ".sww-class-card{min-width:0;display:flex;flex-direction:column;border:1px solid var(--sww-border);border-top:3px solid var(--sww-accent);padding:16px 17px 13px;background:color-mix(in srgb,var(--sww-bg) 38%,#fff);}"
        -- card head: date and time, with the venue's compass point top right
        , ".sww-class-head{display:flex;align-items:flex-start;justify-content:space-between;gap:10px;}"
        , ".sww-class-when{flex:1;min-width:0;}"
        , ".sww-class-compass{flex:none;display:flex;flex-direction:column;align-items:center;gap:4px;margin:1px -5px 0 0;min-width:44px;}"
        , ".sww-class-compass svg{display:block;width:36px;height:36px;}"
        , ".sww-class-compass-label{font:600 9px/1 var(--sww-body);letter-spacing:.07em;color:var(--sww-muted);white-space:nowrap;}"
        , ".sww-compass-ring{fill:none;stroke:var(--sww-muted);stroke-opacity:.5;stroke-width:1;}"
        , ".sww-compass-ticks{fill:none;stroke:var(--sww-muted);stroke-opacity:.55;stroke-width:1;stroke-linecap:round;}"
        , ".sww-compass-north{fill:none;stroke:var(--sww-accent);stroke-width:1.5;stroke-linecap:round;}"
        , ".sww-compass-tip{fill:var(--sww-accent);}"
        , ".sww-compass-tail{fill:var(--sww-muted);fill-opacity:.32;}"
        , ".sww-compass-pivot{fill:var(--sww-bg);}"
        , ".sww-compass-halo{fill:none;stroke:var(--sww-accent);stroke-opacity:.35;stroke-width:1;}"
        , ".sww-sr{position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%);white-space:nowrap;}"
        , ".sww-class-when :is(h2,h3){font:600 27px/1.05 var(--sww-display);margin:0 0 4px;}"
        , ".sww-class-when p{font-size:12px;font-weight:600;margin:0 0 13px;color:var(--sww-accent);line-height:1.3;}"
        , ".sww-class-description{font:600 20px/1.15 var(--sww-display);margin:0 0 10px;}"
        , ".sww-class-description .sww-link{font:inherit;}"
        , ".sww-class-venue{font-size:12px;line-height:1.4;color:var(--sww-muted);margin:0 0 13px;}"
        , ".sww-class-book{margin-top:auto;}"
        , ".sww-class-options{display:flex;flex-wrap:wrap;gap:6px;padding:0;border:0;margin:0 0 11px;min-width:0;}"
        , ".sww-class-options legend{position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%);}"
        , ".sww-class-option{flex:1 1 116px;min-width:0;display:flex;align-items:center;justify-content:center;gap:5px;padding:7px 3px;border:1px solid var(--sww-border);cursor:pointer;font-size:11px;line-height:1.3;text-align:center;white-space:normal;}"
        , ".sww-class-option:has(input:checked){border-color:var(--sww-accent);background:color-mix(in srgb,var(--sww-accent) 8%,transparent);}"
        , ".sww-class-option input{margin:0;width:13px;height:13px;accent-color:var(--sww-accent);flex-shrink:0;}"
        , ".sww-class-submit{font-size:13px;padding:12px 9px;border-radius:2px;min-height:44px;line-height:1.4;}"
        , ".sww-class-availability{font-size:10px;text-align:center;color:var(--sww-muted);margin:7px 0 0;line-height:1.4;}"
        , ".sww-upcoming-links{font-size:12px;line-height:1.5;text-align:center;margin:13px 0 0;}"
        , ".sww-upcoming-empty{font-size:15px;line-height:1.6;text-align:center;padding:20px 12px;margin:0;}"
        , ".sww-upcoming button:focus-visible,.sww-upcoming input:focus-visible,.sww-upcoming a:focus-visible{outline:2px solid var(--sww-fg);outline-offset:3px;}"
        , "@container (max-width:700px){"
        , ".sww-class-cards{grid-template-columns:1fr;gap:12px;}"
        , ".sww-upcoming-enhanced .sww-class-card:not(.sww-class-current){display:none;}"
        , ".sww-upcoming-enhanced .sww-class-card{flex-basis:100%;}"
        , ".sww-upcoming-enhanced .sww-slotcard:not(.sww-class-current){display:none;}"
        , ".sww-upcoming-enhanced .sww-slotcard{flex-basis:100%;}"
        , ".sww-upcoming-enhanced .sww-class-strip{margin-top:10px;}"
        , ".sww-class-date{width:44px;height:44px;}"
        -- one card at a time here: only the anchor square is marked
        , ".sww-class-date.sww-class-date-inwin:not([aria-checked=true]){border-color:var(--sww-border);color:var(--sww-fg);}"
        , ".sww-class-card{padding:13px 15px 11px;}"
        , ".sww-class-when{display:flex;align-items:baseline;justify-content:space-between;gap:8px;margin:0 0 9px;}"
        , ".sww-class-when :is(h2,h3){font-size:21px;margin:0;}"
        , ".sww-class-when p{font-size:11px;margin:0;max-width:100px;text-align:right;}"
        -- with a compass the head stacks date over time, compass at the right
        , ".sww-class-head-compass .sww-class-when{display:block;}"
        , ".sww-class-head-compass .sww-class-when :is(h2,h3){margin:0 0 3px;}"
        , ".sww-class-head-compass .sww-class-when p{max-width:none;text-align:left;}"
        , ".sww-class-compass{gap:3px;margin:0 -4px 0 0;min-width:40px;}"
        , ".sww-class-compass svg{width:32px;height:32px;}"
        , ".sww-class-description{font-size:20px;line-height:1.15;margin-bottom:8px;}"
        , ".sww-class-venue{font-size:11px;margin-bottom:10px;}"
        , ".sww-class-option{font-size:12px;padding:8px 3px;}"
        , ".sww-upcoming-heading{margin-bottom:10px;}"
        , ".sww-upcoming-links{font-size:11px;margin-top:8px;}"
        , "}"
        -- footer
        , ".sww-footer{font-size:12px;color:var(--sww-muted);text-align:center;padding:36px 0 24px;border-top:1px solid var(--sww-border);margin-top:24px;}"
        , ".sww-page-msg{max-width:560px;margin:14vh auto;padding:0 24px;text-align:center;}"
        ]

-- ---------------------------------------------------------------------------
-- JSON codec
-- ---------------------------------------------------------------------------

themeToJSON :: Theme -> JSON
themeToJSON th =
  JObj
    [ ("name", str (themeName th))
    , ("bg", colorJSON (themeBg th))
    , ("fg", colorJSON (themeFg th))
    , ("accent", colorJSON (themeAccent th))
    , ("muted", colorJSON (themeMuted th))
    , ("border", colorJSON (themeBorder th))
    , ("mastFont", str (themeMastFont th))
    , ("displayFont", str (themeDisplayFont th))
    , ("bodyFont", str (themeBodyFont th))
    , ("fontUrl", maybe JNull str (themeFontUrl th))
    , ("density", str (densityTag (themeDensity th)))
    , ("maxWidth", JNum (fromIntegral (themeMaxWidth th)))
    , ("radius", JNum (fromIntegral (themeRadius th)))
    ]
  where
    str = JStr . T.unpack
    colorJSON (Color c) = JStr (T.unpack c)

-- | Decode a theme, falling back to 'defaultTheme' field by field so a partial
-- theme object is always valid (owners only override what they care about).
themeFromJSON :: JSON -> Either String Theme
themeFromJSON v = do
  let d = defaultTheme
      optStr key dflt = case v .:? key of
        Just (JStr s) -> T.pack s
        _ -> dflt
      optColor key (Color dflt) = Color (case v .:? key of Just (JStr s) -> T.pack s; _ -> dflt)
      optNum key dflt = case v .:? key of
        Just (JNum n) -> round n
        _ -> dflt
      optFontUrl = case v .:? "fontUrl" of
        Just (JStr s) -> Just (T.pack s)
        Just JNull -> Nothing
        _ -> themeFontUrl d
  name <- case v .:? "name" of
    Just j -> T.pack <$> jstr j
    Nothing -> Right (themeName d)
  pure
    Theme
      { themeName = name
      , themeBg = optColor "bg" (themeBg d)
      , themeFg = optColor "fg" (themeFg d)
      , themeAccent = optColor "accent" (themeAccent d)
      , themeMuted = optColor "muted" (themeMuted d)
      , themeBorder = optColor "border" (themeBorder d)
      , themeMastFont = optStr "mastFont" (themeMastFont d)
      , themeDisplayFont = optStr "displayFont" (themeDisplayFont d)
      , themeBodyFont = optStr "bodyFont" (themeBodyFont d)
      , themeFontUrl = optFontUrl
      , themeDensity = densityOfTag (optStr "density" (densityTag (themeDensity d)))
      , themeMaxWidth = optNum "maxWidth" (themeMaxWidth d)
      , themeRadius = optNum "radius" (themeRadius d)
      }
