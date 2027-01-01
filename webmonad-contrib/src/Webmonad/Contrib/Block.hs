{-# LANGUAGE OverloadedStrings #-}

-- | The content DSL — a final-tagless algebra of the /things that render inside
-- a window/, orthogonal to the layout algebra (which only places and sizes).
-- Generalised from a reference content DSL: in addition to the storefront blocks
-- (@priceTag@, @buyButton@) it carries the editorial blocks an NYT-style front
-- needs (@kicker@, @byline@, @timestamp@, @headingLink@, @ruleLine@).
--
-- As in the reference app there are three coordinated pieces:
--
--   * 'BlockSym' — the surface syntax (the typeclass),
--   * 'Block' — its /initial encoding/ (the free term, what content-as-data
--     decodes to), with @instance BlockSym Block@ and 'buildBlock' the
--     initial→final transform (mirroring @StickyWM.build@), and
--   * interpreters 'HtmlBlock' (SSR) and 'PlainBlock' (text / accessibility /
--     tests).
--
-- A 'Block' also has a JSON codec ('blockToJSON' / 'blockFromJSON') so a page is
-- literally data: @[{ template, content }]@.
module Webmonad.Contrib.Block
  ( -- * Auxiliary content values
    NavLink (..)
  , navLink
  , BuyTarget (..)
  , SlotSpec (..)
  , ClassOffer (..)
  , RedeemSlot (..)
  , AreaFilter (..)
  , Compass (..)
  , compassName
  , compassFromName
  , ClassTicketOption (..)
  , slotIdOf
  , groupSlotsByArea
  , slotsLeft
  , fmtSlotDay
  , addDaysIso
  , mondayOf
  , weekSessionCount
  , weekIsClosed
  , slotVisible
  , markdownPlain
  , markdownLabel

    -- * The algebra
  , BlockSym (..)

    -- * Initial encoding
  , Block (..)
  , buildBlock

    -- * Interpreters
  , Classes (..)
  , defaultClasses
  , PageRole (..), inPage, withPhotoFrames
  , renderBlock
  , previewBlock
  , HtmlBlock (..)
  , PlainBlock (..)

    -- * JSON codec
  , blockToJSON
  , blockFromJSON
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Webmonad.Contrib.Framing (PhotoFrame, fitWhole, focusX, focusY, frameZoom)
import Webmonad.Contrib.Html
  ( Html
  , elAttr
  , esc
  , htmlConcat
  , rawHtml
  , voidElAttr
  )
import Webmonad.Contrib.Money
  ( Cents (Cents)
  , Currency
  , Price (Price)
  , centsInt
  , currencyCode
  , currencyOfCode
  , formatPrice
  )
import Webmonad.Contrib.Markdown (markdownInline, markdownLabel, markdownPlain, markdownProse, safeHref)
import Webmonad.Contrib.Schedule
import StickyWM
  ( JSON (..)
  , jnum
  , jstr
  , (.:)
  , (.:?)
  )

-- ---------------------------------------------------------------------------
-- Auxiliary values
-- ---------------------------------------------------------------------------

-- | A navigation entry: visible label and target href.
data NavLink = NavLink
  { navLabel :: !Text
  , navHref :: !Text
  }
  deriving (Eq, Show)

navLink :: Text -> Text -> NavLink
navLink = NavLink

-- | The id a buy button posts to. The server resolves it to a priced line item
-- (so the amount is never client-supplied). A strong newtype, never a bare
-- 'Text'.
newtype BuyTarget = BuyTarget Text
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- The algebra
-- ---------------------------------------------------------------------------

-- | Content surface syntax. Every constructor is a /kind of thing that can sit
-- inside a placed window/; none of them know anything about geometry.
class BlockSym repr where
  -- | A section/article headline (rendered as a heading).
  heading :: Text -> repr

  -- | A headline that is also a link (headline text, href). NYT headlines link.
  headingLink :: Text -> Text -> repr

  -- | A standfirst / dek under a headline.
  subhead :: Text -> repr

  -- | A small label above a headline — @ANALYSIS@, @LIVE@, a section kicker.
  kicker :: Text -> repr

  -- | Body prose.
  paragraph :: Text -> repr

  -- | A byline — @"By Jane Doe"@.
  byline :: Text -> repr

  -- | A timestamp / read-length chip — @"5 MIN READ"@, @"8m ago"@.
  timestamp :: Text -> repr

  -- | A horizontal navigation bar.
  navBar :: [NavLink] -> repr

  -- | The site wordmark / masthead title.
  brandMark :: Text -> repr

  compactBrand :: Text -> Maybe Text -> repr

  -- | An image placeholder carrying its caption (a real @\<img>@ when a source
  -- url is supplied, else a captioned gradient box).
  figureBox :: Text -> Maybe Text -> repr

  -- | A commerce price.
  priceTag :: Price -> repr

  -- | A commerce call to action: a POST form to @\/buy\/<target>@.
  buyButton :: BuyTarget -> Text -> repr

  -- | The stand-in for 'buyButton' on a product that is not currently
  -- offered: a disabled button carrying the label, with no form behind it.
  notOfferedButton :: Text -> repr

  -- | Grey a block out (the other parts of a not-offered product's card).
  muted :: repr -> repr

  -- | A standalone inline link (label, href).
  linkText :: Text -> Text -> repr

  -- | The owner's email address, protected: renders a reveal widget whose
  -- client must solve a server-issued proof-of-work before the address is
  -- fetched. The address itself NEVER enters a block or the served HTML —
  -- harvesters reading the page (or the content JSON routes) get nothing.
  emailReveal :: repr

  -- | The ticket-redemption form: one card per bookable class (live
  -- \"spots free\"; full or week-capped classes disappear) showing where it
  -- is, its title and its address, then ticket code + preferred name —
  -- nothing personal — POSTing to @\/schedule@. The cards sit in the same
  -- class window as 'upcomingClasses' (the key namespaces it): with script,
  -- three around an anchor (one on a phone), a DD \/ MM strip that picks a
  -- class, and venue chips from the area filters; without script, every
  -- card in a grid. Either way the choice is the form's own radio, so it is
  -- form-post-and-navigate like 'buyButton'. The 'Int' is the per-week
  -- session cap (0 = none).
  scheduleForm :: Text -> Int -> [AreaFilter] -> [RedeemSlot] -> repr

  -- | Compact dated checkout. The key namespaces accessible date controls.
  upcomingClasses :: Text -> Maybe Text -> Maybe Text -> [AreaFilter] -> [ClassOffer] -> repr

  -- | A hairline rule — a section divider.
  ruleLine :: repr

-- ---------------------------------------------------------------------------
-- Initial encoding
-- ---------------------------------------------------------------------------

-- | The free 'BlockSym' term: what a content file decodes into, and what the
-- renderer stores per window id.
data Block
  = BHeading !Text
  | BHeadingLink !Text !Text
  | BSubhead !Text
  | BKicker !Text
  | BParagraph !Text
  | BByline !Text
  | BTimestamp !Text
  | BNavBar ![NavLink]
  | BBrandMark !Text
  | BCompactBrand !Text !(Maybe Text)
  | BFigureBox !Text !(Maybe Text)
  | BPriceTag !Price
  | BBuyButton !BuyTarget !Text
  | BNotOfferedButton !Text
  | BMuted !Block
  | BLinkText !Text !Text
  | BEmailReveal
  | BScheduleForm !Text !Int ![AreaFilter] ![RedeemSlot]
  | BUpcomingClasses !Text !(Maybe Text) !(Maybe Text) ![AreaFilter] ![ClassOffer]
  | BRuleLine
  deriving (Eq, Show)

instance BlockSym Block where
  heading = BHeading
  headingLink = BHeadingLink
  subhead = BSubhead
  kicker = BKicker
  paragraph = BParagraph
  byline = BByline
  timestamp = BTimestamp
  navBar = BNavBar
  brandMark = BBrandMark
  compactBrand = BCompactBrand
  figureBox = BFigureBox
  priceTag = BPriceTag
  buyButton = BBuyButton
  notOfferedButton = BNotOfferedButton
  muted = BMuted
  linkText = BLinkText
  emailReveal = BEmailReveal
  scheduleForm = BScheduleForm
  upcomingClasses = BUpcomingClasses
  ruleLine = BRuleLine

-- | The initial→final transform: interpret a stored 'Block' into any
-- 'BlockSym'. Mirrors @StickyWM.build@ for the layout algebra.
buildBlock :: (BlockSym repr) => Block -> repr
buildBlock (BHeading t) = heading t
buildBlock (BHeadingLink t h) = headingLink t h
buildBlock (BSubhead t) = subhead t
buildBlock (BKicker t) = kicker t
buildBlock (BParagraph t) = paragraph t
buildBlock (BByline t) = byline t
buildBlock (BTimestamp t) = timestamp t
buildBlock (BNavBar ls) = navBar ls
buildBlock (BBrandMark t) = brandMark t
buildBlock (BCompactBrand t tag) = compactBrand t tag
buildBlock (BFigureBox c s) = figureBox c s
buildBlock (BPriceTag p) = priceTag p
buildBlock (BBuyButton tgt l) = buyButton tgt l
buildBlock (BNotOfferedButton l) = notOfferedButton l
buildBlock (BMuted b) = muted (buildBlock b)
buildBlock (BLinkText l h) = linkText l h
buildBlock BEmailReveal = emailReveal
buildBlock (BScheduleForm key mw filters slots) = scheduleForm key mw filters slots
buildBlock (BUpcomingClasses key title intro filters offers) = upcomingClasses key title intro filters offers
buildBlock BRuleLine = ruleLine

-- ---------------------------------------------------------------------------
-- HTML interpreter (SSR)
-- ---------------------------------------------------------------------------

-- | The server-side rendering interpreter. CSS classes are stable (@sww-*@) so
-- the 'Webmonad.Contrib.Theme' stylesheet — and only it — controls appearance.
newtype HtmlBlock = HtmlBlock {runHtmlBlock :: Html}

instance BlockSym HtmlBlock where
  compactBrand t tag = HtmlBlock $
    elAttr "div" [("class", "sww-compact-brand")] $
      elAttr "a" [("class", "sww-brandlink"), ("href", "/")] (esc t)
        <> maybe mempty (\txt -> elAttr "p" [("class", "sww-compact-tagline")] (esc txt)) tag
  heading t = HtmlBlock (headlineHtml "h2" t Nothing)
  headingLink t h = HtmlBlock (headlineHtml "h2" t (Just h))
  subhead t = HtmlBlock $ markdownProse "sww-subhead" t
  kicker t = HtmlBlock $ elAttr "span" [("class", "sww-kicker")] (esc t)
  paragraph t = HtmlBlock $ markdownProse "sww-paragraph" t
  byline t = HtmlBlock $ elAttr "p" [("class", "sww-byline")] (esc t)
  timestamp t = HtmlBlock $ elAttr "span" [("class", "sww-timestamp")] (esc t)
  brandMark t =
    HtmlBlock $
      elAttr "div" [("class", "sww-brand")] $
        elAttr "a" [("href", "/"), ("class", "sww-brandlink")] (esc t)
  navBar = HtmlBlock . navigation ""
  figureBox cap src = HtmlBlock (picture Nothing False cap src)
  priceTag p = HtmlBlock $ elAttr "span" [("class", "sww-price")] (esc (formatPrice p))
  buyButton (BuyTarget tgt) lbl =
    HtmlBlock $
      elAttr
        "form"
        [ ("class", "sww-buyform")
        , ("method", "post")
        , ("action", "/buy/" <> tgt)
        ]
        (elAttr "button" [("class", "sww-buy"), ("type", "submit")] (esc lbl))
  notOfferedButton lbl =
    HtmlBlock $
      elAttr "button" [("class", "sww-buy sww-buy-off"), ("type", "button"), ("disabled", "disabled")] (esc lbl)
  muted (HtmlBlock h) = HtmlBlock $ elAttr "div" [("class", "sww-muted")] h
  linkText lbl h =
    HtmlBlock $ elAttr "a" [("class", "sww-link"), ("href", safeHref h)] (esc lbl)
  emailReveal = HtmlBlock (revealButton <> rawHtml powClientJs)
  scheduleForm key weekly filters slots =
    HtmlBlock (redeemForm defaultClasses key weekly filters slots)
  upcomingClasses key title intro filters offers =
    HtmlBlock (offerCards defaultClasses key title intro filters offers)
  ruleLine = HtmlBlock $ elAttr "hr" [("class", "sww-rule")] mempty

headlineHtml :: Text -> Text -> Maybe Text -> Html
headlineHtml tag title target =
  elAttr tag [("class", "sww-heading")] $ case target of
    Nothing -> esc title
    Just url -> elAttr "a" [("class","sww-headlink"), ("href",safeHref url)] (esc title)

navigation :: Text -> [NavLink] -> Html
navigation path links =
  elAttr "nav" [("class", "sww-nav")] $
    htmlConcat
      [ elAttr "a" ([("class", "sww-navlink"), ("href", safeHref (navHref l))]
          <> [("aria-current", "page") | not (T.null path), navHref l == path]) (esc (navLabel l))
      | l <- links
      ]

-- The image and its clip share a box. Using the same point for alignment
-- and scaling keeps it in the frame at every size, without a resize client.
photoStyle :: PhotoFrame -> [(Text, Text)]
photoStyle frame
  | fitWhole frame = [("style", "object-fit:contain;object-position:center;")]
  | otherwise = [("style", "object-fit:cover;object-position:" <> point <> ";" <> zoom)]
  where
    point = T.pack (show (focusX frame)) <> "% " <> T.pack (show (focusY frame)) <> "%"
    zoom
      | frameZoom frame == 100 = ""
      | otherwise = "transform-origin:" <> point <> ";transform:scale("
          <> T.pack (show (fromIntegral (frameZoom frame) / 100 :: Double)) <> ");"

picture :: Maybe PhotoFrame -> Bool -> Text -> Maybe Text -> Html
picture frame priority cap src = case src of
  Just url ->
    elAttr "div" [("class", "sww-figure sww-figure-img")] $
      elAttr "div" [("class","sww-photo")]
        (voidElAttr "img" ([("class", "sww-img"), ("src", safeHref url), ("alt", cap)]
          <> loading <> maybe [] photoStyle frame))
        <> figcap
  Nothing ->
    elAttr "div" [("class","sww-figure"), ("role","img"), ("aria-label",cap)] figcap
  where
    loading | priority = [("fetchpriority","high")]
            | otherwise = [("loading","lazy")]
    figcap | T.null cap = mempty
           | otherwise = elAttr "span" [("class","sww-figcap")] (esc cap)

-- | A window's role in the expanded reading order. The same section may
-- lead one page and appear after a heading elsewhere.
data PageRole = PageTitle | LeadImage | Ordinary deriving (Eq, Show)

-- | Apply a shared photo preference to each matching figure, including
-- inside muted cards. Captions, dimensions and priority belong to the use.
withPhotoFrames :: Map Text PhotoFrame -> PageRole -> (Block -> Html) -> Block -> Html
withPhotoFrames frames role draw b = maybe (draw b) id (framed b)
  where
    framed (BFigureBox cap (Just url)) = do
      frame <- Map.lookup url frames
      pure (picture (Just frame) (role == LeadImage) cap (Just url))
    framed (BMuted inner) = runHtmlBlock . muted . HtmlBlock <$> framed inner
    framed _ = Nothing

-- | Decorate an HTML interpreter with document-level semantics. Keep these
-- decisions out of the stored content and off the resize path.
inPage :: Text -> Classes -> (Block -> Html) -> PageRole -> Block -> Html
inPage path classes draw role b = case b of
  BNavBar links -> navigation path links
  BHeading title | role == PageTitle -> headlineHtml "h1" title Nothing
  BHeadingLink title href | role == PageTitle -> headlineHtml "h1" title (Just href)
  BFigureBox caption url | role == LeadImage -> picture Nothing True caption url
  BUpcomingClasses key title intro filters offers ->
    offerCardsAt (role == PageTitle) classes key title intro filters offers
  _ -> draw b

-- | Presentation policy shared by the reservation and booking widgets. The
-- host chooses the routes. Visible labels and destinations are escaped by
-- the renderer. No URLs are read from catalogues or payment requests.
data Classes = Classes
  { classTitleFallback :: !Text
  , classGiftLink :: !Text
  , classRedemptionLink :: !Text
  , classContactLink :: !Text
  , classBookingAction :: !Text
  , classRedemptionAction :: !Text
  }
  deriving (Eq, Show)

defaultClasses :: Classes
defaultClasses = Classes "Workshop" "/gifts" "/classes#redeem" "/contact" "/book" "/schedule"

-- | Render a page block with the host's class copy and routes.
renderBlock :: Classes -> Block -> Html
renderBlock = blockWith (revealButton <> rawHtml powClientJs)

-- | As 'renderBlock', without any executable script, even inside a muted
-- block. Hosts can safely preview the same controls in an inert iframe.
previewBlock :: Classes -> Block -> Html
previewBlock = blockWith revealButton

blockWith :: Html -> Classes -> Block -> Html
blockWith reveal classes b = case b of
  BMuted inner -> runHtmlBlock (muted (HtmlBlock (blockWith reveal classes inner)))
  BEmailReveal -> reveal
  BScheduleForm key weekly filters slots -> redeemForm classes key weekly filters slots
  BUpcomingClasses key title intro filters offers -> offerCards classes key title intro filters offers
  _ -> runHtmlBlock (buildBlock b)

revealButton :: Html
revealButton =
    elAttr "div" [("class", "sww-reveal"), ("data-sww-reveal", "1")] (
      elAttr "button" [("class", "sww-buy sww-reveal-btn"), ("type", "button")] (esc "Show email address")
        <> elAttr "noscript" [] (esc "Please enable JavaScript to see the address (spam protection).")
    )

redeemForm :: Classes -> Text -> Int -> [AreaFilter] -> [RedeemSlot] -> Html
redeemForm display key maxWeekly filters classes =
    elAttr "form" [("class", "sww-sched"), ("id", "redeem"), ("method", "post"), ("action", safeHref (classRedemptionAction display))] $
      cards
        <> (if null offered then elAttr "p" [("class", "sww-schednote sww-schedsoldout")] (esc "Every class is now fully booked \x2014 get in touch and we'll find you a date.") else mempty)
        <> elAttr "div" [("class", "sww-schedfields")] (
             field "Ticket code" [("name", "code"), ("required", "required"), ("autocomplete", "off")]
               <> field "Your preferred name" [("name", "name"), ("required", "required"), ("autocomplete", "off")]
           )
        <> elAttr "button" [("class", "sww-buy sww-schedsubmit"), ("type", "submit")] (esc "Reserve my place")
  where
    field lbl attrs =
      elAttr "label" [("class", "sww-schedfield")] (elAttr "span" [] (esc lbl) <> voidElAttr "input" attrs)
    -- Only bookable classes get a card, in date order; full (or
    -- week-capped) ones are simply absent.
    slots = map rsSlot classes
    offered = sortOn (\c -> (slotDate (rsSlot c), slotStart (rsSlot c))) (filter (slotVisible maxWeekly slots . rsSlot) classes)
    offeredSlots = map rsSlot offered
    -- No square starts checked: nothing is chosen until the visitor picks.
    cards
      | null offered = mempty
      | otherwise =
          elAttr "div" [("class", "sww-upcoming sww-redeem-window"), ("data-upcoming", key), ("data-upcoming-mode", "redeem"), ("role", "group"), ("aria-label", "Classes")] (
            classFilterChips key filters offeredSlots
              <> elAttr "div" [("class", "sww-slots")] (htmlConcat (zipWith slotCard [0 :: Int ..] offered))
              <> classDateStrip key Nothing offeredSlots
          )
    -- The head mirrors a class card: the date at left, the venue's
    -- compass point top right; then the class title and its address.
    slotCard n (RedeemSlot s compass) =
      let left = slotsLeft s
          freeLabel
            | left == 1 = "1 spot free"
            | otherwise = T.pack (show left) <> " spots free"
          (dow, dayNum, monthYear) = slotCardDate (slotDate s)
          descLines = filter (not . T.null) (map T.strip (T.lines (slotDescription s)))
       in elAttr "label" ([("class", "sww-slotcard"), ("id", classCardId key n), ("data-class-card", T.pack (show n))]
            <> maybe [] (\i -> [("data-class-filter", T.pack (show i))]) (classFilterOf filters s)) $
            voidElAttr "input" [("type", "radio"), ("name", "slot"), ("value", slotIdOf s), ("required", "required")]
              <> elAttr "span" [("class", "sww-slotcard-head")] (
                elAttr "span" [("class", "sww-slotcard-when")] (
                  elAttr "span" [("class", "sww-slotcard-dow")] (esc dow)
                    <> elAttr "span" [("class", "sww-slotcard-day")] (esc dayNum)
                    <> elAttr "span" [("class", "sww-slotcard-month")] (esc monthYear)
                )
                  <> maybe mempty compassMark compass
              )
              <> elAttr "span" [("class", "sww-slotcard-time")] (esc (slotStart s <> " \x2013 " <> slotEnd s))
              <> htmlConcat [elAttr "span" [("class", "sww-slotcard-desc")] (markdownInline l) | l <- if null descLines then [classTitleFallback display] else descLines]
              <> (if T.null (slotArea s) then mempty else elAttr "span" [("class", "sww-slotcard-area")] (esc (slotArea s)))
              <> elAttr "em" [("class", "sww-slotcard-free")] (esc freeLabel)

offerCards :: Classes -> Text -> Maybe Text -> Maybe Text -> [AreaFilter] -> [ClassOffer] -> Html
offerCards = offerCardsAt True

offerCardsAt :: Bool -> Classes -> Text -> Maybe Text -> Maybe Text -> [AreaFilter] -> [ClassOffer] -> Html
offerCardsAt primary display key title intro filters offers =
  elAttr "section" [("class", "sww-upcoming"), ("data-upcoming", key), ("aria-label", "Upcoming classes")] $
    elAttr "div" [("class", "sww-upcoming-heading")] (
      elAttr (if primary then "h1" else "h2") [] (esc (maybe "Book your next class" id title))
        <> maybe mempty (\t -> elAttr "p" [] (markdownInline t)) intro
    )
      <> if null offers
        then elAttr "p" [("class", "sww-upcoming-empty")] (
          esc "New class dates are on their way. "
            <> elAttr "a" [("href", safeHref (classGiftLink display)), ("class", "sww-link")] (esc "Buy a transferable ticket")
            <> esc " or " <> elAttr "a" [("href", safeHref (classContactLink display)), ("class", "sww-link")] (esc "get in touch") <> esc "."
        )
        else
          classFilterChips key filters (map coSlot offers)
            <> elAttr "div" [("class", "sww-class-cards")] (htmlConcat (zipWith offerCard [0 :: Int ..] offers))
            <> classDateStrip key (Just 0) (map coSlot offers)
            <> elAttr "p" [("class", "sww-upcoming-links")] (
              esc "Buying for someone else? " <> elAttr "a" [("href", safeHref (classGiftLink display)), ("class", "sww-link")] (esc "Give a ticket")
                <> esc " or "
                <> elAttr "a" [("href", safeHref (classRedemptionLink display)), ("class", "sww-link")] (esc "Redeem a ticket")
            )
  where
    cardId = classCardId key
    dateLabel s = let (_, day, monthYear) = slotCardDate (slotDate s)
                  in day <> " " <> T.takeWhile (/= ' ') monthYear
    filterOf = classFilterOf filters
    offerCard n offer =
      let s = coSlot offer
          options = sortOn ctoSeats (filter (\o -> ctoSeats o > 0 && ctoSeats o <= slotsLeft s) (coOptions offer))
          (dow, day, monthYear) = slotCardDate (slotDate s)
          label = dateLabel s
          free = T.pack (show (slotsLeft s)) <> if slotsLeft s == 1 then " place left" else " places left"
       in elAttr "article" ([("class", "sww-class-card"), ("id", cardId n), ("data-class-card", T.pack (show n)),
            ("aria-labelledby", cardId n <> "-date")] <> maybe [] (\i -> [("data-class-filter", T.pack (show i))]) (filterOf s)) $
            elAttr "div" [("class", "sww-class-head" <> maybe "" (const " sww-class-head-compass") (coCompass offer))] (
              elAttr "div" [("class", "sww-class-when")] (
                elAttr (if primary then "h2" else "h3") [("id", cardId n <> "-date")] (esc (day <> " " <> monthYear))
                  <> elAttr "p" [] (esc (dow <> ", " <> slotStart s <> "–" <> slotEnd s))
              )
                <> maybe mempty compassMark (coCompass offer)
            )
              <> elAttr "div" [("class", "sww-class-description")] (markdownInline (if T.null (slotDescription s) then classTitleFallback display else slotDescription s))
              <> elAttr "p" [("class", "sww-class-venue")] (esc (slotArea s))
              <> elAttr "form" [("class", "sww-class-book"), ("method", "post"), ("action", safeHref (classBookingAction display)), ("data-book-date", label)] (
                voidElAttr "input" [("type", "hidden"), ("name", "slot"), ("value", slotIdOf s)]
                  <> elAttr "fieldset" [("class", "sww-class-options")] (
                    elAttr "legend" [] (esc "Places")
                      <> htmlConcat (zipWith (ticketOption s) [0 :: Int ..] options)
                  )
                  <> case options of
                    [] -> elAttr "p" [("class", "sww-upcoming-empty")] (esc "Please choose another class.")
                    (first : _) ->
                      let Price amount currency = ctoPrice first
                       in voidElAttr "input" [("type", "hidden"), ("name", "expectedAmount"), ("value", T.pack (show (centsInt amount)))]
                            <> voidElAttr "input" [("type", "hidden"), ("name", "expectedCurrency"), ("value", currencyCode currency)]
                            <> elAttr "button" [("type", "submit"), ("class", "sww-buy sww-class-submit")]
                              (esc ("Book " <> label <> " — " <> formatPrice (ctoPrice first)))
                            <> elAttr "p" [("class", "sww-class-availability")] (esc (free <> ". Payment confirms your place."))
              )
    ticketOption _ n option =
      let Price amount currency = ctoPrice option
          seats = ctoSeats option
       in elAttr "label" [("class", "sww-class-option")] (
            voidElAttr "input" (
              [("type", "radio"), ("name", "price"), ("value", ctoPriceId option),
               ("data-amount", T.pack (show (centsInt amount))), ("data-currency", currencyCode currency),
               ("data-price-label", formatPrice (ctoPrice option))]
                <> if n == 0 then [("checked", "checked")] else []
            )
              <> elAttr "span" [] (esc ((if seats == 1 then "1 person" else T.pack (show seats) <> " people") <> " for " <> formatPrice (ctoPrice option)))
              <> voidElAttr "input" [("type", "hidden"), ("name", "expectedAmount_" <> ctoPriceId option), ("value", T.pack (show (centsInt amount)))]
              <> voidElAttr "input" [("type", "hidden"), ("name", "expectedCurrency_" <> ctoPriceId option), ("value", currencyCode currency)]
          )

-- | A dated card's id in a class window, namespaced by its widget's key.
classCardId :: Text -> Int -> Text
classCardId key n = key <> "-class-" <> T.pack (show n)

-- | The first owner filter whose (resolved) area is this slot's area.
classFilterOf :: [AreaFilter] -> SlotSpec -> Maybe Int
classFilterOf filters s = lookup (slotArea s) (zip (map afArea filters) [0 :: Int ..])

-- | The DD \/ MM strip under a class window: one radio-like square per card,
-- in card order, controlling the card it names. The script shows it as a
-- single row, a page of squares at a time between earlier \/ later arrows,
-- with the page's month(s) beneath; however many classes there are, it
-- never grows past one row. @checked@ is the square marked at first (the
-- booking widget's anchor), or none (the redemption form, where nothing is
-- chosen yet); that square, else the first, is the one in the tab order.
-- The accessible name starts with the visible DD \/ MM (label in name) and
-- adds the weekday, full date and time, so two classes on one day stay
-- distinguishable.
classDateStrip :: Text -> Maybe Int -> [SlotSpec] -> Html
classDateStrip key checked slots =
  elAttr "div" [("class", "sww-class-strip")] (
    pager "earlier" "-1" "Earlier dates" "\x2039"
      <> elAttr "div" [("class", "sww-class-dates"), ("role", "radiogroup"), ("aria-label", "Class dates")] (htmlConcat (zipWith tab [0 :: Int ..] slots))
      <> pager "later" "1" "Later dates" "\x203A"
  )
    <> elAttr "p" [("class", "sww-class-month"), ("aria-live", "polite")] mempty
  where
    pager suffix step name glyph =
      elAttr "button" [("type", "button"), ("class", "sww-class-page"), ("id", key <> "-dates-" <> suffix), ("data-class-page", step), ("aria-label", name)] (esc glyph)
    tab n s =
      let (dow, day, monthYear) = slotCardDate (slotDate s)
          full = dow <> " " <> day <> " " <> monthYear <> ", " <> slotStart s
       in elAttr "button"
            [("type", "button"), ("role", "radio"), ("class", "sww-class-date"),
             ("id", classCardId key n <> "-tab"), ("aria-controls", classCardId key n),
             ("aria-label", dayMonth (slotDate s) <> ", " <> full), ("title", full),
             ("aria-checked", if Just n == checked then "true" else "false"),
             ("tabindex", if n == maybe 0 id checked then "0" else "-1"), ("data-class-index", T.pack (show n)),
             ("data-month", monthYear)]
            (esc (dayMonth (slotDate s)))
    -- @YYYY-MM-DD@ -> @DD / MM@: the compact strip label
    dayMonth d = case isoParts d of
      Just (_, m, dd) -> two dd <> " / " <> two m
      Nothing -> d
    two n = T.justifyRight 2 '0' (T.pack (show n))

-- | Venue chips under a class window: one per owner filter that has a class
-- here, and none at all unless at least two do.
classFilterChips :: Text -> [AreaFilter] -> [SlotSpec] -> Html
classFilterChips key filters slots
  | length chips < 2 = mempty
  | otherwise = elAttr "div" [("class", "sww-class-filters"), ("role", "group"), ("aria-label", "Filter classes by venue")] (htmlConcat chips)
  where
    chips =
      [ elAttr "button"
          [("type", "button"), ("class", "sww-class-filter"), ("aria-pressed", "false"),
           ("id", key <> "-filter-" <> T.pack (show n)),
           ("data-class-filter-chip", T.pack (show n))]
          (esc (afLabel f))
      | (n, f) <- zip [0 :: Int ..] filters
      , any (\s -> classFilterOf filters s == Just n) slots
      ]

-- | A class card's compass: a needle pointing the venue's way (a bullseye
-- for the centre) over its lowercase name. The drawing is decoration; the
-- label is the text, read as \"Location: east\". Phrasing content only (a
-- @span@, styled as a flex column), so it may sit inside the redemption
-- form's @label@ cards as well as the booking cards.
compassMark :: Compass -> Html
compassMark c =
  elAttr "span" [("class", "sww-class-compass")] $
    elAttr "svg" [("viewBox", "0 0 32 32"), ("aria-hidden", "true"), ("focusable", "false")] (
      shape "circle" [("class", "sww-compass-ring"), ("cx", "16"), ("cy", "16"), ("r", "14.5")]
        <> shape "path" [("class", "sww-compass-ticks"), ("d", "M30.5 16h-3M16 30.5v-3M1.5 16h3")]
        <> shape "path" [("class", "sww-compass-north"), ("d", "M16 1.5v3.5")]
        <> case compassBearing c of
          Nothing ->
            shape "circle" [("class", "sww-compass-halo"), ("cx", "16"), ("cy", "16"), ("r", "7.5")]
              <> shape "circle" [("class", "sww-compass-tip"), ("cx", "16"), ("cy", "16"), ("r", "3.4")]
          Just deg ->
            elAttr "g" [("transform", "rotate(" <> T.pack (show deg) <> " 16 16)")] (
              shape "path" [("class", "sww-compass-tail"), ("d", "M12.9 16h6.2L16 27z")]
                <> shape "path" [("class", "sww-compass-tip"), ("d", "M16 5l3.1 11h-6.2z")]
            )
              <> shape "circle" [("class", "sww-compass-pivot"), ("cx", "16"), ("cy", "16"), ("r", "1.6")]
    )
      <> elAttr "span" [("class", "sww-class-compass-label")] (
        elAttr "span" [("class", "sww-sr")] (esc "Location: ") <> esc (compassName c)
      )
  where
    -- SVG children are closed explicitly: HTML parses an unclosed
    -- \<circle\> inside foreign content as the parent of what follows.
    shape tag attrs = elAttr tag attrs mempty

-- | The proof-of-work reveal client — a fixed literal (never owner content),
-- bound once per page however many widgets render. Solves the server's
-- sha256 leading-zero-bits challenge in concurrent WebCrypto batches
-- (roughly a second of work), then swaps the widget for the mailto link.
powClientJs :: Text
powClientJs =
  T.concat
    [ "<script>(function(){"
    , "if(window.__swwPowBound)return;window.__swwPowBound=1;"
    , "window.__swwFillReveal=function(){var em=window.__swwRevealedEmail;if(!em)return;"
    , "var all=document.querySelectorAll('[data-sww-reveal]');"
    , "for(var q=0;q<all.length;q++){var bx=all[q];var a=document.createElement('a');"
    , "a.className='sww-link';a.href='mailto:'+em;a.textContent=em;"
    , "while(bx.firstChild)bx.removeChild(bx.firstChild);bx.appendChild(a);}};"
    , "async function sha(s){var b=new TextEncoder().encode(s);"
    , "var d=await crypto.subtle.digest('SHA-256',b);return new Uint8Array(d);}"
    , "function zbits(a){var n=0;for(var i=0;i<a.length;i++){var x=a[i];"
    , "if(x===0){n+=8;continue;}while(!(x&128)){n++;x=(x<<1)&255;}break;}return n;}"
    , "async function solve(ch,bits,onp){var nonce=0;for(;;){"
    , "var batch=[];for(var j=0;j<128;j++)batch.push(sha(ch+':'+(nonce+j)));"
    , "var rs=await Promise.all(batch);"
    , "for(var k=0;k<rs.length;k++){if(zbits(rs[k])>=bits)return nonce+k;}"
    , "nonce+=128;if(onp&&nonce%2048===0)onp(nonce);}}"
    , "document.addEventListener('click',async function(e){"
    , "var b=e.target&&e.target.closest?e.target.closest('.sww-reveal-btn'):null;if(!b)return;"
    , "var box=b.closest('[data-sww-reveal]');if(!box)return;"
    , "b.disabled=true;var t0=b.textContent;b.textContent='One moment\\u2026';"
    , "try{"
    , "var c=await fetch('/email-challenge').then(function(r){return r.json();});"
    , "var nonce=await solve(c.challenge,c.bits,function(n){b.textContent='One moment\\u2026';});"
    , "var r=await fetch('/email-reveal',{method:'POST',headers:{'Content-Type':'application/json'},"
    , "body:JSON.stringify({challenge:c.challenge,nonce:''+nonce})});"
    , "var j=await r.json();"
    -- Remember the revealed address and (re-)fill every live widget: the
    -- relayout client swaps the whole stage on resize / font arrival, which
    -- would otherwise put the button back after a successful reveal. The
    -- relayout calls window.__swwFillReveal after every swap.
    , "if(j&&j.email){window.__swwRevealedEmail=j.email;window.__swwFillReveal();}"
    , "else{b.textContent='Could not verify \\u2014 tap to retry';b.disabled=false;}"
    , "}catch(err){b.textContent=t0;b.disabled=false;}"
    , "});})();</script>"
    ]

-- ---------------------------------------------------------------------------
-- Plain interpreter (text / accessibility / tests)
-- ---------------------------------------------------------------------------

-- | A plain-text interpreter — useful in tests (no HTML to parse) and as the
-- basis of an accessible text dump.
newtype PlainBlock = PlainBlock {runPlainBlock :: Text}

instance BlockSym PlainBlock where
  heading = PlainBlock
  headingLink t _ = PlainBlock t
  subhead = PlainBlock
  kicker t = PlainBlock (T.toUpper t)
  paragraph = PlainBlock
  byline = PlainBlock
  timestamp = PlainBlock
  navBar links = PlainBlock (T.intercalate " | " (map navLabel links))
  brandMark = PlainBlock
  compactBrand t tag = PlainBlock (t <> maybe "" (" — " <>) tag)
  figureBox cap _ = PlainBlock ("(image: " <> cap <> ")")
  priceTag p = PlainBlock (formatPrice p)
  buyButton _ lbl = PlainBlock ("[" <> lbl <> "]")
  notOfferedButton lbl = PlainBlock ("(" <> lbl <> ")")
  muted = id
  linkText lbl _ = PlainBlock lbl
  emailReveal = PlainBlock "(email address \x2014 revealed on the website)"
  scheduleForm _ _ _ classes =
    PlainBlock ("(schedule a class \x2014 " <> T.pack (show (length classes)) <> " slots)")
  upcomingClasses _ title _ _ offers = PlainBlock $
    maybe "Book your next class" id title <> "\n" <> T.intercalate "\n"
      [fmtSlotDay (slotDate (coSlot offer)) <> ": " <> T.intercalate ", " [formatPrice (ctoPrice o) | o <- coOptions offer] | offer <- offers]
  ruleLine = PlainBlock "\x2014"

-- ---------------------------------------------------------------------------
-- JSON codec (content is data)
-- ---------------------------------------------------------------------------

-- | Encode a 'Block' to the wire JSON (tagged by @"b"@).
blockToJSON :: Block -> JSON
blockToJSON b = case b of
  BHeading t -> tagged "heading" [("text", JStr (T.unpack t))]
  BHeadingLink t h -> tagged "headingLink" [("text", JStr (T.unpack t)), ("href", JStr (T.unpack h))]
  BSubhead t -> tagged "subhead" [("text", JStr (T.unpack t))]
  BKicker t -> tagged "kicker" [("text", JStr (T.unpack t))]
  BParagraph t -> tagged "paragraph" [("text", JStr (T.unpack t))]
  BByline t -> tagged "byline" [("text", JStr (T.unpack t))]
  BTimestamp t -> tagged "timestamp" [("text", JStr (T.unpack t))]
  BNavBar ls -> tagged "navBar" [("links", JArr (map navLinkToJSON ls))]
  BBrandMark t -> tagged "brandMark" [("text", JStr (T.unpack t))]
  BCompactBrand t tag -> tagged "compactBrand" ([("text", JStr (T.unpack t))] <> maybe [] (\x -> [("tagline", JStr (T.unpack x))]) tag)
  BFigureBox c s -> tagged "figureBox" (("caption", JStr (T.unpack c)) : maybe [] (\u -> [("src", JStr (T.unpack u))]) s)
  BPriceTag p -> tagged "priceTag" [("price", priceToJSON p)]
  BBuyButton (BuyTarget tgt) l -> tagged "buyButton" [("target", JStr (T.unpack tgt)), ("label", JStr (T.unpack l))]
  BNotOfferedButton l -> tagged "notOfferedButton" [("label", JStr (T.unpack l))]
  BMuted inner -> tagged "muted" [("block", blockToJSON inner)]
  BLinkText l h -> tagged "linkText" [("label", JStr (T.unpack l)), ("href", JStr (T.unpack h))]
  BEmailReveal -> tagged "emailReveal" []
  BScheduleForm key mw filters classes -> tagged "scheduleForm"
    ([("key", JStr (T.unpack key)), ("maxWeekly", JNum (fromIntegral mw)), ("slots", JArr (map redeemJSON classes))]
      <> filtersJSON filters)
  BUpcomingClasses key title intro filters offers -> tagged "upcomingClasses"
    ([("key", JStr (T.unpack key)), ("offers", JArr (map offerJSON offers))]
      <> filtersJSON filters
      <> maybe [] (\t -> [("title", JStr (T.unpack t))]) title
      <> maybe [] (\t -> [("intro", JStr (T.unpack t))]) intro)
  BRuleLine -> tagged "ruleLine" []
  where
    tagged k extra = JObj (("b", JStr k) : extra)
    filtersJSON filters = if null filters then [] else [("filters", JArr [JObj [("label", JStr (T.unpack (afLabel f))), ("area", JStr (T.unpack (afArea f)))] | f <- filters])]
    offerJSON o = JObj ([("slot", slotJSON (coSlot o)), ("options", JArr (map optionJSON (coOptions o)))]
      <> compassJSON (coCompass o))
    -- a redemption class is its slot object plus, when known, a compass key
    redeemJSON (RedeemSlot s c) = JObj (slotFields s <> compassJSON c)
    compassJSON = maybe [] (\c -> [("compass", JStr (T.unpack (compassName c)))])
    optionJSON o = JObj [("priceId", JStr (T.unpack (ctoPriceId o))), ("price", priceToJSON (ctoPrice o)), ("seats", JNum (fromIntegral (ctoSeats o)))]
    -- The block codec is a render-state codec, so 'slotTaken' rides along
    -- (unlike the content codec, which never persists it).
    slotJSON = JObj . slotFields
    slotFields s =
      [ ("date", JStr (T.unpack (slotDate s)))
      , ("start", JStr (T.unpack (slotStart s)))
      , ("end", JStr (T.unpack (slotEnd s)))
      , ("area", JStr (T.unpack (slotArea s)))
      , ("cap", JNum (fromIntegral (slotCap s)))
      , ("taken", JNum (fromIntegral (slotTaken s)))
      , ("description", JStr (T.unpack (slotDescription s)))
      ]

-- | Decode a 'Block' from wire JSON.
blockFromJSON :: JSON -> Either String Block
blockFromJSON v = do
  k <- jstr =<< v .: "b"
  case k of
    "heading" -> BHeading <$> txt "text"
    "headingLink" -> BHeadingLink <$> txt "text" <*> txt "href"
    "subhead" -> BSubhead <$> txt "text"
    "kicker" -> BKicker <$> txt "text"
    "paragraph" -> BParagraph <$> txt "text"
    "byline" -> BByline <$> txt "text"
    "timestamp" -> BTimestamp <$> txt "text"
    "navBar" -> do
      arr <- jarr' =<< v .: "links"
      BNavBar <$> mapM navLinkFromJSON arr
    "brandMark" -> BBrandMark <$> txt "text"
    "compactBrand" -> BCompactBrand <$> txt "text" <*> pure (optTxt v "tagline")
    "figureBox" -> do
      c <- txt "caption"
      let s = case v .:? "src" of
            Just (JStr u) -> Just (T.pack u)
            _ -> Nothing
      pure (BFigureBox c s)
    "priceTag" -> BPriceTag <$> (priceFromJSON =<< v .: "price")
    "buyButton" -> BBuyButton . BuyTarget <$> txt "target" <*> txt "label"
    "notOfferedButton" -> BNotOfferedButton <$> txt "label"
    "muted" -> BMuted <$> (blockFromJSON =<< v .: "block")
    "linkText" -> BLinkText <$> txt "label" <*> txt "href"
    "emailReveal" -> Right BEmailReveal
    "scheduleForm" -> do
      arr <- jarr' =<< v .: "slots"
      let mw = case v .:? "maxWeekly" of
            Just (JNum n) -> round n
            _ -> 0
      BScheduleForm <$> txt "key" <*> pure mw <*> filtersOf <*> mapM (\sv -> RedeemSlot <$> slotOf sv <*> compassOf sv) arr
    "upcomingClasses" -> do
      arr <- jarr' =<< v .: "offers"
      BUpcomingClasses <$> txt "key" <*> pure (optTxt v "title") <*> pure (optTxt v "intro") <*> filtersOf <*> mapM offerOf arr
    "ruleLine" -> Right BRuleLine
    other -> Left ("unknown block kind: " ++ other)
  where
    txt key = T.pack <$> (jstr =<< v .: key)
    optTxt o k = case o .:? k of
      Just (JStr s) -> Just (T.pack s)
      _ -> Nothing
    filtersOf = case v .:? "filters" of
      Just (JArr fs) -> mapM (\f -> AreaFilter <$> (T.pack <$> (jstr =<< f .: "label")) <*> (T.pack <$> (jstr =<< f .: "area"))) fs
      _ -> Right []
    offerOf o = ClassOffer <$> (slotOf =<< o .: "slot") <*> (mapM optionOf =<< (jarr' =<< o .: "options")) <*> compassOf o
    compassOf o = case o .:? "compass" of
      Nothing -> Right Nothing
      Just (JStr t) -> maybe (Left ("unknown compass point: " <> t)) (Right . Just) (compassFromName (T.pack t))
      Just _ -> Left "compass: expected a string"
    optionOf o = do
      pid <- T.pack <$> (jstr =<< o .: "priceId")
      p <- priceFromJSON =<< o .: "price"
      n <- jnum =<< o .: "seats"
      if n < 1 || n /= fromIntegral (round n :: Int)
        then Left "A class ticket must reserve a positive whole number of places."
        else pure (ClassTicketOption pid p (round n))
    jarr' (JArr xs) = Right xs
    jarr' _ = Left "expected array"
    slotOf sv = do
      d <- T.pack <$> (jstr =<< sv .: "date")
      st <- T.pack <$> (jstr =<< sv .: "start")
      en <- T.pack <$> (jstr =<< sv .: "end")
      area <- T.pack <$> (jstr =<< sv .: "area")
      cap <- jnum =<< sv .: "cap"
      let taken = case sv .:? "taken" of
            Just (JNum n) -> round n
            _ -> 0
          desc = case sv .:? "description" of
            Just (JStr t) -> T.pack t
            _ -> ""
      pure (SlotSpec d st en area (round cap) taken desc)

navLinkToJSON :: NavLink -> JSON
navLinkToJSON (NavLink l h) = JObj [("label", JStr (T.unpack l)), ("href", JStr (T.unpack h))]

navLinkFromJSON :: JSON -> Either String NavLink
navLinkFromJSON v = do
  l <- jstr =<< v .: "label"
  h <- jstr =<< v .: "href"
  pure (NavLink (T.pack l) (T.pack h))

priceToJSON :: Price -> JSON
priceToJSON (Price c cur) =
  JObj [("amount", JNum (fromIntegral (centsInt c))), ("currency", JStr (T.unpack (currencyCode cur)))]

priceFromJSON :: JSON -> Either String Price
priceFromJSON v = do
  amount <- jnum =<< v .: "amount"
  code <- jstr =<< v .: "currency"
  cur <- maybe (Left ("unknown currency: " ++ code)) Right (currencyOfCode (T.pack code)) :: Either String Currency
  let n
        | isNaN amount || amount < 0 = 0
        | amount > 1.0e9 = 1000000000
        | otherwise = round amount
  pure (Price (Cents n) cur)
