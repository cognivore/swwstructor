{-# LANGUAGE OverloadedStrings #-}

-- | Editable site templates expressed with the same public combinators a
-- custom site can use. Build a 'Layout Block' directly or start from a
-- 'SectionSpec'. In either case the measurements and contents travel together.
module Webmonad.Contrib.Templates
  ( Section (..)
  , fromLayout
  , sectionLayout
  , pageLayout
  , storyLayout
  , productCard
  , renderSection
  , renderSections
  , pageSection
  , emptySection
  , resolvedSection
  , module Webmonad.Contrib.Partials
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import StickyWM
  ( Document, Win (..), WinType (Custom, Mast, Nav, Strip)
  , chrome, figure, headline, leafIds, prose, stickyTo
  )
import Webmonad.Contrib.Block
  ( AreaFilter, Block, BlockSym (..), RedeemSlot (..), slotIdOf, slotVisible )
import Webmonad.Contrib.Content
  ( Availability (..), Cta (..), HeroContent (..), ImageRef (..)
  , PageSpec (pageSections), Product (..), ScheduleProjection (..)
  , SectionSpec (..), SiteSpec, Story (..)
  )
import Webmonad.Contrib.Layout
  ( Layout, LayoutError, beside, document, entries, grid, weightedGrid, mapWindows
  , namespace, payloads, pinTo, prepare, stack, window
  )
import Webmonad.Contrib.Partials

-- | The constructor's original public representation. Prefer 'fromLayout'
-- to building a content map and document independently.
data Section = Section
  { secLayout :: !Document
  , secBlocks :: !(Map String Block)
  }
  deriving (Eq, Show)

-- | Resolve the window IDs of a custom layout, rejecting duplicates, broken
-- references and malformed measurements before publishing the section.
fromLayout :: Layout Block -> Either LayoutError Section
fromLayout layout = Section (document layout) . payloads <$> prepare layout

-- Built-in templates allocate their own IDs. They never consume authored IDs
-- or references, so they can keep the historical total rendering API.
builtin :: Layout Block -> Section
builtin layout = Section (document layout) (Map.fromList (entries layout))

emptySection :: Section
emptySection = builtin (stack [])

renderSection :: Int -> SectionSpec -> Section
renderSection index = builtin . sectionLayout index

renderSections :: [SectionSpec] -> Section
renderSections = builtin . pageLayout

-- | Render only the authored body. For pages with shared sections use
-- 'resolvedSection' to expand includes and the automatic header and footer.
pageSection :: PageSpec -> Section
pageSection = renderSections . pageSections

resolvedSection :: SiteSpec -> PageSpec -> Section
resolvedSection site = renderSections . resolvePage site

-- | Allocate IDs after expansion, so repeated includes are independent on the
-- page. A sticky nav with no explicit container follows the page to its end.
pageLayout :: [SectionSpec] -> Layout Block
pageLayout specs = mapWindows bindNav layout
  where
    layout = stack (zipWith sectionLayout [0 ..] specs)
    end = take 1 (reverse (leafIds (document layout)))
    bindNav w
      | wType w == Nav, Just _ <- wSticky w, null (wRefs w) = w {wRefs = end}
      | otherwise = w

-- | One template with the same stable @sN-@ window IDs used by the editor,
-- analytics, JSON clients and the public DOM. Prefixes are independent of
-- the viewport and of any provider-generated product or slot IDs.
sectionLayout :: Int -> SectionSpec -> Layout Block
sectionLayout index spec = namespace prefix $ case spec of
  Masthead name tag ->
    stack (window (chrome Mast "mast" 90) (brandMark name)
           : optional (\t -> window (chrome Strip "tag" 22) (kicker t)) tag)
  CompactMasthead name tag -> stack [fixed "compactmast" "mast" 58 (compactBrand name tag)]
  NavStrip links sticky ->
    let nav = chrome Nav "nav" 32
     in stack [window (if sticky then stickyTo 0 [] nav else nav) (navBar links)]
  Ribbon links -> stack [window (chrome Strip "ribbon" 28) (navBar links)]
  Hero h -> hero h
  FeatureSplit ratio gutter articles rail ->
    let column name = stack . concat . indexed name (\key -> map (namespace key) . storyParts)
        mainCol = column "m" articles
        railCol = column "r" rail
     in if ratio > 0 && ratio < 1 && gutter >= 0 && gutter < 320
          then beside ratio gutter mainCol railCol
          else stack [mainCol, railCol]
  StoryRow stories -> grid 4 24 (indexed "c" (\key -> namespace key . storyLayout) stories)
  ProductGrid title intro products ->
    let cards = indexed "p" (\key -> namespace key . productCard) products
     in stack (lead title intro <> [grid 4 24 cards])
  StripeCatalog title intro ->
    stack (lead title intro <> [notice "Online booking is being set up — please get in touch to book a class."])
  ScheduleClass title intro weekly slots projection ->
    let classes = [RedeemSlot s (Map.lookup (slotIdOf s) (spCompasses projection)) | s <- slots]
     in stack (lead title intro <> [calendar (T.pack prefix) weekly (spFilters projection) classes])
  UpcomingClasses title intro _ filters offers ->
    stack [fixed "upcoming" "upcoming" 380 (upcomingClasses (T.pack prefix) title intro filters offers)]
  RichColumns title texts ->
    let parts = indexed "c" (\key t -> copy key t (paragraph t)) texts
        body = case parts of
          [_] -> stack parts
          _ -> grid 4 28 parts
     in stack (optional titlePart title <> [body])
  Gallery title imgs ->
    let pictures = zip (map imageAspect imgs) (indexed "g" (image id) imgs)
     in stack (optional titlePart title <> [weightedGrid 4 20 pictures])
  CtaBand title body cta ->
    stack (titlePart title : optional bodyPart body <> optional (ctaPart 48) cta)
  Contact title body email ->
    -- Only the presence of an address reaches the template. The public
    -- block contains a reveal control and never the address itself.
    stack (titlePart title : optional bodyPart body <> optional (const (fixed "cta" "mail" 60 emailReveal)) email)
  ProseSection kick title body ->
    stack (optional kickerPart kick <> optional titlePart title <> [bodyPart body])
  FooterBand t -> stack [fixed "footer" "footer" 60 (paragraph t)]
  IncludePartial _ -> stack []
  where
    prefix = "s" <> show index

indexed :: String -> (String -> a -> b) -> [a] -> [b]
indexed prefix make = zipWith (\i -> make (prefix <> show i)) [0 :: Int ..]

optional :: (a -> b) -> Maybe a -> [b]
optional f = maybe [] (\x -> [f x])

-- Intrinsic text estimates are only needed by the native interpreter.
chars :: Text -> Int
chars = max 1 . T.length

fixed :: String -> String -> Double -> Block -> Layout Block
fixed tag key height = window (chrome (Custom tag) key height)

copy :: String -> Text -> Block -> Layout Block
copy key t = window (prose key (chars t))

bodyPart, titlePart, kickerPart :: Text -> Layout Block
bodyPart t = copy "body" t (paragraph t)
titlePart t = window (headline "h" (chars t)) (heading t)
kickerPart t = fixed "kicker" "kick" 18 (kicker t)

ctaPart :: Double -> Cta -> Layout Block
ctaPart height (Cta label href) = fixed "cta" "cta" height (linkText label href)

lead :: Maybe Text -> Maybe Text -> [Layout Block]
lead title intro = optional titlePart title <> optional (\t -> copy "intro" t (subhead t)) intro

notice :: Text -> Layout Block
notice = window (prose "body" 120) . paragraph

imageAspect :: ImageRef -> Double
imageAspect ir
  | imgAspect ir > 0 && not (isInfinite (imgAspect ir)) = imgAspect ir
  | otherwise = 1.5

image :: (Win -> Win) -> String -> ImageRef -> Layout Block
image modify key ir =
  let cap = if imgCap ir >= 0 && not (isInfinite (imgCap ir)) then imgCap ir else 360
   in window (modify (figure key (imageAspect ir) cap)) (figureBox (imgCaption ir) (imgSrc ir))

-- | A story in reading order. Use 'namespace' for each occurrence when
-- composing several stories into your own page.
storyLayout :: Story -> Layout Block
storyLayout = stack . storyParts

storyParts :: Story -> [Layout Block]
storyParts s = before <> pictures <> after
  where
    title = storyHeadline s
    titleBlock = maybe (heading title) (headingLink title) (storyHref s)
    before =
      optional kickerPart (storyKicker s)
        <> [window (headline "head" (chars title)) titleBlock]
        <> optional (\t -> copy "dek" t (subhead t)) (storyDek s)
    after = catMaybes
      [ fixed "byline" "by" 18 . byline <$> storyByline s
      , fixed "timestamp" "ts" 18 . timestamp <$> storyTimestamp s
      , bodyPart <$> storyBody s
      ]
    pin = if storyImageSticky s then pinTo 12 (stack (before <> after)) else id
    pictures = optional (image pin "img") (storyImage s)

hero :: HeroContent -> Layout Block
hero h =
  let mainCol = stack $
        optional kickerPart (heroKicker h) <> [titlePart (heroHeadline h)]
          <> optional (\t -> copy "sub" t (subhead t)) (heroDek h)
          <> optional bodyPart (heroBody h)
          <> optional (ctaPart 44) (heroCta h)
   in case heroImage h of
        Nothing -> mainCol
        Just ir -> beside 0.58 28 mainCol rail
          where rail = stack [image (pinTo 48 mainCol) "fig" ir {imgCap = max 360 (imgCap ir)}]

-- | One catalogue card. Paused listings keep the same windows as items on
-- sale. Their CTA has no form behind it.
productCard :: Product -> Layout Block
productCard item =
  stack
    [ fmap look (image id "fig" picture)
    , window (headline "name" (chars name)) (look (heading name))
    , fixed "price" "price" 34 (look (priceTag (prodPrice item)))
    , copy "blurb" blurb (look (paragraph blurb))
    , fixed "cta" "buy" 56 cta
    ]
  where
    name = prodName item
    blurb = prodBlurb item
    picture = fromMaybe (ImageRef Nothing name 1.2 220) (prodImage item)
    (look, cta) = case prodAvailability item of
      OnSale -> (id, buyButton (prodBuy item) ("Buy " <> name))
      NotOffered -> (muted, notOfferedButton "Not currently offered")

-- The standalone form has one intrinsic height, including its date controls.
calendar :: Text -> Int -> [AreaFilter] -> [RedeemSlot] -> Layout Block
calendar _ _ _ [] = notice "Scheduling opens soon — please get in touch to arrange your class."
calendar key weekly filters classes =
  let slots = map rsSlot classes
      offered = length (filter (slotVisible weekly slots) slots)
      estimate = 720 + 50 * fromIntegral ((offered + 19) `div` 20)
   in fixed "schedule" "form" estimate (scheduleForm key weekly filters classes)
