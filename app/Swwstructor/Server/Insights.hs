{-# LANGUAGE OverloadedStrings #-}

-- | Visitor insights: what people do on the public pages, kept so that no
-- record can identify, follow or recognise anyone.
--
-- One record describes one stretch of one page view: which page, roughly
-- what screen size, how long somebody was actively there, which parts of the
-- page were on screen, what they pressed, and how the stretch ended. There is
-- no visitor id, no session, no cookie, no IP address, no user agent, no
-- timestamp finer than the day file it lands in, and nothing anybody typed.
-- Paths that carry a booking code, checkout code or invitation token are
-- reduced to their route ("/booking/:code") before anything is kept.
--
-- A page view sends its first stretch when it is first hidden or left (the
-- 'Opening' part, which is what counts as a view) and, if the visitor comes
-- back to the tab, later stretches as 'Continuation' parts. Parts are never
-- linked to each other: sums (time, clicks) add up exactly, and the few
-- per-view facts (scroll depth reached, which windows were reached) are sent
-- as increments so that adding parts counts each view at most once.
--
-- This module is pure: the browser's report is parsed here into the
-- consumer's types ('parseBeacon'), stored records are re-read through the
-- same constructors ('summaryFromJSON'), and 'summarise' folds them into the
-- admin report. "Swwstructor.Server.InsightsStore" owns the files.
module Swwstructor.Server.Insights
  ( -- * Where things happened
    Route (..)
  , PagePath
  , pagePathText
  , routeText
  , FormTarget (..)
  , formTargetText
  , SiteRoutes
  , siteRoutes
  , routeOf
  , formTargetOf
  , pageWindows
  , WindowId
  , windowIdText
  , windowSection
  , SlotRef
  , slotRefText
  , Host
  , hostText
  , PriceLabel
  , priceLabelText
  , FieldName
  , fieldNameText
    -- * What happened
  , Device (..)
  , deviceText
  , Origin (..)
  , originText
  , Part (..)
  , Target (..)
  , DeadKind (..)
  , deadKindText
  , isChoice
  , isCommitment
  , Click (..)
  , isRage
  , Exit (..)
  , ScrollGain
  , scrollFrom
  , scrollTo
  , Summary (..)
  , isOpening
    -- * Reading reports and records
  , Rejection (..)
  , rejectionText
  , maxBeaconBytes
  , parseBeacon
  , summaryToJSON
  , summaryFromJSON
    -- * The admin report
  , ClickKey (..)
  , ClickStats (..)
  , WindowStats (..)
  , PageStats (..)
  , DayRecords (..)
  , Report (..)
  , summarise
  , scrollThresholds
  ) where

import Control.Monad (when, (<=<))
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map as LM
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day)
import StickyWM (JSON (..), decode)
import Swwstructor.Content
  ( PageSpec (pagePath)
  , SectionSpec (ProductGrid, ScheduleClass, StripeCatalog, UpcomingClasses)
  , SiteSpec (sitePages)
  , redeemPage
  )
import Swwstructor.Templates (Section (secBlocks), resolvePage, resolvedSection)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Routes: a path with every code and token taken out
-- ---------------------------------------------------------------------------

-- | A public page path the site actually serves ("/", "/classes"). Only
-- 'routeOf' (against the live site) and the stored-record reader construct it.
newtype PagePath = PagePath Text deriving (Eq, Ord, Show)

pagePathText :: PagePath -> Text
pagePathText (PagePath p) = p

-- | Which page something happened on, or which page a link or a referrer
-- pointed at. The routes that carry a code or token keep only their shape.
data Route
  = PageRoute !PagePath
  | BookingRoute
  | SuccessRoute
  | CancelRoute
  | CheckoutRoute
  | InviteRoute
  | UnknownRoute
  -- ^ a same-site path that is none of the above (a mistyped or removed page)
  deriving (Eq, Ord, Show)

routeText :: Route -> Text
routeText r = case r of
  PageRoute p -> pagePathText p
  BookingRoute -> "/booking/:code"
  SuccessRoute -> "/success"
  CancelRoute -> "/cancel"
  CheckoutRoute -> "/checkout/:code"
  InviteRoute -> "/invite/:token"
  UnknownRoute -> "(missing page)"

-- | Where a submitted form went. Forms post to endpoints, not pages.
data FormTarget
  = BookForm
  -- ^ a class card's Book button
  | ScheduleForm
  -- ^ reserving a place with a ticket code
  | BuyForm
  -- ^ a catalogue Buy button
  | OtherForm !Route
  deriving (Eq, Ord, Show)

formTargetText :: FormTarget -> Text
formTargetText t = case t of
  BookForm -> "book"
  ScheduleForm -> "schedule"
  BuyForm -> "buy"
  OtherForm r -> routeText r

-- | A window on a page: the unit the layout engine places ("s2-upcoming").
-- Beacon windows must exist on the page they claim to come from.
newtype WindowId = WindowId Text deriving (Eq, Ord, Show)

windowIdText :: WindowId -> Text
windowIdText (WindowId w) = w

-- | The resolved section a window belongs to: window ids are namespaced by
-- section index ("s<index>-<suffix>"), see "Swwstructor.Templates".
windowSection :: WindowId -> Maybe Int
windowSection (WindowId w) = case T.uncons w of
  Just ('s', rest) -> readMaybe (T.unpack (T.takeWhile isDigit rest))
  _ -> Nothing

-- | What the live site serves: every public page and its windows, plus which
-- windows sell or book classes. Window sets are computed lazily, so reading a
-- beacon resolves only the page it names.
data SiteRoutes = SiteRoutes
  { srPages :: LM.Map Text PageWindows
  }

data PageWindows = PageWindows
  { pwAll :: Set WindowId
  , pwBooking :: Set WindowId
  }

siteRoutes :: SiteSpec -> SiteRoutes
siteRoutes site =
  -- An owner page at the redemption path replaces the derived one, so it is
  -- inserted last (fromList keeps the last value for a repeated key).
  SiteRoutes (LM.fromList [(normPath (pagePath pg), windowsOf pg) | pg <- derived <> sitePages site])
  where
    derived = maybe [] pure (redeemPage site)
    windowsOf pg =
      let ids = map (WindowId . T.pack) (M.keys (secBlocks (resolvedSection site pg)))
          sections = M.fromList (zip [0 ..] (resolvePage site pg))
          booking w = maybe False sellsSomething (windowSection w >>= (`M.lookup` sections))
       in PageWindows (S.fromList ids) (S.fromList (filter booking ids))

-- | A section where people book or buy: class cards, the ticket-code
-- reservation form, a shop grid or the live Stripe catalogue.
sellsSomething :: SectionSpec -> Bool
sellsSomething s = case s of
  UpcomingClasses {} -> True
  StripeCatalog {} -> True
  ScheduleClass {} -> True
  ProductGrid {} -> True
  _ -> False

-- | The windows of a page, in the order the layout engine names them.
pageWindows :: SiteRoutes -> Route -> Set WindowId
pageWindows sr r = maybe S.empty pwAll (pageOf sr r)

pageOf :: SiteRoutes -> Route -> Maybe PageWindows
pageOf sr (PageRoute (PagePath p)) = LM.lookup p (srPages sr)
pageOf _ _ = Nothing

isBookingWindow :: SiteRoutes -> Route -> WindowId -> Bool
isBookingWindow sr r w = maybe False (S.member w . pwBooking) (pageOf sr r)

normPath :: Text -> Text
normPath p = case T.dropWhile (== '/') p of
  "" -> "/"
  rest -> "/" <> rest

pathSegments :: Text -> (Text, [Text])
pathSegments raw =
  let path = normPath (T.takeWhile (\c -> c /= '?' && c /= '#') raw)
   in (path, filter (not . T.null) (T.splitOn "/" path))

-- | The route a same-site path names. The code or token in a booking,
-- checkout or invitation path is dropped here and never reaches a record.
routeOf :: SiteRoutes -> Text -> Route
routeOf sr raw = case segments of
  ["booking", _] -> BookingRoute
  ["booking", _, "calendar.ics"] -> BookingRoute
  ["success"] -> SuccessRoute
  ["cancel"] -> CancelRoute
  ["checkout", _] -> CheckoutRoute
  ["checkout", _, _] -> CheckoutRoute
  ["invite", _] -> InviteRoute
  ["invite", _, _] -> InviteRoute
  _
    | LM.member path (srPages sr) -> PageRoute (PagePath path)
    | otherwise -> UnknownRoute
  where
    (path, segments) = pathSegments raw

-- | Where a same-site form posts to.
formTargetOf :: SiteRoutes -> Text -> FormTarget
formTargetOf sr raw = case snd (pathSegments raw) of
  ["book"] -> BookForm
  ["schedule"] -> ScheduleForm
  ["buy", _] -> BuyForm
  _ -> OtherForm (routeOf sr raw)

-- ---------------------------------------------------------------------------
-- The small checked values a click can carry
-- ---------------------------------------------------------------------------

-- | A class slot id, "2026-12-09-1900": a date and a start time, nothing else.
newtype SlotRef = SlotRef Text deriving (Eq, Ord, Show)

slotRefText :: SlotRef -> Text
slotRefText (SlotRef s) = s

slotRef :: Text -> Maybe SlotRef
slotRef t
  | T.length t == 15
  , [y, m, d, hm] <- T.splitOn "-" t
  , T.length y == 4 && T.length m == 2 && T.length d == 2 && T.length hm == 4
  , T.all isDigit (y <> m <> d <> hm) =
      Just (SlotRef t)
  | otherwise = Nothing

-- | The host of another website a visitor followed a link to.
newtype Host = Host Text deriving (Eq, Ord, Show)

hostText :: Host -> Text
hostText (Host h) = h

host :: Text -> Maybe Host
host raw =
  let t = T.toLower raw
   in if T.length t >= 3
        && T.length t <= 100
        && T.all (\c -> isAsciiLower c || isDigit c || c == '.' || c == '-') t
        && T.isInfixOf "." t
        && not (T.isPrefixOf "." t || T.isPrefixOf "-" t)
        then Just (Host t)
        else Nothing

-- | A ticket option's price label as the page shows it ("£80").
newtype PriceLabel = PriceLabel Text deriving (Eq, Ord, Show)

priceLabelText :: PriceLabel -> Text
priceLabelText (PriceLabel p) = p

priceLabel :: Text -> Maybe PriceLabel
priceLabel t
  | T.length t <= 12 && T.any isDigit t && T.all (`elem` ("£$€0123456789.," :: String)) t = Just (PriceLabel t)
  | otherwise = Nothing

-- | The NAME of a form field somebody clicked into ("code"), never its value.
newtype FieldName = FieldName Text deriving (Eq, Ord, Show)

fieldNameText :: FieldName -> Text
fieldNameText (FieldName f) = f

fieldName :: Text -> Maybe FieldName
fieldName t
  | not (T.null t) && T.length t <= 24 && T.all (\c -> isAsciiLower c || isAsciiUpper c || c == '_') t = Just (FieldName t)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- What a record says
-- ---------------------------------------------------------------------------

-- | Screen size, in three buckets. The exact width is never kept.
data Device = Phone | Tablet | Desktop deriving (Eq, Ord, Show, Enum, Bounded)

deviceText :: Device -> Text
deviceText d = case d of
  Phone -> "phone"
  Tablet -> "tablet"
  Desktop -> "desktop"

deviceOfWidth :: Int -> Device
deviceOfWidth w
  | w < 600 = Phone
  | w < 1024 = Tablet
  | otherwise = Desktop

-- | Where a page view came from: typed in or bookmarked, another website
-- (which one is not kept), or one of this site's own pages.
data Origin = Direct | External | Internal !Route deriving (Eq, Ord, Show)

originText :: Origin -> Text
originText o = case o of
  Direct -> "direct"
  External -> "external"
  Internal r -> routeText r

-- | The first stretch of a page view counts as the view; later stretches
-- (after the visitor returned to the tab) only add time and clicks.
data Part = Opening !Origin | Continuation deriving (Eq, Show)

-- | What a click landed on. Each alternative carries only page structure.
data Target
  = NavLink !Route
  -- ^ the menu or the brand mark
  | PageLink !Route
  -- ^ a link in the page's own copy
  | OutLink !Host
  | ClassDate !SlotRef
  -- ^ a date square in the class strip
  | VenueChip !Int
  -- ^ a venue filter chip, by its position
  | TicketOption !PriceLabel
  | BookButton !SlotRef
  | SlotPick !SlotRef
  -- ^ picking a date in the ticket-code reservation form
  | ReserveButton
  | BuyButton
  | FormField !FieldName
  | OtherButton
  | Dead !DeadKind
  -- ^ something that does nothing when clicked
  deriving (Eq, Ord, Show)

data DeadKind = DeadImage | DeadHeading | DeadText | DeadCard | DeadOther
  deriving (Eq, Ord, Show, Enum, Bounded)

deadKindText :: DeadKind -> Text
deadKindText k = case k of
  DeadImage -> "image"
  DeadHeading -> "heading"
  DeadText -> "text"
  DeadCard -> "card"
  DeadOther -> "other"

-- | Looking at a particular class: a date, a venue, a ticket option.
isChoice :: Target -> Bool
isChoice t = case t of
  ClassDate _ -> True
  VenueChip _ -> True
  TicketOption _ -> True
  SlotPick _ -> True
  _ -> False

-- | Pressing the button that starts a purchase or a reservation.
isCommitment :: Target -> Bool
isCommitment t = case t of
  BookButton _ -> True
  BuyButton -> True
  ReserveButton -> True
  _ -> False

-- | One click, or a burst of rapid clicks on the same thing.
data Click = Click
  { clWindow :: !(Maybe WindowId)
  , clTarget :: !Target
  , clRepeats :: !Int
  -- ^ 1..'maxRepeats'; three or more within moments of each other is a
  -- frustrated "rage" click
  }
  deriving (Eq, Show)

isRage :: Click -> Bool
isRage c = clRepeats c >= 3

-- | How a stretch of a page view ended.
data Exit
  = ExitLink !Route
  | ExitOut !Host
  | ExitSubmit !FormTarget
  | ExitHidden
  -- ^ the tab was hidden or closed without following a link
  deriving (Eq, Ord, Show)

-- | New scroll depth reached in this stretch, in percent of the page:
-- @from < to@. Each view's parts carry disjoint, adjacent gains, so a view
-- counts once towards every depth it reached.
data ScrollGain = ScrollGain !Int !Int deriving (Eq, Show)

scrollFrom, scrollTo :: ScrollGain -> Int
scrollFrom (ScrollGain f _) = f
scrollTo (ScrollGain _ t) = t

scrollGain :: Int -> Int -> Maybe ScrollGain
scrollGain f t
  | 0 <= f && f < t && t <= 100 = Just (ScrollGain f t)
  | otherwise = Nothing

data Summary = Summary
  { suRoute :: !Route
  , suPart :: !Part
  , suDevice :: !Device
  , suActiveMs :: !Int
  -- ^ time the visitor was active with the page visible (idle stretches of
  -- more than half a minute do not count)
  , suScroll :: !(Maybe ScrollGain)
  , suAttention :: !(Map WindowId Int)
  -- ^ active milliseconds each window spent in the middle of the screen
  , suReached :: !(Set WindowId)
  -- ^ windows that crossed one second of attention for the first time in
  -- this view during this stretch
  , suClicks :: ![Click]
  , suExit :: !Exit
  , suLastWindow :: !(Maybe WindowId)
  -- ^ what was in the middle of the screen when the stretch ended
  }
  deriving (Eq, Show)

isOpening :: Summary -> Bool
isOpening s = case suPart s of
  Opening _ -> True
  Continuation -> False

-- ---------------------------------------------------------------------------
-- Reading: the browser's report and the stored record
-- ---------------------------------------------------------------------------

-- | Why a report was not kept. 'Malformed' names the offending field.
data Rejection
  = TooLarge
  | NotUtf8
  | NotJson
  | UnsupportedVersion
  | Malformed !Text
  | PageNotTracked
  -- ^ the report names a page that does not carry the recorder
  | UnknownWindow
  -- ^ a window that is not on that page (a stale tab after an edit, or forged)
  | ForeignOrigin
  -- ^ the browser said the report came from another website's page
  deriving (Eq, Ord, Show)

rejectionText :: Rejection -> Text
rejectionText r = case r of
  TooLarge -> "too large"
  NotUtf8 -> "not UTF-8"
  NotJson -> "not JSON"
  UnsupportedVersion -> "unsupported version"
  Malformed f -> "malformed field " <> f
  PageNotTracked -> "page not tracked"
  UnknownWindow -> "unknown window"
  ForeignOrigin -> "sent from another website"

-- | The largest report a browser may send. The client caps its own lists
-- far below this.
maxBeaconBytes :: Int
maxBeaconBytes = 16 * 1024

maxActiveMs, maxClicks, maxWindows, maxRepeats :: Int
maxActiveMs = 6 * 3600 * 1000
maxClicks = 60
maxWindows = 300
maxRepeats = 50

-- | Parse a browser's report against the live site. Raw paths are reduced to
-- routes here; the raw text is not part of the result.
parseBeacon :: SiteRoutes -> BS.ByteString -> Either Rejection Summary
parseBeacon sr bytes
  | BS.length bytes > maxBeaconBytes = Left TooLarge
  | otherwise = do
      text <- first (const NotUtf8) (TE.decodeUtf8' bytes)
      json <- first (const NotJson) (decode (T.unpack text))
      version <- intField "v" 0 1000 json
      when (version /= 1) (Left UnsupportedVersion)
      route <- routeOf sr <$> textField "path" 512 json
      case route of
        CheckoutRoute -> Left PageNotTracked
        InviteRoute -> Left PageNotTracked
        _ -> Right ()
      partNo <- intField "p" 0 10000 json
      part <-
        if partNo == 0
          then Opening <$> maybe (Right Direct) (origin <=< textOf "from" 512) (lookupField "from" json)
          else Right Continuation
      width <- intField "w" 0 100000 json
      let wire = Wire
            { wWindow = \w -> if S.member (WindowId w) (pageWindows sr route) then Right (WindowId w) else Left UnknownWindow
            , wLink = Right . routeOf sr
            , wForm = Right . formTargetOf sr
            }
      body route part (deviceOfWidth width) wire json
  where
    origin t
      | T.null t = Right Direct
      | t == "x" = Right External
      | "/" `T.isPrefixOf` t = Right (Internal (routeOf sr t))
      | otherwise = Left (Malformed "from")

-- | Read a record this module stored. Windows are checked for shape only:
-- the page may have changed since the record was written.
summaryFromJSON :: JSON -> Either Rejection Summary
summaryFromJSON json = do
  version <- intField "v" 0 1000 json
  when (version /= 1) (Left UnsupportedVersion)
  route <- storedRoute =<< textField "r" 512 json
  part <- case lookupField "o" json of
    Nothing -> Right Continuation
    Just o -> Opening <$> (storedOrigin =<< textOf "o" 512 o)
  device <- textField "d" 16 json >>= \d -> case d of
    "phone" -> Right Phone
    "tablet" -> Right Tablet
    "desktop" -> Right Desktop
    _ -> Left (Malformed "d")
  let wire = Wire
        { wWindow = \w -> if storedWindowShape w then Right (WindowId w) else Left (Malformed "window")
        , wLink = storedRoute
        , wForm = storedForm
        }
  body route part device wire json
  where
    storedWindowShape w =
      T.length w <= 64 && "s" `T.isPrefixOf` w && T.all (\c -> isAsciiLower c || isDigit c || c == '-') w

storedRoute :: Text -> Either Rejection Route
storedRoute t = case t of
  "/booking/:code" -> Right BookingRoute
  "/success" -> Right SuccessRoute
  "/cancel" -> Right CancelRoute
  "/checkout/:code" -> Right CheckoutRoute
  "/invite/:token" -> Right InviteRoute
  "(missing page)" -> Right UnknownRoute
  _
    | "/" `T.isPrefixOf` t
    , T.length t <= 200
    , T.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("/-_.~" :: String)) t ->
        Right (PageRoute (PagePath t))
    | otherwise -> Left (Malformed "route")

storedOrigin :: Text -> Either Rejection Origin
storedOrigin t = case t of
  "direct" -> Right Direct
  "external" -> Right External
  _ -> Internal <$> storedRoute t

storedForm :: Text -> Either Rejection FormTarget
storedForm t = case t of
  "book" -> Right BookForm
  "schedule" -> Right ScheduleForm
  "buy" -> Right BuyForm
  _ -> OtherForm <$> storedRoute t

-- | How the two readers differ: the browser sends raw paths and must name
-- windows on its page; a stored record holds routes already.
data Wire = Wire
  { wWindow :: Text -> Either Rejection WindowId
  , wLink :: Text -> Either Rejection Route
  , wForm :: Text -> Either Rejection FormTarget
  }

-- The fields both readers share.
body :: Route -> Part -> Device -> Wire -> JSON -> Either Rejection Summary
body route part device wire json = do
  active <- intField "ms" 0 maxActiveMs json
  scroll <- case (lookupField "sf" json, lookupField "st" json) of
    (Nothing, Nothing) -> Right Nothing
    (Just f, Just t) -> do
      from <- intOf "sf" 0 100 f
      to <- intOf "st" 0 100 t
      maybe (Left (Malformed "st")) (Right . Just) (scrollGain from to)
    _ -> Left (Malformed "sf")
  attention <- case lookupField "a" json of
    Nothing -> Right M.empty
    Just (JObj kvs)
      | length kvs <= maxWindows -> do
          entries <- traverse (\(k, v) -> (,) <$> wWindow wire (T.pack k) <*> intOf "a" 0 maxActiveMs v) kvs
          Right (M.fromListWith (+) entries)
    Just _ -> Left (Malformed "a")
  reached <- case lookupField "re" json of
    Nothing -> Right S.empty
    Just (JArr xs) | length xs <= maxWindows -> S.fromList <$> traverse (wWindow wire <=< textOf "re" 64) xs
    Just _ -> Left (Malformed "re")
  clicks <- case lookupField "c" json of
    Nothing -> Right []
    Just (JArr xs) | length xs <= maxClicks -> traverse (click wire) xs
    Just _ -> Left (Malformed "c")
  exit <- case lookupField "e" json of
    Nothing -> Right ExitHidden
    Just e -> exitOf wire e
  lastWindow <- optional (wWindow wire <=< textOf "lw" 64) (lookupField "lw" json)
  Right
    Summary
      { suRoute = route
      , suPart = part
      , suDevice = device
      , suActiveMs = active
      , suScroll = scroll
      , suAttention = attention
      , suReached = reached
      , suClicks = clicks
      , suExit = exit
      , suLastWindow = lastWindow
      }

click :: Wire -> JSON -> Either Rejection Click
click wire json = do
  window <- optional (wWindow wire <=< textOf "c.w" 64) (lookupField "w" json)
  kind <- textField "t" 16 json
  let arg = textField "x" 120 json
      checked name parse = arg >>= maybe (Left (Malformed ("c.x " <> name))) Right . parse
  target <- case kind of
    "nav" -> NavLink <$> (wLink wire =<< arg)
    "link" -> PageLink <$> (wLink wire =<< arg)
    "out" -> OutLink <$> checked "out" host
    "date" -> ClassDate <$> checked "date" slotRef
    "venue" -> VenueChip <$> checked "venue" (\t -> readMaybe (T.unpack t) >>= \n -> if n >= 0 && n < 32 then Just n else Nothing)
    "ticket" -> TicketOption <$> checked "ticket" priceLabel
    "book" -> BookButton <$> checked "book" slotRef
    "slot" -> SlotPick <$> checked "slot" slotRef
    "reserve" -> Right ReserveButton
    "buy" -> Right BuyButton
    "field" -> FormField <$> checked "field" fieldName
    "button" -> Right OtherButton
    "dead" -> Dead <$> checked "dead" deadKind
    _ -> Left (Malformed "c.t")
  repeats <- maybe (Right 1) (intOf "c.n" 1 maxRepeats) (lookupField "n" json)
  Right (Click window target repeats)
  where
    deadKind t = lookup t [(deadKindText k, k) | k <- [minBound .. maxBound]]

exitOf :: Wire -> JSON -> Either Rejection Exit
exitOf wire json = do
  kind <- textField "k" 16 json
  let arg = textField "x" 512 json
  case kind of
    "link" -> ExitLink <$> (wLink wire =<< arg)
    "out" -> ExitOut <$> (arg >>= maybe (Left (Malformed "e.x")) Right . host)
    "submit" -> ExitSubmit <$> (wForm wire =<< arg)
    "hidden" -> Right ExitHidden
    _ -> Left (Malformed "e.k")

-- JSON field helpers: every failure names the field.

lookupField :: String -> JSON -> Maybe JSON
lookupField k (JObj kvs) = case lookup k kvs of
  Just JNull -> Nothing
  other -> other
lookupField _ _ = Nothing

textField :: Text -> Int -> JSON -> Either Rejection Text
textField k limit json = maybe (Left (Malformed k)) (textOf k limit) (lookupField (T.unpack k) json)

textOf :: Text -> Int -> JSON -> Either Rejection Text
textOf _ limit (JStr s) | length s <= limit = Right (T.pack s)
textOf k _ _ = Left (Malformed k)

intField :: Text -> Int -> Int -> JSON -> Either Rejection Int
intField k lo hi json = maybe (Left (Malformed k)) (intOf k lo hi) (lookupField (T.unpack k) json)

intOf :: Text -> Int -> Int -> JSON -> Either Rejection Int
intOf _ lo hi (JNum d)
  | d == fromIntegral n && n >= lo && n <= hi = Right n
  where
    n = truncate (max (-1) (min 1.0e12 d)) :: Int
intOf k _ _ _ = Left (Malformed k)

optional :: (JSON -> Either Rejection a) -> Maybe JSON -> Either Rejection (Maybe a)
optional _ Nothing = Right Nothing
optional f (Just j) = Just <$> f j

-- ---------------------------------------------------------------------------
-- Writing a record
-- ---------------------------------------------------------------------------

-- | The stored form. 'summaryFromJSON' reads exactly this back.
summaryToJSON :: Summary -> JSON
summaryToJSON s =
  JObj $
    [ ("v", JNum 1)
    , ("r", str (routeText (suRoute s)))
    ]
      <> [("o", str (originText o)) | Opening o <- [suPart s]]
      <> [ ("d", str (deviceText (suDevice s)))
         , ("ms", num (suActiveMs s))
         ]
      <> concat [[("sf", num (scrollFrom g)), ("st", num (scrollTo g))] | Just g <- [suScroll s]]
      <> [("a", JObj [(T.unpack (windowIdText w), num ms) | (w, ms) <- M.toList (suAttention s)]) | not (M.null (suAttention s))]
      <> [("re", JArr (map (str . windowIdText) (S.toList (suReached s)))) | not (S.null (suReached s))]
      <> [("c", JArr (map clickJSON (suClicks s))) | not (null (suClicks s))]
      <> [("e", exitJSON (suExit s))]
      <> [("lw", str (windowIdText w)) | Just w <- [suLastWindow s]]
  where
    str = JStr . T.unpack
    num = JNum . fromIntegral
    clickJSON c =
      JObj $
        [("w", str (windowIdText w)) | Just w <- [clWindow c]]
          <> targetFields (clTarget c)
          <> [("n", num (clRepeats c)) | clRepeats c > 1]
    targetFields t = case t of
      NavLink r -> kx "nav" (routeText r)
      PageLink r -> kx "link" (routeText r)
      OutLink h -> kx "out" (hostText h)
      ClassDate s' -> kx "date" (slotRefText s')
      VenueChip n -> kx "venue" (T.pack (show n))
      TicketOption p -> kx "ticket" (priceLabelText p)
      BookButton s' -> kx "book" (slotRefText s')
      SlotPick s' -> kx "slot" (slotRefText s')
      ReserveButton -> [("t", str "reserve")]
      BuyButton -> [("t", str "buy")]
      FormField f -> kx "field" (fieldNameText f)
      OtherButton -> [("t", str "button")]
      Dead k -> kx "dead" (deadKindText k)
    kx k x = [("t", str k), ("x", str x)]
    exitJSON e = JObj $ case e of
      ExitLink r -> [("k", str "link"), ("x", str (routeText r))]
      ExitOut h -> [("k", str "out"), ("x", str (hostText h))]
      ExitSubmit f -> [("k", str "submit"), ("x", str (formTargetText f))]
      ExitHidden -> [("k", str "hidden")]

-- ---------------------------------------------------------------------------
-- The admin report
-- ---------------------------------------------------------------------------

-- | One day file's readable records and how many of its lines were not.
data DayRecords = DayRecords
  { drDay :: !Day
  , drSummaries :: ![Summary]
  , drUnreadable :: !Int
  }

data ClickKey = ClickKey
  { ckRoute :: !Route
  , ckWindow :: !(Maybe WindowId)
  , ckTarget :: !Target
  }
  deriving (Eq, Ord, Show)

data ClickStats = ClickStats
  { csClicks :: !Int
  -- ^ clicks, counting every click of a burst
  , csRage :: !Int
  -- ^ bursts of three or more rapid clicks
  }
  deriving (Eq, Show)

instance Semigroup ClickStats where
  ClickStats a b <> ClickStats c d = ClickStats (a + c) (b + d)

data WindowStats = WindowStats
  { wsAttentionMs :: !Integer
  , wsReached :: !Int
  , wsClicks :: !Int
  , wsDead :: !Int
  , wsRage :: !Int
  , wsLast :: !Int
  -- ^ how often this was on screen when somebody left the site
  }
  deriving (Eq, Show)

instance Semigroup WindowStats where
  WindowStats a b c d e f <> WindowStats a' b' c' d' e' f' =
    WindowStats (a + a') (b + b') (c + c') (d + d') (e + e') (f + f')

instance Monoid WindowStats where
  mempty = WindowStats 0 0 0 0 0 0

data PageStats = PageStats
  { psViews :: !Int
  , psActiveMs :: !Integer
  , psScroll :: !(Map Int Int)
  -- ^ depth threshold (see 'scrollThresholds') to views that reached it
  , psWindows :: !(Map WindowId WindowStats)
  , psExits :: !(Map Exit Int)
  , psLeftSite :: !Int
  -- ^ stretches that ended without going to another page of the site
  }
  deriving (Eq, Show)

instance Semigroup PageStats where
  PageStats a b c d e f <> PageStats a' b' c' d' e' f' =
    PageStats (a + a') (b + b') (M.unionWith (+) c c') (M.unionWith (<>) d d') (M.unionWith (+) e e') (f + f')

instance Monoid PageStats where
  mempty = PageStats 0 0 M.empty M.empty M.empty 0

data Report = Report
  { rpDays :: ![(Day, Int)]
  -- ^ views per day file, oldest first
  , rpViews :: !Int
  , rpActiveMs :: !Integer
  , rpDevices :: !(Map Device Int)
  , rpFlows :: !(Map (Origin, Route) Int)
  , rpPages :: !(Map Route PageStats)
  , rpClicks :: !(Map ClickKey ClickStats)
  , rpSawBooking :: !Int
  -- ^ stretches in which a class or shop section first got a second of attention
  , rpChose :: !Int
  -- ^ stretches with a click on a date, venue or ticket option
  , rpCommitted :: !Int
  -- ^ stretches with a click on Book, Buy or Reserve
  , rpUnreadable :: !Int
  }

scrollThresholds :: [Int]
scrollThresholds = [25, 50, 75, 100]

-- | Fold day files into the report. Counts are of page views and clicks,
-- never of people: nothing links two records.
summarise :: SiteRoutes -> [DayRecords] -> Report
summarise sr days =
  Report
    { rpDays = [(drDay d, length (filter isOpening (drSummaries d))) | d <- days]
    , rpViews = length openings
    , rpActiveMs = sum (map (fromIntegral . suActiveMs) all')
    , rpDevices = M.fromListWith (+) [(suDevice s, 1) | s <- openings]
    , rpFlows = M.fromListWith (+) [((o, suRoute s), 1) | s <- all', Opening o <- [suPart s]]
    , rpPages = M.fromListWith (<>) [(suRoute s, pageStats s) | s <- all']
    , rpClicks =
        M.fromListWith
          (<>)
          [ (ClickKey (suRoute s) (clWindow c) (clTarget c), ClickStats (clRepeats c) (if isRage c then 1 else 0))
          | s <- all'
          , c <- suClicks s
          ]
    , rpSawBooking = count (\s -> any (isBookingWindow sr (suRoute s)) (S.toList (suReached s))) all'
    , rpChose = count (any (isChoice . clTarget) . suClicks) all'
    , rpCommitted = count (any (isCommitment . clTarget) . suClicks) all'
    , rpUnreadable = sum (map drUnreadable days)
    }
  where
    all' = concatMap drSummaries days
    openings = filter isOpening all'
    count p = length . filter p

pageStats :: Summary -> PageStats
pageStats s =
  PageStats
    { psViews = if isOpening s then 1 else 0
    , psActiveMs = fromIntegral (suActiveMs s)
    , psScroll = M.fromList [(t, 1) | Just g <- [suScroll s], t <- scrollThresholds, scrollFrom g < t, t <= scrollTo g]
    , psWindows = windows
    , psExits = M.singleton (suExit s) 1
    , psLeftSite = if leftSite then 1 else 0
    }
  where
    leftSite = case suExit s of
      ExitHidden -> True
      ExitOut _ -> True
      ExitLink _ -> False
      ExitSubmit _ -> False
    windows =
      foldl'
        (\m (w, st) -> M.insertWith (<>) w st m)
        M.empty
        ( [(w, mempty {wsAttentionMs = fromIntegral ms}) | (w, ms) <- M.toList (suAttention s)]
            <> [(w, mempty {wsReached = 1}) | w <- S.toList (suReached s)]
            <> [ (w, mempty {wsClicks = clRepeats c, wsDead = dead (clTarget c), wsRage = if isRage c then 1 else 0})
               | c <- suClicks s
               , Just w <- [clWindow c]
               ]
            <> [(w, mempty {wsLast = 1}) | leftSite, Just w <- [suLastWindow s]]
        )
    dead (Dead _) = 1
    dead _ = 0
