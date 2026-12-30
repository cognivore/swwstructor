{-# LANGUAGE OverloadedStrings #-}

-- | Dates, places and display availability shared by reservation and
-- redemption views. The host supplies live counts (including holds) and owns
-- admission. These pure functions never make a reservation.
module Webmonad.Contrib.Schedule
  ( SlotSpec (..)
  , ClassOffer (..)
  , RedeemSlot (..)
  , AreaFilter (..)
  , Compass (..)
  , compassName
  , compassFromName
  , compassBearing
  , ClassTicketOption (..)
  , slotIdOf
  , groupSlotsByArea
  , slotsLeft
  , fmtSlotDay
  , slotCardDate
  , isoParts
  , addDaysIso
  , mondayOf
  , weekSessionCount
  , weekIsClosed
  , slotVisible
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Webmonad.Contrib.Money (Price)

-- | A server-resolved ticket option for a dated class. These values are a
-- display snapshot, not authority to charge: checkout rechecks the selected
-- price and capacity against the live catalogue and booking state.
data ClassTicketOption = ClassTicketOption
  { ctoPriceId :: !Text
  , ctoPrice :: !Price
  , ctoSeats :: !Int
  }
  deriving (Eq, Show)

data ClassOffer = ClassOffer
  { coSlot :: !SlotSpec
  , coOptions :: ![ClassTicketOption]
  , coCompass :: !(Maybe Compass)
  -- ^ where the class's venue sits in town, when the venue book says
  }
  deriving (Eq, Show)

-- | A class on the ticket-redemption form: the slot as the server resolved
-- it (live count, area spelled out as the venue's name and address) and the
-- compass point of its venue when the venue book records one. A display
-- snapshot: redemption rechecks the slot against the live schedule.
data RedeemSlot = RedeemSlot
  { rsSlot :: !SlotSpec
  , rsCompass :: !(Maybe Compass)
  }
  deriving (Eq, Show)

-- | Where a venue sits in its city, as a visitor reads it on a class card.
-- Owner-chosen per venue, never computed from coordinates: Hackney Wick is
-- \"east\" to a Londoner although its bearing from Charing Cross is nearer
-- north-east.
data Compass
  = CompassCentral
  | CompassNorth
  | CompassNorthEast
  | CompassEast
  | CompassSouthEast
  | CompassSouth
  | CompassSouthWest
  | CompassWest
  | CompassNorthWest
  deriving (Eq, Show, Enum, Bounded)

-- | The visible label and the stored spelling: @central@, @north-east@, ...
compassName :: Compass -> Text
compassName c = case c of
  CompassCentral -> "central"
  CompassNorth -> "north"
  CompassNorthEast -> "north-east"
  CompassEast -> "east"
  CompassSouthEast -> "south-east"
  CompassSouth -> "south"
  CompassSouthWest -> "south-west"
  CompassWest -> "west"
  CompassNorthWest -> "north-west"

compassFromName :: Text -> Maybe Compass
compassFromName t = lookup (T.toLower (T.strip t)) [(compassName c, c) | c <- [minBound .. maxBound]]

-- | Clockwise degrees from north for the needle; the centre has none.
compassBearing :: Compass -> Maybe Int
compassBearing CompassCentral = Nothing
compassBearing c = Just (45 * (fromEnum c - fromEnum CompassNorth))

-- | An owner-named filter chip over dated classes: the visitor-facing label
-- (e.g. @\"East: JUJUHOME\"@) and the slot area it selects. Owner content;
-- the server resolves 'afArea' exactly as it resolves each slot's area, so
-- the renderer matches the two by plain equality.
data AreaFilter = AreaFilter
  { afLabel :: !Text
  , afArea :: !Text
  }
  deriving (Eq, Show)

-- | A bookable class slot: a calendar date, a time window, the area the class
-- runs in (the precise venue is typically announced closer to the date), and
-- how many students fit. 'slotTaken' is NOT owner content: it is the live
-- reservation count, injected by the server when the page is resolved — the
-- content codec never persists it (the same marker-resolution idea as the
-- Stripe catalogue).
data SlotSpec = SlotSpec
  { slotDate :: !Text
  -- ^ ISO date, @YYYY-MM-DD@
  , slotStart :: !Text
  -- ^ start of class, @HH:MM@ (site-local wall clock)
  , slotEnd :: !Text
  -- ^ end of class, @HH:MM@
  , slotArea :: !Text
  -- ^ neighbourhood/area label, e.g. @\"Islington \/ Finsbury Park\"@
  , slotCap :: !Int
  -- ^ places in the class
  , slotTaken :: !Int
  -- ^ live reservations (server-injected; never persisted)
  , slotDescription :: !Text
  -- ^ what this particular class is (markdown, inline marks only), shown on
  -- its card — e.g. a partner evening; @\"\"@ for an ordinary class
  }
  deriving (Eq, Show)

-- | The stable id a reservation form posts for a slot: @date-HHMM@.
slotIdOf :: SlotSpec -> Text
slotIdOf s = slotDate s <> "-" <> T.filter (/= ':') (slotStart s)

-- | Places still free (never negative).
slotsLeft :: SlotSpec -> Int
slotsLeft s = max 0 (slotCap s - slotTaken s)

-- | Group slots by area, preserving first-appearance order — one fieldset per
-- area (\"week\") in the reservation form.
groupSlotsByArea :: [SlotSpec] -> [(Text, [SlotSpec])]
groupSlotsByArea = foldr ins []
  where
    ins s acc = case lookup (slotArea s) acc of
      Just _ -> [(a, if a == slotArea s then s : ss else ss) | (a, ss) <- acc]
      Nothing -> (slotArea s, [s]) : acc

-- | @\"2026-09-01\"@ → @\"Tue 1 Sep\"@ (pure, no time dependency — Sakamoto's
-- day-of-week congruence). Malformed dates render verbatim.
fmtSlotDay :: Text -> Text
fmtSlotDay iso = case isoParts iso of
  Just (y, m, d) ->
    dayName (sakamoto y m d) <> " " <> T.pack (show d) <> " " <> monthName m
  _ -> iso
  where
    dayName n = ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"] !! max 0 (min 6 n)

monthName :: Int -> Text
monthName m = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"] !! max 0 (min 11 (m - 1))

-- | A slot card's date, spelled out: @\"2026-11-18\"@ →
-- @(\"Wednesday\", \"18\", \"November 2026\")@. Malformed dates show verbatim.
slotCardDate :: Text -> (Text, Text, Text)
slotCardDate iso = case isoParts iso of
  Just (y, m, d) ->
    ( ["Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"] !! max 0 (min 6 (sakamoto y m d))
    , T.pack (show d)
    , ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"] !! (m - 1)
        <> " " <> T.pack (show y)
    )
  _ -> ("", iso, "")

isoParts :: Text -> Maybe (Int, Int, Int)
isoParts iso = case mapM readIntT (T.splitOn "-" iso) of
  Just [y, m, d] | m >= 1 && m <= 12 && d >= 1 && d <= 31 -> Just (y, m, d)
  _ -> Nothing
  where
    readIntT t = case reads (T.unpack t) of [(n :: Int, "")] -> Just n; _ -> Nothing

sakamoto :: Int -> Int -> Int -> Int
sakamoto y m d =
  let t = [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4]
      y' = if m < 3 then y - 1 else y
   in (y' + y' `div` 4 - y' `div` 100 + y' `div` 400 + t !! (m - 1) + d) `mod` 7

-- | @YYYY-MM-DD@ plus N days (N may be negative) — pure Gregorian arithmetic.
-- Malformed dates pass through verbatim.
addDaysIso :: Int -> Text -> Text
addDaysIso n iso = case isoParts iso of
  Just (y, m, d) -> fmt (go n y m d)
  _ -> iso
  where
    go 0 y m d = (y, m, d)
    go k y m d
      | k > 0 = if d < monthLen y m then go (k - 1) y m (d + 1) else if m < 12 then go (k - 1) y (m + 1) 1 else go (k - 1) (y + 1) 1 1
      | otherwise = if d > 1 then go (k + 1) y m (d - 1) else if m > 1 then go (k + 1) y (m - 1) (monthLen y (m - 1)) else go (k + 1) (y - 1) 12 31
    monthLen y m
      | m == 2 = if leap y then 29 else 28
      | m `elem` [4, 6, 9, 11] = 30
      | otherwise = 31
    leap y = (y `mod` 4 == 0 && y `mod` 100 /= 0) || y `mod` 400 == 0
    fmt (y, m, d) = T.pack (pad 4 y <> "-" <> pad 2 m <> "-" <> pad 2 d)
    pad w v = let s = show v in replicate (w - length s) '0' <> s

-- | The Monday that starts the (ISO, Monday-based) week a date falls in —
-- the calendar's week key.
mondayOf :: Text -> Text
mondayOf iso = case isoParts iso of
  Just (y, m, d) -> addDaysIso (negate ((sakamoto y m d + 6) `mod` 7)) iso
  _ -> iso

-- | Sessions already underway in a week: distinct slots with at least one
-- reservation. Adding a student to one of these costs the teacher nothing;
-- a booking on an empty slot opens a NEW session.
weekSessionCount :: [SlotSpec] -> Text -> Int
weekSessionCount slots = count
  where
    -- A schedule can be repeated in several sections. A session that already
    -- has students counts once, including sessions earlier in the same week.
    occupied = Set.fromList [(mondayOf (slotDate s), slotIdOf s) | s <- slots, slotTaken s > 0]
    counts = Map.fromListWith (+) [(week, 1) | (week, _) <- Set.toList occupied]
    count week = Map.findWithDefault 0 week counts

-- | Whether a week has hit the per-week session cap (0 = no cap): no NEW
-- sessions may open, though started ones can still fill.
weekIsClosed :: Int -> [SlotSpec] -> Text -> Bool
weekIsClosed maxWeekly slots = \wk -> maxWeekly > 0 && count wk >= maxWeekly
  where
    count = weekSessionCount slots

-- | Whether a slot is offered to students right now: it has places, and it
-- is not an unopened slot in a week that already teaches at capacity. A slot
-- an individual (whole-class) ticket claimed has no places, so it simply
-- disappears.
slotVisible :: Int -> [SlotSpec] -> SlotSpec -> Bool
slotVisible maxWeekly slots = \s ->
  slotsLeft s > 0 && (slotTaken s > 0 || not (closed (mondayOf (slotDate s))))
  where
    closed = weekIsClosed maxWeekly slots
