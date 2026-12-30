-- | One provider-neutral snapshot powers the shop, booking cards and ticket
-- redemption. Hosts supply catalogue data, current availability, a local clock
-- predicate and their own venue lookup. Rendering is pure and deterministic.
--
-- 'projectSite' is a /view/ over the authored site. Always save the original
-- definitions. Check the live price and capacity again when admitting a sale.
module Webmonad.Contrib.Projection
  ( Listing (..)
  , Location (..)
  , Snapshot (..)
  , needsCatalogue
  , projectSite
  , mapAllSections
  , siteSlots
  , siteMaxWeekly
  ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Webmonad.Contrib.Block (BuyTarget (BuyTarget))
import Webmonad.Contrib.Content
  ( Availability (OnSale)
  , PageSpec (pageSections)
  , Partial (partialSections)
  , Product (..)
  , ScheduleProjection (ScheduleProjection)
  , SectionSpec (..)
  , SiteSpec (..)
  , allSectionsOf
  )
import Webmonad.Contrib.Schedule
  ( AreaFilter (..)
  , ClassOffer (ClassOffer)
  , ClassTicketOption (..)
  , Compass
  , SlotSpec (..)
  , slotIdOf
  , slotVisible
  , slotsLeft
  )

-- | A product offered in the catalogue. A positive seat count also permits
-- dated offers, subject to the section's allow-list, availability and capacity.
-- A gift-only or private lesson can stay in the shop with 'Nothing' here.
data Listing = Listing
  { listingProduct :: !Product
  , listingPlaces :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | Public venue information. The lookup receives the authored area, before
-- any display substitution. A missing venue can simply return the area.
data Location = Location
  { locationLabel :: !Text
  , locationCompass :: !(Maybe Compass)
  }
  deriving (Eq, Show)

-- | The inputs to one consistent render. Include earlier dates in
-- 'snapshotSlots' so they count against this week's teaching limit. Omit
-- cancelled dates. 'snapshotUpcoming' is site-local and controls visibility.
data Snapshot = Snapshot
  { snapshotCatalogue :: ![Listing]
  , snapshotSlots :: ![SlotSpec]
  , snapshotUpcoming :: SlotSpec -> Bool
  , snapshotLocation :: Text -> Location
  }

-- | A host can skip the provider round-trip when no section needs a feed.
needsCatalogue :: SiteSpec -> Bool
needsCatalogue = any needs . allSectionsOf
  where
    needs StripeCatalog{} = True
    needs UpcomingClasses{} = True
    needs _ = False

-- | Visit definitions once, before expanding includes. A shared offer can be
-- included on any number of pages without duplicating its source data.
mapAllSections :: (SectionSpec -> SectionSpec) -> SiteSpec -> SiteSpec
mapAllSections f site =
  site
    { sitePages = [pg {pageSections = map f (pageSections pg)} | pg <- sitePages site]
    , sitePartials = [pt {partialSections = map f (partialSections pt)} | pt <- sitePartials site]
    }

-- | The authored schedule from pages and partials, in definition order.
siteSlots :: SiteSpec -> [SlotSpec]
siteSlots site = concat [ss | ScheduleClass _ _ _ ss _ <- allSectionsOf site]

-- | Shared weekly cap for the whole schedule. Zero means no cap.
siteMaxWeekly :: SiteSpec -> Int
siteMaxWeekly site = maximum (0 : [mw | ScheduleClass _ _ mw _ _ <- allSectionsOf site])

-- | Fill dynamic sections, including those defined in shared partials. A
-- missing catalogue keeps the owner's fallback copy. Dates are keyed by their
-- stable 'slotIdOf', even across repeated schedule definitions.
projectSite :: Snapshot -> SiteSpec -> SiteSpec
projectSite snapshot site = mapAllSections fill site
  where
    products = snapshotCatalogue snapshot
    location = snapshotLocation snapshot
    scheduled = Set.fromList (map slotIdOf (siteSlots site))
    slots = nubOrdOn slotIdOf [s | s <- snapshotSlots snapshot, Set.member (slotIdOf s) scheduled]
    available = slotVisible (siteMaxWeekly site) slots
    upcoming = filter (snapshotUpcoming snapshot) slots
    offers = sortOn (\s -> (slotDate s, slotStart s)) (filter available upcoming)
    decorate s = s {slotArea = locationLabel (location (slotArea s))}
    compass = locationCompass . location . slotArea
    chip f = f {afArea = locationLabel (location (afArea f))}
    chips = nubOrdOn afArea [chip f | UpcomingClasses _ _ _ fs _ <- allSectionsOf site, f <- fs]
    options priceIds = sortOn ctoSeats
      [ ClassTicketOption ident (prodPrice item) places
      | Listing item (Just places) <- products
      , prodAvailability item == OnSale
      , places > 0
      , let BuyTarget ident = prodBuy item
      , Set.member ident priceIds
      ]
    fill (StripeCatalog title intro)
      | not (null products) = ProductGrid title intro (map listingProduct products)
    fill (ScheduleClass title intro weekly authored _) =
      let memberIds = Set.fromList (map slotIdOf authored)
          -- Retain full classes for the sold-out state. An unopened date in a
          -- week already at capacity must not reappear when past dates drop out.
          shown = [s | s <- upcoming, Set.member (slotIdOf s) memberIds, slotTaken s > 0 || available s]
          bearings = Map.fromList [(slotIdOf s, c) | s <- shown, Just c <- [compass s]]
       in ScheduleClass title intro weekly (map decorate shown) (ScheduleProjection bearings chips)
    fill (UpcomingClasses title intro prices filters _) =
      let allowed = options (Set.fromList prices)
       in UpcomingClasses title intro prices (map chip filters)
            [ ClassOffer (decorate s) fits (compass s)
            | s <- offers
            , let fits = filter ((<= slotsLeft s) . ctoSeats) allowed
            , not (null fits)
            ]
    fill other = other
