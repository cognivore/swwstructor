{-# LANGUAGE OverloadedStrings #-}

-- AI-assisted update (Studio dashboard and search), model GPT-6, reasoning effort unavailable.
-- | The overview reads the booking ledger once, projects it to counts, and
-- never passes customer names, ticket codes, contacts or credentials to the
-- view. The command index is a separate, read-only view of authored content.
module Swwstructor.Server.Admin.Overview
  ( Overview, loadOverview, weeklyTicketSales, dashboardPage, commandIndex, sectionSummary
  , unpricedClasses, classPriceWarning
  ) where

import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day, addDays)
import Data.Time.Clock (getCurrentTime, utctDay)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import StickyWM (JSON (JObj, JStr, JArr, JNum))
import Swwstructor.Block (fmtSlotDay, markdownLabel, navLabel, slotVisible)
import Swwstructor.Content
  ( ClassOffer (coSlot), HeroContent (heroHeadline), PageSpec (..), Partial (..), SectionSpec (..), SiteSpec (..)
  , SlotSpec (..), Story (storyHeadline), allSectionsOf, redeemPage, redeemPath, slotIdOf )
import Swwstructor.Edit (isPartialPath, pageIndex, partialPath, sectionLabelOf)
import Swwstructor.Html (Html, el, elAttr, esc, htmlConcat, voidElAttr)
import Swwstructor.Money (Price (..), cents, centsInt, formatPrice)
import qualified Swwstructor.Projection as Projection
import Swwstructor.Server.Admin.Shell
import Swwstructor.Server.Booking
  ( BookingStore, BookingSnapshot, Cancellation (..), CheckoutPurpose (TestGift)
  , HoldState (HoldConfirmed), Ticket (..), bookingSnapshot, chCode, chPrice, chState
  , checkoutPurpose, snapshotAvailability, snapshotEmails, snapshotHolds
  , snapshotPending, snapshotTickets, takenFor )
import Swwstructor.Server.Insights (DayRecords (..), isOpening)
import Swwstructor.Server.InsightsStore (InsightsStore, loadDays)
import Swwstructor.Server.ReservationEmail (Delivery (deliveryState), EmailState (..), ReservationEmails (emailsDeliveries))
import Swwstructor.Server.Revisions (containerRevision, siteMetaRevision, component, pageUrl, sectionUrl)
import Swwstructor.Templates (dependentPages, includeIssues)

-- A missing or damaged report must never look like seven days with no views.
data Traffic = Disabled | Unavailable | Visits ![Int] !Int

data ClassCount = ClassCount
  { classSlot :: !SlotSpec
  , confirmed :: !Int
  , held :: !Int
  }

data Overview = Overview
  { classes :: ![ClassCount]
  , unpriced :: ![SlotSpec]
  , checkouts :: !Int
  , sales :: ![Price]
  , refunds :: !Int
  , deliveries :: !Int
  , visits :: !Traffic
  }

-- | Keep past dates in the snapshot so weekly limits match the public site.
-- Reports use UTC days, while the caller supplies the local checkout clock.
loadOverview :: BookingStore -> Maybe InsightsStore -> SiteSpec -> (SlotSpec -> Bool) -> [Projection.Listing] -> IO Overview
loadOverview bookings insights site upcoming listings = do
  snapshot <- bookingSnapshot bookings (Projection.siteSlots site)
  today <- utctDay <$> getCurrentTime
  traffic <- case insights of
    Nothing -> pure Disabled
    Just store -> do
      records <- loadDays store (firstReportDay today) today
      pure $ case records of
        Left _ -> Unavailable
        Right days -> Visits [length (filter isOpening (drSummaries d)) | d <- days] (sum (map drUnreadable days))
  pure (project today traffic site upcoming listings snapshot)

firstReportDay :: Day -> Day
firstReportDay = addDays (-6)

-- | The overview total and the Bookings filter use the same confirmed sales.
-- Use the issue day (UTC), since a checkout may start before midnight and
-- complete afterwards. Cancellations remain part of gross sales.
weeklyTicketSales :: Day -> BookingSnapshot -> M.Map (Text, Text) Price
weeklyTicketSales today snapshot = M.fromList
  [ (key, chPrice h) | h <- snapshotHolds snapshot, checkoutPurpose h /= TestGift
  , HoldConfirmed ref <- [chState h], let key = (chCode h, ref)
  , S.member key issued ]
  where
    issued = S.fromList
      [ (tkCode t, tkPaymentRef t)
      | t <- snapshotTickets snapshot, Just day <- [parseDay (T.take 10 (tkCreatedAt t))]
      , day >= firstReportDay today, day <= today ]

project :: Day -> Traffic -> SiteSpec -> (SlotSpec -> Bool) -> [Projection.Listing] -> BookingSnapshot -> Overview
project today traffic site upcoming listings snapshot =
  Overview
    { classes = map count (filter upcoming (uniqueSlots (snapshotAvailability snapshot)))
    , unpriced = unpricedClasses site upcoming listings (snapshotAvailability snapshot)
    , checkouts = length (filter ((/= TestGift) . checkoutPurpose) (snapshotPending snapshot))
    , sales = M.elems (weeklyTicketSales today snapshot)
    , refunds = length [() | t <- tickets, tkCancellation t == AwaitingRefund]
    , deliveries = length (filter needsReview (emailsDeliveries (snapshotEmails snapshot)))
    , visits = traffic
    }
  where
    tickets = snapshotTickets snapshot
    booked = takenFor tickets
    count s = let n = booked s in ClassCount s n (slotTaken s - n)
    needsReview d = case deliveryState d of
      Failed _ -> True
      Uncertain _ -> True
      _ -> False

parseDay :: Text -> Maybe Day
parseDay = parseTimeM False defaultTimeLocale "%F" . T.unpack

-- A schedule may be included on several pages. Count each time once, using
-- the original definition, as the public redemption page does.
uniqueSlots :: [SlotSpec] -> [SlotSpec]
uniqueSlots = M.elems . foldr (\s -> M.insert (slotIdOf s) s) M.empty

-- Only sections on a page sell dated tickets. An unused shared block or a
-- schedule for redeeming gifts is not evidence that the owner wants sales.
saleSections :: SiteSpec -> [(Text, [ClassOffer])]
saleSections site =
  [ (sectionUrl path index, offers)
  | (path, name, body) <- sources site
  , (index, UpcomingClasses _ _ _ _ offers) <- zip [0..] body
  , not (isPartialPath path) || not (null (dependentPages site name)) ]

-- Use the public projection for price IDs, availability and ticket sizes.
-- Only dates with space that pass the weekly limit need a matching offer.
unpricedClasses :: SiteSpec -> (SlotSpec -> Bool) -> [Projection.Listing] -> [SlotSpec] -> [SlotSpec]
unpricedClasses site upcoming listings available
  | null sections = []
  | otherwise = [s | s <- slots, upcoming s, visible s, S.notMember (slotIdOf s) offered]
  where
    slots = uniqueSlots available
    visible = slotVisible (Projection.siteMaxWeekly site) slots
    snapshot = Projection.Snapshot listings slots upcoming (\area -> Projection.Location area Nothing)
    sections = saleSections (Projection.projectSite snapshot site)
    offered = S.fromList [slotIdOf (coSlot offer) | (_, offers) <- sections, offer <- offers]

classPriceWarning :: SiteSpec -> [SlotSpec] -> Html
classPriceWarning _ [] = mempty
classPriceWarning site missing =
  elAttr "a" [("class", "home-alert class-price-warning"), ("href", target)] $
    icon "alert" <> el "span" (esc (subject <> " space but no matching ticket price. ") <> el "strong" (esc action))
      <> icon "arrow-right"
  where
    subject = case missing of
      [s] -> "The class on " <> fmtSlotDay (slotDate s) <> " at " <> slotStart s <> " has"
      _ -> number (length missing) <> " upcoming classes have"
    (target, action) = case saleSections site of
      [(url, _)] -> (url, "Edit class prices")
      _ -> ("/admin/stripe#class-prices", "Review class prices")

number :: Int -> Text
number = T.pack . show

plural :: Int -> Text -> Text
plural n noun = number n <> " " <> noun <> (if n == 1 then "" else "s")

-- The index contains no runnable commands or arbitrary URLs. The browser
-- builds destinations only for the four known read-only route variants.
commandIndex :: SiteSpec -> JSON
commandIndex site =
  JObj [("schema", JStr "studio.commands.v1"), ("items", JArr (containers <> sections <> dates))]
  where
    containers = [item (if isPartialPath path then "block" else "page") path name path [] | (path, name, _) <- sources site]
    sections =
      [ item "section" path summary (name <> " · " <> sectionLabelOf sec) [("index", JNum (fromIntegral index))]
      | (path, name, body) <- sources site, (index, sec) <- zip [(0 :: Int)..] body
      , let summary = if T.null (T.strip (sectionSummary sec)) then sectionLabelOf sec else sectionSummary sec ]
    dates =
      [ item "class" (slotIdOf slot) (className slot) (slotDate slot <> " · " <> slotStart slot <> " · " <> slotArea slot) []
      | slot <- uniqueSlots [s | ScheduleClass _ _ _ ss _ <- allSectionsOf site, s <- ss] ]
    item kind path title detail extra = JObj
      ([ ("kind", JStr kind), ("path", JStr (T.unpack path))
       , ("title", short title), ("detail", short detail) ] <> extra)
    short = JStr . T.unpack . T.take 160 . T.unwords . T.words

sources :: SiteSpec -> [(Text, Text, [SectionSpec])]
sources site =
    [(pagePath pg, pageName pg, pageSections pg) | pg <- sitePages site]
    <> [(partialPath (partialName pt), partialName pt, partialSections pt) | pt <- sitePartials site]

pageName :: PageSpec -> Text
pageName pg = if T.null (T.strip (pageTitle pg)) then pagePath pg else pageTitle pg

className :: SlotSpec -> Text
className slot = case T.strip (markdownLabel (slotDescription slot)) of
  "" -> if T.null (T.strip (slotArea slot)) then "Class" else slotArea slot
  title -> title

dashboardPage :: SiteSpec -> Overview -> Maybe Text -> Html
dashboardPage site overview message =
  editorDoc "Overview" $
    elAttr "div" [("class", "wrap home")] (htmlConcat
      [ flash message
      , elAttr "div" [("class", "page-head home-head")] (
          el "h1" (esc (if T.null (T.strip (siteTitle site)) then "Your website" else siteTitle site))
          <> elAttr "div" [("class", "inline")] (
            if hasClasses
              then action "invitations" "/admin/invitations#new-invitation" "New invitation" ""
                <> action "plus" "/admin/bookings#create-class" "New class" "primary"
              else action "media" "/admin/media" "Add media" ""
                <> action "plus" "#new-page" "New page" "primary"))
      , attention
      , elAttr "div" [("class", "home-metrics")] (htmlConcat
          [ if hasClasses then bookingMetric else pagesMetric
          , if hasBusiness then salesMetric else sharedMetric
          , trafficMetric
          ])
      , elAttr "div" [("class", "home-columns")] (
          elAttr "div" [("class", "stack")] (
            elAttr "div" [("id", "studio-drafts"), ("hidden", "")] mempty <> pages <> siteDetails)
          <> elAttr "div" [("class", "stack")] ((if hasClasses then nextClasses else mempty) <> shared))
      ])
  where
    hasClasses = any isBooking (allSectionsOf site)
      where
        isBooking ScheduleClass{} = True
        isBooking UpcomingClasses{} = True
        isBooking _ = False
    hasBusiness = hasClasses || not (null (sales overview)) || checkouts overview > 0
    action glyph href title variant =
      elAttr "a" [("class", "button " <> variant), ("href", href)] (icon glyph <> esc title)
    attention = htmlConcat
      [ warning "/admin/bookings#refunds" (refunds overview) "refund" "to check in Stripe"
      , warning "/admin/bookings#reservation-emails" (deliveries overview) "email" "to review"
      , warning "/admin/template" (length (includeIssues site)) "shared block issue" "to review"
      , classPriceWarning site (unpriced overview)
      ]
    warning href n subject note
      | n == 0 = mempty
      | otherwise = elAttr "a" [("class", "home-alert"), ("href", href)]
          (icon "alert" <> el "span" (esc (plural n subject <> " " <> note)) <> icon "arrow-right")
    metric glyph href title amount note graph =
      elAttr "a" [("class", "home-metric"), ("href", href)] (
        elAttr "span" [("class", "home-label")] (icon glyph <> esc title)
        <> elAttr "span" [("class", "home-value")] (el "strong" (esc amount) <> graph)
        <> elAttr "span" [("class", "muted")] (esc note))
    bookingMetric =
      let upcoming = classes overview
          onHold = sum (map held upcoming)
          booked = sum (map confirmed upcoming)
          count = length upcoming
          dates = if count == 1 then "1 upcoming class" else number count <> " upcoming classes"
       in metric "bookings" "/admin/bookings#slots" "Booked places" (number booked)
          (dates <> (if onHold > 0 then " · " <> number onHold <> " held" else "")) mempty
    salesMetric =
      let amounts = sales overview
          byCurrency = M.fromListWith (+) [(priceCurrency p, centsInt (priceAmount p)) | p <- amounts]
          totals = [formatPrice (cents cur amount) | (cur, amount) <- M.toAscList byCurrency]
       in metric "checkouts" "/admin/bookings#tickets-week" "Ticket sales · 7 days"
            (if null totals then "0" else T.intercalate " + " totals)
            (if null totals then "No paid checkouts" else plural (length amounts) "sale" <> " before refunds") mempty
    pagesMetric = metric "pages" "#pages" "Pages" (number (length (sitePages site)))
      (plural (sum (map (length . pageSections) (sitePages site))) "section") mempty
    sharedMetric = metric "blocks" "/admin/template" "Shared blocks" (number (length (sitePartials site))) "Edit across pages" mempty
    trafficMetric = case visits overview of
      Disabled | hasClasses -> pagesMetric
      Disabled -> metric "insights" "/admin/insights" "Visitor insights" "Off" "View tracking settings" mempty
      Unavailable -> metric "insights" "/admin/insights" "Page views · 7 days" "Unavailable" "Check the insights report" mempty
      Visits days failures -> metric "insights" "/admin/insights?days=7" "Page views · 7 days" (number (sum days))
        (if failures == 0 then "Recorded visits · UTC" else plural failures "unreadable record") (bars days)
    bars days
      | all (== 0) days = mempty
      | otherwise = elAttr "span" [("class", "home-bars"), ("aria-hidden", "true")] $ htmlConcat
          [elAttr "span" [("style", "height:" <> number (100 * n `div` maximum (1:days)) <> "%")] mempty | n <- days]
    nextClasses = panel "Upcoming classes" "/admin/bookings#slots" "All classes" $
      if null (classes overview)
        then elAttr "p" [("class", "home-empty")] (esc "No future dates. " <> elAttr "a" [("href", "/admin/bookings#create-class")] (esc "Add a class"))
        else htmlConcat (map classRow (take 3 (classes overview)))
    shared = panel "Shared blocks" "/admin/template" "Manage" $
      if null (sitePartials site)
        then elAttr "p" [("class", "home-empty")] (
               esc "Reuse a header, footer or offer across pages. "
               <> elAttr "a" [("href", "/admin/template")] (esc "Create a block"))
        else htmlConcat (map partialRow (take 5 (sitePartials site)))
    partialRow pt =
      let name = partialName pt
          count = length (dependentPages site name)
       in elAttr "a" [("class", "home-block"), ("href", pageUrl (partialPath name))] (
           icon "blocks" <> el "strong" (esc name)
           <> elAttr "span" [("class", "muted")] (esc (if count == 0 then "Unused" else plural count "page")))
    panel title href label rows =
      elAttr "section" [("class", "card home-panel")] (
        elAttr "div" [("class", "home-panel-head")] (el "h2" (esc title) <> elAttr "a" [("href", href)] (esc label <> icon "arrow-right"))
        <> rows)
    pages = elAttr "section" [("class", "card home-panel"), ("id", "pages")] (htmlConcat
      [ elAttr "div" [("class", "home-panel-head")] (
          el "h2" (esc "Pages")
          <> (if hasClasses then action "plus" "#new-page" "New page" "" else mempty))
      , newPage
      , htmlConcat (map pageRow (sitePages site))
      , redeemRow
      ])
    pageRow pg =
      let path = pagePath pg
          title = pageName pg
       in elAttr "div" [("class", "home-page")] (
         elAttr "a" [("class", "home-edit"), ("href", pageUrl path)] (
           icon "pages" <> elAttr "span" [("class", "studio-sr")] (esc "Edit ")
           <> el "span" (el "strong" (esc title) <> elAttr "span" [("class", "muted")] (esc path)))
         <> elAttr "span" [("class", "muted home-count")] (esc (plural (length (pageSections pg)) "section"))
         <> elAttr "a" [("class", "home-open"), ("href", pageUrl path), ("aria-label", "Edit " <> title)] (esc "Edit")
         <> pageMenu title path)
    pageMenu title path =
      elAttr "details" [("class", "home-menu")] (
        elAttr "summary" [("aria-label", "More options for " <> title)] (icon "more")
        <> elAttr "div" [("class", "home-options")] (
             publicLink path "View page"
             <> if length (sitePages site) <= 1 then mempty else
                 elAttr "form" [("method", "post"), ("action", "/admin/page/delete")
                               , ("data-confirm", "Delete “" <> title <> "” from your site? Links to " <> path <> " may stop working.")] (
                   hidden "path" path
                   <> hidden "revision" (containerRevision site path)
                   <> elAttr "button" [("class", "danger"), ("type", "submit")] (icon "trash" <> esc "Delete page"))))
    publicLink path label = elAttr "a"
      [ ("href", "/" <> component (T.dropWhile (== '/') path)), ("target", "_blank"), ("rel", "noopener") ]
      (icon "arrow-up-right" <> esc label)
    -- The derived redemption URL is neither independently editable nor
    -- deletable. Go straight to the schedule that owns its title and copy.
    redeemRow = case (pageIndex redeemPath site, redeemPage site, redeemSource) of
      (Nothing, Just _, Just (path, index)) ->
        elAttr "div" [("class", "home-page home-derived")] (
          elAttr "div" [("class", "home-edit")] (
            icon "pages" <> el "span" (el "strong" (esc "Redeem a ticket") <> el "span" (esc redeemPath)
              <> elAttr "span" [("class", "muted")] (esc "Hidden page, not in the menu")))
          <> publicLink redeemPath "View"
          <> elAttr "a" [("class", "home-open"), ("href", sectionUrl path index)] (esc "Edit source"))
      _ -> mempty
    redeemSource = listToMaybe
      [(path, index) | (path, _, body) <- sources site, (index, ScheduleClass{}) <- zip [0..] body]
    siteDetails = elAttr "details" [("class", "card home-details"), ("id", "site-details")] (
      el "summary" (esc "Site details")
      <> elAttr "form" [("method", "post"), ("action", "/admin/site"), ("data-editor", "site")] (
        hidden "revision" (siteMetaRevision site)
        <> ipt "text" "title" "Site title" (siteTitle site)
        <> txtArea "description" "Description" (siteDescription site)
        <> elAttr "div" [("class", "actions edit-actions")] (
          elAttr "span" [("class","save-status"),("role","status")] (esc "Draft")
          <> elAttr "button" [("class", "primary"), ("type", "submit")] (esc "Save site details"))))

newPage :: Html
newPage = elAttr "form" [("id", "new-page"), ("method", "post"), ("action", "/admin/page/new")] (
  elAttr "div" [("class", "row")] (
    elAttr "label" [("class", "field")] (esc "Page title"
      <> voidElAttr "input" [("type", "text"), ("name", "title"), ("required", ""), ("placeholder", "About us")])
    <> elAttr "label" [("class", "field")] (esc "Page address"
      <> voidElAttr "input" [("type", "text"), ("name", "path"), ("required", ""), ("placeholder", "/about-us")
                            , ("pattern", "\\/|\\/?[^\\/]+"), ("title", "Use one path segment, such as /about-us.")]))
  <> elAttr "div" [("class", "actions")] (
     elAttr "button" [("class", "primary"), ("type", "submit")] (esc "Create page")
     <> elAttr "a" [("href", "#pages")] (esc "Cancel")))

classRow :: ClassCount -> Html
classRow row = elAttr "a" [("class", "home-class"), ("href", "/admin/bookings#slot-" <> component (slotIdOf slot))] (
  date <> elAttr "span" [("class", "home-session")] (
    el "strong" (esc (className slot))
    <> elAttr "span" [("class", "muted")] (esc (slotStart slot <> "–" <> slotEnd slot
         <> (if className slot == slotArea slot || T.null (slotArea slot) then "" else " · " <> slotArea slot)))
    <> elAttr "span" [("class", "home-capacity")] (
        elAttr "span" [("class", "home-track"), ("aria-hidden", "true")] (
          bar "confirmed" (confirmed row) <> bar "held" (held row))
        <> esc (number (confirmed row) <> "/" <> number (slotCap slot) <> " booked"
           <> (if held row == 0 then "" else " · " <> number (held row) <> " held")))))
  where
    slot = classSlot row
    date = elAttr "span" [("class", "home-date")] $ case parseDay (slotDate slot) of
      Just day ->
        let formatted pattern' = esc (T.pack (formatTime defaultTimeLocale pattern' day))
        in el "strong" (formatted "%e") <> formatted "%b"
      Nothing -> esc (slotDate slot)
    bar cls n = elAttr "span" [("class", cls), ("style", "width:" <> number (100 * n `div` max 1 (slotCap slot)) <> "%")] mempty

sectionSummary :: SectionSpec -> Text
sectionSummary s = case s of
  Masthead t _ -> t
  CompactMasthead t _ -> t
  NavStrip ls _ -> T.intercalate ", " (map navLabel ls)
  Ribbon ls -> T.intercalate ", " (map navLabel ls)
  Hero h -> heroHeadline h
  FeatureSplit _ _ m r -> headlines m <> " / rail " <> T.pack (show (length r))
  StoryRow ss -> headlines ss
  ProductGrid t _ ps -> fromMaybe "Shop" t <> " (" <> T.pack (show (length ps)) <> " products)"
  StripeCatalog t _ -> fromMaybe "Book a class" t <> " (live from your Stripe catalogue)"
  UpcomingClasses t _ prices _ _ -> fromMaybe "Book your next class" t <> " (" <> T.pack (show (length prices)) <> " ticket options)"
  ScheduleClass t _ mw slots _ ->
    fromMaybe "Schedule a class" t
      <> " (" <> T.pack (show (length slots)) <> " slots"
      <> (if mw > 0 then ", max " <> T.pack (show mw) <> "/week" else "")
      <> ")"
  RichColumns t cs -> fromMaybe "Columns" t <> " (" <> T.pack (show (length cs)) <> ")"
  Gallery t imgs -> fromMaybe "Gallery" t <> " (" <> T.pack (show (length imgs)) <> ")"
  CtaBand h _ _ -> h
  Contact t _ _ -> t
  ProseSection _ h b -> fromMaybe (T.take 40 b) h
  FooterBand t -> t
  IncludePartial nm -> "Include: " <> (if T.null nm then "(choose a partial)" else nm)
  where
    headlines = T.intercalate " / " . map storyHeadline . take 2
