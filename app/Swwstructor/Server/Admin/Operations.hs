{-# LANGUAGE OverloadedStrings #-}

-- AI-assisted update (operations views): model GPT-6, reasoning effort unavailable.
-- | All counts and rows on a booking screen come from one ledger snapshot.
-- It is a display, never authority to change capacity or confirm a payment.
module Swwstructor.Server.Admin.Operations
  ( ClassDraft (..), emptyClassDraft, parseClassDraft
  , bookingsPage, bookingsPageFor, checkoutsPage, stripePage, venuesPage
  , VenueForm (..), parseVenueForm, venuesPageFor
  , listTools, metric, linkedMetric, copyField, copyCode, timestamp, draftAlert
  ) where

import Data.List (partition, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Data.Time.LocalTime (TimeOfDay)
import Text.Read (readMaybe)
import Swwstructor.Block (BuyTarget (..), Compass, compassName, fmtSlotDay, markdownLabel, safeHref)
import Swwstructor.Content
  ( Availability (..), PageSpec (..), Partial (..), Product (..)
  , SectionSpec (..), SiteSpec (..), SlotSpec (..), slotIdOf )
import Swwstructor.Edit (partialPath)
import Swwstructor.Html (Html, el, elAttr, esc, htmlConcat, voidElAttr)
import Swwstructor.Money (formatPrice)
import Swwstructor.Plugins.StripeCatalog (CatalogItem (..))
import qualified Swwstructor.Projection as Projection
import Swwstructor.Server.Admin.Overview (classPriceWarning, unpricedClasses, weeklyTicketSales)
import Swwstructor.Server.Admin.Shell
import Swwstructor.Server.Booking
  ( BookingSnapshot, snapshotTickets, snapshotDiscount, snapshotOccupied
  , snapshotEmails, snapshotAvailability, snapshotHolds
  , Redemption (..), Ticket (..), takenFor, Cancellation (..), classCancelled
  , Discount, discountPercent, replacementPrice, offerExplanation
  , CheckoutHold, CheckoutPurpose (..), HoldState (..), chCode, chCreatedAt, chExpiresAt
  , chPriceId, chPrice, chProduct, chSeats, chState, checkoutSlot, checkoutPurpose )
import Swwstructor.Server.DirectBooking (creationNeedsReview)
import Swwstructor.Server.Invitation (iaInvitationId, iaReferrer, invitationIdText)
import Swwstructor.Server.ReservationEmail
import Swwstructor.Server.Revisions (component, sectionUrl)
import Swwstructor.Server.SecretStore
  ( secretText, bundleHasCheckout, SecretBundle
      ( sbGoogleClientId, sbGoogleClientSecret, sbGoogleRefreshToken
      , sbGoogleMailRefreshToken, sbGoogleMailFrom
      , sbStripePk, sbStripeSk, sbStripeWebhook ) )
import Swwstructor.Server.Venues (Venue (..), venueForArea, venueLocation)

-- Shared, progressively enhanced controls. Search fields have no form,
-- name, action or history. They filter only the rows already on the page.
divClass :: Text -> Html -> Html
divClass cls = elAttr "div" [("class", cls)]

note :: Text -> Html
note = elAttr "p" [("class", "hint")] . esc

number :: Int -> Text
number = T.pack . show

timestamp :: Text -> Text
timestamp value = case parseTimeM True defaultTimeLocale "%FT%T%QZ" (T.unpack value) :: Maybe UTCTime of
  Just t -> T.pack (formatTime defaultTimeLocale "%-d %b %Y, %H:%M UTC" t)
  Nothing -> value

seatsLabel :: Text -> Text
seatsLabel "all" = "Whole class"
seatsLabel "1" = "1 place"
seatsLabel n = n <> " places"

pageHead :: Text -> Html -> Html
pageHead title actions = divClass "page-head" (el "h1" (esc title) <> divClass "inline" actions)

link :: Text -> Text -> Html
link href = elAttr "a" [("href", href)] . esc

draftAlert :: Text -> Text -> Html
draftAlert target why = elAttr "p" [("role", "alert"), ("class", "flash error")] $
  esc why <> esc " " <> link target "Review your entries"

action :: Text -> Text -> Text -> Html
action variant path title = elAttr "a" [("class", "button " <> variant), ("href", path)] $
  (if variant == "primary" then icon "plus" else mempty) <> esc title

external :: Text -> Text -> Html
external url label = elAttr "a" [("href", url), ("class", "ops-external"), ("target", "_blank"), ("rel", "noreferrer")] $
  esc label <> icon "arrow-up-right"

submit :: Text -> Text -> Html
submit variant = elAttr "button" [("type", "submit"), ("class", variant)] . esc

post :: Text -> [(Text, Text)] -> Html -> Html
post path attrs = elAttr "form" ([("method", "post"), ("action", path), ("autocomplete", "off")] <> attrs)

required :: Text -> Text -> Text -> Text -> [(Text, Text)] -> Html
required typ name title value attrs = elAttr "label" [("class", "field")] $
  el "span" (esc title) <> voidElAttr "input"
    ([("type", typ), ("name", name), ("value", value), ("required", ""), ("autocomplete", "off")] <> attrs)

metric :: Text -> Text -> Text -> Html
metric title value sub = divClass "ops-metric" (metricBody title value sub)

linkedMetric :: Text -> Text -> Text -> Text -> Html
linkedMetric path title value sub =
  let (list, status) = T.breakOn "-" path
   in elAttr "a" [("href", list), ("class", "ops-metric"), ("data-ops-filter", T.drop 1 status)]
        (metricBody title value sub)

metricBody :: Text -> Text -> Text -> Html
metricBody title value sub =
  el "span" (esc title) <> el "strong" (esc value)
  <> (if T.null sub then mempty else el "small" (esc sub))

badge :: Text -> Text -> Html
badge cls = elAttr "span" [("class", "pill " <> cls)] . esc

copyField :: Text -> Text -> Text -> Html
copyField ident label value = divClass "ops-copy" $
  elAttr "label" [("for", ident)] (esc label)
  <> voidElAttr "input" [("id", ident), ("type", "text"), ("autocomplete", "off"), ("readonly", ""), ("spellcheck", "false"), ("value", value)]
  <> elAttr "button" [("type", "button"), ("hidden", ""), ("data-copy-target", ident), ("aria-label", "Copy " <> label)] (icon "copy" <> esc "Copy")

copyCode :: Text -> Text -> Html
copyCode title value = divClass "ops-code" $
  el "code" (esc value)
  <> elAttr "button" [("type", "button"), ("class", "quiet"), ("hidden", ""), ("data-copy", value), ("aria-label", "Copy " <> title), ("title", "Copy " <> title)] (icon "copy")

listTools :: Text -> Text -> [(Text, Text)] -> Html
listTools title placeholder filters =
  elAttr "div" [("class", "ops-tools"), ("data-ops-tools", ""), ("hidden", "")] $
    elAttr "label" [("class", "ops-search")] (icon "search" <> voidElAttr "input"
      [ ("type", "search"), ("aria-label", title), ("placeholder", placeholder)
      , ("autocomplete", "off"), ("spellcheck", "false"), ("data-command", title), ("data-keywords", placeholder) ])
    <> (if null filters then mempty else
         elAttr "select" [("aria-label", title <> " by status")] (htmlConcat
           [elAttr "option" [("value", key)] (esc label) | (key, label) <- filters]))
    <> elAttr "span" [("role", "status"), ("class", "hint")] mempty
    <> elAttr "button" [("type", "button"), ("class", "quiet"), ("hidden", "")] (esc "Reset")

-- Text entered here is never rendered back into a password field.
credential :: Text -> Text -> Bool -> Html
credential name label configured = elAttr "label" [("class", "field")] $
  el "span" (esc label <> esc " " <> badge (if configured then "on" else "off") (if configured then "Saved" else "Not set"))
  <> voidElAttr "input" [("type", "password"), ("name", name), ("autocomplete", "off"), ("spellcheck", "false")]

-- Shop and Stripe ----------------------------------------------------------

stripeDashboard :: SecretBundle -> Text
stripeDashboard bundle = "https://dashboard.stripe.com/" <>
  if maybe False (T.isInfixOf "_test_" . secretText) (sbStripeSk bundle) then "test/" else ""

stripePage :: Text -> SiteSpec -> [CatalogItem] -> SecretBundle -> Maybe Text -> Maybe Text -> Html
stripePage baseUrl site catalog bundle testLink fl =
  adminDoc "Shop & Stripe" $ divClass "wrap ops" $ htmlConcat
    [ flash fl
    , pageHead "Shop & Stripe" (external (stripe <> "payments") "Payments" <> external (stripe <> "products") "Manage products")
    , divClass "ops-metrics" $
        metric "Products on sale" (number onSale) (number (length catalog - onSale) <> " paused")
        <> metric "Checkout" keyStatus "Secret key"
        <> metric "Payment confirmations" (if hasWebhook then "Key saved" else "No key") "Stripe webhook"
    , if not connected then divClass "ops-callout" (icon "alert" <> esc "Connect Stripe to take payments. " <> link "#stripe-keys" "Set up keys")
      else if not hasWebhook then divClass "ops-callout" (icon "alert" <> esc "No webhook signing secret saved." <> link "#webhook" "Set up payment confirmations")
      else mempty
    , elAttr "section" [("class", "card stack"), ("id", "catalogue"), ("data-ops-list", "")] $
        el "h2" (esc "Stripe catalogue")
        <> note "The site checks Stripe every five minutes and keeps the last catalogue it received."
        <> (if null catalog then note (if connected
              then "No products returned. Check the account, its active products and their default one-time prices in Stripe."
              else "Your products will appear here once the site can load them from Stripe.")
            else listTools "Find a product" "Product or price ID" [("", "All products"), ("active", "On sale"), ("paused", "Paused")]
              <> divClass "ops-list" (htmlConcat (map catalogRow catalog)))
        <> el "details" (el "summary" (esc "How to change a product") <>
             el "ul" (htmlConcat (map (el "li" . esc)
               [ "Edit the name, photo or default one-time price in Stripe. Archive the product to remove it."
               , "To pause sales but keep the product visible, set its sww_available metadata to false. Remove that key to resume sales."
               , "The sww_seats metadata sets the number of places per ticket. Use all for a private class."
               , "If you replace a price, update each Upcoming classes section that uses its previous ID." ])))
    , if null classBlocks then mempty else
        elAttr "section" [("class", "card stack"), ("id", "class-prices")] $
          el "h2" (esc "Prices for dated classes")
          <> note "These sections choose which Stripe prices to offer. A price missing from the catalogue cannot be selected."
          <> divClass "ops-list" (htmlConcat (map classRow classBlocks))
    , if null authored then mempty else
        elAttr "section" [("class", "card stack")] $
          el "h2" (esc "Products in page content")
          <> note "Edit these prices and buy IDs in their page or shared block."
          <> divClass "ops-list" (htmlConcat
               [ divClass "ops-line" (el "strong" (esc (prodName product')) <> el "span" (esc (formatPrice (prodPrice product')))
                  <> availability (prodAvailability product') <> el "code" (esc target) <> link href location)
               | (location, href, product') <- authored, let BuyTarget target = prodBuy product' ])
    , maybe mempty giftCheck testLink
    , elAttr "details" ([("class", "card ops-panel"), ("id", "stripe-keys")] <> [("open", "") | not connected]) $
        elAttr "summary" [("data-command", "Manage Stripe keys")] (esc "Stripe keys")
        <> post "/admin/secrets" [("class", "stack")] (htmlConcat
             [ note "Enter only the keys you want to replace. Blank fields keep the encrypted values already on the server."
             , divClass "row" (credential "stripePk" "Publishable key" (isJust (sbStripePk bundle))
                            <> credential "stripeSk" "Secret key" connected)
             , credential "stripeWebhook" "Webhook signing secret" hasWebhook
             , divClass "actions" (submit "primary" "Save keys" <> external (stripe <> "apikeys") "API keys in Stripe")
             ])
    , elAttr "details" [("class", "card ops-panel"), ("id", "webhook")] $
        elAttr "summary" [("data-command", "Set up the Stripe webhook")] (esc "Payment confirmations")
        <> divClass "stack" (copyField "stripe-endpoint" "Webhook endpoint" (baseUrl <> "/stripe/webhook")
             <> note "Subscribe to payment_intent.succeeded and checkout.session.expired. Save the endpoint’s signing secret under Stripe keys."
             <> divClass "inline" (link "#stripe-keys" "Stripe keys" <> external (stripe <> "webhooks") "Webhooks in Stripe"))
    ]
  where
    connected = bundleHasCheckout bundle
    hasWebhook = isJust (sbStripeWebhook bundle)
    keyStatus = case secretText <$> sbStripeSk bundle of
      Nothing -> "No key"
      Just sk | "_test_" `T.isInfixOf` sk -> "Test key"
              | "_live_" `T.isInfixOf` sk -> "Live key"
              | otherwise -> "Key saved"
    stripe = stripeDashboard bundle
    onSale = length (filter ((== OnSale) . ciAvailability) catalog)
    availability OnSale = badge "on" "On sale"
    availability NotOffered = badge "off" "Paused"
    catalogRow item = elAttr "div" [("class", "ops-line"), ("data-status", if ciAvailability item == OnSale then "active" else "paused")] $
      divClass "ops-grow" (el "strong" (esc (ciName item))
        <> note (seatsLabel (ciSeats item) <> if isJust (ciImage item) then " · Includes photo" else " · No photo"))
      <> el "strong" (esc (formatPrice (ciPrice item))) <> availability (ciAvailability item)
      <> copyCode "price ID" (ciPriceId item)
    sources = [(pagePath pg, pagePath pg, pageSections pg) | pg <- sitePages site] <>
      [(partialName block, partialPath (partialName block), partialSections block) | block <- sitePartials site]
    sections = [(name, sectionUrl path index, section)
               | (name, path, body) <- sources, (index, section) <- zip [0..] body]
    classBlocks = [(name, href, ids) | (name, href, UpcomingClasses _ _ ids _ _) <- sections]
    authored = [(name, href, product') | (name, href, ProductGrid _ _ items) <- sections, product' <- items]
    classRow (name, href, ids) = divClass "ops-line" $
      divClass "ops-grow" (el "strong" (esc name) <>
        if null ids then note "No price selected" else htmlConcat (map referenced ids))
      <> elAttr "a" [("class", "button"), ("href", href), ("data-command", "Edit class prices · " <> name)] (icon "edit" <> esc "Edit prices")
    referenced ident = divClass "inline" (el "code" (esc ident) <>
      case filter ((== ident) . ciPriceId) catalog of
        item:_ -> esc (ciName item) <> availability (ciAvailability item)
        [] -> badge "ops-alert" "Missing from catalogue")
    giftCheck url = elAttr "details" [("class", "card ops-panel"), ("id", "gift-test")] $
      elAttr "summary" [("data-command", "Test the gift checkout")] (esc "Test the gift checkout · £1")
      <> divClass "stack" (note "This private link starts a real £1 purchase. The voucher prints normally but cannot reserve a class. Reload this screen for a new link after use."
         <> copyField "gift-test-url" "Single-use test link" url <> divClass "inline" (external url "Open test checkout"))

-- Creating a class ---------------------------------------------------------

data ClassDraft = ClassDraft
  { draftDate :: !Text, draftStart :: !Text, draftEnd :: !Text, draftArea :: !Text
  , draftCapacity :: !Text, draftDescription :: !Text
  }

emptyClassDraft :: ClassDraft
emptyClassDraft = ClassDraft "" "" "" "" "" ""

classEntered :: ClassDraft -> Bool
classEntered d = any (not . T.null) [draftDate d, draftStart d, draftEnd d, draftArea d, draftCapacity d, draftDescription d]

parseClassDraft :: ClassDraft -> Either Text SlotSpec
parseClassDraft d = do
  let date = draftDate d
      start = draftStart d
      end = draftEnd d
      area = T.strip (draftArea d)
      clock txt = case parseTimeM True defaultTimeLocale "%R" (T.unpack txt) :: Maybe TimeOfDay of
        Just t -> T.pack (formatTime defaultTimeLocale "%R" t) == txt
        Nothing -> False
  case readMaybe (T.unpack date) :: Maybe Day of
    Just day | T.length date == 10 && T.pack (show day) == date -> Right ()
    _ -> Left "Enter a valid class date."
  if clock start && clock end && end > start then Right () else Left "Choose a start time and a later end time on the same day."
  if T.null area then Left "Enter the venue area so students know where the class takes place." else Right ()
  case readMaybe (T.unpack (draftCapacity d)) :: Maybe Integer of
    Just n | n >= 1 && n <= 1000 -> Right (SlotSpec date start end area (fromInteger n) 0 (T.strip (draftDescription d)))
    _ -> Left "Enter a whole number of places from 1 to 1000."

classForm :: Text -> [Venue] -> [SlotSpec] -> ClassDraft -> Html
classForm csrf venues slots draft =
  elAttr "details" ([("class", "card ops-panel"), ("id", "create-class"), ("data-ops-create", "")] <> [("open", "") | null slots || classEntered draft]) $
    elAttr "summary" [("data-command", "Create a class"), ("data-keywords", "add date schedule availability")] (esc "Create a class")
    <> post "/admin/bookings/create" [("class", "stack")] (htmlConcat
      [ hidden "csrf" csrf
      , divClass "row" $
          required "date" "date" "Date" (draftDate draft) []
          <> required "time" "start" "Start time" (draftStart draft) []
          <> required "time" "end" "End time" (draftEnd draft) []
      , divClass "row" $
          required "text" "area" "Venue area" (draftArea draft) [("list", "class-areas")]
          <> elAttr "datalist" [("id", "class-areas")] (htmlConcat
            [elAttr "option" [("value", area), ("label", venueLocation venues area)] mempty | area <- areas])
          <> required "number" "capacity" "Places" (draftCapacity draft) [("min", "1"), ("max", "1000")]
      , elAttr "div" [("class", "hint"), ("data-area-label", ""), ("role", "status")]
          (esc "Match one active venue to show its address. Otherwise students see the area.")
      , ipt "text" "description" "Class name or description (optional)" (draftDescription draft)
      , divClass "actions" (submit "primary" "Create class" <> link "/admin/venues" "Manage venues")
      ])
  where
    areas = S.toAscList $ S.delete "" $ S.fromList $
      map T.strip ([vnArea v | v <- venues, vnActive v] <> map slotArea slots)

-- Bookings -----------------------------------------------------------------

bookingsPage :: [Ticket] -> S.Set Text -> Discount -> [SlotSpec] -> [Venue] -> ClassDraft -> SecretBundle -> ReservationEmails -> Text -> Maybe Text -> Html
bookingsPage tickets occupied discount slots venues draft bundle emails =
  bookingsFrom mempty (const True) True [] [] S.empty tickets occupied discount slots venues draft bundle emails

bookingsPageFor :: Day -> (SlotSpec -> Bool) -> Bool -> BookingSnapshot -> SiteSpec -> [Projection.Listing] -> [Venue] -> ClassDraft -> SecretBundle -> Text -> Maybe Text -> Html
bookingsPageFor today upcoming calendar snapshot site listings venues draft bundle =
  bookingsFrom warning upcoming calendar (snapshotHolds snapshot) (snapshotAvailability snapshot)
    (M.keysSet (weeklyTicketSales today snapshot)) (snapshotTickets snapshot) (snapshotOccupied snapshot) (snapshotDiscount snapshot)
    (Projection.siteSlots site) venues draft bundle (snapshotEmails snapshot)
  where
    warning = classPriceWarning site (unpricedClasses site upcoming listings (snapshotAvailability snapshot))

classDate :: SlotSpec -> Text
classDate slot = fmtSlotDay (slotDate slot) <> " " <> T.take 4 (slotDate slot)

classTime :: SlotSpec -> Text
classTime slot = slotStart slot <> "–" <> slotEnd slot

attendee :: Redemption -> Text
attendee r = if T.null (T.strip (redName r)) then "Name not supplied" else redName r

bookingsFrom :: Html -> (SlotSpec -> Bool) -> Bool -> [CheckoutHold] -> [SlotSpec] -> S.Set (Text, Text) -> [Ticket] -> S.Set Text -> Discount -> [SlotSpec] -> [Venue] -> ClassDraft -> SecretBundle -> ReservationEmails -> Text -> Maybe Text -> Html
bookingsFrom warning upcoming calendar holds availability week tickets occupied discount slots venues draft bundle emails csrf fl =
  adminDoc "Bookings" $ divClass "wrap ops" $ htmlConcat
    [ if classEntered draft then maybe mempty (draftAlert "#create-class") fl else flash fl
    , pageHead "Bookings" (action "" "/admin/checkouts" "Checkouts" <> action "primary" "#create-class" "New class")
    , warning
    , divClass "ops-metrics" $
        linkedMetric "#slots-upcoming" "Upcoming classes" (number (length live)) (case live of
          [] -> "No dates scheduled"
          s:_ -> "Next · " <> fmtSlotDay (slotDate s) <> " at " <> slotStart s)
        <> linkedMetric "#slots-booked" "Booked places" (number (sum (map booked live))) "Upcoming classes"
        <> linkedMetric "#slots-held" "Places held" (number (sum (map held live))) "Awaiting checkout"
        <> linkedMetric "#tickets-unused" "Unused tickets" (number (length unused)) "Date to be chosen"
    , elAttr "nav" [("class", "ops-jump"), ("aria-label", "Bookings")] $
        link "#slots" "Schedule" <> link "#tickets" ("Tickets · " <> number (length tickets))
        <> link "#refunds" "Refunds"
        <> link "#reservation-emails" "Emails"
        <> link "#google" "Google"
    , if null outstanding && null review then mempty else divClass "ops-callout" $
        icon "alert" <> esc "Needs review"
        <> (if toRefund == 0 then mempty else link "#refunds" (number toRefund <> " " <> plural toRefund "refund"))
        <> (if toRecover == 0 then mempty else link "#refunds" (number toRecover <> " " <> plural toRecover "offer"))
        <> (if null review then mempty else link "#reservation-emails" (number (length review) <> " " <> plural (length review) "email"))
    , classForm csrf venues slots draft
    , elAttr "section" [("id", "slots"), ("class", "card stack"), ("data-ops-list", "")] $
        el "h2" (esc "Class schedule")
        <> (if null slots then note "Create a date to start taking reservations." else
             listTools "Find a class" "Class, date, area or guest" [("", "All dates"), ("upcoming", "Upcoming"), ("booked", "Upcoming with bookings"), ("held", "Places held"), ("past", "Past dates"), ("cancelled", "Cancelled")]
             <> (if null live then note "No upcoming classes." else divClass "ops-list" (htmlConcat (map slotRow live)))
             <> archive archived)
    , ticketList
    , refunds
    , emailPanel csrf emails bundle calendar
    ]
  where
    attention 0 = ""
    attention n = " · " <> number n
    plural 1 word = word
    plural _ word = word <> "s"
    review = filter deliveryNeedsReview (emailsDeliveries emails)
    byId = foldr (\s -> M.insert (slotIdOf s) s) M.empty slots
    capacity = foldr (\s -> M.insert (slotIdOf s) (slotTaken s)) M.empty availability
    byCode = M.fromList [(chCode h, h) | h <- holds]
    -- New sales should not shift the links to previously issued tickets.
    sortedTickets = zip [length tickets, length tickets - 1 ..] (sortOn (Down . tkCreatedAt) tickets)
    bySlot = M.fromListWith (<>) [(redSlotId r, [(index, ticket, r)])
      | (index, ticket) <- sortedTickets, Just r <- [tkRedemption ticket]]
    roster sid = M.findWithDefault [] sid bySlot
    cancelled sid = classCancelled [t | (_, t, _) <- roster sid] sid
    booked = takenFor tickets
    held s = max 0 (M.findWithDefault 0 (slotIdOf s) capacity - booked s)
    active s = upcoming s && not (cancelled (slotIdOf s))
    (live, archived) = partition active (M.elems byId)
    nextId = slotIdOf <$> listToMaybe live
    unused = [t | t <- tickets, not (isTest t), isNothing (tkRedemption t), tkCancellation t == Attending]
    cancelledTickets = filter ((/= Attending) . tkCancellation . snd) sortedTickets
    (outstanding, offered) = partition (needsOffer . tkCancellation . snd) cancelledTickets
    toRefund = length (filter ((== AwaitingRefund) . tkCancellation . snd) outstanding)
    toRecover = length outstanding - toRefund
    needsOffer AwaitingRefund = True
    needsOffer PreparingLink{} = True
    needsOffer _ = False
    csrfField = hidden "csrf" csrf
    archive [] = mempty
    archive rows = elAttr "details" [("class", "ops-archive"), ("data-archive", "")] $
      el "summary" (esc ("Past and cancelled · " <> number (length rows)))
      <> divClass "ops-list" (htmlConcat (map slotRow (reverse rows)))
    slotRow slot =
      let sid = slotIdOf slot
          sold = booked slot
          pending = held slot
          closed = cancelled sid
          location = venueLocation venues (slotArea slot)
          guests = roster sid
          status = T.unwords $ [if closed then "cancelled" else if upcoming slot then "upcoming" else "past"]
            <> ["booked" | sold > 0, active slot] <> ["held" | pending > 0, active slot]
          description = T.strip (markdownLabel (slotDescription slot))
          title = if T.null description then slotArea slot else description
          subtitle = if title == location then "" else location
          showFirst = nextId == Just sid && not (null guests)
          terms = T.unwords ([sid, classDate slot, classTime slot, title, location, slotArea slot]
                  <> [attendee red <> " " <> tkCode t | (_, t, red) <- guests])
       in elAttr "details" ([("class", "ops-item"), ("id", "slot-" <> sid), ("data-status", status), ("data-search", terms)] <> [("open", "") | showFirst]) $
         el "summary" (divClass "ops-date" (el "strong" (esc (classDate slot)) <> el "small" (esc (classTime slot)))
           <> divClass "ops-grow" (el "strong" (esc title) <> el "small" (esc subtitle))
           <> (if closed then badge "off" "Cancelled" else occupancy slot sold pending))
         <> divClass "ops-expanded" (guestList guests <> slotActions slot closed sold pending)
    occupancy slot sold pending = divClass "ops-capacity" $
      el "strong" (esc (number sold <> " booked / " <> number (slotCap slot) <> " places"))
      <> elAttr "meter" [("min", "0"), ("max", number (max 1 (slotCap slot))), ("value", number (sold + pending)), ("aria-label", "Booked and held places")] mempty
      <> (if pending > 0 then el "small" (esc (number pending <> " held at checkout"))
          else if sold >= slotCap slot then el "small" (esc "Full") else mempty)
    guestList [] = mempty
    guestList guests = divClass "ops-guests" (htmlConcat
      [divClass "ops-line" (el "strong" (esc (attendee red)) <> esc (seatsLabel (tkSeats t))
         <> link ("#ticket-" <> number index) (tkCode t))
      | (index, t, red) <- guests])
    slotActions slot closed sold pending =
      let sid = slotIdOf slot
          which = classDate slot <> " at " <> slotStart slot <> " in " <> slotArea slot
          slotFields = csrfField <> hidden "slot" sid
          duplicate = elAttr "button"
            [ ("type", "button"), ("hidden", ""), ("data-repeat-class", ""), ("data-start", slotStart slot)
            , ("data-end", slotEnd slot), ("data-area", slotArea slot), ("data-capacity", number (slotCap slot))
            , ("data-description", slotDescription slot) ] (icon "copy" <> esc "Repeat class")
       in divClass "ops-slot-actions" $ duplicate <>
         if closed then link "#refunds" "Review refunds"
         else if pending > 0 || (sold == 0 && S.member sid occupied)
           then link "/admin/checkouts" "Checkout in progress · review holds"
         else if sold > 0 then
           post "/admin/bookings/cancel-sold" [("data-confirm", "Cancel " <> which <> " with " <> seatsLabel (number sold) <> " booked? This cannot be undone. Refund each buyer separately in Stripe.")] (
             slotFields <> submit "danger" "Cancel sold class")
         else el "details" (el "summary" (esc "Move class") <>
           post "/admin/bookings/slot" [("class", "ops-line"), ("data-confirm", "Move " <> which <> " to the new date? This updates the public schedule.")] (slotFields <> hidden "action" "move"
             <> required "date" "date" "New date" "" [] <> submit "" "Move class"))
           <> post "/admin/bookings/slot" [("data-confirm", "Remove the class on " <> which <> " from the public schedule?")]
                (slotFields <> hidden "action" "cancel" <> submit "danger" "Cancel class")

    ticketList = elAttr "section" [("class", "card stack"), ("id", "tickets"), ("data-ops-list", "")] $
      elAttr "h2" [("id", "tickets-week")] (esc ("Tickets · " <> number (length tickets)))
      <> if null tickets then note "Tickets appear here when a payment is confirmed." else
           listTools "Find a ticket" "Code, name, payment or class" [("", "All tickets"), ("week", "Sales · last 7 days"), ("booked", "Reserved"), ("unused", "Unused"), ("cancelled", "Cancelled"), ("test", "Test purchases")]
           <> divClass "ops-list" (htmlConcat (map ticketRow sortedTickets))
    isTest t = maybe False ((== TestGift) . checkoutPurpose) (M.lookup (tkCode t) byCode)
    ticketRow (index, t) =
      let code = tkCode t
          status
            | tkCancellation t /= Attending = ("cancelled", badge "off" "Cancelled")
            | isTest t = ("test", badge "off" "Test purchase")
            | isNothing (tkRedemption t) = ("unused", badge "" "Unused")
            | otherwise = ("booked", badge "on" "Reserved")
          guest = case tkRedemption t of
            Nothing -> mempty
            Just r -> divClass "ops-grow" (el "strong" (esc (attendee r))
              <> el "small" (esc (slotLabel (redSlotId r))))
          calendarStatus r
            | not calendar = "Automatic invitations off"
            | isJust (redEventId r) = "Staff invited"
            | otherwise = "Staff invitation pending"
          delivery r
            | not (emailsEnabled emails) = link "#reservation-emails" "Set up reservation emails"
            | M.notMember (redSlotId r) byId = note "Restore the missing class before sending notifications."
            | otherwise = post "/admin/reservation-emails/booking" [("class", "ops-line")] (csrfField <> hidden "ticket" code
                <> submit "" "Send missing notifications"
                <> note "Only recipients without a delivery record will receive an email.")
          ticketActions
            | tkCancellation t /= Attending = link ("#refund-" <> number index) "View refund and offer"
            | isTest t = note "This test voucher cannot reserve a class."
            | Just r <- tkRedemption t = divClass "stack" (
                divClass "inline" (esc (calendarStatus r)
                <> (if M.member (redSlotId r) byId then link ("#slot-" <> redSlotId r) "View class" else mempty)
                <> external ("/booking/" <> component code) "Open booking")
                <> delivery r)
            | otherwise = note "Ready to redeem. The student chooses their date later."
          places = if isTest t then "No class places" else seatsLabel (tkSeats t)
          amount = maybe "" (formatPrice . chPrice) (M.lookup code byCode)
          summary = if T.null amount then places else places <> " · " <> amount
          terms = T.unwords ([code, tkProduct t, amount, tkPaymentRef t, tkCreatedAt t, timestamp (tkCreatedAt t)] <>
            [T.unwords [attendee r, redSlotId r, slotLabel (redSlotId r)] | Just r <- [tkRedemption t]])
          tags = fst status <> if S.member (code, tkPaymentRef t) week then " week" else ""
       in elAttr "details" [("id", "ticket-" <> number index), ("class", "ops-item"), ("data-status", tags), ("data-search", terms)] $
            el "summary" (el "code" (esc code) <> divClass "ops-grow" (el "strong" (esc (tkProduct t))
              <> el "small" (esc summary)) <> guest <> snd status)
            <> divClass "ops-expanded" (ticketDetails t <> ticketActions)
    slotLabel sid = case M.lookup sid byId of
      Just s -> classDate s <> ", " <> classTime s <> " · " <> slotArea s
      Nothing -> sid <> " · class no longer listed"
    ticketDetails t = divClass "ops-line" (
      copyCode "ticket code" (tkCode t) <> esc ("Issued " <> timestamp (tkCreatedAt t))
      <> maybe mempty sourceLink (M.lookup (tkCode t) byCode)
      <> copyCode "payment reference" (tkPaymentRef t)
      <> external (stripePayment t) "View payment")
    stripePayment t =
      let ref = tkPaymentRef t
       in stripeDashboard bundle <> (if "pi_" `T.isPrefixOf` ref then "payments/" else "search?query=") <> component ref
    refunds = elAttr "details" ([("class", "card ops-panel"), ("id", "refunds")] <> [("open", "") | not (null outstanding)]) $
      elAttr "summary" [("data-command", "Review refunds and offers")] (esc ("Refunds and offers" <> attention (length outstanding)))
      <> divClass "stack" (htmlConcat
         [ if null cancelledTickets then note "Cancelled reservations will appear here." else
             note "Refund each buyer in Stripe, then check the payment here to prepare a single-use flexiticket."
         , divClass "ops-list" (htmlConcat (map refundRow (outstanding <> offered)))
         , elAttr "details" [("id", "discount")] $
             elAttr "summary" [("data-command", "Change cancellation discount")] (esc ("Cancellation discount · " <> number (discountPercent discount) <> "%"))
             <> post "/admin/bookings/discount" [("class", "stack")] (
               csrfField <> note "This rate applies to new offers for full-price buyers. Discounted buyers keep the price they paid."
               <> divClass "ops-line" (required "number" "percent" "Full-price buyer discount (%)" (number (discountPercent discount)) [("min", "0"), ("max", "99")]
                     <> submit "" "Save discount"))
         ])
    refundRow (index, t) =
      let verify label = post "/admin/bookings/refund" [] (csrfField <> hidden "ticket" (tkCode t) <> submit "primary" label)
          guest = case tkRedemption t of
            Just r -> el "strong" (esc (attendee r <> " · " <> slotLabel (redSlotId r)))
            Nothing -> mempty
          offer = case tkCancellation t of
            AwaitingRefund -> divClass "inline" (badge "ops-alert" "Awaiting refund"
              <> external (stripePayment t) "Refund in Stripe" <> verify "Check refund and prepare offer")
            PreparingLink _ -> divClass "inline" (badge "on" "Refund confirmed" <> verify "Recover compensation link")
            CompensationLink r url -> divClass "stack" (divClass "inline"
              (badge "on" "Refund confirmed" <> esc (offerExplanation r <> " " <> formatPrice (replacementPrice r)))
              <> copyField ("offer-" <> number index) "Private flexiticket link" url)
            Attending -> mempty
       in elAttr "article" [("class", "ops-refund stack"), ("id", "refund-" <> number index)] $
            divClass "inline" (link ("#ticket-" <> number index) (tkCode t) <> guest) <> offer

sourceLink :: CheckoutHold -> Html
sourceLink h = case checkoutPurpose h of
  ViaInvitation source -> link ("/admin/invitations/" <> invitationIdText (iaInvitationId source)) ("Invitation · " <> iaReferrer source)
  _ -> mempty

-- Notifications -------------------------------------------------------------

deliveryNeedsReview :: Delivery -> Bool
deliveryNeedsReview delivery = case deliveryState delivery of
  Failed _ -> True
  Uncertain _ -> True
  _ -> False

emailPanel :: Text -> ReservationEmails -> SecretBundle -> Bool -> Html
emailPanel csrf emails bundle calendar =
  elAttr "details" ([("class", "card ops-panel"), ("id", "reservation-emails")] <> [("open", "") | not (null issues)]) (
    elAttr "summary" [("data-command", "Manage reservation emails"), ("data-keywords", "notifications staff Gmail recipients")] (
      esc "Reservation notifications " <> badge (if enabled then "on" else "off") (if enabled then "On" else "Off"))
    <> divClass "stack" (htmlConcat
       [ if null issues then mempty else divClass "ops-notice" (icon "alert" <> esc "Check Sent mail before retrying an uncertain delivery. Retrying may send a duplicate.")
       , if null issues then mempty else divClass "ops-list" (htmlConcat (map emailRow issues))
       , post "/admin/reservation-emails/save" [("class", "stack")] $
           token <> elAttr "label" [("class", "inline")] (
             voidElAttr "input" ([("type", "checkbox"), ("name", "enabled"), ("value", "yes")] <> [("checked", "") | enabled])
             <> esc "Email staff and venue contacts when a class is reserved")
           <> note (if enabled then "ON — new reservations will email the saved recipients." else "OFF — no reservation emails will be sent. Tick the box and save to enable them.")
           <> txtArea "recipients" "Staff for all venues · up to 20 addresses, one per line or comma-separated"
                (T.intercalate "\n" (map mailboxText (emailsRecipients emails)))
           <> note "Each contact gets a separate message with the class, places, ticket code and preferred name. Changes apply to future reservations only."
           <> divClass "actions" (submit "primary" "Save notification settings" <> link "/admin/venues" "Venue recipients")
       , el "details" (elAttr "summary" [("data-command", "Test a reservation email")] (esc "Send a test notification")
           <> post "/admin/reservation-emails/test" [("class", "stack")] (
                token <> note "This sends a sample using an existing class. It leaves all bookings and saved recipients unchanged."
                <> divClass "ops-line" (required "email" "testRecipient" "Send test to" "" [] <> submit "" "Send test notification")))
       , el "details" (el "summary" (esc "Notification sending account")
           <> post "/admin/reservation-emails/account" [("class", "stack")] (
               token <> note (if isJust (sbGoogleMailRefreshToken bundle)
                 then "A separate account sends reservation emails."
                 else "Reservation emails use the shared Google account below.")
               <> note "Use a Google account with Gmail read and send access. Leave the From address blank to use its primary address. An unverified alias stops delivery."
               <> required "password" "googleMailRefreshToken" "Sending account refresh token" "" []
               <> ipt "email" "googleMailFrom" "From address (verified alias, optional)" (maybe "" mailboxText (sbGoogleMailFrom bundle))
               <> divClass "actions" (submit "" "Save sending account")))
       , el "details" (el "summary" (esc "Recent deliveries")
           <> note "Gmail acceptance confirms handoff to Gmail. Inbox delivery can still fail."
           <> (if null recent then note "No other deliveries yet." else divClass "ops-list" (htmlConcat (map emailRow (take 30 recent)))))
       ]))
  <> elAttr "details" [("class", "card ops-panel"), ("id", "google")] (
    elAttr "summary" [("data-command", "Manage Google connection"), ("data-keywords", "calendar Gmail credentials")] (esc "Google connection")
    <> post "/admin/secrets?from=bookings" [("class", "stack")] (
      note (if calendar
        then "Automatic Google Calendar invitations are enabled for staff. Students can download their own calendar file."
        else "Automatic staff invitations are off on this site. Students can still download a calendar file.")
      <> note "These credentials connect the shared Google account. Leave a field empty to keep its saved value."
      <> divClass "row" (credential "googleClientId" "OAuth client ID" (isJust (sbGoogleClientId bundle))
                      <> credential "googleClientSecret" "Client secret" (isJust (sbGoogleClientSecret bundle))
                      <> credential "googleRefreshToken" "Refresh token" (isJust (sbGoogleRefreshToken bundle)))
      <> divClass "actions" (submit "primary" "Save Google keys")))
  where
    token = hidden "csrf" csrf
    enabled = emailsEnabled emails
    (issues, recent) = partition deliveryNeedsReview (reverse (emailsDeliveries emails))
    emailRow d = divClass "ops-line" $
      divClass "ops-grow" (el "strong" (esc (mailboxText (deliveryTo d))) <> note (deliverySubject d) <> note (timestamp (deliveryCreated d)))
      <> divClass "ops-grow" (esc (emailStatus (deliveryState d)))
      <> if deliveryNeedsReview d then post "/admin/reservation-emails/retry"
          [("data-confirm", "Retry this notification? Check the sender’s Sent folder first to avoid a duplicate.")] (
            token <> hidden "delivery" (deliveryId d) <> submit "" "Retry email")
         else mempty

-- Checkouts -----------------------------------------------------------------

checkoutsPage :: Integer -> [CheckoutHold] -> Html
checkoutsPage now holds =
  adminDoc "Checkouts" $ divClass "wrap ops" $ htmlConcat
    [ pageHead "Checkouts" (action "" "/admin/bookings" "Bookings" <>
        elAttr "a" [("class", "button"), ("href", "/admin/checkouts"), ("data-command", "Refresh checkouts")] (esc "Refresh"))
    , if null holds then mempty else divClass "ops-metrics" (
        linkedMetric "#pending-dated" "Class checkouts" (number (length dated)) "Holding class places"
        <> linkedMetric "#pending-other" "Other checkouts" (number (length holds - length dated)) "No class places held"
        <> linkedMetric "#pending-review" "Needs review" (number (length reviews)) "Check in Stripe")
    , if null reviews then mempty else divClass "ops-callout" (
        icon "alert" <> esc "Some checkouts have passed the safe retry window. Check the ticket references in Stripe before releasing any places. Do not start a replacement purchase.")
    , elAttr "section" [("class", "card stack"), ("id", "pending"), ("data-ops-list", "")] $
        el "h2" (esc (if null holds then "No pending checkouts" else "Pending payments"))
        <> note ("The service checks Stripe every minute. Places stay held until Stripe confirms payment or expiry. Updated " <> epochTime now <> ".")
        <> (if null holds then divClass "inline" (link "/admin/bookings#tickets" "See paid tickets") else
            listTools "Find a checkout" "Code, product, session or date"
              [("", "All checkouts"), ("dated", "Class bookings"), ("other", "Other purchases"), ("review", "Needs review")]
            <> divClass "ops-list" (htmlConcat (map entry (reviews <> pending))))
    ]
  where
    (reviews, pending) = partition (creationNeedsReview now) (sortOn chCreatedAt holds)
    dated = filter (isJust . checkoutSlot) holds
    epochTime stamp = T.pack (formatTime defaultTimeLocale "%-d %b %Y, %H:%M UTC" (posixSecondsToUTCTime (fromInteger stamp)))
    entry h =
      let review = creationNeedsReview now h
          state = case chState h of
            HoldCreating | review -> badge "ops-alert" "Check in Stripe"
            HoldCreating -> badge "off" "Confirming creation"
            HoldCheckout{} | now >= chExpiresAt h -> badge "off" "Checking expiry"
            HoldCheckout{} -> badge "" "Awaiting payment"
            _ -> badge "on" "Completed · refresh"
          session = case chState h of
            HoldCheckout sid _ -> divClass "ops-line" (esc "Stripe session" <> copyCode "session ID" sid)
            _ -> mempty
          target = case checkoutSlot h of
            Just slot -> link ("/admin/bookings#slot-" <> component (slotIdOf slot)) (classDate slot <> ", " <> classTime slot)
              <> esc (seatsLabel (chSeats h) <> " held")
            Nothing | checkoutPurpose h == TestGift -> esc "Gift checkout test"
                    | otherwise -> esc "Transferable ticket"
          group = if isJust (checkoutSlot h) then "dated" else "other"
       in elAttr "article" [("class", "ops-checkout stack"), ("data-status", group <> if review then " review" else "")] $
         divClass "ops-line" (divClass "ops-grow" (el "strong" (esc (chProduct h)) <> note ("Started " <> timestamp (chCreatedAt h)))
          <> el "strong" (esc (formatPrice (chPrice h))) <> state)
         <> divClass "inline" (copyCode "ticket reference" (chCode h) <> target <> sourceLink h)
         <> elAttr "details" [("open", "") | review] (
           el "summary" (esc "Stripe details")
           <> divClass "stack" (note ("Expected expiry " <> epochTime (chExpiresAt h))
              <> divClass "ops-line" (esc "Price or product" <> copyCode "Stripe reference" (chPriceId h)) <> session
              <> divClass "inline" (external "https://dashboard.stripe.com/" "Open Stripe")))

-- Venue address book -------------------------------------------------------

-- Keep unaccepted input separate from a saved Venue. The original text,
-- including a malformed address, only survives in the response to this POST.
data VenueForm = VenueForm
  { vfId :: !Text, vfName :: !Text, vfAddress :: !Text, vfArea :: !Text
  , vfMapUrl :: !Text, vfNotes :: !Text, vfActive :: !Bool
  , vfRecipients :: !Text, vfCompass :: !(Maybe Compass)
  }

parseVenueForm :: VenueForm -> Either Text Venue
parseVenueForm input = do
  contacts <- parseRecipients (vfRecipients input)
  let clean field = T.strip (field input)
      url = clean vfMapUrl
  if T.null (clean vfName) then Left "A venue needs at least a name." else pure ()
  if safeHref url /= url then Left "Use a web address or local path for the map link." else pure ()
  pure (Venue (clean vfId) (clean vfName) (clean vfAddress) (clean vfArea)
         url (clean vfNotes) (vfActive input) contacts (vfCompass input))

venuesPage :: Text -> [Venue] -> [Text] -> Maybe Text -> Html
venuesPage = venuesPageFor Nothing

venuesPageFor :: Maybe VenueForm -> Text -> [Venue] -> [Text] -> Maybe Text -> Html
venuesPageFor draft noun venues areaNames fl =
  adminDoc "Venues" $ divClass "wrap ops" $ htmlConcat
    [ if isJust draft then maybe mempty (draftAlert "#venue-draft") fl else flash fl
    , pageHead "Venues" (action "" "/admin/bookings#slots" "Class schedule" <> action "primary" "#new-venue" ("New " <> noun))
    , elAttr "datalist" [("id", "venue-areas")] (htmlConcat [elAttr "option" [("value", a)] mempty | a <- areas])
    , elAttr "details" ([("id", "new-venue"), ("class", "card ops-panel"), ("data-ops-create", "")] <> [("open", "") | null venues || editing ""]) $
        elAttr "summary" [("data-command", "New venue"), ("data-keywords", "add " <> noun)] (esc ("Add a " <> noun))
        <> venueForm Nothing
    , divClass "ops-venue-layout" $
        elAttr "section" [("class", "card stack"), ("id", "addresses"), ("data-ops-list", "")] (
           el "h2" (esc ("Address book · " <> number (length venues)))
           <> (if null venues then note "Add an address to show it on class cards, booking pages and calendar files." else
               listTools "Find a venue" "Name, area or address" [("", "All venues"), ("active", "Active"), ("inactive", "Inactive")]
               <> divClass "ops-list" (htmlConcat (zipWith venueCard [1..] venues))))
        <> elAttr "section" [("class", "card stack")] (
           el "h2" (esc "Class locations")
           <> note "If an area matches one active venue, students see the address immediately on class cards, bookings and calendar files. Otherwise they see the area."
           <> (if null areas then link "/admin/bookings#create-class" "Schedule a class" else divClass "ops-list" (htmlConcat (map areaCard areas))))
    ]
  where
    -- If another operator removed this venue while the form was open,
    -- recover the rejected values in the new venue panel.
    draftId = case vfId <$> draft of
      Just ident | all ((/= ident) . vnId) venues -> Just ""
      other -> other
    editing ident = draftId == Just ident
    areas = S.toAscList (S.delete "" (S.fromList (map T.strip areaNames)))
    areaCard area = divClass "ops-area" $ el "strong" (esc area)
      <> case venueForArea venues area of
           Just v -> divClass "inline" (badge "on" "Matched" <> esc (vnName v))
           Nothing | any (\v -> vnActive v && T.strip (vnArea v) == area) venues ->
             badge "ops-alert" "Multiple active venues"
           Nothing -> divClass "inline" (badge "off" "Area only"
             <> elAttr "button" [("type", "button"), ("data-add-area", area), ("hidden", "")] (esc ("Add " <> noun)))
    venueCard index v =
      elAttr "details" ([("class", "ops-item"), ("id", "venue-" <> number index), ("data-status", if vnActive v then "active" else "inactive")
                      , ("data-search", T.unwords [vnName v, vnArea v, vnAddress v])] <> [("open", "") | editing (vnId v)]) $
        elAttr "summary" [("data-command", "Edit " <> vnName v), ("data-keywords", "venue " <> vnArea v)] (
          divClass "ops-grow" (el "strong" (esc (vnName v))
            <> el "small" (esc (T.intercalate " · " (filter (not . T.null) [vnArea v, vnAddress v]))))
          <> (if vnActive v then badge "on" "Active" else badge "off" "Inactive"))
        <> divClass "ops-expanded" (venueForm (Just v)
          <> post "/admin/venues/delete" [("data-confirm", "Delete " <> vnName v <> " and its contacts? Check other venues in this area before removing this address.")] (
              hidden "id" (vnId v) <> submit "danger" ("Delete this " <> noun)))
    venueForm current =
      let initial = case current of
            Nothing -> VenueForm "" "" "" "" "" "" True "" Nothing
            Just v -> VenueForm (vnId v) (vnName v) (vnAddress v) (vnArea v) (vnMapUrl v) (vnNotes v)
                       (vnActive v) (T.intercalate "\n" (map mailboxText (vnRecipients v))) (vnCompass v)
          input = case draft of
            Just unsaved | editing (vfId initial) -> unsaved {vfId = vfId initial}
            _ -> initial
       in post "/admin/venues/save" ([("class", "stack")] <> [("id", "venue-draft") | editing (vfId initial)]) $ htmlConcat
          [ hidden "id" (vfId input)
          , divClass "row" (required "text" "name" "Name" (vfName input) []
              <> el "label" (esc "Area" <> voidElAttr "input" [("type", "text"), ("name", "area"), ("value", vfArea input), ("list", "venue-areas")]))
          , ipt "text" "address" "Street address" (vfAddress input)
          , divClass "row" (ipt "text" "mapUrl" "Map link (optional)" (vfMapUrl input)
             <> selField "compass" "Compass point on class cards"
                (("", "None") : [(compassName c, compassName c) | c <- [minBound .. maxBound]])
                (maybe "" compassName (vfCompass input)))
          , chk "active" "Active · show this location when the class area matches" (vfActive input)
          , txtArea "reservationRecipients" "Reservation emails for this venue only · one address per line" (vfRecipients input)
          , txtArea "notes" "Private notes" (vfNotes input)
          , divClass "actions" (submit "primary" (if isNothing current then "Add " <> noun else "Save changes") <> link "/admin/bookings#reservation-emails" "Email settings")
          ]
