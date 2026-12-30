{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The booking store: tickets issued by Stripe checkout and their
-- redemptions (a reserved class slot). Persistence mirrors
-- "Swwstructor.Server.Store" — one JSON file under the data dir, held in an
-- 'MVar', written atomically on every change, surviving restarts.
--
-- Customer email, card and billing details stay with Stripe. This store keeps
-- ticket references, preferred names and invitation referrer labels; Stripe's
-- receipt carries the ticket code to its buyer.
--
-- A 'Ticket' is issued (idempotently, keyed by the Stripe PaymentIntent id)
-- when the payment-succeeded webhook lands; its code was minted before
-- checkout ('newTicketCode') and rode through Stripe as metadata. Cashing it
-- in ('redeemTicket') attaches a 'Redemption': the slot, the preferred name,
-- and — filled in as the side effects complete — the staff calendar event id
-- and the ledger of what has been done (what keeps the loop idempotent).
module Swwstructor.Server.Booking
  ( Ticket (..)
  , Cancellation (..), Replacement (..), validPaymentLink, cancelSoldClass
  , recordFullRefund, saveCompensationLink, classCancelled
  , OriginalFare(..), Discount, discountPercent, discountOf, defaultDiscount, getDiscount, setDiscount, offerExplanation
  , Redemption (..)
  , RedeemError (..)
  , BookingStore
  , newBookingStore
  , newBookingStoreWithVenues
  , listTickets
  , newTicketCode
  , isTicketCode
  , issueTicket
  , issueReplacement
  , redeemTicket
  , setEventId
  , claimNote
  , takenFor
  , CheckoutHold
  , CheckoutTarget (..)
  , CheckoutPurpose (..)
  , checkoutPurpose
  , CheckoutRequestVersion (..)
  , HoldState (..)
  , HoldError (..)
  , holdErrorMessage
  , chCode
  , chTarget
  , checkoutSlot
  , chInvitation
  , chPriceId
  , chProduct
  , chSeats
  , chPrice
  , chCreatedAt
  , chExpiresAt
  , chState
  , chRequestVersion
  , beginCheckoutHold
  , beginInvitationCheckout
  , beginGiftCheckout
  , beginTestGiftCheckout
  , availableInvitationSlots
  , createInvitation
  , listInvitations
  , lookupInvitation
  , setInvitationEnabled
  , deleteInvitation
  , InvitationPurchase (..)
  , listInvitationPurchases
  , attachCheckoutSession
  , confirmCheckoutHold
  , releaseCheckoutHold
  , lookupCheckoutHold
  , listPendingCheckoutHolds
  , listCheckoutHolds
  , BookingSnapshot
  , bookingSnapshot
  , snapshotTickets, snapshotHolds, snapshotEmails, snapshotDiscount, snapshotAvailability
  , snapshotPending, snapshotOccupied
  , bookingAvailability
  , occupiedSlotIds
  , setPreferredName
  , readReservationEmails
  , configureReservationEmails
  , queueTestEmail
  , queueMissingReservationEmails
  , claimReservationEmail
  , finishReservationEmail
  , retryReservationEmail
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (IOException, throwIO, try)
import Crypto.Random (getRandomBytes)
import qualified Data.ByteString as BS
import Data.Char (isAscii, isAlphaNum, isControl)
import Data.List (nub, sortOn)
import Data.Either (isRight)
import Data.Maybe (mapMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (TimeOfDay)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Numeric (showHex)
import Swwstructor.Block (mondayOf)
import Swwstructor.Content (SlotSpec (..), slotIdOf)
import Swwstructor.Money (Price (..), Cents (..), currencyCode, currencyOfCode)
import Swwstructor.Server.Venues (Venue (..), notificationHost)
import Swwstructor.Server.ReservationEmail
import Swwstructor.Server.Invitation
import StickyWM (JSON (JArr, JNull, JObj, JStr, JNum), decode, encode, jstr, (.:), (.:?))
import System.Directory (doesFileExist, renameFile)

-- | A reserved slot on a ticket.
data Redemption = Redemption
  { redSlotId :: !Text
  , redName :: !Text
  -- ^ the name the student asked to be called — nothing more
  , redCreatedAt :: !Text
  -- ^ ISO-8601 UTC
  , redVenueId :: !(Maybe Text)
  , redEventId :: !(Maybe Text)
  -- ^ the staff calendar event id, once created (retried by the loop while
  -- 'Nothing')
  }
  deriving (Eq, Show)

-- | One paid class ticket.
data Ticket = Ticket
  { tkCode :: !Text
  -- ^ the reference code the student types to redeem (unique — the
  -- ticket's key); printed on their Stripe receipt
  , tkProduct :: !Text
  -- ^ display name of what was bought
  , tkPaymentRef :: !Text
  -- ^ Stripe PaymentIntent id (idempotency key for issuance)
  , tkCreatedAt :: !Text
  -- ^ ISO-8601 UTC
  , tkSeats :: !Text
  -- ^ what this ticket occupies when redeemed: @\"1\"@, @\"2\"@… seats, or
  -- @\"all\"@ (a private/whole-class ticket — the slot closes entirely).
  -- Sourced from the Stripe product's @sww_seats@ metadata; default @\"1\"@.
  , tkRedemption :: !(Maybe Redemption)
  , tkNotesSent :: ![Text]
  , tkCancellation :: !Cancellation
  -- ^ ledger of one-off side effects done (@\"venue\"@: the venue
  -- address update on the staff calendar event)
  }
  deriving (Eq, Show)

newtype Discount = Discount { discountPercent :: Int } deriving (Eq, Show)

discountOf :: Int -> Maybe Discount
discountOf n | n >= 0 && n <= 99 = Just (Discount n)
             | otherwise = Nothing

defaultDiscount :: Discount
defaultDiscount = Discount 10

data OriginalFare = FullFare !Price | DiscountFare !Price deriving (Eq, Show)

data Replacement = Replacement { replacementCode :: !Text, replacementPrice :: !Price, preparedAt :: !Integer, extraDiscount :: !(Maybe Discount) }
  deriving (Eq, Show)

offerExplanation :: Replacement -> Text
offerExplanation r = case extraDiscount r of
  Nothing -> "Your flexiticket keeps the discounted price you originally paid."
  Just (Discount 0) -> "Your flexiticket keeps the price you originally paid."
  Just (Discount n) -> "Your flexiticket is " <> T.pack (show n) <> "% off your original full price."

data Cancellation = Attending | AwaitingRefund | PreparingLink !Replacement | CompensationLink !Replacement !Text
  deriving (Eq, Show)

validPaymentLink :: Text -> Bool
validPaymentLink url = case T.stripPrefix "https://buy.stripe.com/" url of
  Just token -> not (T.null token) && T.length token <= 255 && T.all (`elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-" :: String)) token
  Nothing -> False

classCancelled :: [Ticket] -> Text -> Bool
classCancelled ts sid = any ((== Just sid) . cancelledSlot) ts

cancelledSlot :: Ticket -> Maybe Text
cancelledSlot t
  | tkCancellation t == Attending = Nothing
  | otherwise = redSlotId <$> tkRedemption t

cancelSoldClass :: BookingStore -> Text -> IO (Either Text ())
cancelSoldClass store sid = modifyData store $ \old@(BookingData policy ts emails holds invites) ->
  let matches t = (redSlotId <$> tkRedemption t) == Just sid
      close t | matches t && tkCancellation t == Attending = t {tkCancellation = AwaitingRefund}
              | otherwise = t
   in if any (\h -> activeHold h && (slotIdOf <$> checkoutSlot h) == Just sid) holds
        then (old, Left "A checkout is in progress. Wait for Stripe to confirm payment or expiry, then reload Bookings.")
      else if not (any matches ts) then (old, Left "No sold ticket is reserved for this date. Reload Bookings.")
      else (BookingData policy (map close ts) emails holds invites, Right ())

reservedReplacement :: Cancellation -> Maybe Text
reservedReplacement (PreparingLink r) = Just (replacementCode r)
reservedReplacement (CompensationLink r _) = Just (replacementCode r)
reservedReplacement _ = Nothing

getDiscount :: BookingStore -> IO Discount
getDiscount store = do BookingData policy _ _ _ _ <- readMVar (bsVar store); pure policy

setDiscount :: BookingStore -> Discount -> IO (Either Text ())
setDiscount store new = modifyData store $ \(BookingData _ ts emails holds invites) ->
  (BookingData new ts emails holds invites, Right ())

recordFullRefund :: BookingStore -> Text -> OriginalFare -> IO (Either Text Cancellation)
recordFullRefund store code fare = do
  fresh <- newTicketCode store
  now <- floor <$> getPOSIXTime
  modifyData store $ \old@(BookingData policy ts emails holds invites) -> case filter ((== code) . tkCode) ts of
    [t] | tkCancellation t == AwaitingRefund ->
      let (replacement, reduction) = case fare of
            DiscountFare p -> (p, Nothing)
            FullFare (Price (Cents paid) cur) -> (Price (Cents ((paid * (100 - discountPercent policy) + 50) `div` 100)) cur, Just policy)
          next = PreparingLink (Replacement fresh replacement now reduction)
          used = any (\x -> tkCode x == fresh || reservedReplacement (tkCancellation x) == Just fresh) ts || any ((== fresh) . chCode) holds
       in if priceAmount replacement <= Cents 0 then (old, Left "This percentage would make the flexiticket free. Lower the cancellation discount and check the refund again.")
          else if used then (old, Left "The replacement ticket reference was already allocated. Retry the refund check.")
          else (BookingData policy (replaceTicket t {tkCancellation = next} ts) emails holds invites, Right next)
    [t] | tkCancellation t /= Attending -> (old, Right (tkCancellation t))
    _ -> (old, Left "Cancel this class before reconciling its refund.")

saveCompensationLink :: BookingStore -> Text -> Replacement -> Text -> IO (Either Text ())
saveCompensationLink store code r url = modifyStore store $ \ts -> case filter ((== code) . tkCode) ts of
  [t] | validPaymentLink url, tkCancellation t `elem` [PreparingLink r, CompensationLink r url] ->
    (replaceTicket t {tkCancellation = CompensationLink r url} ts, Right ())
  _ -> (ts, Left "The payment link does not match the prepared replacement. Check the payment link in Stripe before sharing it.")

-- | Why a redemption was refused (each gets its own user-facing message).
data RedeemError
  = CodeNotFound
  | AlreadyRedeemed !Redemption
  | SlotUnknown
  | SlotFull
  | WeekFull
  | TestOnly
  -- ^ the code belongs to a test purchase: recorded, never valid for a class
  deriving (Eq, Show)

data BookingStore = BookingStore
  { bsVar :: !(MVar BookingData)
  , bsVenues :: IO [Venue]
  , bsFile :: !FilePath
  }

-- | The local booking state owns capacity. Creating and open dated checkouts
-- occupy places until the payment adapter has established a terminal result.
-- A timestamp alone is never evidence that a payment can no longer succeed.
data HoldState
  = HoldCreating
  | HoldCheckout !Text !Text -- ^ Stripe session id and redirect URL
  | HoldConfirmed !Text -- ^ the successful PaymentIntent id
  | HoldReleased
  deriving (Eq)

-- | What a checkout buys: a ticket to redeem later, a place in one class, or
-- a test certificate (the owner's own test of the gift checkout: a real,
-- recorded payment that never admits anyone to a class).
data CheckoutTarget = TransferableTicket | DatedClass !SlotSpec | TestCertificate deriving (Eq, Show)

-- Stripe retries must use the exact request form originally promised.
data CheckoutRequestVersion = CheckoutRequestV1 | CheckoutRequestV2 deriving (Eq, Show)

-- | A checked, immutable purchase promise. Construction is kept in this module:
-- consumers cannot manufacture a hold without the atomic admission operation.
-- The slot snapshot survives subsequent content edits. The ticket code doubles
-- as the stable attempt reference; it is never reassigned after release.
data CheckoutHold = CheckoutHold
  { chCode :: !Text
  , chTarget :: !CheckoutTarget
  , chPriceId :: !Text
  , chProduct :: !Text
  , chSeats :: !Text
  , chPrice :: !Price
  , chCreatedAt :: !Text
  , chExpiresAt :: !Integer
  , chState :: !HoldState
  , chInvitation :: !(Maybe InvitationAttribution)
  , chRequestVersion :: !CheckoutRequestVersion
  }
  deriving (Eq)

checkoutSlot :: CheckoutHold -> Maybe SlotSpec
checkoutSlot h = case chTarget h of DatedClass slot -> Just slot; _ -> Nothing

-- | Why a checkout exists, decided once from the saved promise: a class
-- booked from the site, a purchase through an invitation (for a class or
-- for a ticket), a gift ticket bought from the site's catalogue, or the
-- owner's test of that gift checkout.
data CheckoutPurpose
  = BookClass !SlotSpec
  | ViaInvitation !InvitationAttribution
  | BuyGift
  | TestGift
  deriving (Eq, Show)

checkoutPurpose :: CheckoutHold -> CheckoutPurpose
checkoutPurpose h = case (chInvitation h, chTarget h) of
  (Just attribution, _) -> ViaInvitation attribution
  (Nothing, DatedClass slot) -> BookClass slot
  (Nothing, TransferableTicket) -> BuyGift
  (Nothing, TestCertificate) -> TestGift

-- Attribution is held once on the immutable purchase promise. The ordinary
-- ticket can subsequently be transferred/redeemed without changing its source.
data InvitationPurchase = InvitationPurchase
  { ipAttribution :: !InvitationAttribution
  , ipTicket :: !Ticket
  , ipTarget :: !CheckoutTarget
  , ipPaidPrice :: !Price
  , ipConfirmedAt :: !Text -- ^ First durable confirmation, not Stripe charge time.
  } deriving (Eq, Show)

-- Expected admission alternatives are separate from storage failures, which
-- propagate to the HTTP/worker recovery owner as IOException without publishing
-- a candidate state. Explanations contain no ticket/session capabilities.
data HoldError
  = HoldNotFound
  | HoldSlotUnknown
  | HoldSlotFull
  | HoldWeekFull
  | HoldInvalidInput !Text
  | HoldConflict
  | HoldAlreadyReleased
  | HoldAlreadyConfirmed
  | HoldPaymentMismatch
  | HoldTicketNotConfirmed
  | HoldInvitationError !InvitationError
  deriving (Eq, Show)

holdErrorMessage :: HoldError -> Text
holdErrorMessage err = case err of
  HoldNotFound -> "This checkout could not be found. No booking was changed. Please return to the class list."
  HoldSlotUnknown -> "This class is no longer offered. No place was held; please choose another date."
  HoldSlotFull -> "There are not enough places left for this booking. No payment was started; please choose another class or ticket option."
  HoldWeekFull -> "That week's available classes are already scheduled. Please join an existing class or choose another week."
  HoldInvalidInput reason -> "Checkout could not be started: " <> reason <> ". No booking was changed."
  HoldConflict -> "This checkout does not match its saved booking. No booking was changed; please contact the school if you have paid."
  HoldAlreadyReleased -> "This checkout has expired. No place is reserved; please choose a class again."
  HoldAlreadyConfirmed -> "This booking is already paid and confirmed. Its place cannot be released as an abandoned checkout."
  HoldPaymentMismatch -> "The payment does not match the saved price or payment reference. Your booking needs to be checked by the school."
  HoldTicketNotConfirmed -> "A confirmed booking is required to change the preferred name. No booking was changed."
  HoldInvitationError err' -> invitationErrorMessage err'

data BookingData = BookingData !Discount ![Ticket] !ReservationEmails ![CheckoutHold] !InvitationRegistry deriving (Eq)

-- | Open the store; an absent file means no tickets yet. A present-but-corrupt
-- file prevents startup: neither paid tickets nor the email outbox may be
-- replaced by an empty store after a read/parse failure.
newBookingStore :: FilePath -> IO BookingStore
newBookingStore = newBookingStoreWithVenues (pure [])

newBookingStoreWithVenues :: IO [Venue] -> FilePath -> IO BookingStore
newBookingStoreWithVenues readVenues path = do
  exists <- doesFileExist path
  tickets <-
    if not exists
      then pure (BookingData defaultDiscount [] emptyReservationEmails [] emptyInvitationRegistry)
      else do
        r <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
        case r of
          Left e -> throwIO e
          Right bs -> case TE.decodeUtf8' bs of
            Left _ -> fail ("Booking store is not UTF-8: " <> path <> "; refusing to overwrite it.")
            Right text -> case decode (T.unpack text) >>= bookingDataFromJSON of
              Right state -> pure state
              Left err -> fail ("Cannot load booking store " <> path <> ": " <> err <> "; refusing to overwrite it.")
  var <- newMVar tickets
  pure (BookingStore var readVenues path)

listTickets :: BookingStore -> IO [Ticket]
listTickets store = do BookingData _ ts _ _ _ <- readMVar (bsVar store); pure ts

listInvitations :: BookingStore -> IO [Invitation]
listInvitations store = do BookingData _ _ _ _ invitations <- readMVar (bsVar store); pure (registryInvitations invitations)

lookupInvitation :: BookingStore -> InvitationToken -> IO (Maybe Invitation)
lookupInvitation store token = do BookingData _ _ _ _ invitations <- readMVar (bsVar store); pure (registryLookupToken invitations token)

createInvitation :: BookingStore -> InvitationDraft -> IO (Either InvitationError Invitation)
createInvitation store draft = do
  bytes <- getRandomBytes 40 :: IO BS.ByteString
  now <- iso8601Now
  let hex = T.pack . concatMap (\byte -> let digits = showHex byte "" in if length digits == 1 then '0' : digits else digits) . BS.unpack
      ident = parseInvitationId ("iv_" <> hex (BS.take 8 bytes))
      token = parseInvitationToken ("in_" <> hex (BS.drop 8 bytes))
  case (ident, token) of
    (Just checkedId, Just checkedToken) -> modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
      let invitation = invitationFromDraft checkedId checkedToken now draft
       in case registryInsert invitation invitations of
         Left err -> (old, Left err)
         Right updated -> (BookingData policy ts emails holds updated, Right invitation)
    _ -> fail "Invitation entropy encoding failed; no invitation was created."

setInvitationEnabled :: BookingStore -> InvitationId -> Bool -> IO (Either InvitationError Invitation)
setInvitationEnabled store ident enabled = modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
  case registrySetEnabled ident enabled invitations of
    Left err -> (old, Left err)
    Right (updated, invitation) -> (BookingData policy ts emails holds updated, Right invitation)

-- | Permanently remove only an unused, disabled invitation. Even released
-- checkouts retain attribution ownership; deletion and admission share a lock.
deleteInvitation :: BookingStore -> InvitationId -> IO (Either InvitationError ())
deleteInvitation store ident = modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
  case registryDelete ident invitations of
    Left err -> (old, Left err)
    Right updated
      | any ((== Just ident) . fmap iaInvitationId . chInvitation) holds -> (old, Left InvitationHasHistory)
      | otherwise -> (BookingData policy ts emails holds updated, Right ())

listInvitationPurchases :: BookingStore -> IO [InvitationPurchase]
listInvitationPurchases store = do
  BookingData _ tickets _ holds _ <- readMVar (bsVar store)
  pure [InvitationPurchase attribution ticket (chTarget hold) (chPrice hold) (tkCreatedAt ticket)
       | hold <- holds, HoldConfirmed payment <- [chState hold], Just attribution <- [chInvitation hold]
       , ticket <- tickets, tkCode ticket == chCode hold, tkPaymentRef ticket == payment]

-- | Seat usage per slot id: total seats claimed, and whether a whole-class
-- (@\"all\"@) ticket sits on it.
seatUsage :: [Ticket] -> Map Text (Int, Bool)
seatUsage ts =
  M.fromListWith
    (\(a, x) (b, y) -> (a + b, x || y))
    [ (redSlotId r, seatQuantityUsage (tkSeats t))
    | t <- ts
    , tkCancellation t == Attending, Just r <- [tkRedemption t]
    ]

seatQuantityUsage :: Text -> (Int, Bool)
seatQuantityUsage s
  | s == "all" = (0, True)
  | otherwise = (seatCount s, False)

seatCount :: Text -> Int
seatCount s = case reads (T.unpack (T.strip s)) of
  [(n, "")] | n >= 1 -> n
  _ -> 1

-- | Seats effectively taken on a slot (a whole-class booking counts as the
-- full capacity — the slot is simply gone).
takenFor :: [Ticket] -> SlotSpec -> Int
takenFor ts = takenFromUsage (seatUsage ts)

takenFromUsage :: Map Text (Int, Bool) -> SlotSpec -> Int
takenFromUsage usage s = case M.lookup (slotIdOf s) usage of
  Nothing -> 0
  Just (n, exclusive) -> if exclusive then slotCap s else min (slotCap s) n

-- | Distinct slots in the same (Monday-based) week that already have a
-- booking — the teacher's committed sessions for that week.
occupiedWeekSessions :: [Ticket] -> [CheckoutHold] -> [SlotSpec] -> Text -> Int
occupiedWeekSessions ts holds slots wk =
  let usage = occupiedUsage ts holds
   in S.size (S.filter ((== wk) . fst) (occupiedWeekSlots usage ts holds slots))

-- Gift redemptions predate hold snapshots. Their checked slot identifiers keep
-- a committed earlier class counted even when callers supply only future dates.
-- The set also prevents a paid ticket and its hold from counting twice.
occupiedWeekSlots :: Map Text (Int, Bool) -> [Ticket] -> [CheckoutHold] -> [SlotSpec] -> S.Set (Text, Text)
occupiedWeekSlots usage ts holds slots = S.fromList $
  [(mondayOf (slotDate s), slotIdOf s) | s <- slots <> mapMaybe checkoutSlot holds, takenFromUsage usage s > 0] <>
  [(mondayOf day, redSlotId red) | ticket <- ts, tkCancellation ticket == Attending, Just red <- [tkRedemption ticket], Just day <- [dateFromSlotId (redSlotId red)]]

dateFromSlotId :: Text -> Maybe Text
dateFromSlotId ident
  | T.length ident /= 15 || T.take 1 (T.drop 10 ident) /= "-" = Nothing
  | otherwise = do
      let dayText = T.take 10 ident
          timeText = T.drop 11 ident
      day <- parseTimeM True defaultTimeLocale "%F" (T.unpack dayText) :: Maybe Day
      start <- parseTimeM True defaultTimeLocale "%H%M" (T.unpack timeText) :: Maybe TimeOfDay
      if T.pack (formatTime defaultTimeLocale "%F" day) == dayText && T.pack (formatTime defaultTimeLocale "%H%M" start) == timeText
        then Just dayText else Nothing

activeHold :: CheckoutHold -> Bool
activeHold h = case chState h of
  HoldCreating -> True
  HoldCheckout _ _ -> True
  HoldConfirmed _ -> False
  HoldReleased -> False

occupiedUsage :: [Ticket] -> [CheckoutHold] -> Map Text (Int, Bool)
occupiedUsage ts holds =
  M.unionWith combine (seatUsage ts)
    (M.fromListWith combine [(slotIdOf slot, seatQuantityUsage (chSeats h)) | h <- holds, activeHold h, Just slot <- [checkoutSlot h]])
  where combine (a, x) (b, y) = (a + b, x || y)

occupiedFor :: [Ticket] -> [CheckoutHold] -> SlotSpec -> Int
occupiedFor ts holds = takenFromUsage (occupiedUsage ts holds)

-- | A read-only projection for renderers. In particular, a checkout cannot
-- change from held to paid between counting held and confirmed places.
-- This is display data only. Admission still checks the store under its lock.
data BookingSnapshot = BookingSnapshot
  { snapshotTickets :: ![Ticket]
  , snapshotHolds :: ![CheckoutHold]
  , snapshotEmails :: !ReservationEmails
  , snapshotDiscount :: !Discount
  , snapshotAvailability :: [SlotSpec]
  , snapshotOccupied :: S.Set Text
  }

snapshotPending :: BookingSnapshot -> [CheckoutHold]
snapshotPending = filter activeHold . snapshotHolds

bookingSnapshot :: BookingStore -> [SlotSpec] -> IO BookingSnapshot
bookingSnapshot store slots = do
  BookingData discount ts emails holds _ <- readMVar (bsVar store)
  let usage = occupiedUsage ts holds
      cancelled = S.fromList (mapMaybe cancelledSlot ts)
      offered = [s {slotTaken = takenFromUsage usage s} | s <- slots, S.notMember (slotIdOf s) cancelled]
  pure (BookingSnapshot ts holds emails discount offered (M.keysSet usage <> cancelled))

-- | One consistent availability snapshot for all renderers. Active checkout
-- holds count exactly like reservations; merely reaching their planned expiry
-- does not remove them. The reconciliation adapter owns terminal evidence.
bookingAvailability :: BookingStore -> [SlotSpec] -> IO [SlotSpec]
bookingAvailability store slots = snapshotAvailability <$> bookingSnapshot store slots

occupiedSlotIds :: BookingStore -> IO (S.Set Text)
occupiedSlotIds store = snapshotOccupied <$> bookingSnapshot store []

-- | Both page rendering and atomic admission use this decision. The caller
-- supplies only currently offered, upcoming slots; this store owns seats and
-- weekly limits. Only a full, still-offered original event permits up to three
-- later classes. General invitations have no dated choices. The original
-- invitation and attribution never change, and saved promises still resume.
availableInvitationSlots :: BookingStore -> [SlotSpec] -> Int -> InvitationToken -> IO (Either HoldError [SlotSpec])
availableInvitationSlots store slots maxWeekly token = do
  BookingData _ ts _ holds invitations <- readMVar (bsVar store)
  pure $ case registryLookupToken invitations token of
    Nothing -> Left (HoldInvitationError InvitationNotFound)
    Just invitation
      | not (invitationEnabled invitation) -> Left (HoldInvitationError InvitationDisabled)
      | otherwise -> Right (selectInvitationSlots ts holds slots maxWeekly invitation)

selectInvitationSlots :: [Ticket] -> [CheckoutHold] -> [SlotSpec] -> Int -> Invitation -> [SlotSpec]
selectInvitationSlots ts holds slots maxWeekly invitation =
  let uniqueSlots = M.elems (M.fromListWith (\_ original -> original) [(slotIdOf slot, slot) | slot <- slots])
      available = sortOn slotOrder (filter (isRight . reservationCapacity ts holds slots maxWeekly "1") uniqueSlots)
      choices = case invitationScope invitation of
        GeneralTicket -> []
        EventTicket original -> case lookup (slotIdOf original) [(slotIdOf s, s) | s <- uniqueSlots] of
          Just current
            | slotCap current > 0 && occupiedFor ts holds current >= slotCap current ->
                take 3 [s | s <- available, slotOrder s > slotOrder current]
            | isRight (reservationCapacity ts holds slots maxWeekly "1" current) -> [current]
          _ -> []
   in [s {slotTaken = occupiedFor ts holds s} | s <- choices]

slotOrder :: SlotSpec -> (Text, Text)
slotOrder slot = (slotDate slot, slotStart slot)

reservationCapacity :: [Ticket] -> [CheckoutHold] -> [SlotSpec] -> Int -> Text -> SlotSpec -> Either HoldError ()
reservationCapacity ts holds slots maxWeekly seats =
  let usage = occupiedUsage ts holds
      occupied = occupiedWeekSlots usage ts holds slots
      weekCounts = M.fromListWith (+) [(week, 1 :: Int) | (week, _) <- S.toList occupied]
   in \slot ->
     let taken = takenFromUsage usage slot
         need = if seats == "all" then slotCap slot else seatCount seats
         weekAtCap = maxWeekly > 0 && M.findWithDefault 0 (mondayOf (slotDate slot)) weekCounts >= maxWeekly
      in if
     | classCancelled ts (slotIdOf slot) -> Left HoldSlotUnknown
     | (seats == "all" && taken > 0) || need > slotCap slot - taken -> Left HoldSlotFull
     | taken == 0 && weekAtCap -> Left HoldWeekFull
     | otherwise -> Right ()

lookupCheckoutHold :: BookingStore -> Text -> IO (Maybe CheckoutHold)
lookupCheckoutHold store code = do
  BookingData _ _ _ holds _ <- readMVar (bsVar store)
  pure (lookup code [(chCode h, h) | h <- holds])

listPendingCheckoutHolds :: BookingStore -> IO [CheckoutHold]
listPendingCheckoutHolds store = snapshotPending <$> bookingSnapshot store []

-- | Every checkout hold, whatever its state (for the admin's counts).
listCheckoutHolds :: BookingStore -> IO [CheckoutHold]
listCheckoutHolds store = do
  BookingData _ _ _ holds _ <- readMVar (bsVar store)
  pure holds

-- | Hold places before making the external checkout call. The caller resolves
-- the permitted price from the live catalogue and checks its booking cutoff;
-- this operation atomically owns the remaining mutable capacity prerequisite.
-- Repeating the same code and exact offer returns its original promise, even
-- if content has since changed. A changed request never reuses that code.
beginCheckoutHold :: BookingStore -> [SlotSpec] -> Int -> Text -> Text -> Text -> Text -> Text -> Price -> Integer -> IO (Either HoldError CheckoutHold)
beginCheckoutHold store slots maxWeekly code slotId priceId product' seats price' expiry = do
  now <- iso8601Now
  epoch <- floor <$> getPOSIXTime
  modifyData store (admitCheckout now epoch slots maxWeekly code (SlotChoice slotId) priceId product' seats price' expiry Nothing)

-- | Authoritative tier price id and eligible current slots are supplied by the
-- server. Price, single-person entitlement, scope and attribution come only
-- from the saved invitation. Disabling and first admission share this lock.
-- Already saved promises remain resumable after disable or content changes.
beginInvitationCheckout :: BookingStore -> [SlotSpec] -> Int -> Text -> InvitationToken -> Maybe Text -> Text -> Text -> Integer -> IO (Either HoldError CheckoutHold)
beginInvitationCheckout store slots maxWeekly code token requestedSlot priceId product' expiry = do
  now <- iso8601Now
  epoch <- floor <$> getPOSIXTime
  modifyData store $ \old@(BookingData _ ts _ holds invitations) ->
    case registryLookupToken invitations token of
      Nothing -> (old, Left (HoldInvitationError InvitationNotFound))
      Just invitation
        | not (invitationEnabled invitation) && not (any (\h -> chCode h == code && maybe False ((== invitationId invitation) . iaInvitationId) (chInvitation h)) holds) ->
            (old, Left (HoldInvitationError InvitationDisabled))
        | otherwise ->
            let saved = lookup code [(chCode h, h) | h <- holds]
                selected = case saved of
                  Just h -> Right (checkoutSlot h)
                  Nothing -> case (invitationScope invitation, requestedSlot) of
                    (GeneralTicket, Nothing) -> Right Nothing
                    (_, Just ident) -> maybe (Left HoldConflict) (Right . Just)
                      (lookup ident [(slotIdOf s, s) | s <- selectInvitationSlots ts holds slots maxWeekly invitation])
                    _ -> Left HoldConflict
             in case selected of
               Left err -> (old, Left err)
               Right chosen
                 | requestedSlot /= fmap slotIdOf chosen -> (old, Left HoldConflict)
                 | otherwise ->
                     let target = maybe TicketChoice (SlotChoice . slotIdOf) chosen
                      in admitCheckout now epoch slots maxWeekly code target priceId product' "1" (invitationPrice invitation) expiry (Just (attributionFor invitation)) old

-- | Promise a gift: one catalogue ticket, redeemed later by whoever holds
-- its code. It reserves no places, so it needs no class or capacity check;
-- the caller resolves the price from the live catalogue.
beginGiftCheckout :: BookingStore -> Text -> Text -> Text -> Text -> Price -> Integer -> IO (Either HoldError CheckoutHold)
beginGiftCheckout store code priceId product' seats price' expiry = do
  now <- iso8601Now
  epoch <- floor <$> getPOSIXTime
  modifyData store (admitCheckout now epoch [] 0 code TicketChoice priceId product' seats price' expiry Nothing)

-- | Promise the owner's test of the gift checkout: the configured private
-- test price, no places. Its ticket is refused by every redemption.
beginTestGiftCheckout :: BookingStore -> Text -> Text -> Text -> Price -> Integer -> IO (Either HoldError CheckoutHold)
beginTestGiftCheckout store code priceId product' price' expiry = do
  now <- iso8601Now
  epoch <- floor <$> getPOSIXTime
  modifyData store (admitCheckout now epoch [] 0 code CertificateChoice priceId product' "0" price' expiry Nothing)

data TargetChoice = TicketChoice | SlotChoice !Text | CertificateChoice

admitCheckout :: Text -> Integer -> [SlotSpec] -> Int -> Text -> TargetChoice -> Text -> Text -> Text -> Price -> Integer -> Maybe InvitationAttribution -> BookingData -> (BookingData, Either HoldError CheckoutHold)
admitCheckout now epoch slots maxWeekly code choice priceId product' seats price' expiry attribution old@(BookingData policy ts emails holds invitations) =
  let reject err = (old, Left err)
      sameTarget h = case (choice, chTarget h) of
        (TicketChoice, TransferableTicket) -> True
        (SlotChoice ident, DatedClass slot) -> ident == slotIdOf slot
        (CertificateChoice, TestCertificate) -> True
        _ -> False
      matching h = sameTarget h && chPriceId h == priceId && chProduct h == product' && chSeats h == seats && chPrice h == price' && chExpiresAt h == expiry && chInvitation h == attribution
      selected = case choice of
        TicketChoice -> Right TransferableTicket
        CertificateChoice -> Right TestCertificate
        SlotChoice ident -> maybe (Left HoldSlotUnknown) (Right . DatedClass) (lookup ident [(slotIdOf s, s) | s <- slots])
      capacity target = case target of
        DatedClass slot -> reservationCapacity ts holds slots maxWeekly seats slot
        _ -> Right ()
   in case [h | h <- holds, chCode h == code] of
     h : _
       | not (matching h) -> reject HoldConflict
       | chState h == HoldReleased -> reject HoldAlreadyReleased
       | otherwise -> (old, Right h)
     [] | any (\t -> tkCode t == code || reservedReplacement (tkCancellation t) == Just code) ts -> reject HoldConflict
     [] -> case selected of
       Left err -> reject err
       Right target -> case checkedHoldFields CheckoutRequestV2 code target priceId product' seats price' attribution of
         Left why -> reject (HoldInvalidInput (T.pack why))
         Right ()
           | expiry <= epoch || expiry > epoch + 86400 -> reject (HoldInvalidInput "the checkout expiry must be within the next 24 hours")
           | otherwise -> case capacity target of
               Left err -> reject err
               Right () ->
                 let canonical = case target of DatedClass slot -> DatedClass slot {slotTaken = 0}; other -> other
                     h = CheckoutHold code canonical priceId product' seats price' now expiry HoldCreating attribution CheckoutRequestV2
                  in (BookingData policy ts emails (holds <> [h]) invitations, Right h)

-- | The adapter has received a successful Stripe create/retrieve response.
-- A concurrent payment event may already have confirmed the hold; attachment
-- then leaves the confirmed result intact. Session capabilities stay private.
attachCheckoutSession :: BookingStore -> Text -> Text -> Text -> IO (Either HoldError CheckoutHold)
attachCheckoutSession store code sessionId redirectUrl = modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
  let reject err = (old, Left err)
      otherSession h = chCode h /= code && case chState h of HoldCheckout ident _ -> ident == sessionId; _ -> False
      publish h = (BookingData policy ts emails (replaceHold h holds) invitations, Right h)
   in if not (validReference "cs_" sessionId) || not ("https://" `T.isPrefixOf` redirectUrl) || T.length redirectUrl > 4096 || T.any isControl redirectUrl
        then reject (HoldInvalidInput "Stripe returned an invalid checkout reference")
        else if any otherSession holds then reject HoldConflict
        else case [h | h <- holds, chCode h == code] of
          [] -> reject HoldNotFound
          h : _ -> case chState h of
            HoldCreating -> publish h {chState = HoldCheckout sessionId redirectUrl}
            HoldCheckout oldId oldUrl | oldId == sessionId && oldUrl == redirectUrl -> (old, Right h)
            HoldCheckout _ _ -> reject HoldConflict
            HoldConfirmed _ -> (old, Right h)
            HoldReleased -> reject HoldAlreadyReleased

-- | A verified payment confirms its saved promise and issues an ordinary
-- ticket. A dated target is redeemed in the same write as the outbox; a
-- transferable target remains available for later ordinary redemption. This
-- does not depend on the browser returning or on mutable catalogue/content.
-- Caller authority: paidPrice and paymentRef are from a verified Stripe event
-- or authenticated API read, never from customer-supplied form fields.
confirmCheckoutHold :: BookingStore -> Text -> Text -> Price -> IO (Either HoldError (Ticket, Bool))
confirmCheckoutHold store code paymentRef paidPrice = do
  venues <- bsVenues store
  now <- iso8601Now
  modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
    let reject err = (old, Left err)
     in case [h | h <- holds, chCode h == code] of
       [] -> reject HoldNotFound
       h : _
         | not (validReference "pi_" paymentRef) || paidPrice /= chPrice h -> reject HoldPaymentMismatch
         | chState h == HoldReleased -> reject HoldAlreadyReleased
         | otherwise -> case chState h of
             HoldConfirmed prior
               | prior /= paymentRef -> reject HoldPaymentMismatch
               | otherwise -> case [t | t <- ts, tkCode t == code, tkPaymentRef t == paymentRef, ticketMatchesTarget h t] of
                   [t] -> (old, Right (t, False))
                   _ -> reject HoldConflict
             _ | any (\t -> tkCode t == code || tkPaymentRef t == paymentRef) ts -> reject HoldConflict
             _ ->
               let redemption = fmap (\slot -> Redemption (slotIdOf slot) "" now (vnId <$> notificationHost venues (slotArea slot)) Nothing) (checkoutSlot h)
                   ticket = Ticket code (chProduct h) paymentRef now (chSeats h) redemption [] Attending
                   messages = [bookingDelivery now ticket red slot recipient | Just red <- [redemption], Just slot <- [checkoutSlot h], recipient <- reservationRecipients emails venues (redVenueId red)]
                   emails' = emails {emailsDeliveries = emailsDeliveries emails <> messages}
                   h' = h {chState = HoldConfirmed paymentRef}
                in (BookingData policy (ts <> [ticket]) emails' (replaceHold h' holds) invitations, Right (ticket, True))

ticketMatchesTarget :: CheckoutHold -> Ticket -> Bool
ticketMatchesTarget hold ticket = tkSeats ticket == chSeats hold && case chTarget hold of
  TransferableTicket -> True -- A bought-ahead ticket may have been redeemed later.
  TestCertificate -> True
  DatedClass slot -> maybe False ((== slotIdOf slot) . redSlotId) (tkRedemption ticket)

-- | Only call after Stripe has established terminal-unpaid expiry/cancellation
-- or a definitive never-created result. A browser cancel or local timer is NOT
-- that evidence. Paid holds cannot be released through this operation.
releaseCheckoutHold :: BookingStore -> Text -> IO (Either HoldError CheckoutHold)
releaseCheckoutHold store code = modifyHold store code $ \h -> case chState h of
  HoldConfirmed _ -> Left HoldAlreadyConfirmed
  _ -> Right h {chState = HoldReleased}

-- | The bearer of the booking code can supply a preferred name after payment.
-- This does not affect payment, capacity, redemption identity or past messages.
setPreferredName :: BookingStore -> Text -> Text -> IO (Either HoldError Ticket)
setPreferredName store code name =
  modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
    let reject err = (old, Left err)
        chosen = T.strip name
     in if T.length chosen > 100 || T.any isControl chosen
          then reject (HoldInvalidInput "the preferred name must be at most 100 characters without control characters")
          else case [t | t <- ts, tkCode t == code] of
            [t] | tkCancellation t == Attending, Just red <- tkRedemption t ->
              let t' = t {tkRedemption = Just red {redName = chosen}}
               in (BookingData policy (replaceTicket t' ts) emails holds invitations, Right t')
            _ -> reject HoldTicketNotConfirmed

modifyHold :: BookingStore -> Text -> (CheckoutHold -> Either HoldError CheckoutHold) -> IO (Either HoldError CheckoutHold)
modifyHold store code change = modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
  case [h | h <- holds, chCode h == code] of
    [] -> (old, Left HoldNotFound)
    h : _ -> case change h of
      Left err -> (old, Left err)
      Right h' -> (BookingData policy ts emails (replaceHold h' holds) invitations, Right h')

replaceHold :: CheckoutHold -> [CheckoutHold] -> [CheckoutHold]
replaceHold h' = map (\h -> if chCode h == chCode h' then h' else h)

validReference :: Text -> Text -> Bool
validReference prefix value = prefix `T.isPrefixOf` value && T.length value > T.length prefix && T.length value <= 255 && T.all (\c -> isAscii c && (isAlphaNum c || c == '_')) value

checkedHoldFields :: CheckoutRequestVersion -> Text -> CheckoutTarget -> Text -> Text -> Text -> Price -> Maybe InvitationAttribution -> Either String ()
checkedHoldFields version code target priceId product' seats price'@(Price (Cents amount) _) attribution
  | not (isTicketCode code) = Left "the ticket reference is invalid"
  | not (validReference referencePrefix priceId) = Left "the Stripe billing reference does not match the ticket pricing terms"
  | T.null (T.strip product') || T.length product' > 1000 = Left "the ticket name is empty or too long"
  | amount <= 0 = Left "a positive ticket price is required"
  | Just source <- attribution, seats /= "1" || price' /= iaPrice source || not (scopeMatches version target (iaScope source)) = Left "the invitation and checkout terms differ"
  | DatedClass slot <- target, slotCap slot < 1 || slotCap slot > 1000 = Left "the class capacity must be between 1 and 1000"
  | DatedClass slot <- target, (parseTimeM True defaultTimeLocale "%F" (T.unpack (slotDate slot)) :: Maybe Day) == Nothing = Left "the class date is invalid"
  | DatedClass slot <- target, (parseTimeM True defaultTimeLocale "%R" (T.unpack (slotStart slot)) :: Maybe TimeOfDay) == Nothing = Left "the class start time is invalid"
  | DatedClass slot <- target, (parseTimeM True defaultTimeLocale "%R" (T.unpack (slotEnd slot)) :: Maybe TimeOfDay) == Nothing = Left "the class end time is invalid"
  | TestCertificate <- target = if attribution == Nothing && seats == "0" then Right () else Left "a test certificate is bought directly and holds no places"
  | seats == "all" = Right ()
  | otherwise = case reads (T.unpack seats) :: [(Int, String)] of
      [(n, "")] | n >= 1 && n <= 1000 && T.pack (show n) == seats -> Right ()
      _ -> Left "the ticket must reserve a positive whole number of places or the whole class"
  where
    referencePrefix = case iaTier <$> attribution of
      Just (Custom _) -> "prod_"
      _ -> "price_"

scopeMatches :: CheckoutRequestVersion -> CheckoutTarget -> InvitationScope -> Bool
scopeMatches _ TransferableTicket GeneralTicket = True
scopeMatches CheckoutRequestV2 (DatedClass _) GeneralTicket = True
scopeMatches version (DatedClass slot) (EventTicket invited) = slotIdOf slot == slotIdOf invited ||
  (version == CheckoutRequestV2 && slotOrder slot > slotOrder invited)
scopeMatches _ _ _ = False

-- | Issue the ticket for a succeeded payment, under the code minted before
-- checkout. Idempotent on the payment: a redelivered webhook finds the ticket
-- it already made. Returns the ticket and whether this call created it; a
-- code already held by a DIFFERENT payment is refused (never reassigned).
issueTicket :: BookingStore -> Text -> Text -> Text -> Text -> IO (Either Text (Ticket, Bool))
issueTicket store paymentRef code product' seats = issuePurchased store paymentRef code (Left (product', seats))

issueReplacement :: BookingStore -> Text -> Text -> Price -> IO (Either Text (Ticket, Bool))
issueReplacement store paymentRef code paid = issuePurchased store paymentRef code (Right paid)

issuePurchased :: BookingStore -> Text -> Text -> Either (Text, Text) Price -> IO (Either Text (Ticket, Bool))
issuePurchased store paymentRef code terms = do
  now <- iso8601Now
  modifyData store $ \old@(BookingData policy ts emails holds invitations) ->
    let unchanged result = (old, result)
        offers = [(r,t) | t <- ts, r <- case tkCancellation t of PreparingLink x -> [x]; CompensationLink x _ -> [x]; _ -> [], replacementCode r == code]
        entitlement = case (terms, offers) of
          (Left original, []) -> Just original
          (Right paid, [(r,t)]) | replacementPrice r == paid -> Just (tkProduct t, tkSeats t)
          _ -> Nothing
     in
    case ([t | t <- ts, tkPaymentRef t == paymentRef], [t | t <- ts, tkCode t == code]) of
      (t : _, _) | tkCode t == code -> unchanged (Right (t, False))
      (_ : _, _) -> unchanged (Left "The payment has a different saved ticket reference.")
      ([], _ : _) -> unchanged (Left "This ticket code already belongs to another payment.")
      ([], []) | any ((== code) . chCode) holds -> unchanged (Left "This checkout has a saved purchase promise and must be confirmed atomically.")
      ([], []) | Just (product', seats) <- entitlement ->
        let t =
              Ticket
                { tkCode = code
                , tkProduct = product'
                , tkPaymentRef = paymentRef
                , tkCreatedAt = now
                , tkSeats = normSeats seats
                , tkRedemption = Nothing
                , tkNotesSent = []
                , tkCancellation = Attending
                }
         in (BookingData policy (ts <> [t]) emails holds invitations, Right (t, True))
      _ -> unchanged (Left "Payment does not match the replacement ticket offer. Check the payment amount and ticket reference in Stripe.")
  where
    normSeats s
      | T.toLower (T.strip s) == "all" = "all"
      | otherwise = T.pack (show (seatCount s))

-- | Cash a ticket in for a slot. All checks and the write happen in one
-- atomic step, so two students racing for the last place cannot both win.
-- A whole-class ticket needs the slot untouched; an n-seat ticket needs n
-- free places; and a booking that would OPEN a new session is refused once
-- the week already teaches @maxWeekly@ sessions (0 = no cap).
redeemTicket :: BookingStore -> [SlotSpec] -> Int -> Text -> Text -> Text -> IO (Either RedeemError Ticket)
redeemTicket store slots maxWeekly code name slotId = do
  venues <- bsVenues store
  now <- iso8601Now
  modifyData store $ \(BookingData policy ts emails holds invitations) ->
    let norm = T.toUpper (T.filter (/= '-') (T.strip code))
        matches t = T.toUpper (T.filter (/= '-') (tkCode t)) == norm
        unchanged result = (BookingData policy ts emails holds invitations, result)
     in case [t | t <- ts, matches t] of
          [] -> unchanged (Left CodeNotFound)
          (t : _)
            | any (\h -> chCode h == tkCode t && chTarget h == TestCertificate) holds -> unchanged (Left TestOnly)
            | Just r <- tkRedemption t -> unchanged (Left (AlreadyRedeemed r))
            | otherwise ->
                case [s | s <- slots, slotIdOf s == slotId] of
                  [] -> unchanged (Left SlotUnknown)
                  (s : _) ->
                    let taken = occupiedFor ts holds s
                        free = slotCap s - taken
                        need
                          | tkSeats t == "all" = slotCap s
                          | otherwise = seatCount (tkSeats t)
                        opensSession = taken == 0
                        weekAtCap =
                          maxWeekly > 0
                            && occupiedWeekSessions ts holds slots (mondayOf (slotDate s)) >= maxWeekly
                     in if
                          | classCancelled ts slotId -> unchanged (Left SlotUnknown)
                          | tkSeats t == "all" && taken > 0 -> unchanged (Left SlotFull)
                          | need > free -> unchanged (Left SlotFull)
                          | opensSession && weekAtCap -> unchanged (Left WeekFull)
                          | otherwise ->
                              let red = Redemption slotId (T.strip name) now (vnId <$> notificationHost venues (slotArea s)) Nothing
                                  t' = t {tkRedemption = Just red}
                                  messages =
                                    [ bookingDelivery now t' red s recipient
                                    | recipient <- reservationRecipients emails venues (redVenueId red) ]
                                  emails' = emails {emailsDeliveries = emailsDeliveries emails <> messages}
                               in (BookingData policy (replaceTicket t' ts) emails' holds invitations, Right t')

-- | Record the created calendar event id on a redeemed ticket.
setEventId :: BookingStore -> Text -> Text -> IO ()
setEventId store code eventId = do
  _ <- modifyStore store $ \ts ->
    ( [ if tkCode t == code
          then t {tkRedemption = (\r -> r {redEventId = Just eventId}) <$> tkRedemption t}
          else t
      | t <- ts
      ]
    , Right ()
    )
  pure ()

-- | Atomically claim a notification: 'True' means "yours to send" (the note
-- was not in the ledger and now is); 'False' means it was already sent.
claimNote :: BookingStore -> Text -> Text -> IO Bool
claimNote store code note = do
  r <- modifyStore store $ \ts ->
    case [t | t <- ts, tkCode t == code] of
      (t : _)
        | note `elem` tkNotesSent t -> (ts, Right False)
        | otherwise -> (replaceTicket t {tkNotesSent = tkNotesSent t <> [note]} ts, Right True)
      [] -> (ts, Right False)
  pure (either (const False) id r)

replaceTicket :: Ticket -> [Ticket] -> [Ticket]
replaceTicket t' = map (\t -> if tkCode t == tkCode t' then t' else t)

-- ---------------------------------------------------------------------------
-- Ticket codes
-- ---------------------------------------------------------------------------

isTicketCode :: Text -> Bool
isTicketCode code =
  T.length code == 9 && T.index code 4 == '-'
    && T.all (`elem` ("23456789ABCDEFGHJKMNPQRSTVWXYZ" :: String)) (T.take 4 code <> T.drop 5 code)

-- | A fresh 8-character code (Crockford-ish alphabet, no confusable glyphs),
-- shown as @XXXX-XXXX@. ~39 bits — unguessable at booking-form rates; still
-- checked for collision against existing tickets. Minted when checkout starts
-- (an abandoned checkout simply never becomes a ticket).
newTicketCode :: BookingStore -> IO Text
newTicketCode store = do
  BookingData _ ts _ holds _ <- readMVar (bsVar store)
  let go = do
        bytes <- getRandomBytes 8 :: IO BS.ByteString
        let chars = map pick (BS.unpack bytes)
            code = T.pack (take 4 chars) <> "-" <> T.pack (take 4 (drop 4 chars))
        if any (\t -> tkCode t == code || reservedReplacement (tkCancellation t) == Just code) ts || any ((== code) . chCode) holds then go else pure code
  go
  where
    alphabet = "23456789ABCDEFGHJKMNPQRSTVWXYZ" :: String
    pick w = alphabet !! (fromIntegral w `mod` length alphabet)

iso8601Now :: IO Text
iso8601Now = do
  now <- getCurrentTime
  pure (T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now))

-- ---------------------------------------------------------------------------
-- Persistence (MVar + atomic file write, mirroring Server.Store)
-- ---------------------------------------------------------------------------

modifyStore :: BookingStore -> ([Ticket] -> ([Ticket], Either e a)) -> IO (Either e a)
modifyStore store f = modifyData store $ \(BookingData policy ts emails holds invitations) ->
  let (ts', result) = f ts in (BookingData policy ts' emails holds invitations, result)

modifyData :: BookingStore -> (BookingData -> (BookingData, Either e a)) -> IO (Either e a)
modifyData store f =
  modifyMVar (bsVar store) $ \old -> do
    let (new, result) = f old
    case result of
      Right _ | new /= old -> do
        r <- saveTickets (bsFile store) new
        case r of
          Right () -> pure ()
          Left e -> fail ("Could not save booking and email state to " <> bsFile store <> ": " <> T.unpack e <> "; no change published.")
      _ -> pure ()
    pure (new, result)

saveTickets :: FilePath -> BookingData -> IO (Either Text ())
saveTickets path state = do
  let bytes = TE.encodeUtf8 (T.pack (encode (bookingDataToJSON state)))
      tmp = path <> ".tmp"
  r <- try (BS.writeFile tmp bytes >> renameFile tmp path) :: IO (Either IOException ())
  pure (either (Left . T.pack . show) Right r)

-- ---------------------------------------------------------------------------
-- JSON codec
-- ---------------------------------------------------------------------------

bookingDataToJSON :: BookingData -> JSON
bookingDataToJSON (BookingData policy ts emails holds invitations) = JObj $
  [("cancellationDiscountPercent", JNum (fromIntegral (discountPercent policy))) | policy /= defaultDiscount] <>
  [("tickets", JArr (map ticketToJSON ts)), ("reservationEmails", emailsToJSON emails), ("checkoutHolds", JArr (map holdToJSON holds))] <>
  [("invitations", invitationRegistryToJSON invitations) | not (null (registryInvitations invitations))]

bookingDataFromJSON :: JSON -> Either String BookingData
bookingDataFromJSON v = do
  policy <- maybe (Right defaultDiscount) parseDiscount (v .:? "cancellationDiscountPercent")
  tickets <- ticketsFromJSON v
  emails <- case v .:? "reservationEmails" of
    Nothing -> Right emptyReservationEmails
    Just settings -> emailsFromJSON settings
  holds <- case v .:? "checkoutHolds" of
    Nothing -> Right []
    Just (JArr entries) -> mapM holdFromJSON entries
    Just _ -> Left "bookings: 'checkoutHolds' is not an array"
  invitations <- maybe (Right emptyInvitationRegistry) invitationRegistryFromJSON (v .:? "invitations")
  if S.size (S.fromList (map chCode holds)) /= length holds
    then Left "bookings: duplicate checkout attempt references; refusing ambiguous capacity"
    else pure ()
  let sessionIds = [ident | h <- holds, HoldCheckout ident _ <- [chState h]]
  if S.size (S.fromList sessionIds) /= length sessionIds
    then Left "bookings: a checkout session belongs to multiple holds; refusing ambiguous payment ownership"
    else pure ()
  mapM_ (validateHeldTicket tickets) holds
  let codes = mapMaybe (reservedReplacement . tkCancellation) tickets
  if length codes /= S.size (S.fromList codes) || any ((`elem` codes) . chCode) holds
    then Left "Replacement ticket references must be unique and separate from dated checkouts" else Right ()
  mapM_ (validateInvitationAttribution invitations) holds
  Right (BookingData policy tickets emails holds invitations)

validateInvitationAttribution :: InvitationRegistry -> CheckoutHold -> Either String ()
validateInvitationAttribution invitations hold = case chInvitation hold of
  Nothing -> Right ()
  Just attribution -> case registryLookupId invitations (iaInvitationId attribution) of
    Just invitation | attributionFor invitation == attribution -> Right ()
    _ -> Left "bookings: invitation attribution does not match its immutable registered terms"

validateHeldTicket :: [Ticket] -> CheckoutHold -> Either String ()
validateHeldTicket tickets h = case chState h of
  HoldConfirmed paymentRef -> case [t | t <- tickets, tkCode t == chCode h] of
    [t] | tkPaymentRef t == paymentRef, ticketMatchesTarget h t -> Right ()
    _ -> Left "bookings: a confirmed checkout is missing its matching paid ticket; refusing inconsistent ownership"
  _ | any ((== chCode h) . tkCode) tickets -> Left "bookings: an unpaid checkout also has a paid ticket; refusing inconsistent payment ownership"
  _ -> Right ()

readReservationEmails :: BookingStore -> IO ReservationEmails
readReservationEmails store = do BookingData _ _ emails _ _ <- readMVar (bsVar store); pure emails

modifyEmails :: BookingStore -> (ReservationEmails -> (ReservationEmails, a)) -> IO a
modifyEmails store f = do
  result <- modifyData store $ \(BookingData policy ts emails holds invitations) -> let (next, value) = f emails in (BookingData policy ts next holds invitations, Right value)
  either (const (fail "Unexpected reservation email store rejection")) pure result

configureReservationEmails :: BookingStore -> Bool -> [Mailbox] -> IO ()
configureReservationEmails store enabled recipients = modifyEmails store $ \s -> (s {emailsEnabled = enabled, emailsRecipients = recipients}, ())

-- An address on a venue record is scoped even if it also appears in the
-- staff list. Inactive hosts and ambiguous IDs have no venue recipients.
reservationRecipients :: ReservationEmails -> [Venue] -> Maybe Text -> [Mailbox]
reservationRecipients emails venues host
  | not (emailsEnabled emails) = []
  | otherwise = nub (staff <> scoped)
  where
    venueAddresses = map (T.toCaseFold . mailboxText) (concatMap vnRecipients venues)
    staff = [m | m <- emailsRecipients emails, T.toCaseFold (mailboxText m) `notElem` venueAddresses]
    scoped = case [v | v <- venues, vnActive v, Just (vnId v) == host] of
      [v] -> vnRecipients v
      _ -> []

bookingDelivery :: Text -> Ticket -> Redemption -> SlotSpec -> Mailbox -> Delivery
bookingDelivery now ticket red slot recipient =
  let d = reservationDelivery False (tkCode ticket <> ":" <> mailboxText recipient) now (tkCode ticket) (tkProduct ticket) (tkSeats ticket) slot recipient
      preferred = T.take 200 (T.unwords (T.words (redName red)))
   in d {deliveryBody = deliveryBody d <> "Preferred name: " <> (if T.null preferred then "Not supplied" else preferred) <> "\n"}

-- Explicit admin recovery for a booking made while notifications were off.
-- Existing jobs, including failures/uncertain sends, are never duplicated.
queueMissingReservationEmails :: BookingStore -> [SlotSpec] -> Text -> IO (Either Text Int)
queueMissingReservationEmails store slots code = do
  venues <- bsVenues store
  now <- iso8601Now
  modifyData store $ \old@(BookingData policy tickets emails holds invitations) ->
    let reject why = (old, Left why)
     in if not (emailsEnabled emails)
          then reject "Enable reservation notifications and save recipients first. No email was queued."
          else case [t | t <- tickets, tkCode t == code] of
            [t] | tkCancellation t /= Attending -> reject "This class was cancelled. No reservation notification was queued."
            [t] | Just red <- tkRedemption t -> case [s | s <- slots, slotIdOf s == redSlotId red] of
              s : _ ->
                let existing = map deliveryId (emailsDeliveries emails)
                    -- A date may since have moved. Require the original host and
                    -- current slot to agree before sharing a recovery email.
                    originalHost = case redVenueId red of
                      Just ident -> Just ident
                      Nothing -> case [slot | h <- holds, chCode h == code, Just slot <- [checkoutSlot h]] of
                        [slot] -> vnId <$> notificationHost venues (slotArea slot)
                        _ -> Nothing
                    host = originalHost >>= \ident -> if (vnId <$> notificationHost venues (slotArea s)) == Just ident then Just ident else Nothing
                    missing = [d | recipient <- reservationRecipients emails venues host, let d = bookingDelivery now t red s recipient, deliveryId d `notElem` existing]
                 in (BookingData policy tickets emails {emailsDeliveries = emailsDeliveries emails <> missing} holds invitations, Right (length missing))
              [] -> reject "The reserved class is no longer defined. Restore it before sending a notification."
            _ -> reject "No redeemed ticket matches that code. No email was queued."

queueTestEmail :: BookingStore -> SlotSpec -> Mailbox -> IO Text
queueTestEmail store slot recipient = do
  nonce <- newTicketCode store
  now <- iso8601Now
  let ident = "test-" <> nonce
      d = reservationDelivery True ident now "TEST-ONLY" "Example double ticket" "2" slot recipient
  modifyEmails store $ \s -> (s {emailsDeliveries = emailsDeliveries s <> [d]}, ident)

-- Claim before network IO and commit the external receipt afterwards. A crash
-- between these steps remains uncertain instead of automatically duplicating.
claimReservationEmail :: BookingStore -> IO (Maybe Delivery)
claimReservationEmail store = modifyEmails store $ \s -> case filter ((== Queued) . deliveryState) (emailsDeliveries s) of
  [] -> (s, Nothing)
  d : _ -> (s {emailsDeliveries = map (\x -> if deliveryId x == deliveryId d then x {deliveryState = Sending} else x) (emailsDeliveries s)}, Just d)

finishReservationEmail :: BookingStore -> Text -> EmailState -> IO ()
finishReservationEmail store ident result = modifyEmails store $ \s ->
  (s {emailsDeliveries = map (\d -> if deliveryId d == ident && deliveryState d == Sending then d {deliveryState = result} else d) (emailsDeliveries s)}, ())

retryReservationEmail :: BookingStore -> Text -> IO Bool
retryReservationEmail store ident = modifyEmails store $ \s ->
  let eligible d = deliveryId d == ident && case deliveryState d of Failed _ -> True; Uncertain _ -> True; _ -> False
   in (s {emailsDeliveries = map (\d -> if eligible d then d {deliveryState = Queued} else d) (emailsDeliveries s)}, any eligible (emailsDeliveries s))

ticketsFromJSON :: JSON -> Either String [Ticket]
ticketsFromJSON v = do
  arr <- case v .: "tickets" of
    Right (JArr xs) -> Right xs
    Right _ -> Left "bookings: 'tickets' is not an array"
    Left e -> Left e
  mapM ticketFromJSON arr

ticketToJSON :: Ticket -> JSON
ticketToJSON t =
  JObj $
    [ ("code", JStr (T.unpack (tkCode t)))
    , ("product", JStr (T.unpack (tkProduct t)))
    , ("paymentRef", JStr (T.unpack (tkPaymentRef t)))
    , ("createdAt", JStr (T.unpack (tkCreatedAt t)))
    , ("seats", JStr (T.unpack (tkSeats t)))
    , ("notesSent", JArr [JStr (T.unpack n) | n <- tkNotesSent t])
    ]
      <> [("cancellation", cancellationJSON c) | let c = tkCancellation t, c /= Attending]
      <> case tkRedemption t of
        Nothing -> []
        Just r ->
          [ ( "redemption"
            , JObj
                [ ("slotId", JStr (T.unpack (redSlotId r)))
                , ("name", JStr (T.unpack (redName r)))
                , ("createdAt", JStr (T.unpack (redCreatedAt r)))
                , ("venueId", maybe JNull (JStr . T.unpack) (redVenueId r))
                , ("eventId", maybe JNull (JStr . T.unpack) (redEventId r))
                ]
            )
          ]

cancellationJSON :: Cancellation -> JSON
cancellationJSON c = case c of
  Attending -> JStr "attending"
  AwaitingRefund -> JStr "awaiting-refund"
  PreparingLink r -> offer r []
  CompensationLink r url -> offer r [("url", JStr (T.unpack url))]
  where offer (Replacement code (Price (Cents amount) cur) epoch reduction) fields = JObj
          ([("code", JStr (T.unpack code)), ("amount", JNum (fromIntegral amount)), ("currency", JStr (T.unpack (currencyCode cur))), ("preparedAt", JStr (show epoch)),
            ("extraDiscount", maybe JNull (JNum . fromIntegral . discountPercent) reduction)] <> fields)

parseDiscount :: JSON -> Either String Discount
parseDiscount (JNum n) | n >= 0 && n <= 99 && fromInteger (round n) == n = Right (Discount (round n))
parseDiscount _ = Left "The cancellation discount must be a whole percentage between 0 and 99"

parseCancellation :: JSON -> Either String Cancellation
parseCancellation (JStr "awaiting-refund") = Right AwaitingRefund
parseCancellation obj@JObj{} = do
  let field k = T.pack <$> (jstr =<< obj .: k)
  code <- field "code"
  cur <- field "currency" >>= maybe (Left "Unknown replacement currency") Right . currencyOfCode
  amount <- case obj .:? "amount" of
    Just (JNum n) | n >= 1 && n <= 99999999 && fromInteger (round n) == n -> Right (round n)
    _ -> Left "Invalid replacement price"
  epoch <- field "preparedAt" >>= \v -> case reads (T.unpack v) of
    [(n,"")] | n > 0 -> Right n
    _ -> Left "Invalid replacement creation time"
  reduction <- obj .: "extraDiscount" >>= \v -> if v == JNull then Right Nothing else Just <$> parseDiscount v
  let r = Replacement code (Price (Cents amount) cur) epoch reduction
  if not (isTicketCode code) then Left "Invalid replacement ticket reference" else case obj .:? "url" of
    Nothing -> Right (PreparingLink r)
    Just (JStr url) | validPaymentLink (T.pack url) -> Right (CompensationLink r (T.pack url))
    _ -> Left "Invalid Stripe compensation link"
parseCancellation _ = Left "Unknown cancellation state"

ticketFromJSON :: JSON -> Either String Ticket
ticketFromJSON v = do
  code <- txt v "code"
  product' <- txt v "product"
  -- Files from before the PII-free redesign keyed tickets by Checkout
  -- session and kept the buyer's email: the email is not read (and so is
  -- gone at the next write); the session id still serves as the key.
  ref <- either (const (txt v "sessionId")) Right (txt v "paymentRef")
  created <- txt v "createdAt"
  let seats = case v .:? "seats" of
        Just (JStr s) | not (null s) -> T.pack s
        _ -> "1"
      notes = case v .:? "notesSent" of
        Just (JArr xs) -> [T.pack s | JStr s <- xs]
        _ -> []
  red <- case v .:? "redemption" of
    Nothing -> Right Nothing
    Just JNull -> Right Nothing
    Just rv -> do
      slotId <- txt rv "slotId"
      name <- txt rv "name"
      rc <- txt rv "createdAt"
      let ev = case rv .:? "eventId" of
            Just (JStr s) -> Just (T.pack s)
            _ -> Nothing
      venueId <- case rv .:? "venueId" of
        Nothing -> Right Nothing
        Just JNull -> Right Nothing
        Just ident -> Just . T.pack <$> jstr ident
      pure (Just (Redemption slotId name rc venueId ev))
  cancellation <- maybe (Right Attending) parseCancellation (v .:? "cancellation")
  if cancellation /= Attending && red == Nothing then Left "A cancelled ticket must retain its original reservation" else Right ()
  pure
    Ticket
      { tkCode = code
      , tkProduct = product'
      , tkPaymentRef = ref
      , tkCreatedAt = created
      , tkSeats = seats
      , tkRedemption = red
      , tkNotesSent = notes
      , tkCancellation = cancellation
      }
  where
    txt o k = T.pack <$> (jstr =<< o .: k)

-- Holds are optional in the legacy file format. Once present, their entire
-- capacity/price/state contract is checked at load; a corrupt hold must never
-- disappear and make places look free. Unrecognised state variants stop load.
holdToJSON :: CheckoutHold -> JSON
holdToJSON h =
  let Price (Cents amount) currency = chPrice h
      state = case chState h of
        HoldCreating -> JObj [("kind", JStr "creating")]
        HoldCheckout sessionId redirectUrl -> JObj [("kind", JStr "checkout"), ("sessionId", string sessionId), ("url", string redirectUrl)]
        HoldConfirmed paymentRef -> JObj [("kind", JStr "confirmed"), ("paymentRef", string paymentRef)]
        HoldReleased -> JObj [("kind", JStr "released")]
      targetFields = case chTarget h of
        TransferableTicket -> [("target", string "transferable")]
        TestCertificate -> [("target", string "certificate")]
        DatedClass slot -> [("slot", slotToJSON slot)]
   in JObj $
        [("code", string (chCode h))] <> targetFields <>
        [ ("priceId", string (chPriceId h)), ("product", string (chProduct h))
        , ("seats", string (chSeats h)), ("amount", JNum (fromIntegral amount))
        , ("currency", string (currencyCode currency)), ("createdAt", string (chCreatedAt h))
        , ("expiresAt", JStr (show (chExpiresAt h))), ("state", state)
        ] <> [("invitation", attributionToJSON attribution) | Just attribution <- [chInvitation h]] <>
        [("requestVersion", JNum 2) | chRequestVersion h == CheckoutRequestV2]
  where string = JStr . T.unpack

slotToJSON :: SlotSpec -> JSON
slotToJSON slot = JObj
  [ ("date", string (slotDate slot)), ("start", string (slotStart slot))
  , ("end", string (slotEnd slot)), ("area", string (slotArea slot))
  , ("capacity", JNum (fromIntegral (slotCap slot)))
  , ("description", string (slotDescription slot)) ]
  where string = JStr . T.unpack

holdFromJSON :: JSON -> Either String CheckoutHold
holdFromJSON v = do
  code <- txt v "code"
  version <- case v .:? "requestVersion" of
    Nothing -> Right CheckoutRequestV1
    Just (JNum 1) -> Right CheckoutRequestV1
    Just (JNum 2) -> Right CheckoutRequestV2
    _ -> Left "checkout request version is unsupported; refusing to change an idempotent payment request"
  target <- case v .:? "target" of
    Nothing -> do
      sv <- v .: "slot"
      DatedClass <$> (SlotSpec <$> txt sv "date" <*> txt sv "start" <*> txt sv "end" <*> txt sv "area" <*> int sv "capacity" <*> pure 0 <*> txt sv "description")
    Just (JStr "transferable") | v .:? "slot" == Nothing -> Right TransferableTicket
    Just (JStr "certificate") | v .:? "slot" == Nothing -> Right TestCertificate
    _ -> Left "checkout hold target is unsupported or ambiguous"
  priceId <- txt v "priceId"
  product' <- txt v "product"
  seats <- txt v "seats"
  amount <- int v "amount"
  currencyText <- txt v "currency"
  currency <- maybe (Left "checkout hold has an unsupported currency") Right (currencyOfCode currencyText)
  let price' = Price (Cents amount) currency
  attribution <- mapM attributionFromJSON (v .:? "invitation")
  checkedHoldFields version code target priceId product' seats price' attribution
  created <- txt v "createdAt"
  expiryText <- txt v "expiresAt"
  expiry <- case reads (T.unpack expiryText) of
    [(n, "")] | n > (0 :: Integer) -> Right n
    _ -> Left "checkout hold expiry is not a positive timestamp"
  stateValue <- v .: "state"
  kind <- txt stateValue "kind"
  state <- case kind of
    "creating" -> Right HoldCreating
    "checkout" -> do
      sessionId <- txt stateValue "sessionId"
      url <- txt stateValue "url"
      if validReference "cs_" sessionId && "https://" `T.isPrefixOf` url && T.length url <= 4096 && not (T.any isControl url)
        then Right (HoldCheckout sessionId url)
        else Left "checkout hold has an invalid Stripe session reference"
    "confirmed" -> do
      paymentRef <- txt stateValue "paymentRef"
      if validReference "pi_" paymentRef then Right (HoldConfirmed paymentRef) else Left "checkout hold has an invalid payment reference"
    "released" -> Right HoldReleased
    _ -> Left "checkout hold has an unsupported state; refusing to assume free capacity"
  pure (CheckoutHold code target priceId product' seats price' created expiry state attribution version)
  where
    txt o k = T.pack <$> (jstr =<< o .: k)
    int o k = do
      value <- o .: k
      case value of
        JNum n | n >= 0 && n <= 9007199254740991
               , let whole = floor n :: Integer
               , n == fromInteger whole, whole <= toInteger (maxBound :: Int) -> Right (fromInteger whole)
        _ -> Left ("checkout hold field " <> k <> " must be a nonnegative integer")
