{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Buy a normal transferable ticket and redeem it as one durable operation.
-- Stripe effects are replaceable; the booking store owns the seat decisions.
module Swwstructor.Server.DirectBooking
  ( DirectBooking (..), CheckoutProgress (..), resumeCheckout, applySession
  , confirmPayment, startCheckoutReconciler, creationNeedsReview
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forever, forM_, void)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Swwstructor.Checkout (CheckoutRequest (..), CheckoutItem (..), CheckoutError (..), Url (..), LineItem (liProductId), lineItem)
import Swwstructor.Content (SlotSpec (..))
import Swwstructor.Money (Quantity (Quantity), Price (..), Cents (..))
import Swwstructor.Server.Invitation
  ( InvitationTier (..), tierName, iaInvitationId, iaTier, iaReferralFee, invitationIdText )
import Swwstructor.Server.Booking
  ( BookingStore, CheckoutHold, HoldState (..), CheckoutRequestVersion (..), CheckoutPurpose (..), Ticket, HoldError
  , checkoutPurpose, chCode, checkoutSlot, chInvitation, chPriceId, chProduct, chSeats, chPrice, chExpiresAt, chState, chRequestVersion
  , attachCheckoutSession, confirmCheckoutHold, releaseCheckoutHold
  , listPendingCheckoutHolds, holdErrorMessage
  )
import Swwstructor.Server.DirectStripe
  ( DirectStripe (..), DirectRequest (..), DirectSession (..), SessionState (..), DirectPayment (..))

data DirectBooking = DirectBooking
  { dbStore :: !BookingStore
  , dbStripe :: !DirectStripe
  , dbBaseUrl :: !Text
  , dbName :: !Text
  }

data CheckoutProgress
  = ReadyToPay !Url
  | BookingPaid !Ticket
  | CheckoutEnded
  | CheckoutPending !Text
  deriving (Eq, Show)

-- The persisted request version keeps the exact form of uncertain attempts.
-- Stripe requires identical parameters when a creation is retried.
requestFor :: DirectBooking -> CheckoutHold -> DirectRequest
requestFor ctx hold = case checkoutPurpose hold of
  BookClass slot -> legacyRequestFor ctx hold slot
  ViaInvitation _ -> invitationRequestFor ctx hold
  BuyGift -> giftRequestFor ctx hold
  TestGift -> giftRequestFor ctx hold

-- | A gift is the catalogue product itself, so Stripe shows its own name and
-- photo; the owner's test is the private £1 test product, through the very
-- same request. Payment returns the buyer to the voucher page; Stripe's receipt
-- carries the same link, so the voucher can be filled in later.
giftRequestFor :: DirectBooking -> CheckoutHold -> DirectRequest
giftRequestFor ctx hold =
  let code = chCode hold
      voucher = dbBaseUrl ctx <> "/gift/" <> code
      request = CheckoutRequest
        (ItemPrice (chPriceId hold) (Quantity 1) :| [])
        (Url voucher)
        (Url (dbBaseUrl ctx <> "/checkout/" <> code))
        [("sww_code", code), ("sww_flow", "gift"), ("sww_product", chProduct hold), ("sww_seats", chSeats hold), ("sww_price_id", chPriceId hold)]
        (Just ("Fill in your gift voucher: " <> voucher))
  in DirectRequest request code (chExpiresAt hold) "After payment, fill in and print your gift voucher."

-- Preserve the previous form for version-one dated holds, including Creating
-- holds which may already have reached Stripe before a restart.
legacyRequestFor :: DirectBooking -> CheckoutHold -> SlotSpec -> DirectRequest
legacyRequestFor ctx hold slot =
  let code = chCode hold
      legacy = chRequestVersion hold == CheckoutRequestV1
      label = slotDate slot <> (if legacy then " " else " at ") <> slotStart slot <> "–" <> slotEnd slot <> (if legacy then " · " else ", ") <> slotArea slot
      summary = "Your class: " <> label <> ". Your place is reserved when payment succeeds."
      receipt = dbName ctx <> " class " <> label <> ". Your booking: " <> dbBaseUrl ctx <> "/booking/" <> code
      ticketLabel = slotDate slot <> (if legacy then " · " else " at ") <> slotStart slot <> "–" <> slotEnd slot <> (if legacy then " · " else ", ") <>
        (if chSeats hold == "1" then "1 person" else chSeats hold <> " people") <> (if legacy then " · " else ", ") <> chProduct hold
      request = CheckoutRequest
        -- A dated line uses the server-checked price snapshot, so Stripe can
        -- name the chosen class without the gift product's redeem-later copy.
        -- The two-person price is already the total: quantity remains one.
        (ItemAdHoc (lineItem ticketLabel (chPrice hold)) :| [])
        (Url (dbBaseUrl ctx <> "/booking/" <> code))
        (Url (dbBaseUrl ctx <> "/checkout/" <> code))
        [("sww_code", code), ("sww_flow", "dated"), ("sww_product", chProduct hold), ("sww_seats", chSeats hold), ("sww_price_id", chPriceId hold)]
        (Just receipt)
  in DirectRequest request code (chExpiresAt hold) summary

-- Use the real fixed Stripe Price, so product reporting includes these sales.
invitationRequestFor :: DirectBooking -> CheckoutHold -> DirectRequest
invitationRequestFor ctx hold =
  let code = chCode hold
      legacy = chRequestVersion hold == CheckoutRequestV1
      target = maybe "A transferable ticket for one person. Choose a class date after payment."
        (\slot -> "Your class: " <> slotDate slot <> (if legacy then " " else " at ") <> slotStart slot <> "–" <> slotEnd slot <> (if legacy then " · " else ", ") <> slotArea slot <> ". Your place is reserved when payment succeeds.")
        (checkoutSlot hold)
      attribution = case chInvitation hold of
        Nothing -> [] -- unreachable: requestFor sends unattributed holds elsewhere
        Just invite ->
          let Price (Cents fee) _ = iaReferralFee invite
          in [("sww_invitation_id", invitationIdText (iaInvitationId invite))
             ,("sww_tier", tierName (iaTier invite))
             ,("sww_fee_minor", T.pack (show fee))]
      scope = maybe [("sww_scope", "general")]
        (\slot -> [("sww_scope", "event"), ("sww_class_date", slotDate slot), ("sww_class_start", slotStart slot)])
        (checkoutSlot hold)
      (item, billingKey) = case iaTier <$> chInvitation hold of
        Just (Custom _) -> (ItemAdHoc ((lineItem (chProduct hold) (chPrice hold)) {liProductId = Just (chPriceId hold)}), "sww_product_id")
        _ -> (ItemPrice (chPriceId hold) (Quantity 1), "sww_price_id")
      request = CheckoutRequest
        (item :| [])
        (Url (dbBaseUrl ctx <> "/booking/" <> code))
        (Url (dbBaseUrl ctx <> "/checkout/" <> code))
        ([("sww_code", code), ("sww_flow", "invitation"), ("sww_product", chProduct hold), ("sww_seats", "1"), (billingKey, chPriceId hold)] <> attribution <> scope)
        (Just (dbName ctx <> ". " <> target <> " Your ticket: " <> dbBaseUrl ctx <> "/booking/" <> code))
  in DirectRequest request code (chExpiresAt hold) target

-- | The operator view must use the same cut-off as the reconciler. Crossing
-- this threshold never releases a hold or proves a payment failed.
creationNeedsReview :: Integer -> CheckoutHold -> Bool
creationNeedsReview now hold =
  chState hold == HoldCreating && now > chExpiresAt hold + 22 * 3600

-- | Resume exactly the saved attempt. A failed/uncertain create retains its
-- hold and reuses the same Stripe idempotency key and immutable request.
-- Never reuse an idempotency key after Stripe's 24-hour retention window.
resumeCheckout :: DirectBooking -> CheckoutHold -> IO (Either Text CheckoutProgress)
resumeCheckout ctx hold = case chState hold of
  HoldConfirmed payment -> fmap (fmap (BookingPaid . fst) . mapHoldError) $
    confirmCheckoutHold (dbStore ctx) (chCode hold) payment (chPrice hold)
  HoldReleased -> pure (Right CheckoutEnded)
  HoldCheckout sid _ -> do
    result <- directRetrieve (dbStripe ctx) sid
    either (pure . Left . checkoutErrorMessage) (applySession ctx hold) result
  HoldCreating -> do
    now <- floor <$> getPOSIXTime
    if creationNeedsReview now hold
      then pure (Left "Checkout creation still needs reconciliation by the school. Its places remain protected; no new payment was created.")
      else do
        result <- directCreate (dbStripe ctx) (requestFor ctx hold)
        case result of
          Right session -> applySession ctx hold session
          -- A 400 returned for this exact idempotent create is definitive:
          -- Stripe has rejected the request rather than created a session.
          -- 409, 429 and 5xx outcomes remain uncertain and retain capacity.
          Left err@(CheckoutHttpStatus code _) | code == 400 -> do
            released <- releaseCheckoutHold (dbStore ctx) (chCode hold)
            pure $ case released of
              Right _ -> Left (checkoutErrorMessage err <> " No place is reserved; return to the class list to try again.")
              Left e -> Left (holdErrorMessage e)
          Left err -> pure (Left (checkoutErrorMessage err))

-- | Reconcile only the session attached to this attempt. Success can race
-- attachment: confirmCheckoutHold handles both Creating and Open atomically.
applySession :: DirectBooking -> CheckoutHold -> DirectSession -> IO (Either Text CheckoutProgress)
applySession ctx hold session
  | dsCode session /= chCode hold || dsExpiresAt session /= chExpiresAt hold =
      pure (Left "Stripe's checkout reference or expiry differs from the saved booking; its places remain held for reconciliation.")
  | HoldCheckout sid _ <- chState hold, sid /= dsId session =
      pure (Left "Stripe returned a different checkout session; no booking was changed.")
  | otherwise = case dsState session of
      SessionPaid payment amount -> fmap (fmap (BookingPaid . fst) . mapHoldError) $
        confirmCheckoutHold (dbStore ctx) (chCode hold) payment amount
      SessionExpired -> fmap (fmap (const CheckoutEnded) . mapHoldError) $
        releaseCheckoutHold (dbStore ctx) (chCode hold)
      SessionUnpaidComplete -> pure (Right (CheckoutPending "Payment is still being confirmed. Your places remain held; this page will update shortly."))
      SessionOpen url@(Url location) -> do
        saved <- attachCheckoutSession (dbStore ctx) (chCode hold) (dsId session) location
        case saved of
          Left e -> pure (Left (holdErrorMessage e))
          Right fresh -> case chState fresh of
            HoldConfirmed _ -> resumeCheckout ctx fresh
            HoldReleased -> pure (Right CheckoutEnded)
            _ -> do
              now <- floor <$> getPOSIXTime
              if now < dsExpiresAt session
                then pure (Right (ReadyToPay url))
                else do
                  -- Even after the local deadline, Stripe must establish that
                  -- the session is terminal before capacity is released.
                  ended <- directExpire (dbStripe ctx) (dsId session)
                  case ended of
                    Right expired | dsState expired == SessionExpired -> applySession ctx fresh expired
                    Right changed -> case dsState changed of
                      SessionPaid _ _ -> applySession ctx fresh changed
                      _ -> pure (Left "Checkout expiry has not been confirmed. Its places remain held until Stripe confirms the outcome.")
                    Left err -> pure (Left (checkoutErrorMessage err))

confirmPayment :: DirectBooking -> DirectPayment -> IO (Either Text (Ticket, Bool))
confirmPayment ctx payment = mapHoldError <$> confirmCheckoutHold (dbStore ctx) (dpCode payment) (dpId payment) (dpPrice payment)

mapHoldError :: Either HoldError a -> Either Text a
mapHoldError = either (Left . holdErrorMessage) Right

checkoutErrorMessage :: CheckoutError -> Text
checkoutErrorMessage err = case err of
  CheckoutTransport reason -> reason
  CheckoutHttpStatus code context -> "Stripe checkout returned HTTP " <> T.pack (show code) <> ". " <> context
  CheckoutBadResponse context -> context

-- | One bounded network operation at a time; pending state survives restart.
-- The worker neither sends messages nor requires the customer's return page.
startCheckoutReconciler :: DirectBooking -> IO ()
startCheckoutReconciler ctx = void . forkIO . forever $ do
  pending <- listPendingCheckoutHolds (dbStore ctx)
  forM_ pending $ \hold -> do
    result <- try (resumeCheckout ctx hold) :: IO (Either IOException (Either Text CheckoutProgress))
    case result of
      Left _ -> putStrLn "[dated checkout] durable reconciliation failed; places remain held, retrying next cycle. Native filesystem details withheld."
      Right (Left _) -> putStrLn "[dated checkout] payment state is unresolved; places remain held, retrying next cycle."
      Right (Right _) -> pure ()
  threadDelay (60 * 1000000)
