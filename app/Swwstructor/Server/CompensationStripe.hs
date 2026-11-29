{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Swwstructor.Server.CompensationStripe
  ( CompensationStripe(..), RefundEvidence(..), liveCompensationStripe, refundEvidence, paymentLinkFields ) where

import Control.Exception (try)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Client
import Network.HTTP.Types.Status (statusCode)
import Swwstructor.Checkout (encodeForm)
import Swwstructor.Money
import Swwstructor.Server.Booking (Ticket(..), Replacement(..), OriginalFare(..), offerExplanation, validPaymentLink)
import Swwstructor.Server.SecretStore (SecretValue, secretText)
import StickyWM (JSON(..), decode, (.:?))

data RefundEvidence = NotFullyRefunded | FullyRefunded !OriginalFare deriving (Eq, Show)
data CompensationStripe = CompensationStripe
  { checkRefund :: Ticket -> Bool -> IO (Either Text RefundEvidence)
  , replacementLink :: Ticket -> Replacement -> IO (Either Text Text)
  }

str :: JSON -> String -> Maybe Text
str obj key = case obj .:? key of Just (JStr s) -> Just (T.pack s); _ -> Nothing

amount :: JSON -> String -> Maybe Int
amount obj key = case obj .:? key of
  Just (JNum n) | n >= 0 && n <= 99999999 && fromInteger (round n) == n -> Just (round n)
  _ -> Nothing

identifier :: Text -> Text -> Bool
identifier prefix s = prefix `T.isPrefixOf` s && T.length s > T.length prefix && T.length s <= 255
  && T.all (`elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_" :: String)) s

entries :: JSON -> Maybe [JSON]
entries obj = case obj .:? "data" of Just (JArr xs) -> Just xs; _ -> Nothing

refundEvidence :: Bool -> Text -> JSON -> JSON -> Either Text RefundEvidence
refundEvidence ordinary piRef session refunds = do
  let require = maybe (Left "Stripe returned incomplete payment or refund details. No compensation link was issued.") Right
  paid <- require (amount session "amount_total")
  cur <- require (str session "currency" >>= currencyOfCode)
  if paid <= 0 || str session "payment_intent" /= Just piRef || str session "payment_status" /= Just "paid"
    then Left "The paid Checkout Session could not be matched to this booking." else Right ()
  rows <- require (entries refunds)
  if refunds .:? "has_more" /= Just (JBool False) then Left "The refund history is incomplete. Review this payment in Stripe." else Right ()
  let succeeded = filter (\r -> str r "status" == Just "succeeded") rows
  refunded <- traverse (\r -> if str r "payment_intent" == Just piRef && str r "currency" == Just (currencyCode cur)
                    then require (amount r "amount") else Left "A refund does not match the payment and currency.") succeeded
  if sum refunded /= paid then Right NotFullyRefunded else do
    discount <- require (session .:? "total_details" >>= (\d -> amount d "amount_discount"))
    let fare = if ordinary && discount == 0 then FullFare else DiscountFare
    Right (FullyRefunded (fare (Price (Cents paid) cur)))

paymentLinkFields :: Text -> Ticket -> Replacement -> [(Text, Text)]
paymentLinkFields base t r =
  let Price (Cents n) cur = replacementPrice r
      code = replacementCode r
      choose = base <> "/classes#booking=" <> code
   in [ ("line_items[0][quantity]", "1")
      , ("line_items[0][price_data][currency]", currencyCode cur)
      , ("line_items[0][price_data][unit_amount]", T.pack (show n))
      , ("line_items[0][price_data][product_data][name]", tkProduct t <> " — flexiticket")
      , ("line_items[0][price_data][product_data][metadata][sww_visibility]", "private")
      , ("restrictions[completed_sessions][limit]", "1")
      , ("payment_method_types[0]", "card")
      , ("custom_text[submit][message]", "We cancelled your class. " <> offerExplanation r <> " Use this link once, then choose a new class date after payment.")
      , ("after_completion[type]", "redirect"), ("after_completion[redirect][url]", base <> "/success?code=" <> code)
      , ("metadata[sww_replacement]", code)
      , ("payment_intent_data[metadata][sww_code]", code), ("payment_intent_data[metadata][sww_flow]", "compensation")
      , ("payment_intent_data[metadata][sww_seats]", tkSeats t), ("payment_intent_data[metadata][sww_product]", tkProduct t)
      , ("payment_intent_data[description]", "Cancellation flexiticket. " <> offerExplanation r <> " Choose your new date: " <> choose)
      ]

liveCompensationStripe :: Manager -> IO (Maybe SecretValue) -> Text -> CompensationStripe
liveCompensationStripe mgr loadKey base = CompensationStripe inspect create
  where
    inspect t ordinary = runExceptT $ do
      let ref = tkPaymentRef t
      session <- if identifier "cs_" ref then do
          s <- get ("checkout/sessions/" <> ref)
          if str s "id" == Just ref then pure s else throwError "Stripe returned a different checkout."
        else if identifier "pi_" ref then do
          result <- get ("checkout/sessions?limit=2&payment_intent=" <> ref)
          case entries result of
            Just [s] | str s "payment_intent" == Just ref -> pure s
            _ -> throwError "Stripe could not match a unique Checkout Session to this ticket."
        else throwError "This ticket has no recognised Stripe payment reference."
      piRef <- case str session "payment_intent" of
        Just p | identifier "pi_" p -> pure p
        _ -> throwError "This checkout has no completed Stripe payment."
      refunds <- get ("refunds?limit=100&payment_intent=" <> piRef)
      ExceptT (pure (refundEvidence ordinary piRef session refunds))
    create t r = do
      now <- floor <$> getPOSIXTime
      runExceptT $ if now >= preparedAt r + 23 * 3600 then recover r Nothing (10 :: Int) else do
        link <- ExceptT (requestJSON "POST" "payment_links" (Just ("school-cancellation-" <> replacementCode r)) (paymentLinkFields base t r))
        checkedLink r link
    checkedLink r link = case (str link "url", link .:? "restrictions" >>= (.:? "completed_sessions") >>= (\s -> amount s "limit"),
                                link .:? "metadata" >>= (\m -> str m "sww_replacement")) of
      (Just url, Just 1, Just c) | validPaymentLink url && c == replacementCode r -> pure url
      _ -> throwError "Stripe did not confirm a single-use payment link for this replacement. Check the link in Stripe before sharing it."
    -- Beyond Stripe's idempotency window, recover the existing link only.
    recover r cursor remaining = do
      page <- get ("payment_links?limit=100" <> maybe "" ("&starting_after=" <>) cursor)
      case entries page of
        Just xs -> case [x | x <- xs, (x .:? "metadata" >>= (\m -> str m "sww_replacement")) == Just (replacementCode r)] of
          [x] -> checkedLink r x
          [] | remaining > 1, page .:? "has_more" == Just (JBool True), x:_ <- reverse xs,
               Just ident <- str x "id", identifier "plink_" ident -> recover r (Just ident) (remaining-1)
          _ -> throwError "The original payment-link request needs review in Stripe. No second link was created."
        _ -> throwError "Stripe returned an incomplete payment-link list."
    get path = ExceptT (requestJSON "GET" path Nothing [])
    requestJSON verb path key fields = do
      sk <- loadKey
      case sk of
        Nothing -> pure (Left "Connect Stripe in Shop & Stripe, then retry.")
        Just secret -> do
          req <- parseRequest ("https://api.stripe.com/v1/" <> T.unpack path)
          let request = req {method = verb, requestBody = RequestBodyBS (TE.encodeUtf8 (encodeForm fields))
                , requestHeaders = [("Authorization", TE.encodeUtf8 ("Bearer " <> secretText secret)), ("Content-Type","application/x-www-form-urlencoded")]
                    <> [("Idempotency-Key", TE.encodeUtf8 k) | Just k <- [key]]
                , responseTimeout = responseTimeoutMicro 20000000}
          res <- try $ withResponse request mgr $ \response -> do
            bytes <- brReadSome (responseBody response) 1048577
            let status = statusCode (responseStatus response)
            pure $ if status < 200 || status >= 300 then Left ("Stripe returned HTTP " <> T.pack (show status) <> ". Check the payment in Stripe, then retry this ticket.")
              else if BL.length bytes > 1048576 then Left "Stripe returned more data than expected. No new link can be confirmed."
              else case TE.decodeUtf8' (BL.toStrict bytes) of
                Right txt | Right obj <- decode (T.unpack txt) -> Right obj
                _ -> Left "Stripe returned an unreadable response. Retry this ticket to reconcile it."
          pure $ case res of
            Left (_ :: HttpException) -> Left "Stripe could not confirm the request. Retry this ticket to recover its original result."
            Right result -> result
