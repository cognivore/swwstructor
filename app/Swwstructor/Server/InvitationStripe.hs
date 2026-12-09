{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Private prices are resolved by configured identifier, never by public
-- catalogue membership or anything supplied by the visitor.
module Swwstructor.Server.InvitationStripe
  ( InvitationPrice (..), fetchInvitationPrice, validateInvitationPrice
  , TestGiftPrice (..), fetchTestGiftPrice, validateTestGiftPrice ) where

import Control.Exception (try)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( Manager, HttpException, parseRequest, withResponse, brReadSome
  , requestHeaders, responseBody, responseStatus, responseHeaders
  , responseTimeout, responseTimeoutMicro )
import Network.HTTP.Types.Status (statusCode)
import Swwstructor.Money (Cents (..), Currency (GBP), Price (..))
import Swwstructor.Server.Invitation (InvitationTier (..))
import Swwstructor.Server.SecretStore (SecretValue, secretText)
import StickyWM (JSON (..), decode, (.:?))

data InvitationPrice = InvitationPrice
  { ipId :: !Text
  , ipProduct :: !Text
  } deriving (Eq, Show)

fetchInvitationPrice :: Manager -> IO (Maybe SecretValue) -> InvitationTier -> Maybe Text -> IO (Either Text InvitationPrice)
fetchInvitationPrice manager loadKey tier configured = case configured of
  Nothing -> pure (Left "Invitation prices have not been configured.")
  Just ident -> fetchPrivatePrice manager loadKey "invitation" ident (validateInvitationPrice tier ident)

-- | The owner's £1 test of the gift checkout: one configured private price.
data TestGiftPrice = TestGiftPrice
  { tgId :: !Text
  , tgProduct :: !Text
  , tgPrice :: !Price
  } deriving (Eq, Show)

fetchTestGiftPrice :: Manager -> IO (Maybe SecretValue) -> Text -> IO (Either Text TestGiftPrice)
fetchTestGiftPrice manager loadKey ident = fetchPrivatePrice manager loadKey "gift test" ident (validateTestGiftPrice ident)

-- | Read one private price by its configured identifier, with its product,
-- and check it with the caller's validator. Response bodies are bounded and
-- never logged.
fetchPrivatePrice :: Manager -> IO (Maybe SecretValue) -> Text -> Text -> (JSON -> Either Text a) -> IO (Either Text a)
fetchPrivatePrice manager loadKey purpose ident validate
  | not (validPriceId ident) = pure (Left ("The configured " <> purpose <> " price identifier is invalid."))
  | otherwise = do
    key <- loadKey
    case key of
      Nothing -> pure (Left "Stripe is not configured.")
      Just sk -> do
        base <- parseRequest ("https://api.stripe.com/v1/prices/" <> T.unpack ident <> "?expand%5B%5D=product")
        let req = base
              { requestHeaders = [("Authorization", TE.encodeUtf8 ("Bearer " <> secretText sk))]
              , responseTimeout = responseTimeoutMicro (20 * 1000000)
              }
        result <- try $ withResponse req manager $ \response -> do
          bytes <- brReadSome (responseBody response) 65537
          let code = statusCode (responseStatus response)
              requestId = maybe "unavailable" (T.take 100 . T.filter (\c -> c >= ' ' && c <= '~') . TE.decodeUtf8With (\_ _ -> Just '?')) (lookup "Request-Id" (responseHeaders response))
              context = "Stripe GET " <> purpose <> " price; request " <> requestId
          pure $ if BL.length bytes > 65536
            then Left (context <> ": response exceeds the 64 KiB limit.")
            else if code < 200 || code >= 300
              then Left (context <> ": HTTP " <> T.pack (show code) <> "; response body withheld.")
              else case TE.decodeUtf8' (BL.toStrict bytes) of
                Left _ -> Left (context <> ": response is not UTF-8.")
                Right body -> case decode (T.unpack body) of
                  Left _ -> Left (context <> ": response is invalid.")
                  Right obj -> validate obj
        pure $ case result of
          Left (_ :: HttpException) -> Left ("Stripe " <> purpose <> " price could not be checked; request and native details withheld.")
          Right value -> value

-- | Exactly £1, private, for no places. A price that drifted from that is
-- refused rather than charged.
validateTestGiftPrice :: Text -> JSON -> Either Text TestGiftPrice
validateTestGiftPrice ident obj = case obj .:? "product" of
  Just productObj
    | str obj "id" == Just ident
    , obj .:? "active" == Just (JBool True)
    , str obj "type" == Just "one_time"
    , str obj "billing_scheme" == Just "per_unit"
    , str obj "currency" == Just "gbp"
    , obj .:? "unit_amount" == Just (JNum 100)
    , productObj .:? "active" == Just (JBool True)
    , meta productObj "sww_visibility" == Just "private"
    , meta productObj "sww_purpose" == Just "gift-test"
    , meta productObj "sww_seats" == Just "0"
    , Just name <- str productObj "name"
    , not (T.null (T.strip name)) -> Right (TestGiftPrice ident name (Price (Cents 100) GBP))
  _ -> Left "The gift test price is not a private £1 test price. No checkout was started."
  where
    str value field = case value .:? field of Just (JStr txt) -> Just (T.pack txt); _ -> Nothing
    meta value field = value .:? "metadata" >>= (\md -> str md field)

validPriceId :: Text -> Bool
validPriceId = validStripeId "price_"

validStripeId :: Text -> Text -> Bool
validStripeId prefix ident = prefix `T.isPrefixOf` ident && T.length ident > T.length prefix && T.length ident <= 255 &&
  T.all (\c -> c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9' || c == '_') ident

-- This is deliberately stricter than the public catalogue. Metadata is not
-- authority on its own: the exact configured id, amount and currency agree.
validateInvitationPrice :: InvitationTier -> Text -> JSON -> Either Text InvitationPrice
validateInvitationPrice tier ident obj = case obj .:? "product" of
  Just productObj
    | str obj "id" == Just ident
    , obj .:? "active" == Just (JBool True)
    , str obj "type" == Just "one_time"
    , str obj "billing_scheme" == Just "per_unit"
    , str obj "currency" == Just "gbp"
    , Just reference <- billingReference productObj
    , productObj .:? "active" == Just (JBool True)
    , meta productObj "sww_visibility" == Just "private"
    , meta productObj "sww_purpose" == Just "invitation"
    , meta productObj "sww_seats" == Just "1"

    , Just name <- str productObj "name"
    , not (T.null (T.strip name)) -> Right (InvitationPrice reference name)
  _ -> Left "The invitation price no longer matches its agreed offer. No checkout was started."
  where
    -- Custom offers reuse the configured private product with an inline amount.
    -- Fixed offers still charge the original, strictly checked Stripe price.
    billingReference productObj = case tier of
      Custom _ -> do
        productId <- str productObj "id"
        if validStripeId "prod_" productId then Just productId else Nothing
      Friend -> fixed 6500 "friend" "0"
      Partner -> fixed 7500 "partner" "500"
    fixed amount name fee
      | obj .:? "unit_amount" == Just (JNum amount)
      , meta obj "sww_tier" == Just name
      , meta obj "sww_fee_minor" == Just fee = Just ident
      | otherwise = Nothing
    str value field = case value .:? field of Just (JStr txt) -> Just (T.pack txt); _ -> Nothing
    meta value field = value .:? "metadata" >>= (\md -> str md field)
