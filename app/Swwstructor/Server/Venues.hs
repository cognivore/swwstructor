{-# LANGUAGE OverloadedStrings #-}

-- | The venue address book: the places classes/events can actually happen.
-- Owner-managed through the admin (name, street address, the area label it
-- belongs to, an optional map link, notes, active flag) and stored
-- separately from site content. A matching active venue's address is shown
-- immediately on class cards, booking pages and calendar files.
--
-- What a venue is CALLED is the deployment's business: the booking config
-- carries a \"venue noun\" (default @venue@; a pastry school says @kitchen@,
-- a draft club would say @hall@) that all student-facing copy uses.
--
-- The booking flow consumes the book through 'venueForArea': when a class
-- slot's area matches exactly ONE active venue, that address is used;
-- with zero or several matches the slot's area remains the location.
module Swwstructor.Server.Venues
  ( Venue (..)
  , VenueStore
  , newVenueStore
  , listVenues
  , upsertVenue
  , deleteVenue
  , venueForArea
  , venueLocation
  , notificationHost
  ) where

import Control.Concurrent.MVar (MVar, modifyMVarMasked_, newMVar, readMVar)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (when)
import Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import StickyWM (JSON (JArr, JBool, JObj, JStr), decode, encode, jstr, (.:), (.:?))
import Swwstructor.Server.ReservationEmail (Mailbox, mailboxText, parseMailbox)
import Swwstructor.Block (Compass, compassFromName, compassName)
import System.Directory (renameFile)
import System.IO.Error (isDoesNotExistError)

data Venue = Venue
  { vnId :: !Text
  -- ^ stable random id (survives renames)
  , vnName :: !Text
  , vnAddress :: !Text
  , vnArea :: !Text
  -- ^ the area label this venue serves — matched against a slot's area
  , vnMapUrl :: !Text
  -- ^ optional map link ("" = none)
  , vnNotes :: !Text
  , vnActive :: !Bool
  -- ^ only active venues are considered for address announcements
  , vnRecipients :: ![Mailbox]
  , vnCompass :: !(Maybe Compass)
  -- ^ where it sits in town, shown on class cards (optional)
  }
  deriving (Eq, Show)

data VenueStore = VenueStore
  { vsVar :: !(MVar [Venue])
  , vsFile :: !FilePath
  }

newVenueStore :: FilePath -> IO VenueStore
newVenueStore path = do
  -- An empty address book is valid only on first use. Treating a failed
  -- read as first use would erase the existing venues on the next edit.
  stored <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  venues <- case stored of
    Left e | isDoesNotExistError e -> pure []
           | otherwise -> throwIO e
    Right bytes -> case TE.decodeUtf8' bytes of
      Left _ -> fail ("Venue store is not UTF-8: " <> path <> ". Refusing to overwrite it.")
      Right text -> case decode (T.unpack text) >>= venuesFromJSON of
        Right vs -> pure vs
        Left _ -> fail ("Cannot parse venue store: " <> path <> ". Refusing to overwrite it.")
  var <- newMVar venues
  pure (VenueStore var path)

listVenues :: VenueStore -> IO [Venue]
listVenues = readMVar . vsVar

-- | Insert or update. An empty id means \"new\" (one is minted); a known id
-- updates in place; an unknown non-empty id appends (idempotent restore).
upsertVenue :: VenueStore -> Venue -> IO ()
upsertVenue store v0 = do
  v <-
    if T.null (T.strip (vnId v0))
      then do
        bytes <- getRandomBytes 3 :: IO BS.ByteString
        pure v0 {vnId = TE.decodeUtf8 (convertToBase Base16 bytes)}
      else pure v0
  modifyStore store $ \vs ->
    if any ((== vnId v) . vnId) vs
      then [if vnId x == vnId v then v else x | x <- vs]
      else vs <> [v]

deleteVenue :: VenueStore -> Text -> IO ()
deleteVenue store vid = modifyStore store (filter ((/= vid) . vnId))

-- | The venue to announce for a slot area: exactly one active venue with
-- that precise area label — anything ambiguous stays a manual announcement.
venueForArea :: [Venue] -> Text -> Maybe Venue
venueForArea vs area = case [v | v <- vs, vnActive v, T.strip (vnArea v) == T.strip area] of
  [v] -> Just v
  _ -> Nothing

-- Holds carry the full promised location; gift redemptions carry the authored
-- area. Either representation must identify exactly one active host.
notificationHost :: [Venue] -> Text -> Maybe Venue
notificationHost venues location = case [v | v <- venues, vnActive v,
    not (T.null key), key `elem` [T.strip (vnArea v), venueLocation [v] (vnArea v)]] of
  [v] -> Just v
  _ -> Nothing
  where key = T.strip location

-- | One location policy for cards, booking pages and calendar events.
-- Ambiguous or absent venues retain the authored area, never a guessed address.
venueLocation :: [Venue] -> Text -> Text
venueLocation vs area = case venueForArea vs area of
  Just v ->
    let name = T.strip (vnName v)
        address = T.strip (vnAddress v)
        foldedName = T.toCaseFold name
        foldedAddress = T.toCaseFold address
     in if T.null name || foldedAddress == foldedName ||
           any (`T.isPrefixOf` foldedAddress) [foldedName <> ",", foldedName <> "\n"]
          then address
          else if T.null address then name else name <> ", " <> address
  Nothing -> area

-- ---------------------------------------------------------------------------
-- Persistence + codec (the Booking-store pattern)
-- ---------------------------------------------------------------------------

modifyStore :: VenueStore -> ([Venue] -> [Venue]) -> IO ()
modifyStore store f = modifyMVarMasked_ (vsVar store) $ \old -> do
  let new = f old
      tmp = vsFile store <> ".tmp"
  -- Publish the new location and notify the owner only after the atomic
  -- write. A failed write propagates to the HTTP handler and keeps 'old'.
  when (new /= old) $ do
    BS.writeFile tmp (TE.encodeUtf8 (T.pack (encode (venuesToJSON new))))
    renameFile tmp (vsFile store)
  pure new

venuesToJSON :: [Venue] -> JSON
venuesToJSON vs =
  JObj
    [ ( "venues"
      , JArr
          [ JObj
              ( [ ("id", JStr (T.unpack (vnId v)))
                , ("name", JStr (T.unpack (vnName v)))
                , ("address", JStr (T.unpack (vnAddress v)))
                , ("area", JStr (T.unpack (vnArea v)))
                , ("mapUrl", JStr (T.unpack (vnMapUrl v)))
                , ("notes", JStr (T.unpack (vnNotes v)))
                , ("active", JBool (vnActive v))
                , ("reservationRecipients", JArr (map (JStr . T.unpack . mailboxText) (vnRecipients v)))
                ]
                <> [("compass", JStr (T.unpack (compassName c))) | Just c <- [vnCompass v]]
              )
          | v <- vs
          ]
      )
    ]

venuesFromJSON :: JSON -> Either String [Venue]
venuesFromJSON v = do
  arr <- case v .: "venues" of
    Right (JArr xs) -> Right xs
    Right _ -> Left "venues: not an array"
    Left e -> Left e
  mapM one arr
  where
    one vv = do
      vid <- txt vv "id"
      name <- txt vv "name"
      addr <- txt vv "address"
      area <- txt vv "area"
      let mapU = opt vv "mapUrl"
          notes = opt vv "notes"
          active = case vv .:? "active" of
            Just (JBool b) -> b
            _ -> True
          -- Compass points are optional. Preserve the rest of a venue
          -- even if the point was added by a newer constructor.
          compass = case vv .:? "compass" of
            Just (JStr s) -> compassFromName (T.pack s)
            _ -> Nothing
      recipients <- case vv .:? "reservationRecipients" of
        Nothing -> Right []
        Just (JArr xs) | length xs <= 20 -> traverse (\x -> jstr x >>= either (Left . T.unpack) Right . parseMailbox . T.pack) xs
        _ -> Left "venue reservationRecipients must contain at most 20 email addresses"
      pure (Venue vid name addr area mapU notes active recipients compass)
    txt o k = T.pack <$> (jstr =<< o .: k)
    opt o k = case o .:? k of
      Just (JStr s) -> T.pack s
      _ -> ""
