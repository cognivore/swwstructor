{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, bracket_, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Swwstructor.Content (SlotSpec (..))
import Swwstructor.Server.Booking (Cancellation (Attending), Ticket (..), newBookingStore)
import Swwstructor.Server.Notify (BookingCtx (..), CalendarTicket (..), CalendarStatus (..), bookingIcs)
import Swwstructor.Server.Venues
  ( Venue (..), deleteVenue, listVenues, newVenueStore, notificationHost
  , upsertVenue, venueLocation )
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectory, removeFile)
import System.IO (hClose, openTempFile)

main :: IO ()
main = do
  manager <- newManager defaultManagerSettings
  temp <- getTemporaryDirectory
  (path, handle) <- openTempFile temp "sww-location-test"
  hClose handle
  removeFile path
  store <- newBookingStore path
  let area = "Ukiyo, Covent Garden"
      venue = Venue "ukiyo" "UKIYO" "8 Slingsby Place, London WC2E 9AB" area "" "" True [] Nothing
      slot = SlotSpec "2027-01-13" "19:30" "21:30" area 8 0 "Mochi class"
      ticket = Ticket "ABCD-2345" "Group Single" "pi_fixture" "2026-10-29T12:00:00Z" "1" Nothing [] Attending
      ctx = BookingCtx manager store True (pure Nothing) (pure Nothing) [] "Okashi School" "https://okashi-school.com" "Europe/London" "+00:00" (pure [slot]) (pure [venue]) "kitchen"
      -- A class months away must already contain its address. This is the
      -- actual calendar renderer, with no network, paid ticket or booking write.
      now = read "2026-10-29 12:00:00 UTC" :: UTCTime
      ics venues = T.replace "\r\n " "" (bookingIcs ctx venues now (CalendarTicket (tkCode ticket) (tkProduct ticket) ConfirmedClass) slot)
      pending = T.replace "\r\n " "" (bookingIcs ctx [venue] now (CalendarTicket (tkCode ticket) (tkProduct ticket) PaymentPending) slot)
      location = "UKIYO, 8 Slingsby Place, London WC2E 9AB"
      check label ok = unless ok (fail label)
  check "a uniquely matched venue resolves its full address" (venueLocation [venue] area == location)
  check "the calendar includes the address months before class" ("LOCATION:UKIYO\\, 8 Slingsby Place\\, London WC2E 9AB\r\n" `T.isInfixOf` ics [venue])
  check "calendar timing and booking reference remain intact" (all (`T.isInfixOf` ics [venue]) ["DTSTART:20270113T193000Z", "UID:ABCD-2345@okashi-school.com", "URL:https://okashi-school.com/booking/ABCD-2345"])
  check "missing venues retain the authored area" (venueLocation [] area == area && "LOCATION:Ukiyo\\, Covent Garden\r\n" `T.isInfixOf` ics [])
  check "inactive venues are not selected" (venueLocation [venue {vnActive = False}] area == area)
  check "ambiguous venues never select an arbitrary address" (venueLocation [venue, venue {vnId = "other", vnAddress = "Elsewhere"}] area == area)
  check "pending and confirmed ICS differ only by the title prefix" ("SUMMARY:[PAYMENT PENDING] " `T.isInfixOf` pending && T.replace "[PAYMENT PENDING] " "" pending == ics [venue])
  check "neither an unknown area nor a partial address selects a mail recipient"
    (all ((== Nothing) . notificationHost [venue]) ["", "UKIYO", "Slingsby Place", "Unknown"])
  check "inactive and ambiguous locations cannot select a mail recipient"
    (notificationHost [venue {vnActive = False}] location == Nothing &&
     notificationHost [venue, venue {vnId = "other"}] location == Nothing)
  let venuePath = path <> ".venues"
      tempPath = venuePath <> ".tmp"
      rejects action = isLeft <$> (try action :: IO (Either IOException ()))
  book <- newVenueStore venuePath
  upsertVenue book venue
  -- A directory in the temporary file's place fails even as a privileged user.
  bracket_ (createDirectory tempPath) (removeDirectory tempPath) $ do
    failedSave <- rejects (upsertVenue book venue {vnArea = "New area"})
    failedDelete <- rejects (deleteVenue book (vnId venue))
    current <- listVenues book
    afterRestart <- listVenues =<< newVenueStore venuePath
    check "failed writes publish no change and report failure"
      (failedSave && failedDelete && current == [venue] && afterRestart == [venue])
  let checkCorrupt bytes = do
        BS.writeFile venuePath bytes
        rejected <- rejects (newVenueStore venuePath >> pure ())
        retained <- BS.readFile venuePath
        check "an unreadable address book is never replaced" (rejected && retained == bytes)
  mapM_ checkCorrupt ["{", BS.pack [255], "{\"venues\":[{}]}"]
  removeFile venuePath
  putStrLn "Booking location checks passed."
