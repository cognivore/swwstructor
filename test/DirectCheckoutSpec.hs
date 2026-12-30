{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (unless, when)
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (addDays)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (hContentType, hLocation, methodGet, methodPost, statusCode)
import Network.Wai (defaultRequest, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (..), runSession, setPath, simpleBody, simpleHeaders, simpleStatus, srequest)
import StickyWM (JSON (..), decode, encode, (.:?))
import Swwstructor.Checkout (CheckoutError (..), Url (..))
import Swwstructor.Content (AreaFilter (..), Availability (..), PageSpec (..), Partial (..), SectionSpec (..), SiteSpec (..), SlotSpec (..), scheduleClass, slotIdOf)
import Swwstructor.Block (Compass (..))
import Swwstructor.Money (Currency (GBP), cents, price)
import Swwstructor.Plugins.StripeCatalog (CatalogItem (..), parsePriceCatalogJSON)
import Swwstructor.Projection (catalogListing)
import Swwstructor.Server.Admin.Overview (unpricedClasses, weeklyTicketSales)
import Swwstructor.Server.App (AppEnv (..), Stage (Test), swwApp)
import Swwstructor.Server.Booking
import Swwstructor.Server.Catalog (primedCatalogCache)
import Swwstructor.Server.DirectStripe
import Swwstructor.Server.CompensationStripe
import qualified Swwstructor.Server.Invitation as Inv
import Swwstructor.Server.InvitationArtwork (newArtworkRenderer)
import Swwstructor.Server.GiftVoucher (parseVoucherTemplate)
import Swwstructor.Server.VoucherDownloads (newVoucherDownloads)
import Swwstructor.Server.InvitationStripe (InvitationPrice (..), TestGiftPrice (..), validateInvitationPrice, validateTestGiftPrice)
import Swwstructor.Server.GiftTestLink (currentTestToken, openTestLinks)
import Swwstructor.Server.Notify (BookingCtx (..), siteSlots)
import Swwstructor.Server.PaymentCodes (newPaymentCodeStore)
import Swwstructor.Server.SecretStore (SecretBundle (..), SecretValue (..), emptyBundle, genMasterKey, saveBundle)
import Swwstructor.Server.Store (modifySite, newSiteStore, readSite, saveSiteFile)
import Swwstructor.Server.Venues (Venue (..), listVenues, newVenueStore, upsertVenue, venueLocation)
import Swwstructor.Theme (nytTheme)
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory, removeFile, removePathForcibly)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Web.Scotty (scottyApp)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

main :: IO ()
main = bracket fixture removePathForcibly exercise

exercise :: FilePath -> IO ()
exercise dir = do
  let first = SlotSpec "2030-01-07" "19:00" "21:00" "Ukiyo, Covent Garden" 3 0 "Mochi with tea"
      lastPlace = first {slotDate = "2030-01-08", slotCap = 1}
      later = first {slotDate = "2030-01-09", slotCap = 8}
      past = first {slotDate = "2020-01-01", slotCap = 8}
      slots = [first, lastPlace, later, past]
      single = CatalogItem "One person" "Transferable ticket" Nothing "price_single" (price GBP 80) "1" OnSale
      double = CatalogItem "Two people" "Transferable ticket" Nothing "price_double" (price GBP 150) "2" OnSale
      paused = single {ciPriceId = "price_paused", ciAvailability = NotOffered}
      prices = ["price_single", "price_double", "price_paused"]
      siteData = SiteSpec "Okashi School" "Fixture" Nothing nytTheme [] Nothing
        [ PageSpec "/classes" "Classes" [UpcomingClasses (Just "Book a class") Nothing prices [AreaFilter "Central: Ukiyo" "Ukiyo, Covent Garden"] [], scheduleClass Nothing Nothing 0 slots]
        , PageSpec "/gifts" "Gifts" [scheduleClass Nothing Nothing 0 slots]
        ] []
      webhookSecret = "fixture-webhook-secret"
      secretPath = dir </> "secrets.enc"
  let future s = slotDate s >= slotDate first
      onePlace = catalogListing (const (Just 1)) single
      twoPlaces = catalogListing (const (Just 2)) double
      inactivePrices = [catalogListing (const (Just 1)) paused, catalogListing (const Nothing) single]
      priceGaps = unpricedClasses siteData future
      giftsOnly = siteData {sitePages = [PageSpec "/gifts" "Gifts" [scheduleClass Nothing Nothing 0 slots]]}
      dated = UpcomingClasses Nothing Nothing prices [] []
      capped = siteData {sitePages = [PageSpec "/classes" "Classes" [dated, scheduleClass Nothing Nothing 1 slots]]}
  check "the price warning follows offer size, availability and occupied places"
    (null (priceGaps [onePlace] slots) && priceGaps [twoPlaces] slots == [lastPlace]
     && priceGaps inactivePrices (slots <> slots) == [first, lastPlace, later]
     && null (priceGaps [] [first {slotTaken = slotCap first}, past]))
  check "gift redemption, unused offers and dates suppressed by a weekly limit do not need prices"
    (null (unpricedClasses giftsOnly future [] slots)
     && null (unpricedClasses giftsOnly {sitePartials = [Partial "draft" [dated]]} future [] slots)
     && null (unpricedClasses capped ((> slotDate first) . slotDate) [] [first {slotTaken = 1}, lastPlace]))
  either (fail . T.unpack) pure =<< saveSiteFile (dir </> "site.json") siteData
  site <- either fail pure =<< newSiteStore (dir </> "site.json") dir
  master <- genMasterKey
  either (fail . T.unpack) pure =<< saveBundle secretPath master emptyBundle {sbStripeWebhook = Just (SecretValue webhookSecret)}
  bookings <- newBookingStore (dir </> "bookings.json")
  payments <- newPaymentCodeStore (dir </> "payment-codes.json")
  venues <- newVenueStore (dir </> "venues.json")
  upsertVenue venues (Venue "ukiyo" "UKIYO" "8 Slingsby Place, London WC2E 9AB" "Ukiyo, Covent Garden" "" "" True [] (Just CompassCentral))
  manager <- newManager defaultManagerSettings
  adminSession <- newIORef 1
  spent <- newIORef M.empty
  -- the page renders its class cards from this catalogue
  catalog <- primedCatalogCache [single, double, paused]
  items <- newIORef (Right [single, double, paused])
  sessions <- newIORef M.empty
  creates <- newIORef ([] :: [[(T.Text, T.Text)]])
  loseCreate <- newIORef False
  rejectCreate <- newIORef False
  failExpiry <- newIORef False
  refunded <- newIORef False
  linkRequests <- newIORef []
  artwork <- newArtworkRenderer (dir </> "artwork")
  downloads <- newVoucherDownloads
  let stripe = DirectStripe
        { directCreate = \request -> do
            let code = drCode request
                parameters = directFormParams request
                candidate = DirectSession ("cs_" <> T.filter (/= '-') code) code (drExpiresAt request)
                  (SessionOpen (Url ("https://checkout.stripe.com/test/" <> code)))
            atomicModifyIORef' creates (\seen -> (parameters : seen, ()))
            rejected <- readIORef rejectCreate
            if rejected then pure (Left (CheckoutHttpStatus 400 "fixture definite validation rejection")) else do
              session <- atomicModifyIORef' sessions $ \existing -> case M.lookup code existing of
                Just original -> (existing, original)
                Nothing -> (M.insert code candidate existing, candidate)
              lost <- atomicModifyIORef' loseCreate (\lose -> (False, lose))
              pure (if lost then Left (CheckoutTransport "fixture response lost after creation") else Right session)
        , directRetrieve = \sid -> do
            existing <- readIORef sessions
            pure $ maybe (Left (CheckoutHttpStatus 404 "fixture session missing")) Right
              (lookup sid [(dsId session, session) | session <- M.elems existing])
        , directExpire = \sid -> do
            failed <- readIORef failExpiry
            if failed then pure (Left (CheckoutTransport "fixture expiry unavailable")) else
              atomicModifyIORef' sessions $ \existing -> case [session | session <- M.elems existing, dsId session == sid] of
                [] -> (existing, Left (CheckoutHttpStatus 404 "fixture session missing"))
                session : _ -> case dsState session of
                  SessionPaid _ _ -> (existing, Right session)
                  _ -> let expired = session {dsState = SessionExpired}
                        in (M.insert (dsCode session) expired existing, Right expired)
        }
      ctx = BookingCtx manager bookings False (pure Nothing) (pure Nothing) [] "Okashi School" "https://okashi-school.com" "Europe/London" "+00:00" (pure slots) (listVenues venues) "kitchen"
      env = AppEnv
        { aeStore = site, aeBaseUrl = "https://okashi-school.com", aeStage = Test
        , aeSecretFile = secretPath, aeMasterKey = master, aeSession = adminSession
        , aeAdminPassword = "fixture-password", aeManager = manager, aeSiteDir = dir, aeDataDir = dir
        , aeCatalog = catalog, aeSpentPow = spent, aeBookings = bookings, aePaymentCodes = payments
        , aeBookingCtx = ctx, aeVenues = venues, aeAnalytics = Nothing, aeInsights = Nothing
        , aeDirectStripe = stripe, aeDatedCatalog = readIORef items
        , aeInvitationPrice = \tier -> pure (Right (InvitationPrice (case tier of Inv.Friend -> "price_friend"; Inv.Partner -> "price_partner"; Inv.Custom _ -> "prod_private") "Mochi class invitation"))
        , aeInvitationArtwork = artwork
        , aeGiftVoucher = Nothing
        , aeVoucherDownloads = downloads
        , aeGiftTestLinks = Nothing
        , aeGiftTestPrice = pure (Left "fixture: no gift test price")
        , aeCompensation = CompensationStripe
            (\t ordinary -> do
              settled <- readIORef refunded
              let fare = if ordinary then FullFare (price GBP (if tkSeats t == "2" then 150 else 80)) else DiscountFare (price GBP 65)
              pure (Right (if settled then FullyRefunded fare else NotFullyRefunded)))
            (\t r -> do
              modifyIORef' linkRequests (paymentLinkFields "https://okashi-school.com" t r :)
              pure (Right "https://buy.stripe.com/test_Example"))
        }
  app <- scottyApp (swwApp env)
  let request method requestPath headers body = runSession (srequest (SRequest ((setPath defaultRequest requestPath) {requestMethod = method, requestHeaders = headers}) body)) app
      get requestPath = request methodGet requestPath [] ""
      form fields = BL.fromStrict (TE.encodeUtf8 (T.intercalate "&" [key <> "=" <> value | (key, value) <- fields]))
      book cookie slot item = request methodPost "/book" [("Cookie", cookie), (hContentType, "application/x-www-form-urlencoded")]
        (form [("slot", slotIdOf slot), ("price", ciPriceId item), ("expectedAmount", if ciPriceId item == "price_double" then "15000" else "8000"), ("expectedCurrency", "gbp")])
      newCookie = do
        response <- get "/classes"
        let cookie = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders response))
        check "GET class page issues a signed retry cookie" ("sww_booking=" `BS.isPrefixOf` cookie)
        pure cookie
      codeOf cookie = TE.decodeUtf8 (BC.takeWhile (/= ':') (BS.drop 12 cookie))
      status response = statusCode (simpleStatus response)
      textOf = TE.decodeUtf8 . BL.toStrict . simpleBody
      path prefix code suffix = TE.encodeUtf8 (prefix <> code <> suffix)
      rawEvent typ obj = TE.encodeUtf8 (T.pack (encode (JObj [("type", JStr typ), ("data", JObj [("object", obj)])])))
      signed rawBytes = do
        timestamp <- BC.pack . show . (floor :: Double -> Integer) . realToFrac <$> getPOSIXTime
        let digest = convertToBase Base16 (hmacGetDigest (hmac (TE.encodeUtf8 webhookSecret) (timestamp <> "." <> rawBytes) :: HMAC SHA256)) :: BS.ByteString
        request methodPost "/stripe/webhook" [(hContentType, "application/json"), ("Stripe-Signature", "t=" <> timestamp <> ",v1=" <> digest)] (BL.fromStrict rawBytes)
      payment code ident amount = rawEvent "payment_intent.succeeded" (JObj
        [("id", JStr ident), ("status", JStr "succeeded"), ("amount_received", JNum amount), ("currency", JStr "gbp")
        , ("metadata", JObj [("sww_code", JStr (T.unpack code)), ("sww_flow", JStr "dated")])])
      expiryEvent session = rawEvent "checkout.session.expired" (JObj
        [("id", JStr (T.unpack (dsId session))), ("status", JStr "expired"), ("payment_status", JStr "unpaid")
        , ("expires_at", JNum (fromInteger (dsExpiresAt session)))
        , ("metadata", JObj [("sww_code", JStr (T.unpack (dsCode session))), ("sww_flow", JStr "dated")])])
      tokenOf response = let marker = "name=\"csrf\" value=\"" in T.takeWhile (/= '"') (T.drop (T.length marker) (snd (T.breakOn marker (textOf response))))
      cancel code token = request methodPost (path "/checkout/" code "/cancel") [(hContentType, "application/x-www-form-urlencoded")] (form [("csrf", token)])
      occupancy slot = map slotTaken <$> bookingAvailability bookings [slot]
      checkDatedLine code item amount people = do
        requests <- readIORef creates
        parameters <- case filter ((== Just code) . lookup "metadata[sww_code]") requests of
          [one] -> pure one
          _ -> fail "The dated checkout fixture must have exactly one create request."
        check "dated checkout charges the saved total once in the saved currency"
          (lookup "line_items[0][price_data][unit_amount]" parameters == Just amount &&
           lookup "line_items[0][price_data][currency]" parameters == Just "gbp" &&
           lookup "line_items[0][quantity]" parameters == Just "1")
        check "Stripe primary item states the promised date, time and number of people"
          (maybe False (\name -> all (`T.isInfixOf` name) [slotDate first, "19:00–21:00", people])
            (lookup "line_items[0][price_data][product_data][name]" parameters))
        check "dated checkout does not inherit gift product copy"
          (lookup "line_items[0][price]" parameters == Nothing &&
           lookup "line_items[0][price_data][product_data][description]" parameters == Nothing)
        check "original catalogue price remains traceable on checkout and payment metadata"
          (lookup "metadata[sww_price_id]" parameters == Just (ciPriceId item) &&
           lookup "payment_intent_data[metadata][sww_price_id]" parameters == Just (ciPriceId item) &&
           lookup "metadata[sww_product]" parameters == Just (ciName item) &&
           lookup "metadata[sww_seats]" parameters == Just (ciSeats item))
  classesPage <- get "/classes"
  -- The owner authors the filter as the class area; the cards show the venue
  -- book's full address. The server must resolve both the same way.
  check "an authored venue filter matches its cards through the venue book"
    ("data-class-filter=\"0\"" `T.isInfixOf` textOf classesPage && "8 Slingsby Place" `T.isInfixOf` textOf classesPage)
  check "a class card shows its venue's compass point from the venue book"
    ("<span class=\"sww-sr\">Location: </span>central</span>" `T.isInfixOf` textOf classesPage && "sww-class-head-compass" `T.isInfixOf` textOf classesPage)
  -- The hidden redemption page: the same schedule on its own, each card
  -- resolved through the venue book exactly as the booking cards are.
  redeem <- get "/redeem"
  let redeemHtml = textOf redeem
      cardsFor s = T.count ("name=\"slot\" value=\"" <> slotIdOf s <> "\"") redeemHtml
  check "the hidden redemption page serves the redemption form"
    (status redeem == 200 && all (`T.isInfixOf` redeemHtml) ["action=\"/schedule\"", "name=\"code\"", "name=\"name\"", "<title>Redeem a ticket"])
  check "each redemption card shows its venue's compass, title and address"
    (all (`T.isInfixOf` redeemHtml) ["class=\"sww-slotcard-head\"", "<span class=\"sww-sr\">Location: </span>central</span>", "Mochi with tea", "UKIYO, 8 Slingsby Place, London WC2E 9AB"])
  check "a class on two schedule sections gets one redemption card"
    (map cardsFor [first, lastPlace, later] == [1, 1, 1])
  check "a past class gets no redemption card" (cardsFor past == 0)
  check "the redemption cards sit in the booking widget's class window"
    ("data-upcoming-mode=\"redeem\"" `T.isInfixOf` redeemHtml && T.count " data-class-index=\"" redeemHtml == 3 && not ("aria-checked=\"true\"" `T.isInfixOf` redeemHtml))
  check "the redemption page stays out of the navigation" (not ("href=\"/redeem\"" `T.isInfixOf` redeemHtml) && not ("href=\"/redeem\"" `T.isInfixOf` textOf classesPage))
  redeemStage <- get "/layout?w=760&path=/redeem"
  check "a resized redemption page relays out the same form"
    (status redeemStage == 200 && "class=\"sww-slotcard-head\"" `T.isInfixOf` textOf redeemStage && "central</span>" `T.isInfixOf` textOf redeemStage)
  -- in a redemption card the compass follows the date's span; in a booking
  -- card it follows a div, so this counts redemption cards only
  let redemptionCompasses = T.count "</span><span class=\"sww-class-compass\">"
  check "the class page's redemption cards show the compass too"
    (redemptionCompasses (textOf classesPage) == 3 && redemptionCompasses redeemHtml == 3)
  check "a class listed by two schedule sections gets one card on each page"
    (T.count "class=\"sww-slotcard\"" (textOf classesPage) == 3)
  -- A hand-edited, unreadable compass point drops; the venue book survives.
  BS.writeFile (dir </> "venues-odd.json") "{\"venues\":[{\"id\":\"x\",\"name\":\"X\",\"address\":\"1 Road\",\"area\":\"X\",\"compass\":\"up\"}]}"
  oddBook <- listVenues =<< newVenueStore (dir </> "venues-odd.json")
  check "an unknown compass point never empties the venue book" (map vnName oddBook == ["X"] && map vnCompass oddBook == [Nothing])
  noCookie <- book "" first single
  check "direct POST without a signed browser attempt is rejected" (status noCookie == 400)
  forged <- book "sww_booking=AAAA-2222:1:forged" first single
  check "forged signed-attempt cookies cannot reserve places" (status forged == 400)
  ordinaryCookie <- newCookie
  let ordinaryCode = codeOf ordinaryCookie
  staffLogin <- request methodPost "/admin/login" [(hContentType, "application/x-www-form-urlencoded")] (form [("password", "fixture-password")])
  let staff = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders staffLogin))
  dashboard <- request methodGet "/admin" [("Cookie", staff)] ""
  check "the admin lists the hidden redemption page and where to edit it"
    (all (`T.isInfixOf` textOf dashboard) [">/redeem</span>", "Hidden page, not in the menu", "href=\"/admin/page?path=/classes\""])
  sectionEditor <- request methodGet "/admin/section?path=/classes&i=1" [("Cookie", staff)] ""
  check "the redemption section editor says it also lives at /redeem"
    ("has a page of its own at <a href=\"/redeem\"" `T.isInfixOf` textOf sectionEditor)
  -- An owner page at the same address replaces the derived one.
  _ <- either (fail . T.unpack) pure =<< modifySite site (\s -> s {sitePages = sitePages s <> [PageSpec "/redeem" "Owner redeem" [ProseSection Nothing (Just "Owner words") "Ask at the door."]]})
  ownerRedeem <- get "/redeem"
  ownerDashboard <- request methodGet "/admin" [("Cookie", staff)] ""
  check "an owner page at /redeem wins over the derived page"
    ("Owner words" `T.isInfixOf` textOf ownerRedeem && not ("action=\"/schedule\"" `T.isInfixOf` textOf ownerRedeem) && not ("Hidden page, not in the menu" `T.isInfixOf` textOf ownerDashboard))
  _ <- either (fail . T.unpack) pure =<< modifySite site (\s -> s {sitePages = filter ((/= "/redeem") . pagePath) (sitePages s)})
  managePage <- request methodGet "/admin/bookings" [("Cookie", staff)] ""
  let editSlot cookie csrf action s date = request methodPost "/admin/bookings/slot"
        [("Cookie", cookie), (hContentType, "application/x-www-form-urlencoded")]
        (form [("csrf", csrf), ("slot", slotIdOf s), ("action", action), ("date", date)])
      manage = editSlot staff (tokenOf managePage)
      moved = past {slotDate = "2031-01-11"}
  unauthorized <- editSlot "" (tokenOf managePage) "cancel" past ""
  badToken <- editSlot staff "wrong" "cancel" past ""
  invalidDate <- manage "move" past "2031-02-30"
  collision <- manage "move" past (slotDate first)
  check "date management verifies admin, form token, calendar date and conflicts"
    (map status [unauthorized, badToken, invalidDate, collision] == [302,403,400,409])
  changed <- manage "move" past (slotDate moved)
  afterMove <- get "/classes"
  check "moving a class publishes its new date across schedule sections" (status changed == 303 && slotIdOf moved `T.isInfixOf` textOf afterMove)
  cancelledSlot <- manage "cancel" moved ""
  staleCheckout <- book ordinaryCookie moved single
  check "cancelled date cannot be purchased from a stale class card" (status cancelledSlot == 303 && status staleCheckout == 400)
  stalePrice <- request methodPost "/book" [("Cookie", ordinaryCookie), (hContentType, "application/x-www-form-urlencoded")]
    (form [("slot", slotIdOf first), ("price", "price_single"), ("expectedAmount", "1"), ("expectedCurrency", "gbp")])
  check "a stale or forged browser price is refused before Stripe" (status stalePrice == 409)
  wrongCurrency <- request methodPost "/book" [("Cookie", ordinaryCookie), (hContentType, "application/x-www-form-urlencoded")]
    (form [("slot", slotIdOf first), ("price", "price_single"), ("expectedAmount", "8000"), ("expectedCurrency", "usd")])
  check "a forged browser currency is refused before Stripe" (status wrongCurrency == 409)
  forgedDate <- book ordinaryCookie (first {slotDate = "2030-02-01"}) single
  check "an unauthored date cannot start payment" (status forgedDate == 400)
  oldDate <- book ordinaryCookie past single
  check "a past authored date cannot start payment" (status oldDate == 400)
  disabled <- book ordinaryCookie first paused
  check "a paused Stripe product cannot start payment" (status disabled == 409)
  forbiddenPrice <- book ordinaryCookie first single {ciPriceId = "price_not_allowed"}
  check "a price outside the authored allowlist cannot start payment" (status forbiddenPrice == 400)
  foreignOrigin <- request methodPost "/book" [("Cookie", ordinaryCookie), ("Origin", "https://elsewhere.example"), (hContentType, "application/x-www-form-urlencoded")]
    (form [("slot", slotIdOf first), ("price", "price_single"), ("expectedAmount", "8000"), ("expectedCurrency", "gbp")])
  check "cross-origin attempts are rejected" (status foreignOrigin == 403)
  check "rejected input creates no external checkout" . null =<< readIORef creates
  writeIORef items (Left "fixture catalogue unavailable")
  unavailable <- book ordinaryCookie first single
  check "catalogue uncertainty fails closed without holding places" (status unavailable == 503)
  check "catalogue uncertainty creates no holds" . null =<< listPendingCheckoutHolds bookings
  writeIORef items (Right [single, double, paused])
  bought <- book ordinaryCookie first single
  heldEdit <- manage "cancel" first ""
  check "unconfirmed Stripe checkout protects the original date" (status heldEdit == 409)
  check "one POST reaches Stripe for the selected class" (status bought == 303 && maybe False (BS.isPrefixOf "https://checkout.stripe.com/") (lookup hLocation (simpleHeaders bought)))
  checkDatedLine ordinaryCode single "8000" "1 person"
  repeated <- book ordinaryCookie first single
  check "double clicking returns to the same checkout" (lookup hLocation (simpleHeaders repeated) == lookup hLocation (simpleHeaders bought))
  check "double clicking creates one session" . ((== 1) . M.size) =<< readIORef sessions
  switched <- book ordinaryCookie later single
  check "an open browser attempt cannot silently switch dates" (status switched == 409)
  check "checkout has not issued a paid ticket prematurely" . null =<< listTickets bookings
  badSignature <- request methodPost "/stripe/webhook" [("Stripe-Signature", "t=1,v1=bad")] (BL.fromStrict (payment ordinaryCode "pi_single" 8000))
  check "unsigned payment evidence cannot confirm a reservation" (status badSignature == 400)
  check "rejected webhook leaves payment unconfirmed" . null =<< listTickets bookings
  wrongPrice <- signed (payment ordinaryCode "pi_wrong_price" 1)
  check "signed but mismatched payment value cannot consume a hold" (status wrongPrice == 503)
  paid <- signed (payment ordinaryCode "pi_single" 8000)
  replay <- signed (payment ordinaryCode "pi_single" 8000)
  check "payment webhook automatically redeems once without a browser return" (status paid == 200 && status replay == 200)
  tickets <- listTickets bookings
  paidSnapshot <- bookingSnapshot bookings slots
  check "weekly ticket sales include the issue day and six more UTC days, without counting replays" (case tickets of
    [ticket] ->
      let issued = read (T.unpack (T.take 10 (tkCreatedAt ticket)))
          salesAfter n = weeklyTicketSales (addDays n issued) paidSnapshot
          expected = M.singleton (ordinaryCode, "pi_single") (price GBP 80)
       in salesAfter 0 == expected && salesAfter 6 == expected && M.null (salesAfter 7) && M.null (salesAfter (-1))
    _ -> False)
  soldEdit <- manage "move" first "2031-03-01"
  check "a paid class cannot be moved as an empty date" (status soldEdit == 409)
  check "paid webhook produced one ordinary redeemed ticket" (case tickets of
    [ticket] -> maybe False ((== slotIdOf first) . redSlotId) (tkRedemption ticket)
    _ -> False)
  paidRetry <- book ordinaryCookie first single
  check "retrying after payment returns to the existing booking" (lookup hLocation (simpleHeaders paidRetry) == Just (path "/booking/" ordinaryCode ""))
  bookedPage <- get (path "/booking/" ordinaryCode "")
  check "confirmed page needs no further date selection or ticket redemption" (status bookedPage == 200 && "You're booked!" `T.isInfixOf` textOf bookedPage && "Add to my calendar" `T.isInfixOf` textOf bookedPage)
  nameSaved <- request methodPost (path "/booking/" ordinaryCode "/name") [(hContentType, "application/x-www-form-urlencoded")]
    (form [("csrf", tokenOf bookedPage), ("name", "Momo")])
  check "preferred name is optional after booking and can be saved" (status nameSaved == 303)
  doubleCookie <- newCookie
  let doubleCode = codeOf doubleCookie
  doubleCheckout <- book doubleCookie first double
  check "two-person option reaches checkout with two places held" (status doubleCheckout == 303)
  checkDatedLine doubleCode double "15000" "2 people"
  check "one paid place plus a double hold fills three places" . (== [3]) =<< occupancy first
  _ <- signed (payment doubleCode "pi_double" 15000)
  check "double payment consumes its two places exactly once" . (== [3]) =<< occupancy first

  -- Gift entitlement remains an ordinary unredeemed ticket until /schedule.
  let giftCode = "GGGG-2222"
      giftEvent = rawEvent "payment_intent.succeeded" (JObj [("id", JStr "pi_gift"), ("status", JStr "succeeded"), ("metadata", JObj [("sww_code", JStr (T.unpack giftCode)), ("sww_product", JStr "Gift"), ("sww_seats", JStr "1")])])
  giftPaid <- signed giftEvent
  check "old gift payment still issues a transferable unredeemed ticket" (status giftPaid == 200)
  gifts <- listTickets bookings
  check "gift purchase reserves no dated capacity" (any (\t -> tkCode t == giftCode && tkRedemption t == Nothing) gifts)
  raceCookie <- newCookie
  let redeemGift = request methodPost "/schedule" [(hContentType, "application/x-www-form-urlencoded")]
        (form [("code", giftCode), ("name", "GiftRecipient"), ("slot", slotIdOf lastPlace)])
  (datedRace, giftRace) <- concurrently (book raceCookie lastPlace single) redeemGift
  check "gift redemption and dated checkout share one last-place decision" ((status datedRace == 303) /= (status giftRace == 303))
  check "the real HTTP race cannot oversell the last place" . (== [1]) =<< occupancy lastPlace

  cancelCookie <- newCookie
  let cancelCode = codeOf cancelCookie
  _ <- book cancelCookie later single
  cancelPage <- get (path "/checkout/" cancelCode "")
  deniedCancel <- cancel cancelCode "forged"
  check "cancellation requires the checkout page token" (status deniedCancel == 403)
  writeIORef failExpiry True
  uncertainCancel <- cancel cancelCode (tokenOf cancelPage)
  check "uncertain Stripe expiry cannot release a place" (status uncertainCancel == 503)
  check "uncertain cancellation retains capacity" . (== [1]) =<< occupancy later
  writeIORef failExpiry False
  cancelled <- cancel cancelCode (tokenOf cancelPage)
  check "verified cancellation releases capacity and returns to classes" (status cancelled == 303 && lookup hLocation (simpleHeaders cancelled) == Just "/classes")
  check "cancelled checkout releases its place" . (== [0]) =<< occupancy later

  expiryCookie <- newCookie
  let expiryCode = codeOf expiryCookie
  _ <- book expiryCookie later single
  expirySessions <- readIORef sessions
  expirySession <- maybe (fail "Expiry fixture has no Stripe session") pure (M.lookup expiryCode expirySessions)
  wrongSession <- signed (expiryEvent expirySession {dsId = "cs_unrelated"})
  wrongDeadline <- signed (expiryEvent expirySession {dsExpiresAt = dsExpiresAt expirySession + 1})
  check "expiry evidence must match the saved session and deadline" (status wrongSession == 503 && status wrongDeadline == 503)
  check "mismatched expiry cannot release capacity" . (== [1]) =<< occupancy later
  ended <- signed (expiryEvent expirySession)
  endedAgain <- signed (expiryEvent expirySession)
  check "verified expiry is durable and safe to replay" (status ended == 200 && status endedAgain == 200)
  check "Stripe expiry releases capacity without a browser return" . (== [0]) =<< occupancy later

  uncertainCookie <- newCookie
  let uncertainCode = codeOf uncertainCookie
  writeIORef loseCreate True
  uncertain <- book uncertainCookie later single
  check "a lost create response keeps the attempt recoverable" (status uncertain == 503)
  check "uncertain creation protects the place" . (== [1]) =<< occupancy later
  recovered <- book uncertainCookie later single
  check "retry after lost create response resumes payment" (status recovered == 303)
  requests <- readIORef creates
  let ownRequests = filter ((== Just uncertainCode) . lookup "metadata[sww_code]") requests
  check "uncertain create retries exactly the persisted Stripe request" (case ownRequests of
    [retry, original] -> retry == original
    _ -> False)
  atomicModifyIORef' sessions (\ss -> (M.adjust (\s -> s {dsState = SessionPaid "pi_return_recovery" (price GBP 80)}) uncertainCode ss, ()))
  recoveredBooking <- get (path "/booking/" uncertainCode "")
  check "return page can recover a paid session before webhook delivery" (status recoveredBooking == 200 && "Add to my calendar" `T.isInfixOf` textOf recoveredBooking)

  rejectedCookie <- newCookie
  writeIORef rejectCreate True
  rejectedCreate <- book rejectedCookie later single
  writeIORef rejectCreate False
  check "definitive Stripe validation rejection ends the unpaid attempt" (status rejectedCreate == 503)
  rejectedHold <- lookupCheckoutHold bookings (codeOf rejectedCookie)
  check "a definitely never-created session releases its hold" (maybe False ((== HoldReleased) . chState) rejectedHold)

  completedCookie <- newCookie
  let completedCode = codeOf completedCookie
  _ <- book completedCookie later single
  atomicModifyIORef' sessions (\ss -> (M.adjust (\s -> s {dsState = SessionUnpaidComplete}) completedCode ss, ()))
  unpaidComplete <- get (path "/booking/" completedCode "")
  check "completed but unpaid checkout remains pending" (status unpaidComplete == 200 && not ("Add to my calendar" `T.isInfixOf` textOf unpaidComplete))
  check "unpaid completion does not release its capacity" . (== [2]) =<< occupancy later
  completedHold <- lookupCheckoutHold bookings completedCode
  check "unpaid completion cannot issue a paid ticket" (maybe False (\h -> case chState h of HoldCheckout{} -> True; _ -> False) completedHold)

  paidCancelCookie <- newCookie
  let paidCancelCode = codeOf paidCancelCookie
  _ <- book paidCancelCookie later single
  paidCancelPage <- get (path "/checkout/" paidCancelCode "")
  atomicModifyIORef' sessions (\ss -> (M.adjust (\s -> s {dsState = SessionPaid "pi_cancel_race" (price GBP 80)}) paidCancelCode ss, ()))
  paidDuringCancel <- cancel paidCancelCode (tokenOf paidCancelPage)
  check "payment winning a cancellation race confirms the booking" (status paidDuringCancel == 303 && lookup hLocation (simpleHeaders paidDuringCancel) == Just (path "/booking/" paidCancelCode ""))
  check "paid cancellation race never releases a paid place" . (== [3]) =<< occupancy later

  -- A future content change cannot erase the date/class snapshot of a payment.
  either (fail . T.unpack) pure =<< modifySite site (\s -> s {sitePages = [PageSpec "/classes" "Classes" [UpcomingClasses Nothing Nothing prices [] [], scheduleClass Nothing Nothing 0 [later]]]})
  upsertVenue venues (Venue "ukiyo" "UKIYO" "A different future address" "Ukiyo, Covent Garden" "" "" True [] Nothing)
  snapshotPage <- get (path "/booking/" ordinaryCode "")
  calendar <- get (path "/booking/" ordinaryCode "/calendar.ics")
  check "removing the class from sale does not erase a paid booking" (status snapshotPage == 200 && "Mochi with tea" `T.isInfixOf` textOf snapshotPage)
  check "calendar retains paid date/time after authored schedule removal" (status calendar == 200 && "DTSTART:20300107T190000Z" `T.isInfixOf` textOf calendar)
  check "confirmed booking includes the immediate venue address" ("8 Slingsby Place" `T.isInfixOf` T.replace "\r\n " "" (textOf calendar))

  -- Exercise the real invitation HTTP journey, including admin authority,
  -- reusable friend links, event admission and paid-sale attribution.
  deniedAdmin <- get "/admin/invitations"
  deniedExports <- traverse (get . ("/admin/invitations/iv_0000000000000000/" <>)) ["invitation.pdf", "invitation.png", "personal.pdf", "personal.png"]
  deniedDelete <- request methodPost "/admin/invitations/iv_0000000000000000/delete" [(hContentType, "application/x-www-form-urlencoded")] (form [("csrf", "wrong")])
  check "invitation registry, both export styles and deletion require admin login"
    (status deniedAdmin == 302 && all ((== 302) . status) deniedExports && status deniedDelete == 302)
  login <- request methodPost "/admin/login" [(hContentType, "application/x-www-form-urlencoded")] (form [("password", "fixture-password")])
  let adminCookie = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders login))
      adminGet p = request methodGet p [("Cookie", adminCookie)] ""
      adminPost p fields = request methodPost p [("Cookie", adminCookie), ("Origin", "null"), (hContentType, "application/x-www-form-urlencoded")] (form fields)
  adminPage <- adminGet "/admin/invitations"
  let adminCsrf = tokenOf adminPage
      createInvite name tier scope sid = do
        response <- adminPost "/admin/invitations" [("csrf", adminCsrf), ("name", name), ("tier", tier), ("scope", scope), ("slot", sid)]
        check "admin can create a checked invitation" (status response == 303)
        registry <- listInvitations bookings
        case filter ((== name) . Inv.invitationReferrer) registry of
          [invitation] -> pure invitation
          _ -> fail "Expected one persisted invitation."
      openInvite invitation = do
        let target = "/invite/" <> Inv.invitationTokenText (Inv.invitationToken invitation)
        page <- get (TE.encodeUtf8 target)
        let cookie = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders page))
        check "private invitation sends no-cache and no-referrer headers"
          (lookup "Referrer-Policy" (simpleHeaders page) == Just "no-referrer" && lookup "Cache-Control" (simpleHeaders page) == Just "private, no-store")
        pure (target, page, cookie)
      buyInvite target page cookie extras = request methodPost (TE.encodeUtf8 (target <> "/checkout"))
        [("Cookie", cookie), ("Origin", "null"), (hContentType, "application/x-www-form-urlencoded")] (form ([("csrf", tokenOf page)] <> extras))
      invitePayment code ident amount = rawEvent "payment_intent.succeeded" (JObj
        [("id", JStr ident), ("status", JStr "succeeded"), ("amount_received", JNum amount), ("currency", JStr "gbp")
        , ("metadata", JObj [("sww_code", JStr (T.unpack code)), ("sww_flow", JStr "invitation")])])
  badAdmin <- adminPost "/admin/invitations" [("csrf", "wrong"), ("name", "Invalid"), ("tier", "friend"), ("scope", "general")]
  check "invitation creation needs CSRF and makes no row on failure" (status badAdmin == 403)
  badOffer <- adminPost "/admin/invitations"
    [("csrf", adminCsrf), ("name", "Partner <A>"), ("ticketPrice", "69.999"), ("referralFee", "5.25"),
     ("scope", "event"), ("slot", slotIdOf later)]
  check "a rejected invitation keeps its escaped inviter, unrounded amounts and selected class"
    (status badOffer == 400 && all (`T.isInfixOf` textOf badOffer)
      ["value=\"Partner &lt;A&gt;\"", "value=\"69.999\"", "value=\"5.25\"", "value=\"event\" selected",
       "value=\"" <> slotIdOf later <> "\" selected"])
  beforeVenue <- listVenues venues
  badVenue <- adminPost "/admin/venues/save"
    [("id", "ukiyo"), ("name", "Studio <A>"), ("compass", "east"), ("notes", "Edited copy"),
     ("reservationRecipients", "invalid address")]
  afterVenue <- listVenues venues
  check "a rejected venue edit retains the submitted fields without changing the address book"
    (status badVenue == 400 && beforeVenue == afterVenue && all (`T.isInfixOf` textOf badVenue)
      ["id=\"venue-draft\"", "value=\"Studio &lt;A&gt;\"", "value=\"east\" selected", "Edited copy", "invalid address"])
  savedVenue <- adminPost "/admin/venues/save"
    [("csrf", adminCsrf), ("id", "ukiyo"), ("name", "UKIYO"), ("address", "8 Slingsby Place, London WC2E 9AB"),
     ("area", "Ukiyo, Covent Garden"), ("active", "on"), ("compass", "north-west")]
  storedVenues <- listVenues venues
  reloadedVenues <- listVenues =<< newVenueStore (dir </> "venues.json")
  venuesAdmin <- adminGet "/admin/venues"
  check "the admin sets a venue's compass point; it persists and is offered back"
    (status savedVenue == 200 && map vnCompass storedVenues == [Just CompassNorthWest] && map vnCompass reloadedVenues == [Just CompassNorthWest]
      && "<option value=\"north-west\" selected=\"selected\">" `T.isInfixOf` textOf venuesAdmin)

  -- Exercise permanent deletion through the authenticated route, rather than
  -- relying on a hidden button to protect enabled or previously used links.
  unusedInvite <- createInvite "UnusedInvitation" "friend" "general" ""
  let unusedAdminPath = "/admin/invitations/" <> Inv.invitationIdText (Inv.invitationId unusedInvite)
      unusedDeletePath = TE.encodeUtf8 (unusedAdminPath <> "/delete")
      unusedPublicPath = TE.encodeUtf8 ("/invite/" <> Inv.invitationTokenText (Inv.invitationToken unusedInvite))
  unusedDetail <- adminGet (TE.encodeUtf8 unusedAdminPath)
  check "invitation detail offers shared and personal PDF cards"
    (all (`T.isInfixOf` textOf unusedDetail) ["href=\"" <> unusedAdminPath <> "/invitation.pdf\"", "href=\"" <> unusedAdminPath <> "/personal.pdf\""])
  activeSnapshot <- BS.readFile (dir </> "bookings.json")
  unauthenticatedDelete <- request methodPost unusedDeletePath [(hContentType, "application/x-www-form-urlencoded")] (form [("csrf", adminCsrf)])
  check "knowing a delete URL and CSRF token cannot replace admin authentication" (status unauthenticatedDelete == 302)
  activeDelete <- adminPost unusedDeletePath [("csrf", adminCsrf)]
  check "a forged delete request for an enabled invitation is refused" (status activeDelete == 400)
  check "unauthenticated and enabled-link deletion leave all records unchanged" . (== activeSnapshot) =<< BS.readFile (dir </> "bookings.json")
  disabledUnused <- adminPost (TE.encodeUtf8 (unusedAdminPath <> "/enabled")) [("csrf", adminCsrf), ("enabled", "no")]
  check "an unused invitation can be disabled before deletion" (status disabledUnused == 303)
  disabledSnapshot <- BS.readFile (dir </> "bookings.json")
  deleteWithoutCsrf <- adminPost unusedDeletePath [("csrf", "wrong")]
  foreignDelete <- request methodPost unusedDeletePath
    [("Cookie", adminCookie), ("Origin", "https://elsewhere.example"), (hContentType, "application/x-www-form-urlencoded")]
    (form [("csrf", adminCsrf)])
  check "permanent deletion rejects invalid CSRF and explicit foreign origins"
    (status deleteWithoutCsrf == 403 && status foreignDelete == 403)
  check "rejected delete authority cannot change even an eligible invitation" . (== disabledSnapshot) =<< BS.readFile (dir </> "bookings.json")
  deletedUnused <- adminPost unusedDeletePath [("csrf", adminCsrf)]
  check "a valid disabled unused invitation delete returns to the registry"
    (status deletedUnused == 303 && lookup hLocation (simpleHeaders deletedUnused) == Just "/admin/invitations")
  check "permanently deleted invitation disappears from the registry" . (== Nothing) =<< lookupInvitation bookings (Inv.invitationToken unusedInvite)
  registryAfterDelete <- adminGet "/admin/invitations"
  check "deleted invitation is absent from the admin list"
    (status registryAfterDelete == 200 && not (unusedAdminPath `T.isInfixOf` textOf registryAfterDelete))
  absentDetail <- adminGet (TE.encodeUtf8 unusedAdminPath)
  absentPublic <- get unusedPublicPath
  absentExports <- traverse (adminGet . TE.encodeUtf8 . (unusedAdminPath <>) . ("/" <>)) ["invitation.pdf", "personal.pdf"]
  check "deleted invitation detail, public link and both PDF routes are gone"
    (status absentDetail == 404 && status absentPublic == 404 && all ((== 404) . status) absentExports)

  let customPost total fee = adminPost "/admin/invitations"
        [("csrf", adminCsrf), ("name", "Dentist"), ("ticketPrice", total), ("referralFee", fee), ("scope", "general")]
  check "operator can enter both amounts on the invitation form"
    (all (`T.isInfixOf` textOf adminPage) ["name=\"ticketPrice\"", "name=\"referralFee\""])
  invalidOffers <- traverse (uncurry customPost) [("0","0"),("70","70.01"),("70","-1"),("70.001","10"),("70","")]
  check "invalid amounts cannot create an offer" (all ((== 400) . status) invalidOffers)
  savedCustom <- customPost "70.00" "10"
  [custom] <- filter ((== "Dentist") . Inv.invitationReferrer) <$> listInvitations bookings
  (customPath, customPage, customCookie) <- openInvite custom
  check "guest sees the operator's total" (status savedCustom == 303 && "Buy a transferable ticket for £70" `T.isInfixOf` textOf customPage)
  customCheckout <- buyInvite customPath customPage customCookie [("ticketPrice","1"),("referralFee","69")]
  let customCode = codeOf customCookie
  customRequests <- filter ((== Just customCode) . lookup "metadata[sww_code]") <$> readIORef creates
  check "Stripe receives the saved £70 on the private product with a £10 referral"
    (status customCheckout == 303 && case customRequests of
      [params] -> all (\(key, val) -> lookup key params == Just val)
        [("line_items[0][price_data][unit_amount]","7000"),("line_items[0][price_data][currency]","gbp"),
         ("line_items[0][price_data][product]","prod_private"),("metadata[sww_fee_minor]","1000"),("line_items[0][quantity]","1")]
      _ -> False)
  let customSales store = filter ((== Inv.invitationId custom) . Inv.iaInvitationId . ipAttribution) <$> listInvitationPurchases store
  check "unpaid custom offer earns no fee" . null =<< customSales bookings
  _ <- signed (invitePayment customCode "pi_dentist" 7000)
  _ <- signed (invitePayment customCode "pi_dentist" 7000)
  reloadedCustom <- newBookingStore (dir </> "bookings.json")
  [sale] <- customSales reloadedCustom
  check "one £10 referral survives payment replay and restart"
    (ipPaidPrice sale == price GBP 70 && Inv.iaReferralFee (ipAttribution sale) == price GBP 10)

  partnerInvite <- createInvite "Partner" "partner" "general" ""
  (partnerPath, partnerPage, partnerCookie) <- openInvite partnerInvite
  check "general invitation explains choosing a date later and displays £75" ("75" `T.isInfixOf` textOf partnerPage && "date" `T.isInfixOf` textOf partnerPage)
  check "a general invitation offers only a transferable ticket with no date buttons"
    ("Buy a transferable ticket for £75" `T.isInfixOf` textOf partnerPage &&
     not ("name=\"slot\"" `T.isInfixOf` textOf partnerPage) &&
     not ("invitation-dates\"" `T.isInfixOf` textOf partnerPage))
  badCsrf <- request methodPost (TE.encodeUtf8 (partnerPath <> "/checkout")) [("Cookie", partnerCookie), (hContentType, "application/x-www-form-urlencoded")] (form [("csrf", "wrong")])
  check "invitation checkout needs its own attempt-bound CSRF" (status badCsrf == 403)
  partnerBought <- buyInvite partnerPath partnerPage partnerCookie [("price", "price_friend"), ("amount", "1"), ("tier", "friend")]
  check "one invitation POST reaches payment" (status partnerBought == 303)
  let partnerCode = codeOf partnerCookie
  partnerRequests <- filter ((== Just partnerCode) . lookup "metadata[sww_code]") <$> readIORef creates
  check "browser cannot alter offer scope, tier, price or referral fee" (case partnerRequests of
    [params] -> lookup "line_items[0][price]" params == Just "price_partner" && lookup "metadata[sww_fee_minor]" params == Just "500" && lookup "metadata[sww_scope]" params == Just "general" && lookup "line_items[0][quantity]" params == Just "1"
    _ -> False)
  _ <- buyInvite partnerPath partnerPage partnerCookie []
  check "repeated invitation clicks create one Stripe session" . ((== 1) . length . filter ((== Just partnerCode) . lookup "metadata[sww_code]")) =<< readIORef creates
  partnerPaid <- signed (invitePayment partnerCode "pi_invitation_partner" 7500)
  _ <- signed (invitePayment partnerCode "pi_invitation_partner" 7500)
  check "signed invitation payment is fulfilled without returning to site" (status partnerPaid == 200)
  partnerTickets <- filter ((== partnerCode) . tkCode) <$> listTickets bookings
  check "general invitation issues exactly one transferable unredeemed ticket" (case partnerTickets of [t] -> tkRedemption t == Nothing && tkSeats t == "1"; _ -> False)
  report <- listInvitationPurchases bookings
  check "dashboard records partner sale and £5 fee only once" (case filter ((== Inv.invitationId partnerInvite) . Inv.iaInvitationId . ipAttribution) report of
    [sale] -> ipPaidPrice sale == price GBP 75 && Inv.iaReferralFee (ipAttribution sale) == price GBP 5
    _ -> False)
  generalReturn <- get (path "/booking/" partnerCode "")
  check "general purchase return hands over its ordinary ticket" (status generalReturn == 200 && partnerCode `T.isInfixOf` textOf generalReturn)
  redeemedInvite <- request methodPost "/schedule" [(hContentType, "application/x-www-form-urlencoded")]
    (form [("code", partnerCode), ("name", "FriendOfPartner"), ("slot", slotIdOf later)])
  replayGeneral <- signed (invitePayment partnerCode "pi_invitation_partner" 7500)
  check "later gift redemption and delayed payment replay remain compatible" (status redeemedInvite == 303 && status replayGeneral == 200)

  friendInvite <- createInvite "Momo" "friend" "event" (slotIdOf later)
  savedFriendSnapshot <- BS.readFile (dir </> "bookings.json")
  -- Venue details may be completed after a link has already been shared.
  upsertVenue venues (Venue "ukiyo" "UKIYO" "8 Slingsby Place, London WC2E 9AB" "Ukiyo, Covent Garden" "" "" True [] Nothing)
  (friendPath, friendPage, friendCookie) <- openInvite friendInvite
  check "event invitation names its venue and gives the complete address"
    (all (`T.isInfixOf` textOf friendPage) ["Learn mochi making at UKIYO", "UKIYO, 8 Slingsby Place, London WC2E 9AB"])
  check "event invitation displays the date, year, time and authored class description"
    (all (`T.isInfixOf` textOf friendPage) ["Wed 9 Jan 2030", "19:00–21:00", slotDescription later])
  check "venue enrichment keeps the saved private URL and checkout action"
    (friendPath == "/invite/" <> Inv.invitationTokenText (Inv.invitationToken friendInvite) &&
     ("action=\"" <> friendPath <> "/checkout\"") `T.isInfixOf` textOf friendPage)
  check "rendering venue details does not rewrite the saved invitation token or terms" . (== savedFriendSnapshot) =<< BS.readFile (dir </> "bookings.json")
  friendBought <- buyInvite friendPath friendPage friendCookie [("slot", slotIdOf later)]
  check "event invitation goes directly to the chosen class payment" (status friendBought == 303)
  let friendCode = codeOf friendCookie
  friendRequests <- filter ((== Just friendCode) . lookup "metadata[sww_code]") <$> readIORef creates
  check "friend offer uses £65 dedicated price and zero referral fee" (case friendRequests of
    [params] -> lookup "line_items[0][price]" params == Just "price_friend" && lookup "metadata[sww_fee_minor]" params == Just "0" && lookup "metadata[sww_class_date]" params == Just (slotDate later)
    _ -> False)
  let friendAdminPath = "/admin/invitations/" <> Inv.invitationIdText (Inv.invitationId friendInvite)
  stopped <- adminPost (TE.encodeUtf8 (friendAdminPath <> "/enabled")) [("csrf", adminCsrf), ("enabled", "no")]
  check "admin can stop new purchases through a reusable link" (status stopped == 303)
  friendPaid <- signed (invitePayment friendCode "pi_invitation_friend" 6500)
  check "disabling a link preserves an existing paid promise" (status friendPaid == 200)
  friendTicket <- filter ((== friendCode) . tkCode) <$> listTickets bookings
  check "event invitation automatically books exactly that class" (case friendTicket of [t] -> maybe False ((== slotIdOf later) . redSlotId) (tkRedemption t); _ -> False)
  (_, stoppedPage, stoppedCookie) <- openInvite friendInvite
  deniedNew <- buyInvite friendPath stoppedPage stoppedCookie []
  check "disabled link exposes no checkout form and cannot start another purchase" (status deniedNew == 403 && not ("/checkout\"" `T.isInfixOf` textOf stoppedPage))
  _ <- adminPost (TE.encodeUtf8 (friendAdminPath <> "/enabled")) [("csrf", adminCsrf), ("enabled", "yes")]
  (_, reusablePage, reusableCookie) <- openInvite friendInvite
  reusable <- buyInvite friendPath reusablePage reusableCookie [("slot", slotIdOf later)]
  check "friends can share the same reusable invitation for a new single ticket" (status reusable == 303 && codeOf reusableCookie /= friendCode)
  detail <- adminGet (TE.encodeUtf8 friendAdminPath)
  check "admin detail shows the purchased ticket and payment reference" (friendCode `T.isInfixOf` textOf detail && "pi_invitation_friend" `T.isInfixOf` textOf detail)
  let reusedCode = codeOf reusableCookie
  openCheckout <- request methodGet (path "/checkout/" reusedCode "") [("Cookie", reusableCookie)] ""
  cancelledInvite <- request methodPost (path "/checkout/" reusedCode "/cancel") [("Cookie", reusableCookie), ("Origin", "null"), (hContentType, "application/x-www-form-urlencoded")] (form [("csrf", tokenOf openCheckout)])
  check "cancelling from original browser returns to its invitation" (status cancelledInvite == 303 && lookup hLocation (simpleHeaders cancelledInvite) == Just (TE.encodeUtf8 friendPath))
  bareCode <- get (path "/checkout/" reusedCode "")
  check "short checkout code does not reveal the reusable invitation capability" (not (Inv.invitationTokenText (Inv.invitationToken friendInvite) `T.isInfixOf` textOf bareCode))
  _ <- adminPost (TE.encodeUtf8 (friendAdminPath <> "/enabled")) [("csrf", adminCsrf), ("enabled", "no")]
  historySnapshot <- BS.readFile (dir </> "bookings.json")
  referencedDelete <- adminPost (TE.encodeUtf8 (friendAdminPath <> "/delete")) [("csrf", adminCsrf)]
  check "disabled invitations with paid or released checkout history cannot be deleted" (status referencedDelete == 400)
  check "refused history deletion preserves all tickets, holds, invitations and reporting" . (== historySnapshot) =<< BS.readFile (dir </> "bookings.json")
  retainedDetail <- adminGet (TE.encodeUtf8 friendAdminPath)
  check "historical invitation remains available to the administrator" (status retainedDetail == 200)

  -- Promote only the nominated event at 7/8. Exactly when its final place is
  -- taken, the same URL offers three later dates with direct checkout buttons.
  let sold = first {slotDate = "2031-02-01", slotCap = 8}
      next = sold {slotDate = "2031-02-08", slotCap = 1, slotTaken = 0}
      third = next {slotDate = "2031-02-15"}
      fourth = next {slotDate = "2031-02-22"}
      fifth = next {slotDate = "2031-03-01"}
      fallbackSite = siteData {sitePages = [PageSpec "/classes" "Classes" [scheduleClass Nothing Nothing 0 [sold, next, third, fourth, fifth]]]}
  _ <- modifySite site (const fallbackSite)
  soldCode <- newTicketCode bookings
  _ <- issueTicket bookings "pi_sold_fixture" soldCode "Existing ticket" "7"
  soldBooking <- redeemTicket bookings [sold] 0 soldCode "Existing guest" (slotIdOf sold)
  check "fallback fixture reserves seven of eight original places" (case soldBooking of Right _ -> True; _ -> False)
  fallbackInvite <- createInvite "FallbackFriend" "friend" "event" (slotIdOf sold)
  immutableInvite <- lookupInvitation bookings (Inv.invitationToken fallbackInvite)
  let dateButton sid = "name=\"slot\" value=\"" <> sid <> "\""
  (promotedPath, promotedPage, promotedCookie) <- openInvite fallbackInvite
  check "at 7/8 the invitation sells only the promoted date and does not advertise alternatives"
    (dateButton (slotIdOf sold) `T.isInfixOf` textOf promotedPage &&
     T.count "name=\"slot\"" (textOf promotedPage) == 1 &&
     not ("invitation-dates\"" `T.isInfixOf` textOf promotedPage))
  forgedAlternative <- buyInvite promotedPath promotedPage promotedCookie [("slot", slotIdOf next)]
  check "a forged alternative checkout is refused while the promoted date has room" (status forgedAlternative == 409)
  check "a refused early alternative creates no hold" . (== Nothing) =<< lookupCheckoutHold bookings (codeOf promotedCookie)
  lastCode <- newTicketCode bookings
  _ <- issueTicket bookings "pi_final_original" lastCode "Final original place" "1"
  lastBooking <- redeemTicket bookings [sold] 0 lastCode "Final guest" (slotIdOf sold)
  check "fallback fixture fills the eighth original place" (case lastBooking of Right _ -> True; _ -> False)
  (fallbackPath, fallbackPage, fallbackCookie) <- openInvite fallbackInvite
  (_, rivalPage, rivalCookie) <- openInvite fallbackInvite
  check "sold date presents exactly three next available direct checkout buttons"
    (all (`T.isInfixOf` textOf fallbackPage) (map (dateButton . slotIdOf) [next, third, fourth]) &&
     not (dateButton (slotIdOf sold) `T.isInfixOf` textOf fallbackPage) &&
     not (dateButton (slotIdOf fifth) `T.isInfixOf` textOf fallbackPage) &&
     T.count ">Book for £65</button>" (textOf fallbackPage) == 3)
  fallbackBought <- buyInvite fallbackPath fallbackPage fallbackCookie [("slot", slotIdOf next), ("amount", "1")]
  check "one alternative date click redirects straight to Stripe" (status fallbackBought == 303 && maybe False ("https://checkout.stripe.com/" `BS.isPrefixOf`) (lookup hLocation (simpleHeaders fallbackBought)))
  changedChoice <- buyInvite fallbackPath fallbackPage fallbackCookie [("slot", slotIdOf third)]
  check "a different date click cannot silently resume the previous date" (status changedChoice == 409 && not (maybe False ("https://checkout.stripe.com/" `BS.isPrefixOf`) (lookup hLocation (simpleHeaders changedChoice))))
  rivalBought <- buyInvite fallbackPath rivalPage rivalCookie [("slot", slotIdOf next)]
  check "a stale last-seat click returns fresh available buttons without silently changing dates"
    (status rivalBought == 409 && not (dateButton (slotIdOf next) `T.isInfixOf` textOf rivalBought) && dateButton (slotIdOf fifth) `T.isInfixOf` textOf rivalBought)
  check "rejected stale selection creates no hold" . (== Nothing) =<< lookupCheckoutHold bookings (codeOf rivalCookie)
  let fallbackCode = codeOf fallbackCookie
  fallbackRequests <- filter ((== Just fallbackCode) . lookup "metadata[sww_code]") <$> readIORef creates
  check "fallback retains the friend price and original invitation attribution with the selected date" (case fallbackRequests of
    [params] -> lookup "line_items[0][price]" params == Just "price_friend" && lookup "metadata[sww_class_date]" params == Just (slotDate next) && lookup "metadata[sww_fee_minor]" params == Just "0"
    _ -> False)
  _ <- signed (invitePayment fallbackCode "pi_fallback" 6500)
  fallbackTickets <- filter ((== fallbackCode) . tkCode) <$> listTickets bookings
  check "payment books the explicitly selected alternative" (case fallbackTickets of [ticket] -> maybe False ((== slotIdOf next) . redSlotId) (tkRedemption ticket); _ -> False)
  check "fallback checkout never changes the invitation URL or saved terms" . (== immutableInvite) =<< lookupInvitation bookings (Inv.invitationToken fallbackInvite)
  _ <- modifySite site (const fallbackSite {sitePages = [PageSpec "/classes" "Classes" [scheduleClass Nothing Nothing 0 [sold {slotCap = 9}, next, third, fourth, fifth]]]})
  (_, reopenedPage, reopenedCookie) <- openInvite fallbackInvite
  check "when the promoted event has room again the alternatives disappear"
    (dateButton (slotIdOf sold) `T.isInfixOf` textOf reopenedPage && T.count "name=\"slot\"" (textOf reopenedPage) == 1)
  staleAlternative <- buyInvite fallbackPath reopenedPage reopenedCookie [("slot", slotIdOf third)]
  check "reopened original rejects a valid-authority stale alternative" (status staleAlternative == 409)
  check "reopened event refusal creates no hold" . (== Nothing) =<< lookupCheckoutHold bookings (codeOf reopenedCookie)
  generalDates <- createInvite "GeneralDates" "partner" "general" ""
  (generalDatesPath, generalDatesPage, generalDatesCookie) <- openInvite generalDates
  generalDatedBuy <- buyInvite generalDatesPath generalDatesPage generalDatesCookie [("slot", slotIdOf third)]
  check "general invitations cannot start a dated checkout through a forged button" (status generalDatedBuy == 409 && not ("name=\"slot\"" `T.isInfixOf` textOf generalDatesPage))
  check "refused general dated checkout creates no hold" . (== Nothing) =<< lookupCheckoutHold bookings (codeOf generalDatesCookie)
  check "new public invitation presentation contains no middle dots" (not ("·" `T.isInfixOf` textOf fallbackPage))
  bookingAdmin <- adminGet "/admin/bookings"
  let formCsrf = tokenOf bookingAdmin
      cancelSold s = adminPost "/admin/bookings/cancel-sold" [("csrf",formCsrf),("slot",slotIdOf s)]
      verify c = adminPost "/admin/bookings/refund" [("csrf",formCsrf),("ticket",c)]
  beforeCancel <- verify ordinaryCode
  closed <- cancelSold first
  cancelledPage <- get (path "/booking/" ordinaryCode "")
  cancelledIcs <- get (path "/booking/" ordinaryCode "/calendar.ics")
  check "only cancelled bookings enter refund review and stop confirming attendance"
    (status beforeCancel == 409 && status closed == 200 && "Your class has been cancelled" `T.isInfixOf` textOf cancelledPage && status cancelledIcs == 404)
  pendingRefund <- verify ordinaryCode
  check "pending refunds issue no offer" (status pendingRefund == 409)
  writeIORef refunded True
  confirmed <- verify ordinaryCode
  _ <- verify ordinaryCode
  replacementRequests <- readIORef linkRequests
  check "a repeated full refund check reuses one Stripe URL and preserves the replacement entitlement"
    (status confirmed == 200 && "https://buy.stripe.com/test_Example" `T.isInfixOf` textOf confirmed && case replacementRequests of
      [fields] -> lookup "restrictions[completed_sessions][limit]" fields == Just "1" &&
        lookup "line_items[0][price_data][unit_amount]" fields == Just "7200" &&
        lookup "payment_intent_data[metadata][sww_seats]" fields == Just "1"
      _ -> False)
  case replacementRequests of
    [fields] | Just c <- lookup "payment_intent_data[metadata][sww_code]" fields -> do
      let replacementEvent n = rawEvent "payment_intent.succeeded" (JObj
            [("id",JStr "pi_replacement"),("status",JStr "succeeded"),("amount_received",JNum n),("currency",JStr "gbp"),
             ("metadata",JObj [("sww_code",JStr (T.unpack c)),("sww_flow",JStr "compensation")])])
      wrong <- signed (replacementEvent 1)
      paidOnce <- signed (replacementEvent 7200)
      repeatedPaid <- signed (replacementEvent 7200)
      newTickets <- filter ((== c) . tkCode) <$> listTickets bookings
      check "the signed replacement payment issues exactly one transferable ticket for the promised amount"
        (map status [wrong,paidOnce,repeatedPaid] == [503,200,200] && case newTickets of
          [t] -> tkRedemption t == Nothing && tkSeats t == "1"; _ -> False)
    _ -> fail "Stripe replacement request did not contain the ticket reference."
  _ <- cancelSold next
  let changeRate p = adminPost "/admin/bookings/discount" [("csrf",formCsrf),("percent",p)]
  badRate <- changeRate "130"
  newRate <- changeRate "20"
  discounted <- verify fallbackCode
  doubleOffer <- verify doubleCode
  _ <- verify ordinaryCode
  allLinks <- readIORef linkRequests
  check "the owner can change future full-price discounts while invitation buyers retain their fare"
    (map status [badRate,newRate,discounted,doubleOffer] == [400,200,200,200] &&
     "discounted price you originally paid" `T.isInfixOf` textOf discounted &&
     map (lookup "line_items[0][price_data][unit_amount]") allLinks == map Just ["12000","6500","7200"])
  restored <- newBookingStore (dir </> "bookings.json")
  restoredTickets <- listTickets restored
  check "the configured rate survives restart" . (== 20) . discountPercent =<< getDiscount restored
  check "restart retains cancellation and the original compensation link" (classCancelled restoredTickets (slotIdOf first) &&
    any (\t -> case tkCancellation t of CompensationLink _ url -> url == "https://buy.stripe.com/test_Example"; _ -> False) restoredTickets)
  let session discount = JObj [("payment_intent", JStr "pi_paid"), ("payment_status", JStr "paid"),("currency",JStr "gbp"),
                               ("amount_total", JNum 8000), ("amount_subtotal",JNum 8000), ("total_details",JObj [("amount_discount",JNum discount)])]
      refunds state qty = JObj [("has_more",JBool False),("data",JArr [JObj [("status",JStr state),("amount",JNum qty),("currency",JStr "gbp"),("payment_intent",JStr "pi_paid")]])]
      match d st n = refundEvidence True "pi_paid" (session d) (refunds st n)
  check "Stripe evidence distinguishes full, partial, pending and promotional purchases"
    (match 0 "succeeded" 8000 == Right (FullyRefunded (FullFare (price GBP 80))) &&
     match 100 "succeeded" 8000 == Right (FullyRefunded (DiscountFare (price GBP 80))) &&
     match 0 "succeeded" 4000 == Right NotFullyRefunded && match 0 "pending" 8000 == Right NotFullyRefunded)
  either (fail . T.unpack) pure =<< modifySite site (const siteData)
  let newClass = first {slotDate = "2031-04-09", slotDescription = "Spring wagashi"}
      create cookie csrf s = request methodPost "/admin/bookings/create"
        [("Cookie", cookie), (hContentType,"application/x-www-form-urlencoded")]
        (form [("csrf",csrf),("date",slotDate s),("start",slotStart s),("end",slotEnd s),
               ("area",slotArea s),("capacity",T.pack (show (slotCap s))),("description",slotDescription s)])
      saveClass = create adminCookie formCsrf
  check "bookings exposes the create form" ("action=\"/admin/bookings/create\"" `T.isInfixOf` textOf bookingAdmin)
  noAdmin <- create "" formCsrf newClass
  noToken <- create adminCookie "" newClass
  badDay <- saveClass newClass {slotDate = "2031-02-29"}
  badTime <- saveClass newClass {slotEnd = slotStart newClass}
  noPlaces <- saveClass newClass {slotCap = 0}
  noArea <- saveClass newClass {slotArea = ""}
  pastClass <- saveClass past {slotDate = "2020-02-20"}
  check "only an authenticated admin can create a valid future class, and invalid drafts keep their name"
    (map status [noAdmin,noToken,badDay,badTime,noPlaces,noArea,pastClass] == [302,403,400,400,400,400,409] &&
     slotDescription newClass `T.isInfixOf` textOf badDay)
  (attempt1,attempt2) <- concurrently (saveClass newClass) (saveClass newClass)
  check "concurrent creations publish one date" (map status [attempt1,attempt2] `elem` [[303,409],[409,303]])
  savedSite <- either fail readSite =<< newSiteStore (dir </> "site.json") dir
  publicClasses <- get "/classes"
  check "the new class survives restart and appears on the public booking page"
    (filter ((== slotIdOf newClass) . slotIdOf) (siteSlots savedSite) == [newClass] &&
     all (`T.isInfixOf` textOf publicClasses) [slotIdOf newClass,slotDescription newClass])
  student <- newCookie
  checkout <- book student newClass single
  check "students can buy a place in the newly created class"
    (status checkout == 303 && maybe False (BS.isPrefixOf "https://checkout.stripe.com/") (lookup hLocation (simpleHeaders checkout)))
  -- Gifts: a catalogue ticket bought through the same held checkout as a
  -- booked class, landing on its printable voucher once Stripe confirms.
  voucher <- either (fail . T.unpack) pure (parseVoucherTemplate "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"210mm\" height=\"148mm\"><text>{{for}}</text><text>{{from}}</text><text>{{note}}</text><text>{{code}}</text></svg>")
  giftApp <- scottyApp (swwApp env {aeGiftVoucher = Just voucher})
  let giftRequest method requestPath headers body = runSession (srequest (SRequest ((setPath defaultRequest requestPath) {requestMethod = method, requestHeaders = headers}) body)) giftApp
      buy cookie item = giftRequest methodPost (TE.encodeUtf8 ("/buy/" <> ciPriceId item)) [("Cookie", cookie), (hContentType, "application/x-www-form-urlencoded")] ""
      printVoucher code headers fields = giftRequest methodPost (path "/gift/" code "/voucher.pdf") ((hContentType, "application/x-www-form-urlencoded") : headers) (form fields)
      giftPage code = giftRequest methodGet (path "/gift/" code "") [] ""
      giftPayment code ident amount = rawEvent "payment_intent.succeeded" (JObj
        [("id", JStr ident), ("status", JStr "succeeded"), ("amount_received", JNum amount), ("currency", JStr "gbp")
        , ("metadata", JObj [("sww_code", JStr (T.unpack code)), ("sww_flow", JStr "gift")])])
      ticketsWith code = filter ((== code) . tkCode) <$> listTickets bookings
  noAttempt <- buy "" double
  check "a gift purchase needs the page's signed attempt" (status noAttempt == 400)
  buyer <- newCookie
  let gift = codeOf buyer
  giftBought <- buy buyer double
  check "Buy opens Stripe's checkout" (status giftBought == 303 && maybe False (BS.isPrefixOf "https://checkout.stripe.com/") (lookup hLocation (simpleHeaders giftBought)))
  pressedAgain <- buy buyer double
  check "pressing Buy again reuses the same checkout"
    (status pressedAgain == 303 && lookup hLocation (simpleHeaders pressedAgain) == lookup hLocation (simpleHeaders giftBought))
  otherGift <- buy buyer single
  check "a different gift waits for the open checkout" (status otherGift == 409)
  giftCreates <- filter ((== Just gift) . lookup "metadata[sww_code]") <$> readIORef creates
  giftParameters <- case giftCreates of
    [one] -> pure one
    _ -> fail "The gift checkout must be created exactly once."
  check "the gift checkout sells the catalogue price itself"
    (lookup "line_items[0][price]" giftParameters == Just "price_double" && lookup "line_items[0][quantity]" giftParameters == Just "1")
  check "Stripe returns the buyer to the voucher page; cancelling returns to the checkout"
    (lookup "success_url" giftParameters == Just ("https://okashi-school.com/gift/" <> gift) &&
     lookup "cancel_url" giftParameters == Just ("https://okashi-school.com/checkout/" <> gift))
  check "Stripe's receipt carries the voucher link and nothing else"
    (lookup "payment_intent_data[description]" giftParameters == Just ("Fill in your gift voucher: https://okashi-school.com/gift/" <> gift))
  check "the payment is marked as a gift for the webhook, with the product's places"
    (lookup "payment_intent_data[metadata][sww_flow]" giftParameters == Just "gift" && lookup "payment_intent_data[metadata][sww_seats]" giftParameters == Just "2")
  waiting <- giftPage gift
  check "before payment the voucher page waits for Stripe"
    (status waiting == 200 && "Confirming your purchase" `T.isInfixOf` textOf waiting && lookup "Refresh" (simpleHeaders waiting) == Just "2")
  early <- printVoucher gift [] [("for", "Ann")]
  check "no voucher prints before payment" (lookup hContentType (simpleHeaders early) /= Just "application/pdf" && "Confirming your purchase" `T.isInfixOf` textOf early)
  atomicModifyIORef' sessions (\existing -> (M.adjust (\s -> s {dsState = SessionPaid "pi_gift_voucher" (price GBP 150)}) gift existing, ()))
  landed <- giftPage gift
  check "after payment the buyer lands on the voucher, its code filled in"
    (status landed == 200 && all (`T.isInfixOf` textOf landed) ["<tspan data-slot=\"code\">" <> gift <> "</tspan>", "name=\"for\"", "name=\"from\"", "name=\"note\"", "Download PDF"])
  check "the voucher page sends no referrer and carries no analytics"
    (lookup "Referrer-Policy" (simpleHeaders landed) == Just "no-referrer" && not ("sendBeacon" `T.isInfixOf` textOf landed))
  paidGifts <- ticketsWith gift
  check "the gift is an ordinary two-person ticket for whoever holds the code"
    (case paidGifts of [t] -> tkSeats t == "2" && tkRedemption t == Nothing && tkPaymentRef t == "pi_gift_voucher"; _ -> False)
  lateWebhook <- signed (giftPayment gift "pi_gift_voucher" 15000)
  afterWebhook <- ticketsWith gift
  check "a later gift webhook is accepted without a second ticket" (status lateWebhook == 200 && length afterWebhook == 1)
  checkoutAfter <- giftRequest methodGet (path "/checkout/" gift "") [] ""
  check "the paid checkout continues to the voucher, not to a booking"
    (status checkoutAfter == 303 && lookup hLocation (simpleHeaders checkoutAfter) == Just (path "/gift/" gift ""))
  emoji <- printVoucher gift [] [("for", "Ann"), ("from", "Sam"), ("note", "Happy+birthday+%F0%9F%8E%82")]
  check "a line the voucher cannot print is refused, keeping what was typed"
    (status emoji == 400 && all (`T.isInfixOf` textOf emoji) ["cannot print", "value=\"Ann\"", "value=\"Sam\""])
  foreignForm <- printVoucher gift [("Origin", "https://attacker.example")] [("for", "Ann")]
  check "another website cannot use the voucher printer" (status foreignForm == 403)
  printed <- printVoucher gift [("Origin", "null")] [("for", "Ann"), ("from", "Sam"), ("note", "")]
  case (status printed, lookup hLocation (simpleHeaders printed)) of
    (303, Just location) -> do
      check "the PDF downloads from an ordinary address carrying no typed words"
        (path "/gift/" gift "/voucher/" `BS.isPrefixOf` location && TE.encodeUtf8 ("/gift-voucher-" <> gift <> ".pdf") `BS.isSuffixOf` location
          && not ("Ann" `BS.isInfixOf` location))
      firstFetch <- giftRequest methodGet location [] ""
      secondFetch <- giftRequest methodGet location [] ""
      check "the download is a real A4 PDF that can be fetched again, as phones do to save it"
        (all ((== 200) . status) [firstFetch, secondFetch]
          && lookup hContentType (simpleHeaders firstFetch) == Just "application/pdf"
          && "%PDF-" `BL.isPrefixOf` simpleBody firstFetch && simpleBody firstFetch == simpleBody secondFetch
          && lookup "Content-Disposition" (simpleHeaders firstFetch) == Just (TE.encodeUtf8 ("attachment; filename=\"gift-voucher-" <> gift <> ".pdf\"")))
      let token = BC.takeWhile (/= '/') (BS.drop (BS.length (path "/gift/" gift "/voucher/")) location)
      otherFile <- giftRequest methodGet (path "/gift/" gift "/voucher/" <> token <> "/other.pdf") [] ""
      foreignVoucher <- giftRequest methodGet (path "/gift/" "ZZZZ-9999" "/voucher/" <> token <> TE.encodeUtf8 "/gift-voucher-ZZZZ-9999.pdf") [] ""
      guessed <- giftRequest methodGet (path "/gift/" gift "/voucher/" <> "00000000000000000000000000000000" <> TE.encodeUtf8 ("/gift-voucher-" <> gift <> ".pdf")) [] ""
      check "a download address works only for its own voucher and token"
        (all ((== 404) . status) [otherFile, foreignVoucher, guessed] && "has expired" `T.isInfixOf` textOf guessed)
    (500, _) -> check "a voucher that could not be rendered says so and keeps what was typed"
      ("couldn't make the" `T.isInfixOf` textOf printed && "value=\"Ann\"" `T.isInfixOf` textOf printed)
    _ -> fail "Download PDF must lead to the PDF or explain why it could not"
  -- The webhook can also arrive first; the return page then finds the ticket.
  secondBuyer <- newCookie
  let secondGift = codeOf secondBuyer
  _ <- buy secondBuyer single
  earlyWebhook <- signed (giftPayment secondGift "pi_gift_first" 8000)
  firstLanding <- giftPage secondGift
  check "a gift confirmed by the webhook first lands on its voucher"
    (status earlyWebhook == 200 && status firstLanding == 200 && ("<tspan data-slot=\"code\">" <> secondGift <> "</tspan>") `T.isInfixOf` textOf firstLanding)
  redeemed <- request methodPost "/schedule" [(hContentType, "application/x-www-form-urlencoded")] (form [("code", secondGift), ("name", "Ann"), ("slot", slotIdOf later)])
  usedGift <- giftPage secondGift
  check "a gift already used for a class continues to its booking"
    (status redeemed == 303 && status usedGift == 303 && lookup hLocation (simpleHeaders usedGift) == Just (path "/booking/" secondGift ""))
  plainGift <- get (path "/gift/" secondGift "")
  missing <- giftPage "ZZZZ-9999"
  check "an unknown gift link is not found" (status missing == 404 && status plainGift == 303)
  -- The owner's £1 test: a rotating secret link through the same checkout.
  links <- openTestLinks (dir </> "gift-test-link")
  firstToken <- currentTestToken links
  sameToken <- currentTestToken =<< openTestLinks (dir </> "gift-test-link")
  check "the test link is a long secret that survives a restart" (firstToken == sameToken && T.length firstToken == 48)
  testApp <- scottyApp (swwApp env {aeGiftVoucher = Just voucher, aeGiftTestLinks = Just links, aeGiftTestPrice = pure (Right (TestGiftPrice "price_gift_test" "Gift voucher test" (price GBP 1)))})
  let testRequest method requestPath headers body = runSession (srequest (SRequest ((setPath defaultRequest requestPath) {requestMethod = method, requestHeaders = headers}) body)) testApp
      testLink token = TE.encodeUtf8 ("/gift-test/" <> token)
      startTest cookie token = testRequest methodPost (testLink token) [("Cookie", cookie), (hContentType, "application/x-www-form-urlencoded"), ("Origin", "null")] ""
  wrongLink <- testRequest methodGet (testLink "0000") [] ""
  check "an unknown test link is not found" (status wrongLink == 404)
  opened <- testRequest methodGet (testLink firstToken) [] ""
  let tester = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders opened))
      testCode = codeOf tester
  check "the test link continues straight to payment, sending no referrer"
    (status opened == 200 && "document.getElementById('sww-gift-test').submit();" `T.isInfixOf` textOf opened
      && "sww_booking=" `BS.isPrefixOf` tester && lookup "Referrer-Policy" (simpleHeaders opened) == Just "no-referrer")
  unspent <- currentTestToken links
  check "opening the link alone does not spend it" (unspent == firstToken)
  paying <- startTest tester firstToken
  rotated <- currentTestToken links
  check "starting the test checkout opens Stripe and replaces the link"
    (status paying == 303 && maybe False (BS.isPrefixOf "https://checkout.stripe.com/") (lookup hLocation (simpleHeaders paying)) && rotated /= firstToken)
  rotatedOnDisk <- currentTestToken =<< openTestLinks (dir </> "gift-test-link")
  check "the replacement link is saved" (rotatedOnDisk == rotated)
  pressedTwice <- startTest tester firstToken
  check "a second press from the same browser resumes its checkout"
    (status pressedTwice == 303 && lookup hLocation (simpleHeaders pressedTwice) == lookup hLocation (simpleHeaders paying))
  someoneElse <- newCookie
  reused <- startTest someoneElse firstToken
  check "a used link buys nothing for anyone else" (status reused == 404 && "has been used" `T.isInfixOf` textOf reused)
  testCreates <- filter ((== Just testCode) . lookup "metadata[sww_code]") <$> readIORef creates
  testParameters <- case testCreates of
    [one] -> pure one
    _ -> fail "The test checkout must be created exactly once."
  check "the test sells the private £1 price through the gift request"
    (lookup "line_items[0][price]" testParameters == Just "price_gift_test"
      && lookup "payment_intent_data[metadata][sww_flow]" testParameters == Just "gift"
      && lookup "payment_intent_data[metadata][sww_seats]" testParameters == Just "0"
      && lookup "success_url" testParameters == Just ("https://okashi-school.com/gift/" <> testCode)
      && lookup "payment_intent_data[description]" testParameters == Just ("Fill in your gift voucher: https://okashi-school.com/gift/" <> testCode))
  atomicModifyIORef' sessions (\existing -> (M.adjust (\s -> s {dsState = SessionPaid "pi_gift_test" (price GBP 1)}) testCode existing, ()))
  testLanding <- testRequest methodGet (path "/gift/" testCode "") [] ""
  check "the paid test lands on the same voucher page"
    (status testLanding == 200 && ("<tspan data-slot=\"code\">" <> testCode <> "</tspan>") `T.isInfixOf` textOf testLanding)
  classAttempt <- request methodPost "/schedule" [(hContentType, "application/x-www-form-urlencoded")] (form [("code", testCode), ("name", "Ann"), ("slot", slotIdOf later)])
  check "a test voucher is never valid for a class" (status classAttempt == 400 && "test purchase" `T.isInfixOf` textOf classAttempt)
  testBooking <- testRequest methodGet (path "/booking/" testCode "") [] ""
  check "a test voucher's booking link opens its voucher"
    (status testBooking == 303 && lookup hLocation (simpleHeaders testBooking) == Just (path "/gift/" testCode ""))
  ownerLogin <- testRequest methodPost "/admin/login" [(hContentType, "application/x-www-form-urlencoded")] (form [("password", "fixture-password")])
  let owner = maybe "" (BC.takeWhile (/= ';')) (lookup "Set-Cookie" (simpleHeaders ownerLogin))
  shop <- testRequest methodGet "/admin/stripe" [("Cookie", owner)] ""
  check "the admin shows the current test link, never a used one"
    (status shop == 200 && ("/gift-test/" <> rotated) `T.isInfixOf` textOf shop && not (firstToken `T.isInfixOf` textOf shop))
  restarted <- newBookingStore (dir </> "bookings.json")
  savedTest <- lookupCheckoutHold restarted testCode
  stillRefused <- redeemTicket restarted slots 0 testCode "Ann" (slotIdOf later)
  check "a test checkout stays a test across a restart"
    (fmap checkoutPurpose savedTest == Just TestGift && either (== TestOnly) (const False) stillRefused)
  let testPrice amount purpose seats visibility = JObj
        [("id", JStr "price_gift_test"), ("active", JBool True), ("type", JStr "one_time"), ("billing_scheme", JStr "per_unit")
        , ("currency", JStr "gbp"), ("unit_amount", JNum amount)
        , ("product", JObj [("id", JStr "prod_okashi_gift_test_v1"), ("active", JBool True), ("name", JStr "Gift voucher test")
          , ("metadata", JObj [("sww_purpose", JStr purpose), ("sww_seats", JStr seats), ("sww_visibility", JStr visibility)])])]
      accepted = either (const False) (const True) . validateTestGiftPrice "price_gift_test"
  check "only a private £1 test price for no places is accepted"
    (accepted (testPrice 100 "gift-test" "0" "private")
      && not (any accepted [testPrice 8000 "gift-test" "0" "private", testPrice 100 "invitation" "0" "private", testPrice 100 "gift-test" "1" "private", testPrice 100 "gift-test" "0" "public"]))
  parserChecks
  priceCatalogChecks
  invitationPriceChecks
  putStrLn "Direct checkout HTTP, invitation deletion, webhook, recovery, gift compatibility and parser checks passed."

parserChecks :: IO ()
parserChecks = do
  let prefixedVenue = Venue "ukiyo" "UKIYO" "UKIYO, 8 Slingsby Place, London WC2E 9AB" "Covent Garden" "" "" True [] Nothing
  check "an address already starting with its venue name receives no duplicate prefix"
    (venueLocation [prefixedVenue] "Covent Garden" == "UKIYO, 8 Slingsby Place, London WC2E 9AB")
  -- Reduced schema from actual Stripe sandbox responses, with synthetic ids,
  -- reference and URL. No ephemeral checkout capability enters the repository.
  let session state paymentStatus intent url = JObj
        [("id", JStr "cs_test_fixture"), ("status", JStr state), ("payment_status", JStr paymentStatus)
        , ("payment_intent", intent), ("amount_total", JNum 8000), ("currency", JStr "gbp")
        , ("expires_at", JNum 1900000000), ("url", url), ("livemode", JBool False)
        , ("metadata", JObj [("sww_flow", JStr "dated"), ("sww_code", JStr "AAAA-2222")])]
      wrapped object = TE.encodeUtf8 (T.pack (encode (JObj [("data", JObj [("object", object)])])))
      parsed state = directSessionOf (wrapped state)
  check "Stripe open sessions accept a null PaymentIntent before payment" (maybe False (\s -> case dsState s of SessionOpen _ -> True; _ -> False) (parsed (session "open" "unpaid" JNull (JStr "https://checkout.stripe.com/test/fixture"))))
  check "Stripe expired sessions accept a null URL and PaymentIntent" (maybe False ((== SessionExpired) . dsState) (parsed (session "expired" "unpaid" JNull JNull)))
  check "completed unpaid sessions retain capacity rather than claiming payment" (maybe False ((== SessionUnpaidComplete) . dsState) (parsed (session "complete" "unpaid" JNull JNull)))
  check "paid sessions preserve the exact payment amount and currency" (maybe False ((== SessionPaid "pi_fixture" (price GBP 80)) . dsState) (parsed (session "complete" "paid" (JStr "pi_fixture") JNull)))
  check "a hostile checkout redirect URL is rejected" (parsed (session "open" "unpaid" JNull (JStr "https://attacker.example/pay")) == Nothing)
  let actualPath = "/Users/sweater/.local/state/okashi-direct-booking-20261031/stripe-sandbox-session.json"
  actualExists <- doesFileExist actualPath
  when actualExists $ do
    bytes <- BS.readFile actualPath
    actual <- either fail pure (decode (T.unpack (TE.decodeUtf8 bytes)))
    mapM_ (\key -> case actual .:? key of
      Nothing -> fail "The optional sandbox evidence is missing a response."
      Just response -> check "actual Stripe sandbox response matches the production session parser" (directSessionOf (wrapped response) /= Nothing)) ["created", "retrieved", "expired", "readback"]

priceCatalogChecks :: IO ()
priceCatalogChecks = do
  let productObject active defaultPrice seats = JObj
        [("name", JStr "Gift class ticket"), ("active", JBool active), ("default_price", defaultPrice)
        , ("description", JStr "Choose your date later; tickets can be given to a friend.")
        , ("images", JArr [JStr "https://example.invalid/class.jpg"])
        , ("metadata", JObj [("sww_seats", JStr seats)])]
      priceObject ident amount currency active kind productObject' = JObj
        [("id", JStr ident), ("unit_amount", JNum amount), ("currency", JStr currency)
        , ("active", JBool active), ("type", JStr kind), ("product", productObject')]
      ordinary ident amount = priceObject ident amount "gbp" True "one_time" (productObject True (JStr ident) "1")
      parsePage hasMore entries = parsePriceCatalogJSON (encode (JObj [("has_more", JBool hasMore), ("data", JArr entries)]))
      single = ordinary "price_single" 8000
      double = priceObject "price_double" 15000 "gbp" True "one_time" (productObject True (JStr "price_double") "2")
      ignored =
        [ priceObject "price_old" 7000 "gbp" True "one_time" (productObject True (JStr "price_single") "1")
        , priceObject "price_archived_product" 8000 "gbp" True "one_time" (productObject False (JStr "price_archived_product") "1")
        , priceObject "price_archived_price" 8000 "gbp" False "one_time" (productObject True (JStr "price_archived_price") "1")
        , priceObject "price_recurring" 8000 "gbp" True "recurring" (productObject True (JStr "price_recurring") "1")
        , priceObject "price_inline" 8000 "gbp" True "one_time" (productObject True JNull "1")
        , priceObject "price_unknown_currency" 8000 "xyz" True "one_time" (productObject True (JStr "price_unknown_currency") "1")
        , ordinary "price_fraction" 8000.5
        , ordinary "price_negative" (-1)
        , ordinary "price_out_of_range" 1e30
        , priceObject "price_private" 6500 "gbp" True "one_time"
            (JObj [("name", JStr "Private invitation"), ("active", JBool True), ("default_price", JStr "price_private"), ("metadata", JObj [("sww_visibility", JStr "private")])])
        ]
  parsed <- either fail pure (parsePage False (double : ignored <> [single]))
  check "price catalogue preserves only active current one-time defaults, sorted by price"
    (map ciPriceId parsed == ["price_single", "price_double"] && map ciPrice parsed == [price GBP 80, price GBP 150])
  check "price catalogue preserves the gift explanation, image and seat entitlement"
    (case parsed of
      [_, item] -> ciSeats item == "2" && ciBlurb item == "Choose your date later; tickets can be given to a friend." && ciImage item == Just "https://example.invalid/class.jpg"
      _ -> False)
  check "partial catalogue is an error, never a misleading incomplete offer list"
    (case parsePage True [single] of Left _ -> True; Right _ -> False)
  check "catalogue requires an explicit completeness marker"
    (case parsePriceCatalogJSON (encode (JObj [("data", JArr [single])])) of Left _ -> True; Right _ -> False)
  check "zero-minor-unit amounts remain representable without rounding"
    (case parsePage False [ordinary "price_zero" 0] of Right [item] -> ciPrice item == price GBP 0; _ -> False)

invitationPriceChecks :: IO ()
invitationPriceChecks = do
  let obj amount tier fee visibility = JObj
        [("id", JStr "price_invite"), ("active", JBool True), ("type", JStr "one_time"), ("billing_scheme", JStr "per_unit")
        , ("currency", JStr "gbp"), ("unit_amount", JNum amount)
        , ("metadata", JObj [("sww_tier", JStr tier), ("sww_fee_minor", JStr fee)])
        , ("product", JObj [("id", JStr "prod_private"), ("active", JBool True), ("name", JStr "Invitation"), ("metadata", JObj [("sww_visibility", JStr visibility), ("sww_purpose", JStr "invitation"), ("sww_seats", JStr "1")])])]
      valid value = case validateInvitationPrice Inv.Partner "price_invite" value of Right _ -> True; Left _ -> False
  custom <- either (fail . T.unpack) pure (Inv.parseCustomTier "69.99" "0.01")
  check "custom pricing uses the private product and preserves pennies"
    (validateInvitationPrice custom "price_invite" (obj 7500 "partner" "500" "private") == Right (InvitationPrice "prod_private" "Invitation")
      && Inv.tierPrice custom == cents GBP 6999 && Inv.tierReferralFee custom == cents GBP 1)
  check "server validates a dedicated £75 partner price with £5 fee" (valid (obj 7500 "partner" "500" "private"))
  check "wrong amount, tier, fee or public product cannot authorise invitation purchase"
    (all (not . valid) [obj 6500 "partner" "500" "private", obj 7500 "friend" "500" "private", obj 7500 "partner" "0" "private", obj 7500 "partner" "500" "public"])

fixture :: IO FilePath
fixture = do
  temp <- getTemporaryDirectory
  (path, handle) <- openTempFile temp "sww-direct-checkout"
  hClose handle
  removeFile path
  createDirectory path
  pure path

concurrently :: IO a -> IO b -> IO (a, b)
concurrently left right = do
  a <- newEmptyMVar
  b <- newEmptyMVar
  _ <- forkIO (capture left >>= putMVar a)
  _ <- forkIO (capture right >>= putMVar b)
  leftResult <- takeMVar a >>= either throwIO pure
  rightResult <- takeMVar b >>= either throwIO pure
  pure (leftResult, rightResult)
  where
    capture :: IO c -> IO (Either SomeException c)
    capture = try
