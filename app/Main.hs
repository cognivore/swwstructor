{-# LANGUAGE OverloadedStrings #-}

-- | The swwstructor server entry point.
--
-- Reads its instance configuration from the environment, loads the site from a
-- content directory (JSON or YAML), resolves the master key for the
-- encrypted-at-rest secret store, and serves the site. Each running process is
-- ONE single-tenant website; a NixOS box runs several of these (different
-- @PORT@ / @SWW_SITE_DIR@ / @SWW_DATA_DIR@) behind Caddy.
--
-- Environment:
--
--   * @PORT@              — listen port (default 3000)
--   * @SWW_SITE_DIR@      — content directory holding @site.json@/@site.yaml@
--                           (default @sites/nyt@)
--   * @SWW_DATA_DIR@      — writable dir for @secrets.enc@ (default = site dir)
--   * @BASE_URL@          — public base url (default @http://localhost:PORT@)
--   * @SWW_STAGE@         — @prod@ | @test@ | @showcase@ (isolated local examples)
--   * @SWW_MASTER_KEY@    — 64 hex chars (32 bytes) for the secret store; if
--                           unset, an ephemeral key is generated (dev only)
--   * @SWW_ADMIN_PASSWORD@— admin login password; if unset, a random one is
--                           generated and printed once (dev only)
--
-- Booking (the @scheduleClass@ section; all optional):
--
--   * @SWW_BOOKING_CALENDAR_ENABLED@ — true (default) or false; controls staff
--                               Google Calendar events and updates, not email
--   * @SWW_BOOKING_STAFF@     — comma-separated staff addresses invited to
--                               every class event (no mail goes to students:
--                               the site holds no student contact details)
--   * @SWW_BOOKING_NAME@      — short brand name for event and calendar-file
--                               copy (default: site title)
--   * @SWW_BOOKING_TZ@        — IANA zone classes run in (default Europe\/London)
--   * @SWW_BOOKING_TZ_OFFSET@ — that zone's UTC offset for the class dates
--                               (default +01:00; no tz database in-process)
--   * @SWW_BOOKING_VENUE_NOUN@— what this site calls a venue in student-facing
--                               copy (default \"venue\"; e.g. \"kitchen\")
--   * @SWW_GOOGLE_CLIENT_ID@ \/ @SWW_GOOGLE_CLIENT_SECRET@ \/
--     @SWW_GOOGLE_REFRESH_TOKEN@ — seed the Google connection (calendar
--     invites + Gmail booking mail), same store-wins rule as the Stripe keys
module Main (main) where

import Control.Exception (IOException, SomeException, try)
import qualified Data.ByteString as BS
import Control.Monad (when)
import Data.IORef (newIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Network.HTTP.Client (newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Posix.Process (getProcessID)
import qualified Network.Socket as Socket
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stderr, stdout)
import Data.String (fromString)
import qualified Network.Wai.Handler.Warp as Warp
import Web.Scotty (Options (settings), defaultOptions, scottyApp, scottyOpts)

import Swwstructor.Content (siteTitle)
import Swwstructor.Plugins.StripeCatalog (parseCatalogJSON, ciPriceId)
import Swwstructor.Server.App (AppEnv (..), Stage (Prod, Test, Showcase), swwAppWith)
import Swwstructor.Server.Booking (newBookingStoreWithVenues)
import Swwstructor.Server.PaymentCodes (newPaymentCodeStore)
import Swwstructor.Server.Google (googleCredsOf, googleMailCredsOf)
import Swwstructor.Server.Venues (listVenues, newVenueStore)
import Swwstructor.Server.Notify (BookingCtx (..), siteSlots)
import Swwstructor.Server.Reminders (startReminderLoop)
import Swwstructor.Server.DirectBooking (DirectBooking (..), startCheckoutReconciler)
import Swwstructor.Server.DirectStripe (liveDirectStripe)
import Swwstructor.Server.CompensationStripe (liveCompensationStripe)
import Swwstructor.Server.Invitation (InvitationTier (..))
import Swwstructor.Server.InvitationStripe (fetchInvitationPrice, fetchTestGiftPrice)
import Swwstructor.Server.GiftTestLink (TestLinks, openTestLinks)
import Swwstructor.Server.InvitationArtwork (newArtworkRenderer)
import Swwstructor.Server.GiftVoucher (VoucherTemplate, parseVoucherTemplate)
import Swwstructor.Server.VoucherDownloads (newVoucherDownloads)
import Swwstructor.Server.SecretStore
  ( MasterKey
  , SecretBundle
      ( sbGoogleClientId
      , sbGoogleClientSecret
      , sbGoogleRefreshToken
      , sbStripePk
      , sbStripeSk
      , sbStripeWebhook
      )
  , SecretValue (SecretValue)
  , genAdminPassword
  , genMasterKey
  , genSessionSeed
  , loadBundle
  , parseMasterKeyHex
  , saveBundle
  )
import Swwstructor.Server.Catalog (newCatalogCache, fetchCatalog)
import Swwstructor.Site (Analytics (..), Insights (..), Tracker (..), defaultPublication, Publication (..))
import Swwstructor.Server.InsightsStore (newInsightsStore)
import Swwstructor.Server.Store (newSiteStore, readSite)

main :: IO ()
main = do
  -- Line-buffer stdout/stderr so startup logs reach the systemd journal
  -- immediately (Haskell block-buffers a piped stdout by default).
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  port <- readEnvInt "PORT" 3000
  siteDir <- fromMaybe "sites/nyt" <$> lookupEnv "SWW_SITE_DIR"
  -- Data dir defaults to a dedicated writable dir, NOT the site dir (which may be
  -- a read-only, world-readable Nix store path). The NixOS unit always sets this
  -- to /var/lib/swwstructor/<name> with umask 077.
  stateDir <- fromMaybe ".swwstructor-data" <$> lookupEnv "SWW_DATA_DIR"
  baseUrl <- readBaseUrl port
  stage <- readStage siteDir
  let showcase = case stage of Showcase{} -> True; _ -> False
      dataDir = if showcase then stateDir </> "showcase" else stateDir
  analytics <- if showcase then pure Nothing else readAnalytics baseUrl
  insights <- if showcase then pure NoInsights else readInsights
  let secretFile = dataDir </> "secrets.enc"
  createDirectoryIfMissing True dataDir

  -- The master key for the encrypted secret store.
  mkHex <- setting "SWW_MASTER_KEY"
  when (showcase && mkHex == Nothing) (fail "A showcase must have an isolated storage key.")
  masterKey <- case mkHex of
    Just h -> case parseMasterKeyHex (T.pack h) of
      Right k -> pure k
      Left e -> do
        putStrLn ("[swwstructor] FATAL: SWW_MASTER_KEY invalid: " <> T.unpack e)
        exitFailure
    Nothing -> do
      putStrLn "[swwstructor] WARNING: SWW_MASTER_KEY unset; using an ephemeral key (admin secrets will NOT survive a restart)."
      genMasterKey

  -- The admin password.
  adminPw <- do
    mp <- setting "SWW_ADMIN_PASSWORD"
    case mp of
      Just p | not (null p) -> pure (T.pack p)
      _ | showcase -> fail "A showcase must have its own administrator password."
      _ -> do
        p <- genAdminPassword
        putStrLn ("[swwstructor] dev admin password: " <> T.unpack p <> "  (set SWW_ADMIN_PASSWORD to control this)")
        pure p

  -- If Stripe keys are in the environment (e.g. pulled from rageveil by
  -- `just run`) and the store has none yet, seed the encrypted store with them —
  -- so a fresh clone with correct rageveil credentials works without manual
  -- entry. Never clobbers keys already set via the admin WebUI.
  if showcase
    then do
      found <- doesFileExist secretFile
      when found (fail "A showcase must not have integration credentials.")
    else do
      seedStripeFromEnv secretFile masterKey
      seedGoogleFromEnv secretFile masterKey

  -- Open the runtime content store: a writable site.json in the data dir,
  -- seeded once from the deployed template (SWW_SITE_DIR). Admin edits mutate
  -- and persist it; content is therefore editable at runtime.
  let contentFile = dataDir </> "site.json"
  eStore <- newSiteStore contentFile siteDir
  store <- case eStore of
    Right s -> pure s
    Left e -> do
      putStrLn ("[swwstructor] FATAL: no content (tried " <> contentFile <> " then " <> siteDir <> "): " <> e)
      exitFailure
  site0 <- readSite store

  mgr <- newManager tlsManagerSettings
  sessionRef <- newIORef =<< genSessionSeed
  catalogCache <- newCatalogCache
  spentPow <- newIORef M.empty

  -- Bookings: the ticket store (codes + preferred names only), and the
  -- side-effect context. Staff addresses are invited to every class event.
  paymentCodes <- newPaymentCodeStore (dataDir </> "payment-codes.json")
  venues <- newVenueStore (dataDir </> "venues.json")
  bookings <- newBookingStoreWithVenues (listVenues venues) (dataDir </> "bookings.json")
  insightsStore <- case insights of
    NoInsights -> pure Nothing
    RecordInteractions -> Just <$> newInsightsStore (dataDir </> "insights")
  staff <- splitCsv . fromMaybe "" <$> lookupEnv "SWW_BOOKING_STAFF"
  calendarSetting <- lookupEnv "SWW_BOOKING_CALENDAR_ENABLED"
  calendarEnabled <- case calendarSetting of
    Nothing -> pure True
    Just "true" -> pure True
    Just "false" -> pure False
    _ -> do
      putStrLn "[swwstructor] FATAL: SWW_BOOKING_CALENDAR_ENABLED must be true or false."
      exitFailure
  when (not calendarEnabled) $ putStrLn "[booking] automatic staff calendar events and updates are disabled."
  bookingName <- fromMaybe (T.unpack (siteTitle site0)) . nonEmptyEnv <$> lookupEnv "SWW_BOOKING_NAME"
  tzName <- fromMaybe "Europe/London" . nonEmptyEnv <$> lookupEnv "SWW_BOOKING_TZ"
  tzOffset <- fromMaybe "+01:00" . nonEmptyEnv <$> lookupEnv "SWW_BOOKING_TZ_OFFSET"
  venueNoun <- fromMaybe "venue" . nonEmptyEnv <$> lookupEnv "SWW_BOOKING_VENUE_NOUN"
  friendPrice <- fmap T.pack . nonEmptyEnv <$> lookupEnv "SWW_INVITATION_FRIEND_PRICE_ID"
  partnerPrice <- fmap T.pack . nonEmptyEnv <$> lookupEnv "SWW_INVITATION_PARTNER_PRICE_ID"
  artwork <- newArtworkRenderer (dataDir </> "invitation-artwork")
  giftVoucher <- readGiftVoucher
  voucherDownloads <- newVoucherDownloads
  giftTestPrice <- fmap T.pack . nonEmptyEnv <$> lookupEnv "SWW_GIFT_TEST_PRICE_ID"
  giftTestLinks <- maybe (pure Nothing) (const (readGiftTestLinks (dataDir </> "gift-test-link"))) giftTestPrice
  let bookingCtx =
        BookingCtx
          { bcManager = mgr
          , bcStore = bookings
          , bcCalendarEnabled = not showcase && calendarEnabled
          , bcCreds = googleCredsOf <$> loadBundle secretFile masterKey
          , bcMailCreds = googleMailCredsOf <$> loadBundle secretFile masterKey
          , bcStaff = staff
          , bcSiteName = T.pack bookingName
          , bcBaseUrl = T.pack baseUrl
          , bcTimeZone = T.pack tzName
          , bcTzOffset = T.pack tzOffset
          , bcSlots = siteSlots <$> readSite store
          , bcVenues = listVenues venues
          , bcVenueNoun = T.pack venueNoun
          }

  let loadStripe = sbStripeSk <$> loadBundle secretFile masterKey
      directStripe = liveDirectStripe mgr loadStripe
      freshCatalog = do
        sk <- loadStripe
        maybe (pure (Left "Stripe is not configured.")) (fetchCatalog mgr) sk
      env =
        AppEnv
          { aeStore = store
          , aeBaseUrl = T.pack baseUrl
          , aeStage = stage
          , aeSecretFile = secretFile
          , aeMasterKey = masterKey
          , aeSession = sessionRef
          , aeAdminPassword = adminPw
          , aeManager = mgr
          , aeSiteDir = siteDir
          , aeDataDir = dataDir
          , aeCatalog = catalogCache
          , aeSpentPow = spentPow
          , aeBookings = bookings
          , aePaymentCodes = paymentCodes
          , aeBookingCtx = bookingCtx
          , aeVenues = venues
          , aeAnalytics = withInsights insights analytics
          , aeInsights = insightsStore
          , aeDirectStripe = directStripe
          , aeDatedCatalog = freshCatalog
          , aeInvitationPrice = \tier -> fetchInvitationPrice mgr loadStripe tier (case tier of Friend -> friendPrice; Partner -> partnerPrice; Custom _ -> partnerPrice)
          , aeInvitationArtwork = artwork
          , aeGiftVoucher = giftVoucher
          , aeVoucherDownloads = voucherDownloads
          , aeGiftTestLinks = giftTestLinks
          , aeGiftTestPrice = maybe (pure (Left "No gift test price is configured.")) (fetchTestGiftPrice mgr loadStripe) giftTestPrice
          , aeCompensation = liveCompensationStripe mgr loadStripe (T.pack baseUrl)
          }

  -- The reminder loop: retries unfinished booking side effects and sends the
  -- week-before / day-of nags. In-process, minute tick, ledger-idempotent.
  when (not showcase) $ do
    startReminderLoop bookingCtx
    startCheckoutReconciler (DirectBooking bookings directStripe (T.pack baseUrl) (T.pack bookingName))

  when (T.null adminPw) (putStrLn "[swwstructor] note: admin is unconfigured (no password).")
  socketMode <- lookupEnv "SWW_SYSTEMD_SOCKET"
  let addressLabel = case socketMode of Just "1" -> " on the service socket"; _ -> " on port " <> show port
  putStrLn ("[swwstructor] serving \"" <> T.unpack (siteTitle site0) <> "\" (editable) from " <> contentFile <> addressLabel <> " (" <> show stage <> ")")
  styled <- doesFileExist (siteDir </> "site.css")
  let publication = if styled then defaultPublication {publicationStyle = Just "/assets/site.css"} else defaultPublication
  bind <- lookupEnv "SWW_BIND"
  let listener = Warp.setPort port (settings defaultOptions)
      opts = defaultOptions {settings = maybe listener (\address -> Warp.setHost (fromString address) listener) bind}
  case socketMode of
    Nothing -> scottyOpts opts (swwAppWith publication env)
    Just "1" -> do
      pid <- getProcessID
      owner <- lookupEnv "LISTEN_PID"
      count <- lookupEnv "LISTEN_FDS"
      when (owner /= Just (show pid) || count /= Just "1")
        (fail "Expected one service manager socket for this process.")
      -- systemd passes a blocking descriptor by default. Blocking accept
      -- would freeze the RTS on a single capability, including the first
      -- request waiting for a response.
      Socket.setNonBlockIfNeeded 3
      Socket.setCloseOnExecIfNeeded 3
      sock <- Socket.mkSocket 3
      address <- Socket.getSocketName sock
      kind <- Socket.getSocketType sock
      case (address, kind) of
        (Socket.SockAddrUnix{}, Socket.Stream) -> scottyApp (swwAppWith publication env) >>= Warp.runSettingsSocket listener sock
        _ -> fail "Expected an AF_UNIX stream socket."
    _ -> fail "SWW_SYSTEMD_SOCKET must be 1 or unset."

-- Read credential files at runtime. Explicit file settings fail closed on
-- missing or empty credentials instead of selecting a development fallback.
setting :: String -> IO (Maybe String)
setting name = do
  file <- lookupEnv (name <> "_FILE")
  case file of
    Nothing -> lookupEnv name
    Just path -> do
      value <- T.dropWhileEnd (\c -> c == '\n' || c == '\r') <$> TIO.readFile path
      when (T.null value || T.any (\c -> c == '\n' || c == '\r') value)
        (fail (name <> "_FILE must contain one non-empty line."))
      pure (Just (T.unpack value))

-- ---------------------------------------------------------------------------
-- Environment parsing
-- ---------------------------------------------------------------------------

readEnvInt :: String -> Int -> IO Int
readEnvInt name dflt = do
  mv <- lookupEnv name
  pure $ case mv >>= readMaybeInt of
    Just n -> n
    Nothing -> dflt

readMaybeInt :: String -> Maybe Int
readMaybeInt s = case reads s of
  [(n, "")] -> Just n
  _ -> Nothing

readBaseUrl :: Int -> IO String
readBaseUrl port = do
  mb <- lookupEnv "BASE_URL"
  pure $ case mb of
    Just b | not (null b) -> stripTrailingSlash b
    _ -> "http://localhost:" <> show port
  where
    stripTrailingSlash = reverse . dropWhile (== '/') . reverse

-- | Whether public pages carry the first-party interaction recorder behind
-- the admin's Insights page: @SWW_INSIGHTS=on@. Unset, empty or @off@ means
-- no recorder and no endpoint; any other value stops startup, so a typo
-- cannot silently switch recording on or off.
readInsights :: IO Insights
readInsights = do
  v <- nonEmptyEnv <$> lookupEnv "SWW_INSIGHTS"
  case v of
    Nothing -> pure NoInsights
    Just "off" -> pure NoInsights
    Just "on" -> pure RecordInteractions
    Just other -> do
      putStrLn ("[swwstructor] FATAL: SWW_INSIGHTS must be \"on\" or \"off\", not " <> show other <> ".")
      exitFailure

-- | The printable gift voucher: @SWW_GIFT_VOUCHER@ names its SVG template.
-- Unset means gifts land on their plain ticket page. A template that cannot
-- be read or does not meet the contract stops startup with the reason.
readGiftVoucher :: IO (Maybe VoucherTemplate)
readGiftVoucher = do
  path <- nonEmptyEnv <$> lookupEnv "SWW_GIFT_VOUCHER"
  case path of
    Nothing -> pure Nothing
    Just file -> do
      loaded <- try (BS.readFile file)
      case loaded of
        Left (err :: IOException) -> do
          putStrLn ("[swwstructor] FATAL: SWW_GIFT_VOUCHER " <> file <> " cannot be read: " <> show err)
          exitFailure
        Right bytes -> case parseVoucherTemplate bytes of
          Left why -> do
            putStrLn ("[swwstructor] FATAL: SWW_GIFT_VOUCHER " <> file <> ": " <> T.unpack why <> ".")
            exitFailure
          Right template -> do
            putStrLn ("[swwstructor] gift vouchers print from " <> file)
            pure (Just template)

-- | The owner's rotating gift-test link (@SWW_GIFT_TEST_PRICE_ID@ set). It is
-- a convenience: when its file cannot be read or written the site still
-- starts, without the test link, and says why.
readGiftTestLinks :: FilePath -> IO (Maybe TestLinks)
readGiftTestLinks path = do
  opened <- try (openTestLinks path)
  case opened of
    Left (err :: IOException) -> do
      putStrLn ("[swwstructor] gift test link disabled: " <> path <> " could not be prepared: " <> show err)
      pure Nothing
    Right links -> pure (Just links)

withInsights :: Insights -> Maybe Analytics -> Maybe Analytics
withInsights NoInsights a = a
withInsights RecordInteractions a = Just ((fromMaybe (Analytics Nothing NoInsights) a) {anInsights = RecordInteractions})

-- | The analytics tag public pages carry, if the deployment asked for one.
-- @SWW_ANALYTICS_SRC@ is the tracker script (a self-hosted Plausible
-- @plausible.js@, say); @SWW_ANALYTICS_DOMAIN@ is the name it reports as and
-- defaults to the host of @BASE_URL@; @SWW_ANALYTICS_INLINE@ optionally points
-- at a pinned copy of that script, which is then shipped inside the page
-- instead of loaded. Unset = no analytics at all.
readAnalytics :: String -> IO (Maybe Analytics)
readAnalytics baseUrl = do
  msrc <- nonEmptyEnv <$> lookupEnv "SWW_ANALYTICS_SRC"
  mdom <- nonEmptyEnv <$> lookupEnv "SWW_ANALYTICS_DOMAIN"
  mfile <- nonEmptyEnv <$> lookupEnv "SWW_ANALYTICS_INLINE"
  inline <- maybe (pure Nothing) readTracker mfile
  pure $ do
    src <- msrc
    pure (Analytics (Just (Tracker (T.pack src) (T.pack (fromMaybe (hostOf baseUrl) mdom)) inline)) NoInsights)
  where
    hostOf u = takeWhile (/= '/') $ case dropWhile (/= '/') u of
      ('/' : '/' : rest) -> rest
      _ -> u

-- | The tracker source to inline. Unreadable, or carrying a closing script tag
-- (which would end the element early and spill JS into the page), means we fall
-- back to loading it from its URL rather than serving broken markup.
readTracker :: FilePath -> IO (Maybe T.Text)
readTracker path = do
  e <- try (TIO.readFile path) :: IO (Either SomeException T.Text)
  case e of
    Left err -> do
      putStrLn ("[swwstructor] WARNING: cannot read SWW_ANALYTICS_INLINE (" <> path <> "): " <> show err <> " — loading the tracker over the network instead.")
      pure Nothing
    Right js
      | "</script" `T.isInfixOf` T.toLower js -> do
          putStrLn "[swwstructor] WARNING: SWW_ANALYTICS_INLINE contains a closing script tag; loading the tracker over the network instead."
          pure Nothing
      | otherwise -> pure (Just (T.strip js))

readStage :: FilePath -> IO Stage
readStage siteDir = do
  ms <- lookupEnv "SWW_STAGE"
  case fmap (map toLowerAscii) ms of
    Just "prod" -> pure Prod
    Just "production" -> pure Prod
    Just "showcase" -> do
      name <- T.strip . T.pack . fromMaybe "Private" <$> lookupEnv "SWW_PREVIEW_NAME"
      when (T.null name || T.length name > 24 || T.any (< ' ') name)
        (fail "SWW_PREVIEW_NAME must be a short, single-line preview label.")
      example <- TIO.readFile (siteDir </> "preview-catalogue.json")
      case parseCatalogJSON (T.unpack example) of
        Right products | not (null products), all (T.isPrefixOf "price_preview_" . ciPriceId) products -> pure (Showcase name products)
        _ -> fail "Expected a non-empty preview catalogue with price_preview_ identifiers."
    Nothing -> pure Test
    Just "test" -> pure Test
    _ -> fail "SWW_STAGE must be test, prod, production or showcase."
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

-- ---------------------------------------------------------------------------
-- Stripe-from-environment seeding (the rageveil path)
-- ---------------------------------------------------------------------------

-- | Seed the encrypted store from @SWW_STRIPE_{PK,SK,WEBHOOK}@ env vars, but
-- only when a secret key is provided AND the store has none yet (so the admin
-- WebUI remains the source of truth once used).
seedStripeFromEnv :: FilePath -> MasterKey -> IO ()
seedStripeFromEnv file key = do
  sk <- envSecret "SWW_STRIPE_SK"
  case sk of
    Nothing -> pure ()
    Just _ -> do
      cur <- loadBundle file key
      case sbStripeSk cur of
        Just _ -> pure () -- already configured; never clobber
        Nothing -> do
          pk <- envSecret "SWW_STRIPE_PK"
          wh <- envSecret "SWW_STRIPE_WEBHOOK"
          r <-
            saveBundle
              file
              key
              cur
                { sbStripePk = pk `orKeep` sbStripePk cur
                , sbStripeSk = sk
                , sbStripeWebhook = wh `orKeep` sbStripeWebhook cur
                }
          case r of
            Right () -> putStrLn "[swwstructor] seeded Stripe keys from the environment (rageveil)."
            Left e -> putStrLn ("[swwstructor] WARNING: could not seed Stripe keys: " <> T.unpack e)
  where
    orKeep new old = case new of Just _ -> new; Nothing -> old

-- | Seed the Google OAuth credentials from @SWW_GOOGLE_{CLIENT_ID,CLIENT_SECRET,REFRESH_TOKEN}@,
-- but only when the store has no refresh token yet (admin WebUI wins after).
seedGoogleFromEnv :: FilePath -> MasterKey -> IO ()
seedGoogleFromEnv file key = do
  tok <- envSecret "SWW_GOOGLE_REFRESH_TOKEN"
  case tok of
    Nothing -> pure ()
    Just _ -> do
      cur <- loadBundle file key
      case sbGoogleRefreshToken cur of
        Just _ -> pure () -- already configured; never clobber
        Nothing -> do
          gid <- envSecret "SWW_GOOGLE_CLIENT_ID"
          gsec <- envSecret "SWW_GOOGLE_CLIENT_SECRET"
          r <-
            saveBundle
              file
              key
              cur
                { sbGoogleClientId = gid `orKeep` sbGoogleClientId cur
                , sbGoogleClientSecret = gsec `orKeep` sbGoogleClientSecret cur
                , sbGoogleRefreshToken = tok
                }
          case r of
            Right () -> putStrLn "[swwstructor] seeded Google credentials from the environment."
            Left e -> putStrLn ("[swwstructor] WARNING: could not seed Google credentials: " <> T.unpack e)
  where
    orKeep new old = case new of Just _ -> new; Nothing -> old

envSecret :: String -> IO (Maybe SecretValue)
envSecret name = do
  mv <- lookupEnv name
  pure $ case mv of
    Just s | not (null s) -> Just (SecretValue (T.pack s))
    _ -> Nothing

nonEmptyEnv :: Maybe String -> Maybe String
nonEmptyEnv (Just s) | not (null s) = Just s
nonEmptyEnv _ = Nothing

splitCsv :: String -> [T.Text]
splitCsv = filter (not . T.null) . map T.strip . T.splitOn "," . T.pack
