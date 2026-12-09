{-# LANGUAGE OverloadedStrings #-}

-- | Visitor insights: what a browser report may contain, what is kept, and
-- how kept records are counted. Hand-rolled harness, like the other specs.
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import StickyWM (encode)
import Swwstructor.Content (PageSpec (..), SectionSpec (..), SiteSpec (..), scheduleClass)
import Swwstructor.Server.Insights
import Swwstructor.Server.InsightsStore (Ingest (..), loadDays, newInsightsStore, recordSummary)
import Swwstructor.Theme (nytTheme)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (hClose, openTempFile)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

site :: SiteSpec
site =
  SiteSpec
    "Fixture"
    ""
    Nothing
    nytTheme
    []
    Nothing
    [ PageSpec "/" "Home" [Masthead "Okashi" Nothing, ProseSection Nothing (Just "Welcome") "Hello."]
    , PageSpec "/classes" "Classes" [scheduleClass Nothing Nothing 0 []]
    ]
    []

report :: String -> BS.ByteString
report = TE.encodeUtf8 . T.pack

main :: IO ()
main = do
  let sr = siteRoutes site
      home = routeOf sr "/"
      homeWindows = map windowIdText (S.toList (pageWindows sr home))
      beacon extra =
        report
          ( "{\"v\":1,\"p\":0,\"path\":\"/booking/ABCD-EFGH\",\"from\":\"/booking/ABCD-EFGH\",\"w\":390,\"ms\":1200"
              <> extra
              <> "}"
          )
  w <- case homeWindows of
    first : _ -> pure first
    [] -> fail "the home page has no windows"

  -- A booking page report keeps the route, never the code.
  case parseBeacon sr (beacon ",\"e\":{\"k\":\"submit\",\"x\":\"/schedule\"}") of
    Left why -> fail ("booking report refused: " <> show why)
    Right s -> do
      check "booking path becomes its route" (suRoute s == BookingRoute)
      check "booking referrer becomes its route" (suPart s == Opening (Internal BookingRoute))
      check "a 390px screen is a phone" (suDevice s == Phone)
      check "form target is the reservation form" (suExit s == ExitSubmit ScheduleForm)
      let stored = encode (summaryToJSON s)
      check "no code in the stored record" (not ("ABCD" `T.isInfixOf` T.pack stored))
      check "stored record reads back" (summaryFromJSON (summaryToJSON s) == Right s)

  -- A page report with attention, clicks and a scroll gain round-trips.
  let pageReport =
        report
          ( "{\"v\":1,\"p\":0,\"path\":\"/\",\"from\":\"x\",\"w\":1440,\"ms\":9000,\"sf\":0,\"st\":60"
              <> ",\"a\":{\"" <> T.unpack w <> "\":4000},\"re\":[\"" <> T.unpack w <> "\"]"
              <> ",\"c\":[{\"w\":\"" <> T.unpack w <> "\",\"t\":\"dead\",\"x\":\"image\",\"n\":4},{\"t\":\"out\",\"x\":\"Example.COM\"},{\"t\":\"field\",\"x\":\"code\"}]"
              <> ",\"e\":{\"k\":\"out\",\"x\":\"example.com\"},\"lw\":\"" <> T.unpack w <> "\"}"
          )
  opening <- either (fail . ("page report refused: " <>) . show) pure (parseBeacon sr pageReport)
  check "external referrer" (suPart opening == Opening External)
  check "burst of four is a rage click" (map isRage (suClicks opening) == [True, False, False])
  check "page record reads back" (summaryFromJSON (summaryToJSON opening) == Right opening)

  -- Refusals, each for its own reason.
  let refused name expected bytes = case parseBeacon sr bytes of
        Left why -> check (name <> ": " <> show why) (why == expected)
        Right _ -> fail (name <> ": accepted")
  refused "window from another page" UnknownWindow (beacon ",\"a\":{\"s99-nope\":5}")
  refused "checkout pages carry no recorder" PageNotTracked (report "{\"v\":1,\"p\":0,\"path\":\"/checkout/ABCD-EFGH\",\"w\":1,\"ms\":1}")
  refused "future version" UnsupportedVersion (report "{\"v\":2,\"p\":0,\"path\":\"/\",\"w\":1,\"ms\":1}")
  refused "not JSON" NotJson (report "{nope")
  refused "too large" TooLarge (BS.replicate (maxBeaconBytes + 1) 32)
  refused "a slot that is not a slot" (Malformed "c.x date") (beacon ",\"c\":[{\"t\":\"date\",\"x\":\"tomorrow\"}]")
  refused "a field name with digits" (Malformed "c.x field") (beacon ",\"c\":[{\"t\":\"field\",\"x\":\"card4242\"}]")
  refused "scroll that goes backwards" (Malformed "st") (beacon ",\"sf\":50,\"st\":20")

  -- Counting: a returning tab adds time but not a view, and a view counts
  -- once towards each depth it reached across its parts.
  let continuation = opening {suPart = Continuation, suScroll = Nothing, suReached = S.empty, suClicks = [], suActiveMs = 1000}
      later = case parseBeacon sr (report ("{\"v\":1,\"p\":1,\"path\":\"/\",\"w\":1440,\"ms\":500,\"sf\":60,\"st\":100}")) of
        Right s -> s
        Left why -> error (show why)
      day = fromGregorian 2026 12 9
      r = summarise sr [DayRecords day [opening, continuation, later] 1]
      ps = rpPages r M.! home
  check "one view" (rpViews r == 1 && psViews ps == 1)
  check "time adds up" (rpActiveMs r == 10500)
  check "each depth once" (psScroll ps == M.fromList [(25, 1), (50, 1), (75, 1), (100, 1)])
  check "rage counted" (sum (map csRage (M.elems (rpClicks r))) == 1)
  check "unreadable lines counted" (rpUnreadable r == 1)

  -- The day file: records written are records read.
  bracket sandbox removeDirectoryRecursive $ \dir -> do
    store <- newInsightsStore dir
    Recorded <- recordSummary store day opening
    Recorded <- recordSummary store day later
    Right [DayRecords _ kept bad] <- loadDays store day day
    check "both records read back" (kept == [opening, later] && bad == 0)
  putStrLn "insights: all checks passed"
  where
    sandbox = do
      temp <- getTemporaryDirectory
      (path, handle) <- openTempFile temp "sww-insights-test"
      hClose handle
      removeFile path
      createDirectory path
      pure path
