{-# LANGUAGE OverloadedStrings #-}

-- | The admin's Insights page: how people find their way to a booking, where
-- their attention goes on each page, what they press, what confuses them and
-- where they leave. It renders the pure 'Report' from
-- "Swwstructor.Server.Insights" plus checkout and reservation counts from the
-- booking store; every number is a count of page views, clicks or
-- checkouts, never of people.
module Swwstructor.Server.InsightsView
  ( Range (..)
  , rangeDays
  , rangeFromParam
  , BookingFacts (..)
  , bookingFacts
  , InsightsState (..)
  , insightsPage
  ) where

import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Numeric (showFFloat)
import StickyWM (Ctx (Ctx), Rect (..), Viewport (..), build, solveWith, totalHeight, wId)
import Swwstructor.Block (AreaFilter (..))
import Swwstructor.Content (PageSpec (..), SectionSpec (..), SiteSpec (..), redeemPage)
import Swwstructor.Edit (sectionLabelOf)
import Swwstructor.Html (Html, el, elAttr, esc, htmlConcat, rawHtml)
import Swwstructor.Server.Admin (adminDoc, sectionSummary, topbar)
import Swwstructor.Server.Booking (CheckoutHold, HoldState (HoldConfirmed), Redemption (..), Ticket (..), chCreatedAt, chInvitation, chState)
import Swwstructor.Server.Insights
import Swwstructor.Site (pageContentWidth)
import Swwstructor.Templates (Section (secLayout), resolvePage, resolvedSection)
import Swwstructor.Theme (Theme)

-- ---------------------------------------------------------------------------
-- Inputs
-- ---------------------------------------------------------------------------

data Range = Week | Month | Quarter deriving (Eq, Show, Enum, Bounded)

rangeDays :: Range -> Integer
rangeDays r = case r of
  Week -> 7
  Month -> 30
  Quarter -> 90

rangeLabel :: Range -> Text
rangeLabel r = T.pack (show (rangeDays r)) <> " days"

-- | The @days@ query parameter; anything unrecognised shows the last 30 days.
rangeFromParam :: Maybe Text -> Range
rangeFromParam p = fromMaybe Month (p >>= \t -> lookup t [(T.pack (show (rangeDays r)), r) | r <- [minBound .. maxBound]])

-- | What the booking store saw in the same days: website checkouts (started
-- and paid), invitation-link checkouts, and places reserved with a code.
data BookingFacts = BookingFacts
  { bfStarted :: !Int
  , bfPaid :: !Int
  , bfInvitedStarted :: !Int
  , bfInvitedPaid :: !Int
  , bfReserved :: !Int
  }

bookingFacts :: Day -> Day -> [CheckoutHold] -> [Ticket] -> BookingFacts
bookingFacts from to holds tickets =
  BookingFacts
    { bfStarted = length site
    , bfPaid = length (filter paid site)
    , bfInvitedStarted = length invited
    , bfInvitedPaid = length (filter paid invited)
    , bfReserved = length [() | t <- tickets, Just r <- [tkRedemption t], inRange (redCreatedAt r)]
    }
  where
    (invited, site) = partition (isJust . chInvitation) (filter (inRange . chCreatedAt) holds)
    paid h = case chState h of
      HoldConfirmed _ -> True
      _ -> False
    inRange stamp = maybe False (\d -> d >= from && d <= to) (dayOf stamp)
    dayOf stamp = parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack (T.take 10 stamp)) :: Maybe Day

data InsightsState
  = InsightsOff
  | InsightsUnreadable !Text
  -- ^ the day files could not be read; the text is the operating-system error
  | InsightsReady !Report !(Map Text Int)
  -- ^ the report, and reports refused since the service started (by reason)

-- ---------------------------------------------------------------------------
-- The page
-- ---------------------------------------------------------------------------

insightsPage :: Theme -> SiteSpec -> Range -> Day -> Day -> BookingFacts -> InsightsState -> Html
insightsPage th site range from to facts state =
  adminDoc "Insights" $
    topbar
      <> elAttr
        "div"
        [("class", "wrap ins")]
        ( htmlConcat
            [ elAttr "style" [] (rawHtml insightsCss)
            , header
            , promise
            , case state of
                InsightsOff -> offCard
                InsightsUnreadable e -> card "" (el "h2" (esc "The insight files could not be read") <> para ("Nothing was changed. The server said: " <> e))
                InsightsReady r refusals -> dashboard th site facts r refusals
            , rawHtml insightsJs
            ]
        )
  where
    header =
      elAttr "div" [("class", "ins-head")] $
        htmlConcat
          [ elAttr "div" [] $
              el "h1" (esc "Visitor insights")
                <> elAttr "p" [("class", "ins-sub")] (esc (fmtDay from <> " \x2013 " <> fmtDay to <> " \x00b7 counts of visits and clicks, never of people"))
          , elAttr "nav" [("class", "ins-range"), ("aria-label", "Date range")] $
              htmlConcat
                [ elAttr "a" ([("href", "/admin/insights?days=" <> T.pack (show (rangeDays r)))] <> [("class", "on") | r == range] <> [("aria-current", "page") | r == range]) (esc (rangeLabel r))
                | r <- [minBound .. maxBound]
                ]
          ]
    promise =
      elAttr "div" [("class", "ins-promise")] $
        htmlConcat
          (map (elAttr "span" [] . esc) ["No visitor IDs", "No cookies", "Nothing typed is read", "Day-level dates only", "Codes stripped from links", "Off for Do Not Track"])
    offCard =
      card "" $
        el "h2" (esc "Insights are switched off for this site")
          <> para "Nothing is being recorded. Insights are a deployment setting: set insights = true on this site in the server configuration (SWW_INSIGHTS=on) and redeploy. Pages then carry a small recorder and this page fills up as people visit."

dashboard :: Theme -> SiteSpec -> BookingFacts -> Report -> Map Text Int -> Html
dashboard th site facts r refusals =
  htmlConcat
    [ findingsCard
    , kpis
    , grid2 funnelCard dailyCard
    , if null pages then mempty else el "h2" (esc "Where attention goes, page by page") <> htmlConcat (map pageCard pages)
    , otherPagesCard
    , grid2 flowsCard pressesCard
    , grid2 confusedCard frustratedCard
    , grid2 leavingCard devicesCard
    , howCard
    ]
  where
    views = rpViews r
    -- Owner pages by views, then the routes without a page layout.
    ranked = sortOn (Down . psViews . snd) (M.toList (rpPages r))
    pages = take 8 [(p, pg, ps) | (PageRoute p, ps) <- ranked, Just pg <- [pageSpecFor site p], psViews ps > 0 || psActiveMs ps > 0]
    others = [(rt, ps) | (rt, ps) <- ranked, not (isPage rt)]
    isPage (PageRoute _) = True
    isPage _ = False

    -- What stands out -------------------------------------------------------
    findingsCard
      | null findings = mempty
      | otherwise =
          elAttr "section" [("class", "ins-find")] $
            el "h2" (esc "What stands out")
              <> elAttr "ul" [] (htmlConcat [elAttr "li" [] (elAttr "span" [("class", "ins-find-ico"), ("aria-hidden", "true")] (esc ico) <> esc txt) | (ico, txt) <- take 4 findings])
    findings =
      mapMaybe
        id
        [ biggestDrop >>= \(a, b, va, vb) ->
            Just ("\x2198", "The biggest drop on the way to a booking is from \x201c" <> a <> "\x201d (" <> fmtInt va <> ") to \x201c" <> b <> "\x201d (" <> fmtInt vb <> ").")
        , listToMaybe confused >>= \((rt, w), n) ->
            Just ("?", plural n "click" "clicks" <> " on " <> windowLabel site rt w <> " (" <> routeLabel site rt <> ") did nothing \x2014 people may expect it to be a link or a button.")
        , listToMaybe frustrated >>= \(k, n) ->
            Just ("!", plural n "burst" "bursts" <> " of rapid repeated clicks on " <> targetLabel site k <> " (" <> routeLabel site (ckRoute k) <> ") \x2014 something there feels slow or broken.")
        , listToMaybe leaving >>= \(rt, ps) ->
            Just ("\x2192", routeLabel site rt <> " is where most visits end (" <> fmtInt (psLeftSite ps) <> ")" <> maybe "." (\w -> "; the part on screen at the end is usually " <> windowLabel site rt w <> ".") (topLast ps))
        , case M.lookup UnknownRoute (rpPages r) of
            Just ps | psViews ps > 0 -> Just ("\x2716", plural (psViews ps) "visit" "visits" <> " landed on a page that does not exist \x2014 check old links and QR codes.")
            _ -> Nothing
        ]

    -- Headline numbers ------------------------------------------------------
    kpis =
      elAttr "div" [("class", "ins-kpis")] . htmlConcat $
          [ kpi "Visits" (fmtInt views) ("page views, " <> fmtInt (length (filter ((> 0) . snd) (rpDays r))) <> " active days") (sparkline (map snd (rpDays r)))
          , kpi "Attention per visit" (if views == 0 then "\x2013" else fmtMs (rpActiveMs r `div` fromIntegral views)) "active time with the page on screen" mempty
          , kpi "Reached the classes or shop" (pct (rpSawBooking r) views) (fmtInt (rpSawBooking r) <> " visits spent a second on them") mempty
          , kpi "Paid checkouts" (fmtInt (bfPaid facts)) ("of " <> fmtInt (bfStarted facts) <> " started on the website" <> (if bfStarted facts > 0 then " (" <> pct (bfPaid facts) (bfStarted facts) <> ")" else "")) mempty
          ]
    kpi label value sub extra =
      elAttr "div" [("class", "ins-kpi")] $
        elAttr "div" [("class", "l")] (esc label)
          <> elAttr "div" [("class", "v")] (esc value)
          <> elAttr "div" [("class", "s")] (esc sub)
          <> extra

    -- Funnel ----------------------------------------------------------------
    webSteps =
      [ ("Visits", views)
      , ("Saw the classes or shop", rpSawBooking r)
      , ("Chose a date, venue or ticket", rpChose r)
      , ("Pressed Book, Buy or Reserve", rpCommitted r)
      ]
    shopSteps = [("Started a checkout", bfStarted facts), ("Paid", bfPaid facts)]
    allSteps = webSteps <> shopSteps
    biggestDrop =
      listToMaybe
        ( sortOn
            (\(_, _, a, b) -> fromIntegral b / fromIntegral a :: Double)
            [(a, b, va, vb) | ((a, va), (b, vb)) <- zip allSteps (drop 1 allSteps), va > 0, vb < va]
        )
    funnelCard =
      card "ins-funnel" $
        el "h2" (esc "The way to a booking")
          <> group "On the website \x00b7 per visit" webSteps Nothing
          <> group "In the booking system \x00b7 per checkout" shopSteps (Just (snd (last webSteps)))
          <> elAttr
            "p"
            [("class", "ins-note")]
            ( esc
                ( fmtInt (bfReserved facts) <> " places were reserved with a ticket code. Invitation links: "
                    <> fmtInt (bfInvitedStarted facts) <> " checkouts started, " <> fmtInt (bfInvitedPaid facts) <> " paid (invitation pages carry no recorder)."
                )
            )
    funnelMax = max 1 (maximum (map snd allSteps))
    group title steps before =
      elAttr "div" [("class", "ins-fgroup")] $
        elAttr "div" [("class", "ins-fgt")] (esc title)
          <> htmlConcat (zipWith step steps (before : map (Just . snd) steps))
    step (label, v) prev =
      let isDrop = maybe False (\(_, b, _, _) -> b == label) biggestDrop
          conv = case prev of
            Just p | p > 0 -> pct v p <> " of the step before"
            _ -> ""
       in elAttr "div" ([("class", "ins-fstep" <> if isDrop then " ins-fstep-drop" else ""), ("data-tip", label <> "\n" <> fmtInt v <> (if T.null conv then "" else "\n" <> conv))]) $
            elAttr "div" [("class", "ins-fl")] (esc label <> (if isDrop then elAttr "span" [("class", "ins-fdrop")] (elAttr "span" [("aria-hidden", "true")] (esc "\x25bc ") <> esc "biggest drop") else mempty))
              <> elAttr "div" [("class", "ins-ftrack")] (elAttr "div" [("class", "ins-fbar"), ("style", "width:" <> barPct v funnelMax)] mempty)
              <> elAttr "div" [("class", "ins-fv")] (el "b" (esc (fmtInt v)) <> (if T.null conv then mempty else elAttr "span" [] (esc conv)))

    -- Daily visits ----------------------------------------------------------
    dailyCard =
      card "" $
        el "h2" (esc "Visits per day")
          <> dailyBars (rpDays r)

    -- One card per page -----------------------------------------------------
    pageCard (p, pg, ps) =
      card "ins-page" $
        elAttr "div" [("class", "ins-page-head")] (el "h3" (esc (pageTitle pg <> "  \x00b7  " <> pagePathText p)) <> elAttr "span" [("class", "ins-page-meta")] (esc (pageMeta ps)))
          <> elAttr
            "div"
            [("class", "ins-page-body"), ("data-page", pagePathText p)]
            ( elAttr "div" [("class", "ins-map")] (pageMap th site p pg ps <> heatLegend)
                <> elAttr "div" [("class", "ins-page-table")] (scrollReach ps <> windowTable site (PageRoute p) pg ps th)
            )
    pageMeta ps =
      fmtInt (psViews ps) <> " visits \x00b7 " <> (if psViews ps == 0 then "\x2013" else fmtMs (psActiveMs ps `div` fromIntegral (psViews ps))) <> " attention per visit \x00b7 " <> fmtInt (psLeftSite ps) <> " ended here"

    otherPagesCard
      | null others = mempty
      | otherwise =
          card "" $
            el "h2" (esc "Other pages")
              <> table
                ["Page", "Visits", "Attention per visit", "Ended here"]
                [ [esc (routeLabel site rt), num (psViews ps), esc (if psViews ps == 0 then "\x2013" else fmtMs (psActiveMs ps `div` fromIntegral (psViews ps))), num (psLeftSite ps)]
                | (rt, ps) <- others
                ]

    -- Arrivals and movement -------------------------------------------------
    flows = take 10 (sortOn (Down . snd) (M.toList (rpFlows r)))
    flowsCard =
      card "" $
        el "h2" (esc "How people arrive and move")
          <> if null flows
            then para "No visits yet."
            else barList [(originLabel site o <> " \x2192 " <> routeLabel site rt, n) | ((o, rt), n) <- flows]

    presses =
      take 12 . sortOn (Down . snd) . M.toList $
        M.fromListWith (+) [((ckRoute k, ckTarget k), csClicks s) | (k, s) <- M.toList (rpClicks r), not (isDead (ckTarget k))]
    pressesCard =
      card "" $
        el "h2" (esc "What people press")
          <> if null presses
            then para "No clicks yet."
            else barList [(targetLabel site (ClickKey rt Nothing t) <> " \x00b7 " <> routeLabel site rt, n) | ((rt, t), n) <- presses]

    -- Confusion -------------------------------------------------------------
    confused =
      sortOn (Down . snd) . M.toList $
        M.fromListWith (+) [((ckRoute k, w), csClicks s) | (k, s) <- M.toList (rpClicks r), isDead (ckTarget k), Just w <- [ckWindow k]]
    confusedCard =
      card "" $
        el "h2" (statusIcon "warn" "?" <> esc " Clicks that did nothing")
          <> para "People clicked something that is not a link or a button. Often they expect a picture, a heading or a class card to open something."
          <> if null confused
            then para "None so far."
            else table ["Where", "Page", "Clicks"] [[esc (windowLabel site rt w), esc (routeLabel site rt), num n] | ((rt, w), n) <- take 10 confused]
    frustrated = sortOn (Down . snd) [(k, csRage s) | (k, s) <- M.toList (rpClicks r), csRage s > 0]
    frustratedCard =
      card "" $
        el "h2" (statusIcon "crit" "!" <> esc " Rapid repeated clicks")
          <> para "Three or more quick clicks on the same spot: usually something that looks clickable but responds slowly or not at all."
          <> if null frustrated
            then para "None so far."
            else table ["On", "Page", "Bursts"] [[esc (targetLabel site k <> maybe "" (\w -> " \x00b7 " <> windowLabel site (ckRoute k) w) (ckWindow k)), esc (routeLabel site (ckRoute k)), num n] | (k, n) <- take 10 frustrated]

    -- Leaving ---------------------------------------------------------------
    leaving = sortOn (Down . psLeftSite . snd) [(rt, ps) | (rt, ps) <- M.toList (rpPages r), psLeftSite ps > 0]
    topLast ps = fst <$> listToMaybe (sortOn (Down . snd) [(w, wsLast s) | (w, s) <- M.toList (psWindows ps), wsLast s > 0])
    leavingCard =
      card "" $
        el "h2" (esc "Where visits end")
          <> para "A visit ends when the tab is closed or hidden, or the visitor follows a link to another website."
          <> if null leaving
            then para "No visits yet."
            else
              table
                ["Page", "Ended here", "On screen at the end"]
                [[esc (routeLabel site rt), num (psLeftSite ps), esc (maybe "\x2013" (windowLabel site rt) (topLast ps))] | (rt, ps) <- take 8 leaving]

    -- Devices ---------------------------------------------------------------
    devicesCard =
      card "" $
        el "h2" (esc "Screens")
          <> deviceBar (rpDevices r)

    -- How this works ----------------------------------------------------------
    howCard =
      card "ins-how" $
        el "h2" (esc "What is recorded")
          <> elAttr
            "ul"
            []
            ( htmlConcat
                ( map
                    (el "li" . esc)
                    [ "Per page view: the page (with booking codes and invitation tokens removed), the screen size as phone, tablet or desktop, active time, how far down the page it got, which parts were on screen and for how long, what was clicked, and how the view ended."
                    , "Clicks are recorded as page structure: \x201c" <> "the Book button for 9 December\x201d, \x201c" <> "a link to /gifts\x201d, \x201c" <> "the code field\x201d \x2014 never what anyone typed."
                    , "Nothing identifies a visitor: no IDs, no cookies, no IP addresses, no browser details, and only the day, not the time. Two page views by the same person cannot be linked."
                    , "Browsers that send Do Not Track or Global Privacy Control record nothing. Checkout and invitation pages carry no recorder."
                    , "Records are kept for 90 days, then deleted."
                    ]
                )
            )
          <> refusalNote
    refusalNote
      | M.null refusals && rpUnreadable r == 0 = mempty
      | otherwise =
          elAttr "p" [("class", "ins-note")] . esc $
            T.intercalate
              " "
              ( [ "Reports not kept since the service started: " <> T.intercalate ", " [k <> " " <> fmtInt n | (k, n) <- M.toList refusals] <> "." | not (M.null refusals)]
                  <> [fmtInt (rpUnreadable r) <> " stored lines could not be read and were skipped." | rpUnreadable r > 0]
              )

isDead :: Target -> Bool
isDead (Dead _) = True
isDead _ = False

-- ---------------------------------------------------------------------------
-- The page map: the page's own layout, coloured by attention
-- ---------------------------------------------------------------------------

-- | The page as the layout engine places it on a wide screen, each window
-- shaded by the average attention it got per visit, with badges where clicks
-- did nothing (?) or came in rapid bursts (!).
pageMap :: Theme -> SiteSpec -> PagePath -> PageSpec -> PageStats -> Html
pageMap th site path pg ps =
  elAttr
    "svg"
    [ ("viewBox", "0 0 " <> n (cw * s) <> " " <> n (h * s))
    , ("width", n (cw * s))
    , ("height", n (h * s))
    , ("role", "img")
    , ("aria-label", "Attention map of " <> pagePath pg <> ": darker parts held attention longer")
    ]
    (htmlConcat (map box placements))
  where
    vp = Viewport 1180 900
    cw = pageContentWidth th vp
    placements = sortOn (\(_, rc) -> (ry rc, rx rc)) (solveWith (Ctx vp M.empty) (build (secLayout (resolvedSection site pg))) cw)
    h = max 1 (totalHeight placements)
    s = min (240 / cw) (900 / h)
    stats = M.mapKeysMonotonic windowIdText (psWindows ps)
    box (w, rc) =
      let wid = T.pack (wId w)
          st = M.lookup wid stats
          secs = maybe 0 (\ws -> fromIntegral (wsAttentionMs ws) / 1000 / fromIntegral (max 1 (psViews ps))) st :: Double
          x = rx rc * s
          y = ry rc * s
          bw = max 2 (rw rc * s - 2)
          bh = max 2 (rh rc * s - 2)
          dead = maybe 0 wsDead st
          rage = maybe 0 wsRage st
          tip = windowTip site (PageRoute path) wid st (psViews ps)
       in elAttr "g" [("class", "ins-w"), ("data-win", wid), ("data-tip", tip)] $
            elAttr "rect" [("x", n x), ("y", n y), ("width", n bw), ("height", n bh), ("rx", "2"), ("fill", heatColour secs)] mempty
              <> badge (x + bw - 7) (y + 7) "ins-b-warn" "?" dead
              <> badge (x + bw - (if dead > 0 then 22 else 7)) (y + 7) "ins-b-crit" "!" rage
    badge cx cy cls mark count
      | count <= 0 = mempty
      | otherwise =
          elAttr "circle" [("cx", n cx), ("cy", n cy), ("r", "6.5"), ("class", cls)] mempty
            <> elAttr "text" [("x", n cx), ("y", n (cy + 3.5)), ("class", "ins-bt")] (esc mark)
    n v = T.pack (showFFloat (Just 1) (v :: Double) "")

heatSteps :: [(Double, Text, Text)]
heatSteps =
  [ (0, "#f1f3f5", "none")
  , (1, "#cce3fd", "under 1 s")
  , (3, "#9dc8f7", "1\x2013" <> "3 s")
  , (6, "#6aabf1", "3\x2013" <> "6 s")
  , (12, "#338ced", "6\x2013" <> "12 s")
  , (25, "#2370cd", "12\x2013" <> "25 s")
  , (1 / 0, "#0f4a96", "25 s +")
  ]

heatColour :: Double -> Text
heatColour secs
  | secs <= 0 = "#f1f3f5"
  | otherwise = fromMaybe "#0f4a96" (listToMaybe [c | (limit, c, _) <- drop 1 heatSteps, secs <= limit])

heatLegend :: Html
heatLegend =
  elAttr "div" [("class", "ins-legend")] $
    elAttr "span" [("class", "ins-legend-t")] (esc "attention per visit")
      <> htmlConcat [elAttr "span" [("class", "ins-sw")] (elAttr "i" [("style", "background:" <> c)] mempty <> esc l) | (_, c, l) <- heatSteps]
      <> elAttr "span" [("class", "ins-sw")] (elAttr "i" [("class", "ins-b-warn ins-dot")] (esc "?") <> esc "did nothing")
      <> elAttr "span" [("class", "ins-sw")] (elAttr "i" [("class", "ins-b-crit ins-dot")] (esc "!") <> esc "rapid clicks")

windowTip :: SiteSpec -> Route -> Text -> Maybe WindowStats -> Int -> Text
windowTip site rt wid st views =
  T.intercalate "\n" $
    [windowLabelText site rt wid]
      <> case st of
        Nothing -> ["Not seen yet"]
        Just x ->
          [ "Seen by " <> pct (wsReached x) views <> " of visits"
          , fmtMs (wsAttentionMs x `div` fromIntegral (max 1 views)) <> " attention per visit"
          ]
            <> [fmtInt (wsClicks x) <> " clicks" | wsClicks x > 0]
            <> [fmtInt (wsDead x) <> " did nothing" | wsDead x > 0]
            <> [fmtInt (wsRage x) <> " rapid bursts" | wsRage x > 0]
            <> [fmtInt (wsLast x) <> " visits ended here" | wsLast x > 0]

windowTable :: SiteSpec -> Route -> PageSpec -> PageStats -> Theme -> Html
windowTable site rt pg ps th
  | null rows = para "Nobody has looked at this page yet in these days."
  | otherwise =
      tableRows
        ["Part of the page", "Seen by", "Per visit", "Clicks", "Did nothing", "Rapid", "Ended"]
        [ ( [("data-win", windowIdText w)]
          , [ esc (windowLabel site rt w)
            , meter (wsReached x) (psViews ps)
            , esc (fmtMs (wsAttentionMs x `div` fromIntegral (max 1 (psViews ps))))
            , num (wsClicks x)
            , flagNum "warn" (wsDead x)
            , flagNum "crit" (wsRage x)
            , num (wsLast x)
            ]
          )
        | (w, x) <- rows
        ]
  where
    rows = [(w, x) | (w, x) <- inPageOrder, wsAttentionMs x > 0 || wsClicks x > 0]
    order = M.fromList (zip (map (\(w, _) -> T.pack (wId w)) placed) [0 :: Int ..])
    placed = sortOn (\(_, rc) -> (ry rc, rx rc)) (solveWith (Ctx vp M.empty) (build (secLayout (resolvedSection site pg))) (pageContentWidth th vp))
    vp = Viewport 1180 900
    inPageOrder = sortOn (\(w, _) -> M.findWithDefault maxBound (windowIdText w) order) (M.toList (psWindows ps))

scrollReach :: PageStats -> Html
scrollReach ps =
  elAttr "div" [("class", "ins-scroll")] $
    elAttr "span" [("class", "ins-scroll-t")] (esc "Scrolled to")
      <> htmlConcat
        [ elAttr "span" [("class", "ins-scroll-i"), ("data-tip", show' t <> "% of the page\n" <> pct v (psViews ps) <> " of visits")] $
            elAttr "span" [("class", "ins-scroll-l")] (esc (show' t <> "%"))
              <> elAttr "span" [("class", "ins-scroll-b")] (elAttr "i" [("style", "width:" <> barPct v (max 1 (psViews ps)))] mempty)
              <> elAttr "b" [] (esc (pct v (psViews ps)))
        | t <- scrollThresholds
        , let v = M.findWithDefault 0 t (psScroll ps)
        ]
  where
    show' = T.pack . show

-- ---------------------------------------------------------------------------
-- Small charts
-- ---------------------------------------------------------------------------

dailyBars :: [(Day, Int)] -> Html
dailyBars days =
  elAttr "div" [("class", "ins-days")] $
    elAttr "div" [("class", "ins-days-grid")] (htmlConcat [elAttr "div" [("class", "ins-gl"), ("style", "bottom:" <> T.pack (show (q * 25)) <> "%")] (if q == 4 then elAttr "span" [] (esc (fmtInt top)) else mempty) | q <- [0 .. 4 :: Int]])
      <> elAttr
        "div"
        [("class", "ins-days-bars")]
        ( htmlConcat
            [ elAttr "div" [("class", "ins-day"), ("data-tip", fmtDay d <> "\n" <> fmtInt v <> (if v == 1 then " visit" else " visits"))] $
                elAttr "i" [("style", "height:" <> barPct v top)] mempty
            | (d, v) <- days
            ]
        )
      <> elAttr "div" [("class", "ins-days-x")] (htmlConcat [elAttr "span" [] (esc (fmtDay d)) | d <- ends])
  where
    top = niceTop (maximum (1 : map snd days))
    ends = case (days, reverse days) of
      ((first, _) : _, (final, _) : _) -> [first] <> [fst m | m <- take 1 (drop (length days `div` 2) days), fst m /= first, fst m /= final] <> [final | final /= first]
      _ -> []

-- Round a maximum up to a tidy axis value.
niceTop :: Int -> Int
niceTop v = fromMaybe v (listToMaybe [c | c <- [4, 8, 12, 20, 40, 60, 80, 100, 200, 400, 600, 800, 1000], c >= v])

sparkline :: [Int] -> Html
sparkline vs
  | length vs < 2 = mempty
  | otherwise =
      elAttr "svg" [("class", "ins-spark"), ("viewBox", "0 0 120 28"), ("preserveAspectRatio", "none"), ("aria-hidden", "true")] $
        elAttr "polyline" [("points", T.unwords [pt i v | (i, v) <- zip [0 :: Int ..] vs])] mempty
  where
    top = fromIntegral (maximum (1 : vs)) :: Double
    step = 120 / fromIntegral (length vs - 1) :: Double
    pt i v = T.pack (showFFloat (Just 1) (fromIntegral i * step) "" <> "," <> showFFloat (Just 1) (26 - 24 * fromIntegral v / top) "")

barList :: [(Text, Int)] -> Html
barList rows =
  elAttr "div" [("class", "ins-bars")] $
    htmlConcat
      [ elAttr "div" [("class", "ins-bar"), ("data-tip", l <> "\n" <> fmtInt v)] $
          elAttr "div" [("class", "ins-bar-l")] (esc l)
            <> elAttr "div" [("class", "ins-bar-t")] (elAttr "i" [("style", "width:" <> barPct v top)] mempty)
            <> elAttr "b" [] (esc (fmtInt v))
      | (l, v) <- rows
      ]
  where
    top = maximum (1 : map snd rows)

deviceBar :: Map Device Int -> Html
deviceBar m
  | total == 0 = para "No visits yet."
  | otherwise =
      elAttr "div" [("class", "ins-stack")] (htmlConcat [elAttr "i" [("class", "ins-dev-" <> deviceText d), ("style", "flex-grow:" <> T.pack (show v)), ("data-tip", label d <> "\n" <> fmtInt v <> " visits (" <> pct v total <> ")")] mempty | (d, v) <- shown])
        <> elAttr "div" [("class", "ins-stack-legend")] (htmlConcat [elAttr "span" [] (elAttr "i" [("class", "ins-dev-" <> deviceText d)] mempty <> esc (label d) <> el "b" (esc (pct v total))) | (d, v) <- shown])
  where
    shown = [(d, v) | d <- [minBound .. maxBound], let v = M.findWithDefault 0 d m, v > 0]
    total = sum (M.elems m)
    label d = case d of
      Phone -> "Phone"
      Tablet -> "Tablet"
      Desktop -> "Desktop"

-- ---------------------------------------------------------------------------
-- Labels
-- ---------------------------------------------------------------------------

pageSpecFor :: SiteSpec -> PagePath -> Maybe PageSpec
pageSpecFor site p =
  listToMaybe ([pg | pg <- sitePages site, norm (pagePath pg) == pagePathText p] <> [pg | Just pg <- [redeemPage site], norm (pagePath pg) == pagePathText p])
  where
    norm x = case T.dropWhile (== '/') x of
      "" -> "/"
      rest -> "/" <> rest

routeLabel :: SiteSpec -> Route -> Text
routeLabel _ rt = case rt of
  PageRoute p -> pagePathText p
  BookingRoute -> "Booking page"
  SuccessRoute -> "Payment received page"
  CancelRoute -> "Checkout cancelled page"
  CheckoutRoute -> "Checkout"
  InviteRoute -> "Invitation link"
  UnknownRoute -> "Missing page"

originLabel :: SiteSpec -> Origin -> Text
originLabel site o = case o of
  Direct -> "Typed in or bookmarked"
  External -> "Another website"
  Internal rt -> routeLabel site rt

-- | A window in words: its section kind, then which part of the section.
windowLabel :: SiteSpec -> Route -> WindowId -> Text
windowLabel site rt = windowLabelText site rt . windowIdText

windowLabelText :: SiteSpec -> Route -> Text -> Text
windowLabelText site rt wid = case (rt, section) of
  (PageRoute _, Just sec) -> kindOf sec <> part
  _ -> wid
  where
    section = do
      PageRoute p <- Just rt
      pg <- pageSpecFor site p
      i <- readIndex
      listToMaybe (drop i (resolvePage site pg))
    readIndex = case T.uncons wid of
      Just ('s', rest) | (digits, _) <- T.span (`elem` ['0' .. '9']) rest, not (T.null digits) -> Just (read (T.unpack digits))
      _ -> Nothing
    suffix = T.drop 1 (T.dropWhile (/= '-') wid)
    part = case nickname suffix of
      "" -> ""
      nk -> " \x00b7 " <> nk
    kindOf sec =
      let kind = T.strip (T.takeWhile (/= '(') (sectionLabelOf sec))
          about = T.strip (sectionSummary sec)
       in if T.null about || T.length about > 42 then kind else kind <> " \x201c" <> about <> "\x201d"

-- | Template window suffixes in plain words ("m0-head" → "story 1 headline").
nickname :: Text -> Text
nickname suffix = T.unwords (map word (T.splitOn "-" suffix))
  where
    word w = case w of
      "mast" -> "wordmark"
      "nav" -> "menu"
      "upcoming" -> "class cards"
      "kick" -> "kicker"
      "h" -> "heading"
      "sub" -> "subheading"
      "body" -> "text"
      "fig" -> "picture"
      "img" -> "picture"
      "cta" -> "button"
      "form" -> "form"
      "intro" -> "intro"
      "dek" -> "standfirst"
      "head" -> "headline"
      "footer" -> "footer"
      _ | Just (c, digits) <- T.uncons w, not (T.null digits), T.all (`elem` ['0' .. '9']) digits ->
            let k = T.pack (show ((read (T.unpack digits) :: Int) + 1))
             in case c of
                  'm' -> "main story " <> k
                  'r' -> "side story " <> k
                  'c' -> "column " <> k
                  'p' -> "item " <> k
                  _ -> w
      _ -> w

targetLabel :: SiteSpec -> ClickKey -> Text
targetLabel site k = case ckTarget k of
  NavLink rt -> "Menu \x2192 " <> routeLabel site rt
  PageLink rt -> "Link \x2192 " <> routeLabel site rt
  OutLink h -> "Link to " <> hostText h
  ClassDate s -> "Date square " <> slotLabel s
  VenueChip i -> "Venue chip " <> chipLabel i
  TicketOption p -> "Ticket option " <> priceLabelText p
  BookButton s -> "Book button " <> slotLabel s
  SlotPick s -> "Picked " <> slotLabel s <> " (ticket code form)"
  ReserveButton -> "Reserve button (ticket code form)"
  BuyButton -> "Buy button"
  FormField f -> "The \x201c" <> fieldNameText f <> "\x201d field"
  OtherButton -> "Other button"
  Dead kind -> deadNoun kind <> " that is not clickable"
  where
    chipLabel i = case [afLabel f | UpcomingClasses _ _ _ filters _ <- concatMap sectionsOf (sitePages site), f <- take 1 (drop i filters)] of
      (l : _) -> "\x201c" <> l <> "\x201d"
      [] -> T.pack (show (i + 1))
    sectionsOf = resolvePage site

deadNoun :: DeadKind -> Text
deadNoun k = case k of
  DeadImage -> "a picture"
  DeadHeading -> "a heading"
  DeadText -> "some text"
  DeadCard -> "a class card"
  DeadOther -> "part of the page"

slotLabel :: SlotRef -> Text
slotLabel s =
  let t = slotRefText s
   in case parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack (T.take 10 t)) :: Maybe Day of
        Just d -> fmtDay d <> ", " <> T.take 2 (T.drop 11 t) <> ":" <> T.drop 13 t
        Nothing -> t

-- ---------------------------------------------------------------------------
-- Formatting and markup helpers
-- ---------------------------------------------------------------------------

fmtDay :: Day -> Text
fmtDay = T.pack . formatTime defaultTimeLocale "%a %-d %b"

fmtInt :: Int -> Text
fmtInt v
  | v < 0 = "-" <> fmtInt (negate v)
  | otherwise = T.reverse (T.intercalate "," (T.chunksOf 3 (T.reverse (T.pack (show v)))))

fmtMs :: Integer -> Text
fmtMs ms
  | secs < 10 = T.pack (showFFloat (Just 1) secs "") <> " s"
  | secs < 60 = T.pack (show (round secs :: Int)) <> " s"
  | otherwise = let whole = round secs :: Int in T.pack (show (whole `div` 60)) <> " min " <> T.pack (show (whole `mod` 60)) <> " s"
  where
    secs = fromIntegral ms / 1000 :: Double

plural :: Int -> Text -> Text -> Text
plural n one many = fmtInt n <> " " <> (if n == 1 then one else many)

pct :: Int -> Int -> Text
pct _ 0 = "\x2013"
pct a b = T.pack (show (min 100 (round (100 * fromIntegral a / fromIntegral b :: Double) :: Int))) <> "%"

barPct :: Int -> Int -> Text
barPct v top
  | v <= 0 = "0"
  | otherwise = T.pack (showFFloat (Just 2) (max 0.8 (100 * fromIntegral v / fromIntegral (max 1 top) :: Double)) "") <> "%"

card :: Text -> Html -> Html
card extra = elAttr "section" [("class", T.unwords (filter (not . T.null) ["card", "ins-card", extra]))]

grid2 :: Html -> Html -> Html
grid2 a b = elAttr "div" [("class", "ins-grid")] (a <> b)

para :: Text -> Html
para = elAttr "p" [("class", "ins-p")] . esc

num :: Int -> Html
num = esc . fmtInt

meter :: Int -> Int -> Html
meter v total =
  elAttr "span" [("class", "ins-meter")] $
    elAttr "span" [("class", "ins-meter-t")] (elAttr "i" [("style", "width:" <> barPct v (max 1 total))] mempty)
      <> esc (pct v total)

flagNum :: Text -> Int -> Html
flagNum _ 0 = esc "\x2013"
flagNum kind v = statusIcon kind (if kind == "warn" then "?" else "!") <> esc (" " <> fmtInt v)

statusIcon :: Text -> Text -> Html
statusIcon kind mark = elAttr "i" [("class", "ins-dot ins-b-" <> kind), ("aria-hidden", "true")] (esc mark)

table :: [Text] -> [[Html]] -> Html
table heads rows = tableRows heads [([], row) | row <- rows]

-- | A table whose rows may carry attributes: page cards mark each row with
-- the window it describes, so hovering a row lights up that window on the
-- page map (and the other way round).
tableRows :: [Text] -> [([(Text, Text)], [Html])] -> Html
tableRows heads rows =
  elAttr "table" [("class", "plist ins-table")] $
    el "thead" (el "tr" (htmlConcat [el "th" (esc h) | h <- heads]))
      <> el "tbody" (htmlConcat [elAttr "tr" attrs (htmlConcat (map (el "td") row)) | (attrs, row) <- rows])

-- ---------------------------------------------------------------------------
-- Style and behaviour
-- ---------------------------------------------------------------------------

insightsCss :: Text
insightsCss =
  T.concat
    [ ".ins{--i1:#191919;--i2:#666;--gl:#e7e7e7;--ax:#c2c2c2;--blue:#257de0;--warn:#fbb315;--crit:#dc3c3d;max-width:1240px}"
    , ".ins h2{font-size:17px;letter-spacing:-.01em}"
    , ".ins-head{display:flex;align-items:flex-end;justify-content:space-between;gap:16px;flex-wrap:wrap;margin:6px 0 4px}"
    , ".ins-head h1{font-size:30px;letter-spacing:-.02em;margin:0}.ins-sub{margin:4px 0 0;color:var(--i2);font-size:14px}"
    , ".ins-range{display:inline-flex;background:#fff;border:1px solid var(--line);border-radius:999px;padding:3px}"
    , ".ins-range a{padding:6px 14px;border-radius:999px;font-weight:600;font-size:13px;color:var(--i2)}"
    , ".ins-range a:hover{text-decoration:none;color:var(--i1)}.ins-range a.on{background:var(--i1);color:#fff}"
    , ".ins-promise{display:flex;flex-wrap:wrap;gap:6px;margin:12px 0 18px}"
    , ".ins-promise span{font-size:12px;font-weight:600;color:#065f46;background:#ecfdf5;border:1px solid #a7f3d0;padding:3px 10px;border-radius:999px}"
    , ".ins-find{background:linear-gradient(135deg,#0e3d7e 0%,#1757ac 55%,#2370cd 100%);color:#fff;border-radius:14px;padding:20px 24px;margin:0 0 16px;box-shadow:0 10px 30px -18px rgba(14,61,126,.8)}"
    , ".ins-find h2{color:#fff;margin:0 0 10px;font-size:15px;text-transform:uppercase;letter-spacing:.08em;opacity:.85}"
    , ".ins-find ul{list-style:none;margin:0;padding:0;display:grid;gap:8px}.ins-find li{display:flex;gap:12px;align-items:baseline;font-size:16px;line-height:1.45}"
    , ".ins-find-ico{flex:none;width:24px;height:24px;border-radius:8px;background:rgba(255,255,255,.16);display:inline-flex;align-items:center;justify-content:center;font-weight:800;font-size:13px}"
    , ".ins-kpis{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:14px;margin:0 0 16px}@media(max-width:900px){.ins-kpis{grid-template-columns:repeat(2,minmax(0,1fr))}}"
    , ".ins-kpi{background:#fff;border:1px solid var(--line);border-radius:12px;padding:16px 18px 14px;position:relative;overflow:hidden}"
    , ".ins-kpi .l{font-size:13px;font-weight:700;color:var(--i2)}.ins-kpi .v{font-size:36px;font-weight:800;letter-spacing:-.03em;line-height:1.15;margin:2px 0}"
    , ".ins-kpi .s{font-size:12px;color:var(--i2)}"
    , ".ins-spark{position:absolute;right:14px;top:16px;width:96px;height:28px;overflow:visible}.ins-spark polyline{fill:none;stroke:var(--blue);stroke-width:2;stroke-linejoin:round;stroke-linecap:round;vector-effect:non-scaling-stroke}"
    , ".ins-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:16px}.ins-grid>.card{margin:0 0 16px}@media(max-width:900px){.ins-grid{grid-template-columns:1fr}}"
    , ".ins-card{border-radius:12px}.ins-p{color:var(--i2);font-size:13px;margin:0 0 10px}.ins-note{color:var(--i2);font-size:12px;margin:12px 0 0}"
    , ".ins-fgroup{margin:4px 0 12px}.ins-fgt{font-size:11px;font-weight:700;text-transform:uppercase;letter-spacing:.06em;color:var(--i2);margin:0 0 6px}"
    , ".ins-fstep{display:grid;grid-template-columns:200px minmax(0,1fr) 150px;gap:10px;align-items:center;padding:5px 6px;border-radius:8px;position:relative}"
    , ".ins-fstep:hover{background:#f6f8fb}.ins-fl{font-size:13px;font-weight:600}"
    , ".ins-ftrack{height:22px;background:#f1f3f5;border-radius:4px;overflow:hidden}.ins-fbar{height:100%;background:var(--blue);border-radius:0 4px 4px 0}"
    , ".ins-fv{font-size:12px;color:var(--i2);display:flex;flex-direction:column;line-height:1.2}.ins-fv b{font-size:15px;color:var(--i1)}"
    , ".ins-fstep-drop .ins-fv b{color:var(--crit)}.ins-fdrop{display:inline-block;margin-left:8px;font-size:10px;font-weight:800;text-transform:uppercase;letter-spacing:.05em;color:#fff;background:var(--crit);padding:1px 7px;border-radius:999px;vertical-align:1px}"
    , "@media(max-width:700px){.ins-fstep{grid-template-columns:1fr 90px}.ins-ftrack{grid-column:1/-1;grid-row:2}}"
    , ".ins-days{position:relative;height:190px;padding:8px 0 22px}.ins-days-grid{position:absolute;inset:8px 0 22px 0}"
    , ".ins-gl{position:absolute;left:0;right:0;border-top:1px solid var(--gl)}.ins-gl:first-child{border-top-color:var(--ax)}"
    , ".ins-gl span{position:absolute;right:0;top:-16px;font-size:11px;color:var(--i2);font-variant-numeric:tabular-nums}"
    , ".ins-days-bars{position:absolute;inset:8px 0 22px 0;display:flex;align-items:flex-end;gap:2px}"
    , ".ins-day{flex:1;height:100%;display:flex;align-items:flex-end;cursor:default}.ins-day i{display:block;width:100%;background:var(--blue);border-radius:4px 4px 0 0;min-height:0}"
    , ".ins-day:hover i{background:#1b64be}.ins-days-x{position:absolute;left:0;right:0;bottom:0;display:flex;justify-content:space-between;font-size:11px;color:var(--i2)}"
    , ".ins-page{padding:18px 20px}.ins-page-head{display:flex;justify-content:space-between;gap:12px;align-items:baseline;flex-wrap:wrap;margin:0 0 12px}"
    , ".ins-page-head h3{font-size:16px;color:var(--i1);text-transform:none;letter-spacing:-.01em;margin:0}.ins-page-meta{font-size:13px;color:var(--i2)}"
    , ".ins-page-body{display:grid;grid-template-columns:auto minmax(0,1fr);gap:22px;align-items:start}@media(max-width:820px){.ins-page-body{grid-template-columns:1fr}}"
    , ".ins-map{position:sticky;top:70px;background:#fafbfc;border:1px solid var(--line);border-radius:10px;padding:10px}.ins-map svg{display:block}"
    , ".ins-w rect{stroke:#fff;stroke-width:0;transition:stroke-width .1s}.ins-w:hover rect,.ins-w.ins-hl rect{stroke:var(--i1);stroke-width:2}"
    , ".ins-b-warn{fill:var(--warn);background:var(--warn);color:#0b0b0b}.ins-b-crit{fill:var(--crit);background:var(--crit);color:#fff}"
    , ".ins-bt{font:800 9px system-ui,sans-serif;text-anchor:middle;fill:#0b0b0b;pointer-events:none}.ins-b-crit+.ins-bt{fill:#fff}"
    , ".ins-legend{display:flex;flex-wrap:wrap;gap:4px 10px;max-width:240px;margin-top:10px;font-size:11px;color:var(--i2)}.ins-legend-t{width:100%;font-weight:700}"
    , ".ins-sw{display:inline-flex;align-items:center;gap:4px}.ins-sw>i{width:12px;height:12px;border-radius:3px;display:inline-block}"
    , ".ins-dot{display:inline-flex!important;align-items:center;justify-content:center;width:16px;height:16px;border-radius:50%;font:800 10px system-ui,sans-serif;font-style:normal;vertical-align:-3px}"
    , ".ins-table{font-size:13px}.ins-table td,.ins-table th{padding:6px 8px}.ins-table td:first-child{width:100%}.ins-table td:not(:first-child),.ins-table th:not(:first-child){text-align:right;white-space:nowrap;font-variant-numeric:tabular-nums}"
    , ".ins-table tbody tr:hover,.ins-table tr.ins-hl{background:#eef4fd}"
    , ".ins-meter{display:inline-flex;align-items:center;gap:6px}.ins-meter-t{width:56px;height:6px;background:#eef0f3;border-radius:3px;overflow:hidden;display:inline-block}.ins-meter-t i{display:block;height:100%;background:var(--blue)}"
    , ".ins-scroll{display:flex;flex-wrap:wrap;gap:6px 14px;align-items:center;margin:0 0 12px;font-size:12px;color:var(--i2)}.ins-scroll-t{font-weight:700}"
    , ".ins-scroll-i{display:inline-flex;align-items:center;gap:6px}.ins-scroll-b{width:64px;height:6px;background:#eef0f3;border-radius:3px;overflow:hidden;display:inline-block}"
    , ".ins-scroll-b i{display:block;height:100%;background:var(--blue)}.ins-scroll-i b{color:var(--i1);font-variant-numeric:tabular-nums}"
    , ".ins-bars{display:grid;gap:4px}.ins-bar{display:grid;grid-template-columns:minmax(0,1.4fr) minmax(0,1fr) 44px;gap:10px;align-items:center;padding:3px 4px;border-radius:6px}"
    , ".ins-bar:hover{background:#f6f8fb}.ins-bar-l{font-size:13px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}"
    , ".ins-bar-t{height:10px;background:#f1f3f5;border-radius:3px;overflow:hidden}.ins-bar-t i{display:block;height:100%;background:var(--blue);border-radius:0 3px 3px 0}"
    , ".ins-bar b{text-align:right;font-size:13px;font-variant-numeric:tabular-nums}"
    , ".ins-stack{display:flex;gap:2px;height:28px;border-radius:6px;overflow:hidden;margin:4px 0 10px}.ins-stack i{display:block;min-width:4px}"
    , ".ins-dev-phone{background:#257de0}.ins-dev-tablet{background:#f47230}.ins-dev-desktop{background:#00b894}"
    , ".ins-stack-legend{display:flex;gap:16px;flex-wrap:wrap;font-size:13px}.ins-stack-legend span{display:inline-flex;align-items:center;gap:6px}"
    , ".ins-stack-legend i{width:12px;height:12px;border-radius:3px;display:inline-block}.ins-stack-legend b{font-variant-numeric:tabular-nums}"
    , ".ins-how ul{margin:0;padding-left:18px;color:var(--i2);font-size:13px}.ins-how li{margin:0 0 6px}"
    , ".ins-tip{position:fixed;z-index:50;pointer-events:none;opacity:0;transition:opacity .08s;background:#191919;color:#efefef;font-size:12px;line-height:1.45;padding:8px 10px;border-radius:8px;max-width:300px;box-shadow:0 8px 24px -10px rgba(0,0,0,.5)}"
    , ".ins-tip .h{font-weight:700;color:#fff;margin-bottom:2px}"
    , "[data-tip]{cursor:default}"
    ]

-- Hover: a tooltip for every mark carrying @data-tip@, and on page cards,
-- hovering a window on the map or its table row highlights both.
insightsJs :: Text
insightsJs =
  T.concat
    [ "<script>(function(){var tip=document.createElement('div');tip.className='ins-tip';tip.setAttribute('role','tooltip');document.body.appendChild(tip);"
    , "function hl(w,page){document.querySelectorAll('.ins-hl').forEach(function(x){x.classList.remove('ins-hl');});"
    , "if(!w||!page)return;page.querySelectorAll('[data-win=\"'+w+'\"]').forEach(function(x){x.classList.add('ins-hl');});}"
    , "document.addEventListener('mouseover',function(e){var t=e.target.closest&&e.target.closest('[data-tip],[data-win]');"
    , "if(!t){tip.style.opacity=0;hl(null);return;}var text=t.getAttribute('data-tip');"
    , "if(text){tip.textContent='';text.split('\\n').forEach(function(line,i){var d=document.createElement('div');if(i===0)d.className='h';d.textContent=line;tip.appendChild(d);});tip.style.opacity=1;}else tip.style.opacity=0;"
    , "hl(t.getAttribute('data-win'),t.closest('[data-page]'));});"
    , "document.addEventListener('mousemove',function(e){if(tip.style.opacity==='0')return;var x=e.clientX+14,y=e.clientY+14;"
    , "if(x+tip.offsetWidth>innerWidth-8)x=e.clientX-tip.offsetWidth-14;if(y+tip.offsetHeight>innerHeight-8)y=e.clientY-tip.offsetHeight-14;"
    , "tip.style.left=x+'px';tip.style.top=y+'px';});"
    , "})();</script>"
    ]
