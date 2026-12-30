{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified StickyWM as WM
import Webmonad.Contrib.Block (NavLink (..), BlockSym (heading, paragraph), BuyTarget (..))
import Webmonad.Contrib.Content
import Webmonad.Contrib.Html (renderHtml)
import Webmonad.Contrib.Layout
import Webmonad.Contrib.Money (Currency (EUR), price)
import Webmonad.Contrib.Partials
import Webmonad.Contrib.Projection
import Webmonad.Contrib.Responsive (responsiveCss)
import Webmonad.Contrib.Site
import Webmonad.Contrib.Templates (Section (..), fromLayout, resolvedSection)
import Webmonad.Contrib.Theme (defaultTheme)

main :: IO ()
main = do
  geometry
  validation
  responsive
  publication
  partials
  projection
  putStrLn "webmonad-contrib tests passed"

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

same :: (Eq a, Show a) => String -> a -> a -> IO ()
same name expected actual = unless (expected == actual) $
  fail (name <> "\nexpected " <> show expected <> "\ngot      " <> show actual)

expect :: Show e => Either e a -> IO a
expect = either (fail . show) pure

wide, narrow :: WM.Viewport
wide = WM.Viewport WM.breakpointPx 768
narrow = WM.Viewport (WM.breakpointPx - 1) 768

tile :: String -> Double -> Layout String
tile key height = window (WM.fixed WM.Aside key height) key

geometry :: IO ()
geometry = do
  let news = tall 1 0.75 20 [tile "lead" 150, tile "first" 30, tile "second" 40]
      cards = grid 2 10 [tile "a" 40, tile "b" 90, tile "c" 20]
      page = stack [news, cards]
      gap = WM.gap
      keys = ["lead", "first", "second", "a", "b", "c"]
      rects = map snd
  plan <- expect (prepare page)
  same "reading order" (zip keys keys) (entries page)
  same "mapping preserves IDs" (zip keys (map length keys)) (entries (fmap length page))
  same "payload index" (Map.fromList (entries page)) (payloads plan)
  desktop <- expect (resize plan (WM.ctx0 wide) 820)
  same "weighted master, independent rail, row maximum and full-width last row"
    [ WM.Rect 0 0 600 150, WM.Rect 620 0 200 30, WM.Rect 620 (30 + gap) 200 40
    , WM.Rect 0 (150 + gap) 405 40, WM.Rect 415 (150 + gap) 405 90
    , WM.Rect 0 (240 + 2 * gap) 820 20
    ] (rects desktop)
  mobile <- expect (resize plan (WM.ctx0 narrow) 820)
  let heights = [150, 30, 40, 40, 90, 20]
  same "breakpoint uses viewport, even when parent width stays constant"
    (zipWith (\y h -> WM.Rect 0 y 820 h) (scanl (\y h -> y + h + gap) 0 heights) heights)
    (rects mobile)
  measured <- expect (resize plan (WM.Ctx wide (Map.fromList [("first", 200), ("gone", 999)])) 820)
  same "a taller rail repacks following rows" [0, 0, 200 + gap, 240 + 2 * gap, 240 + 2 * gap, 330 + 3 * gap]
    (map WM.ry (rects measured))
  same "resizing back drops old measurements" (Right desktop) (resize plan (WM.ctx0 wide) 820)
  forM_ [320, WM.breakpointPx - 0.5, WM.breakpointPx, 1440] $ \width -> do
    let ctx = WM.ctx0 (WM.Viewport width 720)
    placed <- expect (resize plan ctx width)
    same "same order at every width" keys (map (WM.wId . fst) placed)
    same "plan agrees with the engine" (WM.solveDoc ctx (document page) width) placed
  forM_ [grid 0 10 [], row 8 [], tall 1 0.5 10 []] $ \empty -> do
    p <- expect (prepare empty)
    same "empty feed" (Right []) (resize p (WM.ctx0 wide) 820)
  forM_ [tall 0 0.6 12, tall 2 0.6 12, grid 0 10] $ \arrange -> do
    p <- expect (prepare (arrange [tile "a" 10, tile "b" 20]))
    boxes <- expect (resize p (WM.ctx0 wide) 820)
    same "one populated column" [820, 820] (map (WM.rw . snd) boxes)

validation :: IO ()
validation = do
  let bad name err layout = same name (Left err) (() <$ prepare layout)
      leaf w = window w ()
      one = tile "x" 10
  bad "duplicate" (DuplicateWindow "x") (row 1 [one, one])
  bad "empty ID" (InvalidWindowId "") (tile "" 5)
  bad "ambiguous ID" (InvalidWindowId "two words") (tile "two words" 5)
  bad "missing target" (UnknownReference "nav" "x") (leaf (pinTo 0 one (WM.chrome WM.Nav "nav" 32)))
  bad "invalid aspect" (InvalidMeasure "pic" (WM.MFigure 0 80)) (leaf (WM.figure "pic" 0 80))
  bad "infinite offset" (InvalidOffset "nav" (1/0)) (leaf (WM.stickyTo (1/0) [] (WM.chrome WM.Nav "nav" 32)))
  plan <- expect (prepare (row 50 [one, tile "y" 20]))
  same "gutter consumes parent" (Left (InvalidGeometry wide 50)) (resize plan (WM.ctx0 wide) 50)
  forM_ [WM.Viewport (0/0) 600, WM.Viewport 800 (1/0), WM.Viewport 0 600, WM.Viewport 800 (-1)] $ \badVp ->
    check "reject invalid viewport dimensions" $ case resize plan (WM.ctx0 badVp) 820 of
      Left InvalidGeometry{} -> True
      _ -> False
  same "negative measurement" (Left (InvalidOverride "x" (-1)))
    (resize plan (WM.Ctx wide (Map.singleton "x" (-1))) 820)

responsive :: IO ()
responsive = do
  let body = window (WM.prose "text" 800) (paragraph "Salt & pepper")
      pic = window (WM.figure "art" 1.5 240) (paragraph "Illustration")
      title = window (pinTo 8.75 body (WM.chrome WM.Nav "title" 40)) (heading "Field notes")
      group = stack [title, columns 12 [(0.375, body), (0.125, pic)]]
      page = stack [namespace "a" group, namespace "b" group]
  section <- expect (fromLayout page)
  let full = renderHtml . renderFullPage defaultTheme Nothing "Notes" Nothing section
      preview = renderHtml (renderPreviewPage defaultTheme "Notes" Nothing section narrow)
      absolute = renderHtml (renderStage defaultTheme section wide)
      ids = map (T.takeWhile (/= '"')) . drop 1 . T.splitOn "data-win=\""
      expected = map (T.pack . fst) (entries page)
  same "browser decides width" (full narrow) (full wide)
  same "stage order" expected (ids absolute)
  same "DOM order" expected (ids preview)
  same "local pins target their own copy" [["a-text"], ["b-text"]]
    [WM.wRefs w | w <- WM.leaves (secLayout section), WM.wSticky w /= Nothing]
  forM_ ["data-responsive=\"grid\"", "data-sticky-refs=\"b-text\"", "data-sticky-offset=\"8.75\"", "Salt &amp; pepper",
         "minmax(0,1.5fr) minmax(0,0.5fr)", "aspect-ratio:1.5", "max-height:240.0px",
         T.pack (show WM.breakpointPx) <> "px", responsiveCss] $ \fragment ->
    check ("missing responsive markup " <> T.unpack fragment) (fragment `T.isInfixOf` preview)
  check "script-free preview" (not ("<script" `T.isInfixOf` preview))
  check "public sticky client" ("ResizeObserver" `T.isInfixOf` full wide)
  check "absolute stage" ("position:absolute;" `T.isInfixOf` absolute)
  same "narrow page width" [280, 320, 336]
    [pageContentWidth defaultTheme (WM.Viewport w 720) | w <- [280, 360, 400]]

publication :: IO ()
publication = do
  let settings = defaultPublication {publicationPath="/journal",publicationStyle=Just "/assets/site.css"}
      photo = ImageRef (Just "/assets/paper.jpg") "Paper" 1.4 280
      cards = UpcomingClasses (Just "Events") Nothing [] [] []
      headingBlock = ProseSection Nothing (Just "Journal") "An opening paragraph."
      navigation = NavStrip [NavLink "Home" "/",NavLink "Notes" "/journal"] True
      render mode body = renderHtml $
        renderPublication settings mode defaultTheme "Journal" Nothing (navigation : body)
      ordinary = render Preview [headingBlock,cards,Gallery Nothing [photo,photo]]
      first = render Showcase [cards,headingBlock]
  forM_ [ordinary,first] $ \html -> do
    same "one page heading" 1 (T.count "<h1" html)
    same "one current nav link" 1 (T.count "aria-current=\"page\"" html)
    check "active stylesheet" ("href=\"/assets/site.css\"" `T.isInfixOf` html)
    check "section hook" ("data-section=\"upcomingClasses\"" `T.isInfixOf` html)
  check "first authored heading leads" ("<h1 class=\"sww-heading\">Journal" `T.isInfixOf` ordinary)
  check "nested workshop heading" ("<h2>Events</h2>" `T.isInfixOf` ordinary)
  check "workshops can lead" ("<h1>Events</h1>" `T.isInfixOf` first)
  same "lead image priority" 1 (T.count "fetchpriority=\"high\"" ordinary)
  same "remaining images deferred" 1 (T.count "loading=\"lazy\"" ordinary)
  check "preview is inert" (not ("<script" `T.isInfixOf` ordinary))
  check "showcase announces sample data" ("Sample dates and prices" `T.isInfixOf` first)
  check "no tracker or recorder" (not ("/insights" `T.isInfixOf` first))

site :: [PageSpec] -> [Partial] -> SiteSpec
site = SiteSpec "Journal" "" Nothing defaultTheme [] Nothing

note :: Text -> SectionSpec
note = ProseSection Nothing Nothing

partials :: IO ()
partials = do
  let use = IncludePartial
      home = PageSpec "/" "Home" [use "pair", note "middle", use "card"]
      other = PageSpec "/about" "About" [note "about"]
      journal = site [home, other]
        [ Partial headerPartial [use "mark"], Partial "mark" [note "top"]
        , Partial "card" [note "card"], Partial "pair" [use "card", note "label", use "card"]
        , Partial "unused" [use "pair"], Partial footerPartial [note "end"] ]
      card = (Just "card", 0, note "card")
      origins = [(Just "mark", 0, note "top"), card, (Just "pair", 1, note "label"), card,
                 (Nothing, 1, note "middle"), card, (Just footerPartial, 0, note "end")]
  same "shared source indexes" origins (resolveWithOrigins journal home)
  same "partial preview has no automatic wrappers" [card, (Just "pair", 1, note "label"), card]
    (resolvePartialWithOrigins journal "pair")
  same "rendered sections" [s | (_, _, s) <- origins] (resolvePage journal home)
  same "repeated sections have distinct window IDs" (length origins)
    (Map.size (secBlocks (resolvedSection journal home)))
  same "nested dependencies, no duplicates" [home] (dependentPages journal "card")
  same "implicit header" [home, other] (dependentPages journal "mark")
  same "implicit footer" [home, other] (dependentPages journal footerPartial)
  same "includes unused definitions" ["pair", "unused"] (map partialName (dependentPartials journal "card"))
  check "would close a loop" (wouldCreateCycle journal "card" "unused")
  check "sibling reuse is safe" (not (wouldCreateCycle journal "pair" "card"))
  same "valid graph" [] (includeIssues journal)
  same "site JSON round trip" (Right journal) (siteSpecFromJSON (siteSpecToJSON journal))
  let page = PageSpec "/" "Home" [use "a", use "missing", use "b", use "self"]
      broken = site [page]
        [ Partial "a" [use "b", note "A"], Partial "b" [use "a", note "B"]
        , Partial "self" [use "self", use "missing"], Partial "a" [note "shadowed"] ]
      issues = [DuplicatePartial "a", MissingOnPage "/" 1 "missing", MissingInPartial "self" 1 "missing",
                IncludeCycle ["a", "b"], IncludeCycle ["self"]]
  same "each cyclic branch terminates independently" (map note ["B", "A", "A", "B"])
    (resolvePage broken page)
  same "active path blocks recursion" [note "B"] (expandSection broken ["a"] (use "b"))
  same "cycle-safe dependency lookup" [page] (dependentPages broken "b")
  same "all diagnostics once" (length issues) (length (includeIssues broken))
  forM_ issues $ \issue -> check (show issue) (issue `elem` includeIssues broken)

projection :: IO ()
projection = do
  let slot = SlotSpec "2027-04-03" "10:00" "12:00" "park" 3 0 ""
      ticket = Product "Walk" "" (price EUR 20) Nothing (BuyTarget "walk") OnSale
      page = PageSpec "/" "Walks" [IncludePartial "dates", IncludePartial "dates"]
      authored = site [page] [Partial "dates"
        [scheduleClass Nothing Nothing 0 [slot], UpcomingClasses Nothing Nothing ["walk"] [] []]]
      live = slot {slotTaken = 2}
      snapshot = Snapshot [Listing ticket (Just 1)] [live, live] (const True) (const (Location "Park" Nothing))
      projected = projectSite snapshot authored
      shown = live {slotArea = "Park"}
      offer = ClassOffer shown [ClassTicketOption "walk" (price EUR 20) 1] Nothing
      expected = [scheduleClass Nothing Nothing 0 [shown], UpcomingClasses Nothing Nothing ["walk"] [] [offer]]
  check "catalogue requested through partial" (needsCatalogue authored)
  same "project definitions once" [shown] (siteSlots projected)
  same "expand the same live snapshot twice" (expected <> expected) (resolvePage projected page)
