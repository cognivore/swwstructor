{-# LANGUAGE OverloadedStrings #-}

-- A complete offline page on stdout, native resize diagnostics on stderr.
module Main (main) where

import Control.Monad (forM_)
import qualified Data.Text.IO as T
import qualified StickyWM as WM
import System.IO (hPutStrLn, stderr)
import Webmonad.Contrib.Block (Block, BlockSym (brandMark, navBar), navLink)
import Webmonad.Contrib.Content (Story (..), story)
import Webmonad.Contrib.Html (renderHtml)
import Webmonad.Contrib.Layout
import Webmonad.Contrib.Site (pageContentWidth, renderFullPage)
import Webmonad.Contrib.Templates (fromLayout, storyLayout)
import Webmonad.Contrib.Theme (Theme (themeFontUrl), defaultTheme)

frontPage :: Layout Block
frontPage = stack [mast, menu, stories]
  where
    mast = window (WM.chrome WM.Mast "mast" 90) (brandMark "Tide notes")
    menu = window (pinTo 0 stories (WM.chrome WM.Nav "menu" 36)) $
      navBar [navLink "Field notes" "#cove-head", navLink "Logbook" "#wind-head"]
    stories = stack [tall 1 0.625 28 features, grid 3 20 logbook]
    article key title body = namespace key (storyLayout (story title) {storyBody = Just body})
    features =
      [ article "cove" "The cove at low tide"
          "A double line of prints cuts across the mud. At the water's edge a pair of oystercatchers turns over small stones, working from opposite ends of the same pool."
      , article "path" "On the cliff path"
          "Sea thrift is flowering in the cracks of the old wall. The first buds opened on the south side."
      , article "light" "Last light"
          "The lighthouse beam reaches the far side of the bay just as the ferry departs."
      ]
    logbook =
      [ article "wind" "Wind" "A light westerly pushed the morning fog inland."
      , article "sound" "Sound" "The bell buoy rang twice in the wake of a fishing boat."
      , article "colour" "Colour" "In the shade of the pier the green water looked almost black."
      ]

main :: IO ()
main = do
  let theme = defaultTheme {themeFontUrl = Nothing}
      desktop = WM.Viewport 1280 800
  plan <- either (fail . show) pure (prepare frontPage)
  forM_ [desktop, WM.Viewport 390 844] $ \vp -> do
    boxes <- either (fail . show) pure (resize plan (WM.ctx0 vp) (pageContentWidth theme vp))
    hPutStrLn stderr (show (WM.vpW vp) <> "px, " <> show (length boxes)
      <> " windows, estimated height " <> show (WM.totalHeight boxes) <> "px")
  section <- either (fail . show) pure (fromLayout frontPage)
  T.putStrLn (renderHtml (renderFullPage theme Nothing "Tide notes" Nothing section desktop))
