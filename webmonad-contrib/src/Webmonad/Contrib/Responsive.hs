{-# LANGUAGE OverloadedStrings #-}

-- | A CSS Grid interpreter for 'LayoutSym'. The engine owns the layout
-- language, column weights, breakpoint and spacing. The browser supplies
-- intrinsic heights in the same pass that lays out text. The DOM stays in
-- reading order, including when a split re-homes to a stack.
module Webmonad.Contrib.Responsive
  ( Responsive
  , runResponsive
  , runResponsiveSections
  , responsiveCss
  , figureStyle
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import StickyWM (LayoutSym (..), MeasureSpec (MFigure), Win (wSpec), breakpointPx, colWidths, gap)
import Webmonad.Contrib.Html (Html, elAttr, htmlConcat)

-- | Fold a document with 'StickyWM.build', then supply the renderer for each
-- window. The interpreter has no dependency on the block or site vocabulary.
type Attrs = [(Text,Text)]
newtype Responsive = Responsive (Attrs -> [Text] -> (Win -> Html) -> Html)

runResponsive :: Responsive -> (Win -> Html) -> Html
runResponsive = runResponsiveSections []

-- | Label the top-level groups with their template kind. Styling then
-- survives page reordering and reuse, without any additional grid boxes
-- or dependence on positional window IDs. Untagged children still render.
runResponsiveSections :: [Text] -> Responsive -> (Win -> Html) -> Html
runResponsiveSections kinds (Responsive draw) = draw [] kinds

instance LayoutSym Responsive where
  leaf w = Responsive (\_ _ render -> render w)
  stack = group [("class", "sww-stack")]
  splitN _ [] = stack []
  splitN gutter columns =
    group [("class", "sww-split"), ("style", tracks)] (map snd columns)
    where
      -- CSS distributes less than the full space if the sum is below 1fr.
      -- Normalise via the engine with one unit per column to avoid that edge.
      widths = colWidths (fromIntegral (length columns)) 0 (map fst columns)
      track width = "minmax(0," <> number width <> "fr)"
      tracks = "--sww-tracks:" <> T.unwords (map track widths) <> ";--sww-gutter:" <> px gutter <> ";"

group :: [(Text, Text)] -> [Responsive] -> Responsive
group attrs children = Responsive $ \extra kinds render ->
  let labels = map (\kind -> [("data-section",kind)]) kinds <> repeat []
   in elAttr "div" (attrs <> extra)
        (htmlConcat [child tag [] render | (tag, Responsive child) <- zip labels children])

-- | Shared rules for all responsive stages. A zero minimum track width
-- prevents a long word or intrinsic image width from widening its column.
-- A stack containing a single child still defines a grid formatting context.
responsiveCss :: Text
responsiveCss =
  T.unlines
    [ ".sww-stack,.sww-split{display:grid;grid-template-columns:minmax(0,1fr);"
    , "align-items:start;align-content:start;min-width:0;row-gap:" <> px gap <> ";}"
    , ".sww-stack>.sww-win,.sww-split>.sww-win{min-width:0;overflow-wrap:anywhere;}"
    , ".sww-stage[data-responsive] [data-sticky]{position:relative;}"
    -- A percentage-height child of an aspect-ratio box can resolve against
    -- the uncapped height in WebKit. The track uses the actual capped size.
    , ".sww-stage[data-responsive] .sww-win-figure,[data-section=gallery] .sww-photo{"
    , "display:grid;grid-template:minmax(0,1fr)/minmax(0,1fr);}"
    , "[data-sww-figure],[data-section=gallery] .sww-photo{width:100%;min-height:0;contain:size;overflow:hidden;"
    , "aspect-ratio:var(--sww-aspect-ratio);max-height:var(--sww-max-height);}"
    , ".sww-stage[data-responsive] .sww-win-figure .sww-figure{min-height:0;}"
    -- WebKit can reuse the old auto track after a change of width, even
    -- though the image itself has resized. Re-measure the intrinsic rows.
    , ":is(.sww-stack,.sww-split):has(>.sww-win-figure){grid-auto-rows:max-content;}"
    , "@media (min-width:" <> px breakpointPx <> "){"
    , ".sww-split{grid-template-columns:var(--sww-tracks);column-gap:var(--sww-gutter);}}"
    -- Gallery rows depend on available room. State both sides explicitly
    -- so shrinking a desktop viewport or an embed resets its old columns.
    , ".sww-stage[data-responsive] [data-section=gallery]{container:sww-gallery / inline-size;}"
    -- Use the whole weighted column for the photo. The caption can then
    -- wrap below it without changing the crop. Empty figures keep their box.
    , "[data-section=gallery] [data-sww-figure]:has(.sww-photo){padding:0;contain:none;aspect-ratio:auto;max-height:none;}"
    , "[data-section=gallery] .sww-figure-img{height:auto;display:flex;flex-direction:column;}"
    , "@container sww-gallery (width < 34rem){[data-section=gallery] .sww-split{grid-template-columns:minmax(0,1fr);column-gap:0;}}"
    , "@container sww-gallery (width >= 34rem){.sww-split{grid-template-columns:var(--sww-tracks);column-gap:var(--sww-gutter);}}"
    ]

-- | Supply the engine's aspect and height limit to 'responsiveCss'.
-- Inheritable dimensions let the photo itself own the crop in a gallery.
figureStyle :: Win -> [(Text, Text)]
figureStyle w = case wSpec w of
  MFigure aspect cap ->
    [ ("data-sww-figure", "")
    , ("style", "--sww-aspect-ratio:" <> number aspect <> ";--sww-max-height:" <> px cap <> ";")
    ]
  _ -> []

number :: Double -> Text
number = T.pack . show

px :: Double -> Text
px n = number n <> "px"
