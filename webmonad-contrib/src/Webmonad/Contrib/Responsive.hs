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
    , "@media (min-width:" <> px breakpointPx <> "){"
    , ".sww-split{grid-template-columns:var(--sww-tracks);column-gap:var(--sww-gutter);}}"
    ]

-- | Express the engine's capped aspect crop in CSS. Other windows use the
-- browser's real height, just as a measured 'StickyWM.Ctx' overrides their
-- analytic estimate. Size containment prevents a portrait image escaping.
figureStyle :: Win -> [(Text, Text)]
figureStyle w = case wSpec w of
  MFigure aspect cap ->
    [ ("style", "width:100%;min-height:0;contain:size;overflow:hidden;aspect-ratio:"
                 <> number aspect <> ";max-height:" <> px cap <> ";")
    ]
  _ -> []

number :: Double -> Text
number = T.pack . show

px :: Double -> Text
px n = number n <> "px"
