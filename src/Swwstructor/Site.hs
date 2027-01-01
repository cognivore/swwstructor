{-# LANGUAGE OverloadedStrings #-}

-- | Compatibility surface for the constructor. The original workshop copy
-- belongs here. Other sites may choose their own 'Classes' and routes.
module Swwstructor.Site
  ( module Webmonad.Contrib.Site
  , renderStage
  , renderStageWith
  , renderStageWithFrames
  , renderStaticPage
  , renderStaticPageWith
  , renderFullPage
  , renderPreviewPage
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import StickyWM (Viewport)
import Webmonad.Contrib.Block (Classes (..), PageRole (Ordinary), defaultClasses, renderBlock, withPhotoFrames)
import Webmonad.Contrib.Framing (PhotoFrame)
import Webmonad.Contrib.Html (Html)
import Webmonad.Contrib.Site hiding
  ( renderFullPage, renderPreviewPage, renderStage, renderStageWith
  , renderStaticPage, renderStaticPageWith
  )
import Webmonad.Contrib.Templates (Section)
import Webmonad.Contrib.Theme (Theme)

classes :: Classes
classes = defaultClasses {classTitleFallback = "Japanese pastry workshop"}

renderStage :: Theme -> Section -> Viewport -> Html
renderStage th = renderStageWith th Map.empty

renderStageWith :: Theme -> Map String Double -> Section -> Viewport -> Html
renderStageWith = renderStageWithFrames Map.empty

renderStageWithFrames :: Map Text PhotoFrame -> Theme -> Map String Double -> Section -> Viewport -> Html
renderStageWithFrames frames = renderStageUsing (withPhotoFrames frames Ordinary (renderBlock classes))

renderStaticPage :: Theme -> Text -> Section -> Viewport -> Html
renderStaticPage th title = renderStaticPageWith th title Map.empty

renderStaticPageWith :: Theme -> Text -> Map String Double -> Section -> Viewport -> Html
renderStaticPageWith = renderStaticPageUsing classes

renderFullPage :: Theme -> Maybe Analytics -> Text -> Maybe Text -> Section -> Viewport -> Html
renderFullPage th analytics = renderPageWith classes (Public analytics) th

renderPreviewPage :: Theme -> Text -> Maybe Text -> Section -> Viewport -> Html
renderPreviewPage = renderPageWith classes Preview
