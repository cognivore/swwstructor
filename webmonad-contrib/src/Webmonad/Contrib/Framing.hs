{-# LANGUAGE OverloadedStrings #-}

-- | Non-destructive photo settings shared by every use of a local image.
-- The focus is a percentage of the original image, independent of its
-- eventual box size. Zoom is a percentage of the initial cover scale.
module Webmonad.Contrib.Framing
  ( PhotoFrame, photoFrame, defaultFrame
  , focusX, focusY, frameZoom, fitWhole
  , frameToJSON, frameFromJSON, framesToJSON, framesFromJSON
  , validFrameUrl, isSafeMediaName
  ) where

import Control.Monad (unless)
import Data.Char (isAlphaNum, isAscii)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import StickyWM (JSON (..), jnum, (.:))

-- Keep the constructor and record updates private so even hand-authored
-- Haskell sites must go through the same bounds checks as the JSON codec.
data PhotoFrame = PhotoFrame !Int !Int !Int !Bool
  deriving (Eq, Show)

focusX, focusY, frameZoom :: PhotoFrame -> Int
focusX (PhotoFrame x _ _ _) = x
focusY (PhotoFrame _ y _ _) = y
frameZoom (PhotoFrame _ _ z _) = z

fitWhole :: PhotoFrame -> Bool
fitWhole (PhotoFrame _ _ _ whole) = whole

defaultFrame :: PhotoFrame
defaultFrame = PhotoFrame 50 50 100 False

photoFrame :: Int -> Int -> Int -> Bool -> Either String PhotoFrame
photoFrame x y zoom whole
  | x < 0 || x > 100 || y < 0 || y > 100 = Left "Choose a focus between 0% and 100% on each axis."
  | zoom < 100 || zoom > 250 = Left "Choose a zoom between 100% and 250%."
  | otherwise = Right (PhotoFrame x y zoom whole)

frameToJSON :: PhotoFrame -> JSON
frameToJSON (PhotoFrame x y zoom whole) = JObj
  [ ("x", JNum (fromIntegral x)), ("y", JNum (fromIntegral y))
  , ("zoom", JNum (fromIntegral zoom)), ("fit", JStr (if whole then "contain" else "cover"))
  ]

frameFromJSON :: JSON -> Either String PhotoFrame
frameFromJSON v@(JObj fields) | length fields == 4 = do
  x <- percent "x"
  y <- percent "y"
  zoom <- percent "zoom"
  fit <- v .: "fit"
  whole <- case fit of
    JStr "cover" -> Right False
    JStr "contain" -> Right True
    _ -> Left "Choose cover or contain for this photo."
  photoFrame x y zoom whole
  where
    percent key = do
      n <- jnum =<< v .: key
      if n >= 0 && n <= 250 && n == fromIntegral (round n :: Int)
        then Right (round n)
        else Left ("Expected a whole percentage for " <> key <> ".")
frameFromJSON _ = Left "Each photo frame needs x, y, zoom and fit."

framesToJSON :: Map Text PhotoFrame -> JSON
framesToJSON frames = JObj [(T.unpack url, frameToJSON f) | (url, f) <- M.toList frames]

framesFromJSON :: JSON -> Either String (Map Text PhotoFrame)
framesFromJSON (JObj entries) = do
  frames <- M.fromList <$> traverse parse entries
  unless (M.size frames == length entries) (Left "Duplicate photo URL in frames.")
  pure frames
  where
    parse (path, value) = do
      let url = T.pack path
      unless (validFrameUrl url) (Left "Choose a local /assets/ or /media/ photo.")
      frame <- frameFromJSON value
      pure (url, frame)
framesFromJSON _ = Left "Expected a map of photo URLs to frames."

-- | Exactly one canonical key per local file. The same filename check
-- governs uploading, serving, deleting and editing an image.
validFrameUrl :: Text -> Bool
validFrameUrl url = any (maybe False isSafeMediaName . (`T.stripPrefix` url)) ["/assets/", "/media/"]

isSafeMediaName :: Text -> Bool
isSafeMediaName name =
  not (T.null name)
    && T.length name <= 120
    && not ("." `T.isPrefixOf` name)
    && not (".." `T.isInfixOf` name)
    && T.all ok name
  where
    ok c = (isAscii c && isAlphaNum c) || c == '-' || c == '_' || c == '.'
