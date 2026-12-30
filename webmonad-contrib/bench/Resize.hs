-- Time repeated viewport changes after building and warming one plan.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified StickyWM as WM
import System.CPUTime (getCPUTime)
import Text.Printf (printf)
import Webmonad.Contrib.Layout

front :: Int -> Layout ()
front count =
  let card i = namespace (show i) $ stack
        [ window (WM.headline "title" (24 + i `mod` 48)) ()
        , window (WM.figure "picture" 1.5 240) ()
        , window (WM.prose "copy" (200 + i `mod` 500)) ()
        ]
      (features, rest) = splitAt 4 (map card [1 .. count])
   in stack [tall 1 0.625 24 features, grid 4 16 rest]

-- Each step changes the width and supplies one fresh measured height. Fold
-- every coordinate into a checksum so laziness cannot skip the placements.
frame :: Plan () -> Int -> Double
frame plan i =
  let width = 320 + fromIntegral ((i * 73) `mod` 1121)
      measured = Map.singleton "1-copy" (80 + fromIntegral (i `mod` 180))
      ctx = WM.Ctx (WM.Viewport width 768) measured
      add acc (_, WM.Rect x y w h) = acc + x + y + w + h
   in case resize plan ctx (width - 32) of
        Left err -> error (show err)
        Right ps -> F.foldl' add 0 ps

main :: IO ()
main = forM_ [12, 120, 1200] $ \count -> do
  plan <- either (fail . show) pure (prepare (front count))
  let iterations = 120000 `div` count
  _ <- evaluate (frame plan 0 + frame plan 10)
  start <- getCPUTime
  checksum <- evaluate (F.foldl' (\acc i -> acc + frame plan i) 0 [1 .. iterations])
  end <- getCPUTime
  let micros = fromIntegral (end - start) / 1e6 / fromIntegral iterations :: Double
  printf "%4d windows  %5d resizes  %9.2f CPU us/resize  checksum %.2f\n"
    (Map.size (payloads plan)) iterations micros checksum
