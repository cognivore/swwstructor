-- | Tiling combinators over arbitrary payloads. Each window gets its content
-- at construction. The window manager only sees the resulting 'Document'.
-- Its native placement, well-formedness, JSON and responsive HTML interpreters
-- all consume the very same tree.
--
-- @
-- let news = tall 1 0.65 24 articles
--     nav  = window (pinTo 0 news (chrome Nav "menu" 40)) links
-- in stack [nav, news]
-- @
--
-- Each split re-homes to a stack in reading order at the engine breakpoint.
-- Reuse a layout under different 'namespace's to keep its references local.
module Webmonad.Contrib.Layout
  ( Layout
  , window
  , stack
  , columns
  , row
  , beside
  , tall
  , grid
  , weightedGrid
  , pinTo
  , namespace
  , mapWindows
  , document
  , entries
  , LayoutError (..)
  , prepare
  , Plan
  , payloads
  , resize
  ) where

import Control.Monad (foldM, forM_, unless, when)
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified StickyWM as WM
import StickyWM (Ctx (..), Document (..), MeasureSpec (..), Placement, Win (..), WinId)

-- The only way to add a leaf is 'window'. The sequence follows leaf order,
-- even through splits, so concatenation needs neither an ID lookup nor a
-- duplicate-key policy. A functor may interpret the contents independently.
data Layout a = Layout !Document !(Seq a)
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | A named, measured window carrying a value of the caller's choice.
window :: Win -> a -> Layout a
window w = Layout (WM.leaf w) . Seq.singleton

-- | The original engine tree, suitable for 'WM.build' or 'WM.documentToJSON'.
document :: Layout a -> Document
document (Layout d _) = d

-- | Contents in reading order. Duplicate keys are visible here and rejected
-- by 'prepare', never silently dropped by a left-biased map union.
entries :: Layout a -> [(WinId, a)]
entries (Layout d xs) = zip (WM.leafIds d) (toList xs)

values :: Layout a -> Seq a
values (Layout _ xs) = xs

-- | Vertical flow. An empty stack is the empty document.
stack :: [Layout a] -> Layout a
stack xs = Layout (WM.stack (map document xs)) (foldMap values xs)

-- | Weighted columns with a horizontal gutter in CSS pixels. A feed that
-- returns no columns produces a well-formed empty stack.
columns :: Double -> [(Double, Layout a)] -> Layout a
columns _ [] = stack []
columns gutter cs =
  Layout (WM.splitN gutter [(weight, document x) | (weight, x) <- cs]) (foldMap (values . snd) cs)

-- | Equal-weight columns.
row :: Double -> [Layout a] -> Layout a
row gutter = columns gutter . map (1,)

-- | A primary and secondary column. The first argument is the fraction
-- of available width for the primary column, then the horizontal gutter.
beside :: Double -> Double -> Layout a -> Layout a -> Layout a
beside ratio gutter mainCol rail =
  Layout (WM.split2 ratio gutter (document mainCol) (document rail)) (values mainCol <> values rail)

-- | XMonad's master/stack arrangement. Keep the first @n@ items in a
-- vertically stacked master area and put the others in a rail. When either
-- side would be empty, give the populated side the entire width.
tall :: Int -> Double -> Double -> [Layout a] -> Layout a
tall n ratio gutter xs = case splitAt n xs of
  ([], _) -> stack xs
  (_, []) -> stack xs
  (masters, rest) -> beside ratio gutter (stack masters) (stack rest)

-- | Row-major grid, with at most @n@ columns per row. A short final row
-- shares its available width equally. Nonpositive limits mean a single
-- column. Handles an empty or changing catalogue without empty splits.
grid :: Int -> Double -> [Layout a] -> Layout a
grid n gutter = weightedGrid n gutter . map (1,)

-- | Like 'grid', with independent weights per row. Using width / height
-- as the weight gives neighbouring pictures the same natural height.
weightedGrid :: Int -> Double -> [(Double, Layout a)] -> Layout a
weightedGrid n gutter xs
  | n <= 1 = stack (map snd xs)
  | otherwise = case splitAt n xs of
      (_, []) -> columns gutter xs
      (first, rest) -> stack (columns gutter first : more rest)
  where
    more [] = []
    more ys = let (current, later) = splitAt n ys in columns gutter current : more later

-- | Pin a window until the bottom of the referenced group. This only names
-- the group. Compose the window and its group into the result exactly once.
pinTo :: Double -> Layout a -> Win -> Win
pinTo offset group = WM.stickyTo offset (WM.leafIds (document group))

-- | Prefix the IDs and references of a self-contained component together.
-- Keys are joined by a hyphen. The content is left untouched.
namespace :: String -> Layout a -> Layout a
namespace prefix = mapWindows rename
  where
    qualify name = prefix <> "-" <> name
    rename w = w {wId = qualify (wId w), wRefs = map qualify (wRefs w)}

-- | Apply a window modifier without changing the contents or tree shape.
-- Use 'namespace' when renaming a whole group of related windows.
mapWindows :: (Win -> Win) -> Layout a -> Layout a
mapWindows f (Layout d xs) = Layout (go d) xs
  where
    go (DLeaf w) = DLeaf (f w)
    go (DStack ds) = DStack (map go ds)
    go (DSplitN g cs) = DSplitN g [(r, go sub) | (r, sub) <- cs]

-- | Invalid construction or viewport input. Width-specific failures are
-- reported on resize, because even valid weights can run out of gutter space.
data LayoutError
  = InvalidWindowId !WinId
  | DuplicateWindow !WinId
  | UnknownReference !WinId !WinId
  | InvalidMeasure !WinId !MeasureSpec
  | InvalidOffset !WinId !Double
  | InvalidOverride !WinId !Double
  | InvalidGeometry !WM.Viewport !Double
  deriving (Eq, Show)

-- | Cached engine interpreters and the checked ID index for a single layout.
-- Build this once per content change, then pass it to 'resize' for every
-- viewport or new set of measured heights.
data Plan a = Plan !(Map WinId a) !WM.Geom !WM.Wf

payloads :: Plan a -> Map WinId a
payloads (Plan xs _ _) = xs

finite :: Double -> Bool
finite n = not (isNaN n || isInfinite n)

validMeasure :: MeasureSpec -> Bool
validMeasure spec = case spec of
  MProse n -> n >= 0
  MHeadline n -> n >= 0
  MText n c h -> n >= 0 && positive c && positive h
  MFigure a h -> positive a && finite h && h >= 0
  MFixed h -> finite h && h >= 0
  where
    positive n = finite n && n > 0

-- | Index a layout once. Requires nonblank, whitespace-free IDs unique
-- throughout the layout and references that resolve to existing windows.
prepare :: Layout a -> Either LayoutError (Plan a)
prepare layout = do
  index <- foldM insert Map.empty (entries layout)
  forM_ (WM.leaves d) $ \w -> do
    unless (validMeasure (wSpec w)) (Left (InvalidMeasure (wId w) (wSpec w)))
    forM_ (wSticky w) $ \offset ->
      unless (finite offset) (Left (InvalidOffset (wId w) offset))
    forM_ (wRefs w) $ \ref ->
      unless (Map.member ref index) (Left (UnknownReference (wId w) ref))
  pure (Plan index (WM.build d) (WM.build d))
  where
    d = document layout
    insert index (key, value) = do
      when (null key || any isSpace key) (Left (InvalidWindowId key))
      when (Map.member key index) (Left (DuplicateWindow key))
      pure (Map.insert key value index)

-- | Recompute rectangles with the pinned engine. The parent width can be
-- smaller than the viewport, for example a page with outer gutters. Stale
-- measurements for missing IDs are ignored by the engine.
resize :: Plan a -> Ctx -> Double -> Either LayoutError [Placement]
resize (Plan _ geom wf) ctx width = do
  let vp = ctxViewport ctx
      positive x = finite x && x > 0
  unless (all positive [WM.vpW vp, WM.vpH vp, width] && WM.wellFormed wf vp width) (Left (InvalidGeometry vp width))
  forM_ (Map.toList (ctxOverrides ctx)) $ \(key, height) ->
    unless (finite height && height >= 0) (Left (InvalidOverride key height))
  pure (WM.solveWith ctx geom width)
