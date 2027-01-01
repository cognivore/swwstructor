{-# LANGUAGE OverloadedStrings #-}

-- | Content reuse, independent of the layout and rendering interpreters.
-- An include references a definition, so the same edit reaches every reader.
-- Source indexes address the original definition even when the same partial
-- occurs several times in the flattened page.
module Webmonad.Contrib.Partials
  ( headerPartial
  , footerPartial
  , resolvePage
  , resolveWithOrigins
  , resolvePartialWithOrigins
  , expandSection
  , dependentPages
  , dependentPartials
  , photoUsage
  , wouldCreateCycle
  , IncludeIssue (..)
  , includeIssues
  ) where

import Data.Graph (SCC (CyclicSCC), stronglyConnComp)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Webmonad.Contrib.Content
  ( ImageRef (imgSrc)
  , PageSpec (pagePath, pageSections)
  , Partial (partialName, partialSections)
  , SectionSpec (IncludePartial)
  , SiteSpec (sitePages, sitePartials)
  , sectionImages
  )

-- | These two partials, when present, wrap every page automatically.
headerPartial, footerPartial :: Text
headerPartial = "header"
footerPartial = "footer"

-- A malformed legacy site can contain duplicate definitions. Preserve the
-- original first-definition-wins rule and let editors report 'DuplicatePartial'.
type Definitions = Map Text [SectionSpec]

definitions :: SiteSpec -> Definitions
definitions = foldr (\p -> Map.insert (partialName p) (partialSections p)) Map.empty . sitePartials

-- | The body between the site header and footer. Missing references and cyclic
-- edges produce no output. Use 'includeIssues' to flag them before publication.
resolvePage :: SiteSpec -> PageSpec -> [SectionSpec]
resolvePage site = map (\(_, _, s) -> s) . resolveWithOrigins site

-- | One entry per rendered section in the same order as 'resolvePage'.
-- @Nothing@ means the page body, @Just name@ the partial that owns that
-- section. The zero-based index is local to that source, /not/ the flattened
-- page. Two references to one partial deliberately share a source address.
resolveWithOrigins :: SiteSpec -> PageSpec -> [(Maybe Text, Int, SectionSpec)]
resolveWithOrigins site pg =
  named headerPartial <> expand defs Set.empty Nothing (pageSections pg) <> named footerPartial
  where
    defs = definitions site
    named name = expand defs Set.empty Nothing [IncludePartial name]

-- | Preview a reusable definition with the same source map as a page,
-- without wrapping it in the automatic site header and footer.
resolvePartialWithOrigins :: SiteSpec -> Text -> [(Maybe Text, Int, SectionSpec)]
resolvePartialWithOrigins site name =
  expand (definitions site) Set.empty Nothing [IncludePartial name]

-- | Expand an individual authored section, optionally inside the given chain
-- of partial names. Useful when previewing just a shared component.
expandSection :: SiteSpec -> [Text] -> SectionSpec -> [SectionSpec]
expandSection site seen sec =
  [s | (_, _, s) <- expand (definitions site) (Set.fromList seen) Nothing [sec]]

-- Guard the current branch, never the entire traversal. Including the same
-- definition from two sibling branches is ordinary reuse.
expand :: Definitions -> Set Text -> Maybe Text -> [SectionSpec] -> [(Maybe Text, Int, SectionSpec)]
expand defs seen owner = concat . zipWith step [0 ..]
  where
    step _ (IncludePartial name)
      | Set.member name seen = []
      | Just ss <- Map.lookup name defs = expand defs (Set.insert name seen) (Just name) ss
      | otherwise = []
    step i section = [(owner, i, section)]

-- Dependency queries walk the graph of /definitions/ without materialising all
-- occurrences in the page. This matters for heavily reused nested fragments.
references :: [SectionSpec] -> [Text]
references ss = [name | IncludePartial name <- ss]

type Graph = Map Text [Text]

reachable :: Graph -> [Text] -> Set Text
reachable graph = visit Set.empty
  where
    visit seen [] = seen
    visit seen (name : names)
      | Set.member name seen = visit seen names
      | otherwise = visit (Set.insert name seen) (Map.findWithDefault [] name graph <> names)

dependents :: SiteSpec -> Text -> Set Text
dependents site start = reachable parents [start]
  where
    parents = Map.fromListWith (<>)
      [(name, [owner]) | (owner, ss) <- Map.toList (definitions site), name <- references ss]

-- | Every authored page that would see an edit to the given partial, once in
-- site order. Includes nested references through the header and footer.
-- Synthetic routes created by the host application are outside this list.
dependentPages :: SiteSpec -> Text -> [PageSpec]
dependentPages site name =
  [pg | pg <- sitePages site, any (`Set.member` users) (headerPartial : footerPartial : references (pageSections pg))]
  where
    users = dependents site name

-- | Direct and indirect users in definition order. Includes partials that are
-- not on any page yet, so editing tools can avoid breaking unpublished work.
dependentPartials :: SiteSpec -> Text -> [Partial]
dependentPartials site name = [p | p <- sitePartials site, Set.member (partialName p) users]
  where
    users = Set.delete name (dependents site name)

-- | Reverse index of photo URLs to the pages using them, once in site
-- order. Inspect each definition's images once. Repeated and nested
-- includes need no expanded layout, even when a page uses many photos.
photoUsage :: SiteSpec -> Map Text [Text]
photoUsage site = Map.fromListWith (<>)
  [(url, [pagePath pg]) | pg <- reverse (sitePages site), url <- Set.toList (onPage (pageSections pg))]
  where
    defs = definitions site
    links = Map.map references defs
    shared = Map.map sources defs
    onPage sections =
      let names = reachable links (headerPartial : footerPartial : references sections)
       in Set.unions (sources sections : mapMaybe (`Map.lookup` shared) (Set.toList names))
    sources = Set.fromList . mapMaybe imgSrc . concatMap sectionImages

-- | Would adding @IncludePartial child@ to @parent@ close a loop? Works with
-- proposed names too, so an editor can check an extraction before writing it.
wouldCreateCycle :: SiteSpec -> Text -> Text -> Bool
wouldCreateCycle site parent child =
  Set.member parent (reachable (Map.map references (definitions site)) [child])

-- | Diagnostics from the original, unexpanded content. Missing references
-- include the owner, zero-based local index and missing name. Cycles list the
-- members of each strongly connected component once, in name order.
data IncludeIssue
  = DuplicatePartial !Text
  | MissingOnPage !Text !Int !Text
  | MissingInPartial !Text !Int !Text
  | IncludeCycle ![Text]
  deriving (Eq, Show)

-- | Check every definition, including partials that are not on a page yet.
-- Automatic header and footer references are optional.
includeIssues :: SiteSpec -> [IncludeIssue]
includeIssues site =
  [DuplicatePartial name | (name, count) <- Map.toList counts, count > 1]
    <> concat [missing (MissingOnPage (pagePath pg)) (pageSections pg) | pg <- sitePages site]
    <> concat [missing (MissingInPartial (partialName p)) (partialSections p) | p <- sitePartials site]
    <> [IncludeCycle (sort members) | CyclicSCC members <- stronglyConnComp graph]
  where
    defs = definitions site
    counts = Map.fromListWith (+) [(partialName p, 1 :: Int) | p <- sitePartials site]
    graph = [(name, name, references ss) | (name, ss) <- Map.toList defs]
    missing problem ss =
      [problem index name | (index, IncludePartial name) <- zip [0 ..] ss, Map.notMember name defs]
