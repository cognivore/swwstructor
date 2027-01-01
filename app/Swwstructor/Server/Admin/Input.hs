{-# LANGUAGE OverloadedStrings #-}

-- | Validate editor envelopes before the backwards-compatible form parsers.
-- A truncated list must never silently become a request to clear the list.
module Swwstructor.Server.Admin.Input
  ( applyFields, source, validName, newPath, validateChange, require, listAction, generateAvailability
  , frameFields ) where

import Control.Monad (forM_, unless)
import Data.Bifunctor (first)
import Data.Char (isAscii, isAlphaNum, isControl, isDigit)
import Data.List (nub, (\\))
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay, diffDays, defaultTimeLocale, parseTimeM)
import Swwstructor.Content
import Swwstructor.Edit
import Swwstructor.Projection (siteSlots)
import Swwstructor.Server.Admin (appendGeneratedSlots, parseSection, parseTheme)
import Swwstructor.Server.Drafts (Target (..), changed)
import Swwstructor.Server.Store (EditError (..))
import Swwstructor.Templates (includeIssues)
import Text.Read (readMaybe)
import Swwstructor.Block (safeHref)

type Fields = [(Text,Text)]
type Checked a = Either EditError a

require :: Bool -> Text -> Checked ()
require ok reason = unless ok (Left (InvalidEdit reason))

frameFields :: Fields -> Checked (Text, Text, PhotoFrame)
frameFields ps = do
  require (length ps == 6 && all (\key -> M.member key values) ["url","revision","x","y","zoom","fit"])
    "Incomplete or duplicate photo settings. Reopen this photo and try again."
  require (validFrameUrl (value "url")) "Choose a photo in the library."
  require (not (T.null (value "revision"))) "Reopen this photo to get its latest settings."
  x <- percent "x"
  y <- percent "y"
  zoom <- percent "zoom"
  whole <- case value "fit" of
    "cover" -> Right False
    "contain" -> Right True
    _ -> Left (InvalidEdit "Choose cover or contain for this photo.")
  frame <- first (InvalidEdit . T.pack) (photoFrame x y zoom whole)
  pure (value "url", value "revision", frame)
  where
    values = M.fromList ps
    value key = M.findWithDefault "" key values
    percent key
      | let raw = value key, T.length raw <= 3, T.all isDigit raw, Just n <- readMaybe (T.unpack raw) = Right n
      | otherwise = Left (InvalidEdit ("Enter a whole percentage for " <> key <> "."))

validName :: Text -> Checked ()
validName name = require (not (T.null name) && T.length name <= 80 && not (T.any isControl name))
  "Give this block a name of 1 to 80 characters."

newPath :: Text -> Checked Text
newPath input = do
  let trimmed = T.strip input
      slug = maybe trimmed id (T.stripPrefix "/" trimmed)
      allowed c = isAscii c && (isAlphaNum c || c `elem` ("-._~" :: String))
  require ((trimmed == "/" || not (T.null slug)) && T.length slug <= 120 && T.all allowed slug)
    "Use a single page address such as /about-us. Choose letters, numbers, dashes or underscores."
  require (slug `notElem` [".","..","admin","health","assets","media","fonts","layout","email-challenge",
     "invite","checkout","success","cancel","booking","gift","gift-test","stripe","insights","buy","book"])
    "That address is reserved. Choose another address."
  pure ("/" <> slug)

source :: SiteSpec -> Target -> Maybe (Text,Int,Maybe Text,SectionSpec)
source site (Existing path i) = (path,i,Nothing,) <$> sectionAt path i site
source site (Adding path kind) | containerExists site path =
  (path,length (sectionsOf path site),Just kind,) <$> blankSection kind
source _ _ = Nothing

applyFields :: Target -> Fields -> SiteSpec -> Checked SiteSpec
applyFields target ps site = do
  require (M.size values == length ps) "The editor sent duplicate fields. Reload the draft before publishing."
  case target of
    SiteDetails -> do
      need ["title","description"]
      requireTitle
      pure (setSiteMeta (value "title") (value "description") site)
    PageTitle path -> do
      requireTitle
      pure (setPageTitle path (value "title") site)
    SiteTheme -> do
      need ["name","bg","fg","accent","muted","border","mastFont","bodyFont","displayFont","fontUrl","density"]
      integer "maxWidth" 240 10000
      integer "radius" 0 1000
      require (value "density" `elem` ["airy","cozy","compact"]) "Choose a density."
      forM_ ["name","bg","fg","accent","muted","border","mastFont","bodyFont","displayFont"] $ \key ->
        require (not (T.null (T.strip (value key)))) ("Fill in " <> key <> ".")
      pure (setTheme (parseTheme (siteTheme site) ps) site)
    _ -> case source site target of
      Nothing -> Left changed
      Just (path,i,kind,old) -> do
        require (value "type" == sectionTagOf old) "The section format changed. Reopen it to continue."
        validate old
        let sec = parseSection old ps
        case sec of
          ScheduleClass _ _ _ slots _ -> do
            mapM_ validSlot slots
            require (length (nub (map slotIdOf slots)) == length slots) "Two classes have the same date and start time."
          IncludePartial name -> require (name `elem` partialNames site) "Choose a shared block."
          _ -> pure ()
        require (null (includeIssues (put path i kind sec) \\ includeIssues site))
          "This block link is missing or would cause a loop."
        pure (put path i kind sec)
  where
    put p i kind sec = case kind of
      Just _ -> appendSection p sec site
      Nothing -> setSectionAt p i sec site
    values = M.fromList ps
    value name = M.findWithDefault "" name values
    need keys = forM_ keys $ \key ->
      require (M.member key values) ("Incomplete form. Check “" <> key <> "” and try again.")
    requireTitle = require (not (T.null (T.strip (value "title")))) "Enter a title."
    integer key low high = case readMaybe (T.unpack (value key)) :: Maybe Integer of
      Just n | n >= low && n <= high -> pure ()
      _ -> Left (InvalidEdit ("Enter a whole number between " <> number low <> " and " <> number high <> " for " <> key <> "."))
    decimal key low high = case readMaybe (T.unpack (value key)) :: Maybe Double of
      Just n | n >= low && n <= high -> pure ()
      _ -> Left (InvalidEdit ("Check the number in " <> key <> "."))
    url key = do
      let u = T.strip (value key)
      need [key]
      require (T.null u || safeHref u == u) ("Use a web address or a local path for " <> key <> ".")
    items name check = do
      let count = name <> "-count"
      integer count 0 1000
      case readMaybe (T.unpack (value count)) :: Maybe Int of
        Just n -> forM_ [0 .. n-1] $ \i -> check (name <> "-" <> number i <> "-")
        Nothing -> Left (InvalidEdit "Check the list length.")
    figure prefix = do
      need [prefix <> "caption"]
      url (prefix <> "src")
      decimal (prefix <> "aspect") 0.01 100
      decimal (prefix <> "cap") 1 10000
    stories name = items name $ \p -> do
      need (map (p <>) ["headline","kicker","dek","byline","timestamp","body"])
      url (p <> "href")
      figure (p <> "img-")
    links = items "links" $ \p -> need [p <> "label"] >> url (p <> "href")
    cta = do
      need ["cta-label"]
      url "cta-href"
      require (T.null (T.strip (value "cta-label")) == T.null (T.strip (value "cta-href")))
        "Give the button both a label and a link, or leave both blank."
    validate sec = case sec of
      Masthead{} -> need ["title","tagline"]
      CompactMasthead{} -> need ["title","tagline"]
      NavStrip{} -> links
      Ribbon{} -> links
      Hero{} -> need ["headline","kicker","dek","body"] >> figure "img-" >> cta
      FeatureSplit{} -> decimal "rho" 0.01 0.99 >> decimal "gutter" 0 2000 >> stories "main" >> stories "rail"
      StoryRow{} -> stories "stories"
      ProductGrid{} -> do
        need ["title","intro"]
        items "products" $ \p -> do
          need (map (p <>) ["name","blurb","price","currency","buy"])
          let currency = T.toLower (value (p <> "currency"))
              (whole,fraction) = T.breakOn "." (value (p <> "price"))
          require (currency `elem` ["eur","gbp","usd","jpy"]) "Choose a currency."
          require (not (T.null whole) && T.all isDigit whole &&
             (T.null fraction || (currency /= "jpy" && T.length fraction `elem` [2,3] && T.all isDigit (T.drop 1 fraction))))
            "Enter the price as an amount in this currency, for example 85 or 12.50."
          decimal (p <> "price") 0 1000000000
          figure (p <> "img-")
      StripeCatalog{} -> need ["title","intro"]
      ScheduleClass{} -> do
        need ["title","intro"]
        integer "maxWeekly" 0 1000
        items "slots" $ \p -> do
          need (map (p <>) ["date","start","end","description","area"])
          integer (p <> "cap") 1 100000
      UpcomingClasses{} -> do
        need ["title","intro","areaFilters","priceIds"]
        forM_ (filter (not . T.null) (map T.strip (T.lines (value "areaFilters")))) $ \line -> do
          let (label,area) = T.breakOn "=" line
          require (not (T.null (T.strip label) || T.null (T.strip (T.drop 1 area))))
            "Use one venue filter per line in the form Label = class area."
      RichColumns{} -> need ["title"] >> items "columns" (\p -> need [p <> "text"])
      Gallery{} -> need ["title"] >> items "images" figure
      CtaBand{} -> need ["headline","body"] >> cta
      Contact{} -> need ["title","body","email"]
      ProseSection{} -> need ["kicker","headline","body"]
      FooterBand{} -> need ["text"]
      IncludePartial{} -> need ["partial"]

number :: Show a => a -> Text
number = T.pack . show

validSlot :: SlotSpec -> Checked ()
validSlot s = do
  let day = readMaybe (T.unpack (slotDate s)) :: Maybe Day
      clock t = parseTimeM False defaultTimeLocale "%H:%M" (T.unpack t) :: Maybe TimeOfDay
  require (maybe False ((== slotDate s) . number) day) "Check the class date. Use YYYY-MM-DD."
  require (T.length (slotStart s) == 5 && T.length (slotEnd s) == 5 &&
        maybe False id ((<) <$> clock (slotStart s) <*> clock (slotEnd s)))
    "Enter a start and a later end time in 24-hour format."
  require (not (T.null (slotArea s))) "Add a class location."

-- | Compare by the same id used by the booking store. An occupied slot
-- cannot disappear, be replaced or pick up a conflicting second definition
-- through a section edit, a shared block, a page deletion or a restore.
validateChange :: Set Text -> SiteSpec -> SiteSpec -> Checked ()
validateChange booked before after = do
  require (null (includeIssues after \\ includeIssues before)) "Fix missing shared blocks or loops before publishing."
  let byId site = M.map nub (M.fromListWith (<>) [(slotIdOf s,[s]) | s <- siteSlots site])
      old = byId before
      new = byId after
  require (all (\key -> M.lookup key new == M.lookup key old) (S.toList booked))
    "A class has a booking or a checkout in progress. Manage it from Bookings."
  require (all (\(key,ss) -> length ss == 1 || Just ss == M.lookup key old) (M.toList new))
    "Different classes share a date and start time. Choose a different time."

generateAvailability :: Fields -> Checked [SlotSpec]
generateAvailability ps = do
  let day key = lookup key ps >>= readMaybe . T.unpack :: Maybe Day
      field key = maybe "" T.strip (lookup key ps)
      window key = let start = field (key <> "-start")
                       end = field (key <> "-end")
                   in T.null start == T.null end
  require (maybe False (\n -> n >= 0 && n < 366) (diffDays <$> day "gen-to" <*> day "gen-from"))
    "Choose a valid date range of up to one year."
  require (window "gen-aft" && window "gen-eve") "Complete both times for each class."
  require (maybe False (\n -> n > 0 && n <= 100000) (readMaybe (T.unpack (field "gen-cap")) :: Maybe Integer))
    "Enter a whole number of places per class."
  case appendGeneratedSlots ps (scheduleClass Nothing Nothing 0 []) of
    ScheduleClass _ _ _ ss@(_:_) _ -> mapM_ validSlot ss >> pure ss
    _ -> Left (InvalidEdit "Choose teaching days and a time window in this range.")

listAction :: Text -> Fields -> SectionSpec -> Checked SectionSpec
listAction action ps sec
  | action == "gen-slots", ScheduleClass t i w slots cs <- sec = do
      extra <- generateAvailability ps
      pure (ScheduleClass t i w (slots <> extra) cs)
  | Just name <- T.stripPrefix "add-" action = pure (addListItem name sec)
  | Just suffix <- T.stripPrefix "del-" action
  , (prefix,idx) <- T.breakOnEnd "-" suffix
  , Just name <- T.stripSuffix "-" prefix
  , Just i <- readMaybe (T.unpack idx), i >= 0 = pure (deleteListItem name i sec)
  | otherwise = Left (InvalidEdit "Choose an editing action.")
