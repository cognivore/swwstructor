{-# LANGUAGE OverloadedStrings #-}

-- | Version history is restricted to site content. Neither a restore nor the
-- preview touches sales, reservations, media files or service credentials.
module Swwstructor.Server.Admin.History (historyPage, reviewPage, restore) where

import Data.Maybe (fromMaybe)
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import Swwstructor.Content
import Swwstructor.Edit
import Swwstructor.Html
import Swwstructor.Server.Admin.Shell
import Swwstructor.Server.Revisions
import Swwstructor.Server.Store
import Swwstructor.Templates (photoUsage)

historyPage :: Int -> [(Version, Maybe SiteSpec)] -> Bool -> Html
historyPage offset entries more = editorDoc "Version history" $
  elAttr "div" [("class","wrap version-list")] (
    el "header" (el "h1" (esc "Version history")
      <> elAttr "p" [("class","muted")] (esc "Review a previous copy before restoring. Each publish keeps the version it replaced."))
    <> elAttr "div" [("id","studio-drafts"),("hidden","")] mempty
    <> elAttr "section" [("class","card")] (
      if null entries then el "p" (esc "Your first saved changes will appear here.")
      else htmlConcat (map row entries))
    <> elAttr "nav" [("class","inline"),("aria-label","History pages")] (
         (if offset > 0 then link (max 0 (offset-20)) "Newer" else mempty)
         <> if more then link (offset+20) "Older" else mempty))
  where
    link n label = elAttr "a" [("href","/admin/history?offset=" <> T.pack (show n))] (esc label)
    row (v, state) = elAttr "a" [("class","version-row"),("href","/admin/history?v=" <> versionId v)] (
      icon "history" <> el "span" (
        el "strong" (esc (T.pack (formatTime defaultTimeLocale "%e %b %Y, %H:%M:%S UTC" (versionTime v))))
        <> elAttr "span" [("class","muted")] (esc (case state of
              Nothing -> "Could not verify this snapshot"
              Just s -> siteTitle s <> " · " <> T.pack (show (length (sitePages s))) <> " pages")))
      <> icon "arrow-right")

reviewPage :: Text -> SiteSpec -> SiteSpec -> Html
reviewPage version live previous = editorDoc "Review a version" $
  elAttr "div" [("class","wrap version-list")] (
    elAttr "a" [("href","/admin/history")] (esc "← Version history")
    <> el "header" (el "h1" (esc "Review changes") <> elAttr "p" [("class","muted")]
          (esc "Compare this earlier copy with the current site. A restore saves another version. Tickets, original photos and account settings stay as they are."))
    <> elAttr "div" [("class","card")] (if null changes then el "p" (esc "This version is already live.") else htmlConcat changes)
    <> if null changes then mempty else restoreButton "all" "" "Restore entire site")
  where
    changes =
      [row "Theme" "theme" "" | siteTheme live /= siteTheme previous]
      <> [row "Site title and description" "site" "" | siteMetaRevision live /= siteMetaRevision previous]
      <> [frameRow url | url <- M.keys (M.union (siteFrames live) (siteFrames previous))
                       , frameFor live url /= frameFor previous url]
      <> [row (fromMaybe p (partialPathName p)) "container" p
         | p <- nub (paths previous <> paths live)
         , containerExists live p /= containerExists previous p || containerRevision live p /= containerRevision previous p]
    paths s = map pagePath (sitePages s) <> map (partialPath . partialName) (sitePartials s)
    earlierUses = photoUsage previous
    frameRow url = elAttr "div" [("class","restore-row")] (
      el "strong" (esc ("Photo framing · " <> url))
      <> elAttr "div" [("class","inline")] (
        el "span" (esc (framing (frameFor previous url)))
        <> (case M.lookup url earlierUses of
              Just (p:_) -> preview p
              _ -> mempty)
        <> restoreButton "frame" url "Restore"))
    framing frame
      | fitWhole frame = "Full photo"
      | otherwise = "Focus " <> pct (focusX frame) <> ", " <> pct (focusY frame) <> " · Zoom " <> pct (frameZoom frame)
    pct n = T.pack (show n) <> "%"
    preview path = elAttr "a" [("href","/admin/render?v=" <> version <> "&path=" <> component (if T.null path then "/" else path))
                              ,("target","_blank"),("rel","noopener")] (esc "Preview")
    row title kind path = elAttr "div" [("class","restore-row")] (
      el "strong" (esc title)
      <> if kind == "container" && not (containerExists previous path)
           then el "span" (esc "Added since this version")
           else elAttr "div" [("class","inline")] (
             (if kind == "site" then el "span" (esc (siteTitle previous <> " · " <> siteDescription previous))
              else preview path)
             <> restoreButton kind path "Restore"))
    restoreButton kind path label = elAttr "form"
      [("method","post"),("action","/admin/history/restore")
      ,("data-confirm",if kind=="all" then "Restore all pages, shared blocks, photo framing, site details and theme?" else "Restore just this item?")] (
       hidden "v" version <> hidden "revision" (if kind == "frame" then frameRevision live path else siteRevision live)
       <> hidden "scope" kind <> hidden "path" path
       <> elAttr "button" [("class","button"),("type","submit")] (esc label))

-- | Select a previous item without rolling back unrelated changes.
restore :: Text -> Text -> SiteSpec -> SiteSpec -> Either EditError SiteSpec
restore "all" _ previous _ = Right previous
restore "theme" _ previous live = Right live {siteTheme = siteTheme previous}
restore "site" _ previous live = Right (setSiteMeta (siteTitle previous) (siteDescription previous) live)
restore "frame" url previous live
  | M.member url (siteFrames previous) || M.member url (siteFrames live) =
      let frames = M.alter (const (M.lookup url (siteFrames previous))) url (siteFrames live)
       in Right (withSiteFrames frames live)
restore "container" path previous live
  | Just name <- partialPathName path
  , [old] <- filter ((== name) . partialName) (sitePartials previous) =
      Right live {sitePartials = replaceBy partialName old (sitePartials live)}
  | [old] <- filter ((== path) . pagePath) (sitePages previous) =
      Right live {sitePages = replaceBy pagePath old (sitePages live)}
  where
    replaceBy key old current = case break ((== key old) . key) current of
      (_, []) -> current <> [old]
      (before,_:after) -> before <> [old] <> after
restore _ _ _ _ = Left (InvalidEdit "Choose an item present in the saved version.")
