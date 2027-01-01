{-# LANGUAGE OverloadedStrings #-}

-- | The HTTP boundary for content editing. Reads and previews never mutate
-- the site. Every publication checks both its source and its shared draft
-- against the live versions while holding the same lock as schedule edits.
module Swwstructor.Server.Admin.Editor (editorRoutes) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless, void)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Network.HTTP.Types.Status
  (status204, status303, status400, status403, status404, status409, status503)
import StickyWM (JSON (..), encode)
import Swwstructor.Content
import Swwstructor.Edit
import Swwstructor.Html (Html, elAttr, htmlConcat, rawHtml, renderHtml)
import Swwstructor.Media (contentTypeFor, isSafeMediaName)
import Swwstructor.Server.Admin
import Swwstructor.Server.Admin.History
import Swwstructor.Server.Admin.Input
import Swwstructor.Server.Drafts
import Swwstructor.Server.Media (MediaEntry (..))
import Swwstructor.Server.Revisions
import Swwstructor.Server.Store
import Swwstructor.Site (Publication (..), PageMode (Preview), renderPublicationWithFrames)
import Swwstructor.Templates
import Text.Read (readMaybe)
import Web.Scotty
  ( ActionM, ScottyM, body, captureParam, finish, formParams, get, header, html
  , post, queryParamMaybe, raw, setHeader, status, text )

editorRoutes
  :: Publication -> SiteStore -> IO (Set Text) -> (SiteSpec -> ActionM SiteSpec)
  -> (ActionM () -> ActionM ()) -> ActionM Bool
  -> IO [MediaEntry] -> IO [MediaEntry] -> ScottyM ()
editorRoutes publication store occupied resolve gate sameOrigin photos assets = do
  get "/admin/page" $ gate $ do
    site <- current
    path <- query "path" "/"
    if containerExists site path then view (pageEditorPage site path Nothing) else missing
  get "/admin/section" $ gate $ do
    site <- current
    target <- sectionTarget
    case describe site target >> source site target of
      Just (path,i,kind,sec) -> view (sectionFormPage site path i kind sec Nothing)
      Nothing -> missing
  get "/admin/theme" $ gate $ current >>= \s -> view (themeEditorPage (siteTheme s) Nothing)
  get "/admin/template" $ gate $ current >>= \s -> view (templatePage s Nothing)
  get "/admin/render" $ gate $ do
    path <- query "path" "/"
    version <- queryParamMaybe "v"
    site <- maybe current (checked . readVersion store) version
    preview path site
  get "/admin/history" $ gate $ do
    version <- queryParamMaybe "v"
    case version of
      Just v -> do
        previous <- checked (readVersion store v)
        live <- current
        view (reviewPage v live previous)
      Nothing -> do
        offset <- max 0 . fromMaybe 0 <$> queryParamMaybe "offset"
        versions <- take 21 . drop offset <$> disk (listVersions store)
        entries <- forM (take 20 versions) $ \v -> do
          snapshot <- disk (readVersion store (versionId v))
          pure (v, either (const Nothing) Just snapshot)
        view (historyPage offset entries (length versions > 20))
  get "/admin/editor/v1/media" $ gate $ do
    entries <- library
    site <- current >>= resolve
    json (JArr (map (mediaJSON site) entries))
  write "/admin/editor/v1/media/frame" $ do
    ps <- formParams
    (url, expected, frame) <- either problem pure (frameFields ps)
    entries <- library
    entry <- maybe (problem (InvalidEdit "This photo is no longer in the library.")) pure (lookup url entries)
    published <- publish $ \live -> pure $ do
      unless (frameRevision live url == expected) $
        Left (StaleEdit "Someone changed this photo. Reopen it to check the latest framing before saving.")
      let updateFrame = if frame == defaultFrame then M.delete url else M.insert url frame
      pure $ if frame == frameFor live url then live else withSiteFrames (updateFrame (siteFrames live)) live
    resolved <- resolve published
    json (mediaJSON resolved (url, entry))
  get "/admin/editor/v1/drafts" $ gate $ do
    entries <- disk (withSite store (\_ -> listDrafts store))
    json $ JArr [JObj [("key",str (keyText (infoKey info))),("title",str (infoTitle info))
                       ,("url",str (infoUrl info)),("edited",JStr (show modified))]
                  | (info,modified) <- sortOn (Down . snd) entries]
  get "/admin/editor/v1/drafts/:key" $ gate $ do
    key <- capturedKey
    scope <- query "scope" ""
    unless (T.null scope) $ do
      target <- queryTarget
      live <- current
      unless (fmap infoKey (describe live target) == Just key) (problem changed)
    version <- header "X-Studio-Draft"
    d <- disk (loadDraft store key)
    setHeader "Content-Type" "application/octet-stream"
    setHeader "X-Studio-Draft" (TL.fromStrict (draftVersion d))
    if version == Just (TL.fromStrict (draftVersion d))
      then status status204 else raw (BL.fromStrict (draftBytes d))
  write "/admin/editor/v1/drafts/:key" $ do
    key <- capturedKey
    target <- queryTarget
    expected <- draftHeader
    bytes <- BL.toStrict <$> body
    version <- checked (storeDraft store target key expected bytes)
    setHeader "X-Studio-Draft" (TL.fromStrict version)
    text "Saved"
  write "/admin/editor/v1/drafts/:key/archive" $ do
    key <- capturedKey
    expected <- draftHeader
    checked (retireDraft store key expected)
    text "Archived"
  write "/admin/editor/v1/generate" $ do
    ps <- formParams
    slots <- either problem pure (generateAvailability ps)
    json (JArr [JObj [("date",str (slotDate s)),("start",str (slotStart s)),("end",str (slotEnd s))
              ,("area",str (slotArea s)),("cap",JStr (show (slotCap s)))] | s <- slots])
  write "/admin/editor/v1/preview" $ do
    target <- queryTarget
    ps <- formParams
    live <- current
    _ <- verify live target ps
    candidate <- either problem pure (applyFields target ps live)
    let path = case target of
          PageTitle p -> p
          Existing p _ -> p
          Adding p _ -> p
          _ -> "/"
    preview path candidate
  write "/admin/site" $ formParams >>= save SiteDetails
  write "/admin/theme" $ formParams >>= save SiteTheme
  write "/admin/page/title" $ do
    ps <- formParams
    save (PageTitle (field "path" ps)) ps
  write "/admin/section" $ do
    target <- sectionTarget
    ps <- formParams
    case field "action" ps of
      "" -> save target ps
      "save" -> save target ps
      action -> do
        -- Fallback for a browser without JS. List operations only change
        -- the form. It still needs an explicit publish to change the site.
        site <- current
        _ <- verify site target ps
        case source site target of
          Nothing -> missing
          Just (path,i,kind,sec) -> do
            let draft = parseSection sec ps
            updated <- either problem pure (listAction action ps draft)
            view (sectionFormPage site path i kind updated (Just "Draft updated. Publish when ready."))
  write "/admin/section/new" $ do
    ps <- formParams
    done ("/admin/section?path=" <> component (field "path" ps) <> "&new=" <> component (field "kind" ps))
  write "/admin/page/new" $ do
    ps <- formParams
    path <- either problem pure (newPath (field "path" ps))
    let title = T.strip (field "title" ps)
    update (pageUrl path) $ \site -> do
      require (not (containerExists site path)) "There is already a page at that address."
      require (not (T.null title)) "Give the page a title."
      pure (addPage path title site)
  write "/admin/page/delete" $ structural (const "/admin#pages") $ \path _ site -> do
    require (path /= "/" && not (isPartialPath path) && length (sitePages site) > 1)
      "Keep the home page and at least one page."
    pure (deletePage path site)
  write "/admin/section/delete" $ structural pageUrl $ \path ps site -> do
    i <- index ps
    require (sectionAt path i site /= Nothing) "That section has moved."
    pure (deleteSection path i site)
  write "/admin/section/move" $ structural pageUrl $ \path ps site -> do
    i <- index ps
    let delta = readMaybe (T.unpack (field "d" ps))
    case delta of
      Just d | abs d == 1, Just _ <- sectionAt path i site, Just _ <- sectionAt path (i+d) site ->
        pure (moveSection path i d site)
      _ -> Left (InvalidEdit "This section cannot move any further.")
  write "/admin/partial/new" $ do
    ps <- formParams
    let name = T.strip (field "name" ps)
    update (pageUrl (partialPath name)) $ \site -> do
      validName name
      require (name `notElem` partialNames site) "This name is in use. Choose a different name."
      pure (addPartial name site)
  write "/admin/partial/delete" $ do
    ps <- formParams
    let name = field "name" ps
    update "/admin/template" $ \site -> do
      guardContainer site (partialPath name) ps
      require (canRemovePartial site name) "This block is still in use. Remove the links first."
      pure (deletePartial name site)
  write "/admin/partial/place" $ do
    ps <- formParams
    let path = field "path" ps
    update (pageUrl path) $ \site -> do
      if lookup "siteRevision" ps == Nothing then guardContainer site path ps
        else guardRevision (siteRevision site) (field "siteRevision" ps)
      first InvalidEdit (placeShared path (field "name" ps) site)
  write "/admin/partial/share" $ do
    ps <- formParams
    let name = T.strip (field "name" ps)
    update (pageUrl (partialPath name)) $ \site -> do
      guardRevision (siteRevision site) (field "revision" ps)
      validName name
      i <- index ps
      first InvalidEdit (makeShared (field "path" ps) i name
        (if field "all" ps == "on" then AllIdentical else ThisSection) site)
  write "/admin/history/restore" $ do
    ps <- formParams
    previous <- checked (readVersion store (field "v" ps))
    update "/admin/history" $ \site -> do
      let scope = field "scope" ps
          path = field "path" ps
      guardRevision (if scope == "frame" then frameRevision site path else siteRevision site) (field "revision" ps)
      restore scope path previous site
  where
    current = liftIO (readSite store)
    library = do
      uploaded <- disk photos
      packaged <- disk assets
      let images dir xs = [(dir <> meName e, e) | e <- xs, isSafeMediaName (meName e), isJust (contentTypeFor (meName e))]
      pure (images "/media/" uploaded <> images "/assets/" packaged)
    write route action = post route $ gate $ do
      origin <- sameOrigin
      fetchSite <- header "Sec-Fetch-Site"
      if origin && maybe True (`elem` ["same-origin","none"]) fetchSite
        then action else status status403 >> text "Open the editor on this site to continue."
    publish change = checked $ publishSite store $ \live -> do
      result <- change live
      case result of
        Left issue -> pure (Left issue)
        Right next -> do
          booked <- occupied
          pure (validateChange booked live next >> Right next)
    update url edit = void (publish (pure . edit)) >> done url
    structural destination edit = do
      ps <- formParams
      let path = field "path" ps
      let change live = guardContainer live path ps >> edit path ps live
      update (destination path) change
    save target ps = do
      site <- current
      info <- verify site target ps
      let expected = fromMaybe "none" (lookup "draftVersion" ps)
          key = infoKey info
      published <- publish $ \live -> case describe live target of
        Just now | infoKey now == key -> do
          clean <- checkDraft store key expected
          pure (clean >> applyFields target ps live)
        _ -> pure (Left changed)
      -- The publication is durable even if archiving failed. Never erase
      -- a later update, and never turn a committed write into a failed save.
      unless (expected == "none") $ void (liftIO (tryIO (retireDraft store key expected)))
      done $ case target of
        Adding path _ -> sectionUrl path (length (sectionsOf path published) - 1)
        _ -> infoUrl info
    preview path candidate = do
      unless (containerExists candidate path) missing
      site <- resolve candidate
      let items = case partialPathName path of
            Just name -> resolvePartialWithOrigins site name
            Nothing -> case filter ((== path) . pagePath) (sitePages site) of
              pg:_ -> resolveWithOrigins site pg
              [] -> []
          title = containerTitle path site
          out = renderPublicationWithFrames (siteFrames site) publication {publicationPath = path} Preview (siteTheme site) title
                    (siteFooter site) [sec | (_,_,sec) <- items]
          origins = elAttr "nav" [("hidden",""), ("id","studio-origins")] $
            htmlConcat [elAttr "a" [("href",sectionUrl (maybe path partialPath name) i)] mempty | (name,i,_) <- items]
      setHeader "Content-Security-Policy" "frame-ancestors 'self'; script-src 'none'; object-src 'none'; base-uri 'none'; form-action 'none'"
      view (rawHtml (T.replace "</body>" (renderHtml origins <> "</body>") (renderHtml out)))

-- Build the usage index just once per response, independent of library size.
mediaJSON :: SiteSpec -> (Text, MediaEntry) -> JSON
mediaJSON site = render
  where
    pages = photoUsage site
    ratios = photoRatios site
    render (url, e) = JObj
      [ ("name", str (meName e)), ("url", str url), ("bytes", JNum (fromIntegral (meBytes e)))
      , ("frame", frameToJSON (frameFor site url)), ("revision", str (frameRevision site url))
      , ("pages", JArr (map str (M.findWithDefault [] url pages)))
      , ("ratios", JArr (map JNum (M.findWithDefault [] url ratios)))
      ]

field :: Text -> [(Text,Text)] -> Text
field name = fromMaybe "" . lookup name

index :: [(Text,Text)] -> Either EditError Int
index ps = case readMaybe (T.unpack (field "i" ps)) of
  Just i | i >= 0 -> Right i
  _ -> Left (InvalidEdit "Choose a section.")

verify :: SiteSpec -> Target -> [(Text,Text)] -> ActionM TargetInfo
verify site target ps = case describe site target of
  Just info | keyText (infoKey info) == field "revision" ps -> pure info
  _ -> problem changed

guardContainer :: SiteSpec -> Text -> [(Text,Text)] -> Either EditError ()
guardContainer site path ps = do
  unless (containerExists site path) (Left changed)
  guardRevision (containerRevision site path) (field "revision" ps)

guardRevision :: Text -> Text -> Either EditError ()
guardRevision live expected = unless (live == expected) (Left changed)

query :: Text -> Text -> ActionM Text
query name fallback = fromMaybe fallback <$> queryParamMaybe (TL.fromStrict name)

sectionTarget :: ActionM Target
sectionTarget = do
  path <- query "path" "/"
  kind <- queryParamMaybe "new"
  case kind of
    Just k -> pure (Adding path k)
    Nothing -> Existing path . fromMaybe (-1) <$> queryParamMaybe "i"

queryTarget :: ActionM Target
queryTarget = do
  scope <- query "scope" ""
  case scope of
    "site" -> pure SiteDetails
    "theme" -> pure SiteTheme
    "title" -> PageTitle <$> query "path" "/"
    "section" -> sectionTarget
    _ -> problem (InvalidEdit "Choose a content field.")

capturedKey :: ActionM DraftKey
capturedKey = captureParam "key" >>= maybe missing pure . draftKey

draftHeader :: ActionM Text
draftHeader = do
  value <- header "X-Studio-Draft"
  maybe (problem (InvalidEdit "Missing the draft version.")) (pure . TL.toStrict) value

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

disk :: IO a -> ActionM a
disk op = liftIO (tryIO op) >>= either (problem . StorageFault) pure

checked :: IO (Either EditError a) -> ActionM a
checked op = disk op >>= either problem pure

problem :: EditError -> ActionM a
problem issue = do
  case issue of
    DurabilityFault _ -> status status503 >> text "Your edit is visible, but storage could not confirm a durable save. Download a copy and reload before making another change."
    StorageFault _ -> status status503 >> text "Storage is unavailable. Keep this tab open and retry, or download a copy."
    StaleEdit why -> status status409 >> text (TL.fromStrict why)
    InvalidEdit why -> status status400 >> text (TL.fromStrict why)
  finish

missing :: ActionM a
missing = status status404 >> text "This page, section or draft no longer exists." >> finish

done :: Text -> ActionM ()
done path = do
  studio <- header "X-Studio"
  case studio of
    Just "1" -> json (JObj [("location",str path)])
    _ -> status status303 >> setHeader "Location" (TL.fromStrict path)

str :: Text -> JSON
str = JStr . T.unpack

json :: JSON -> ActionM ()
json val = do
  setHeader "Content-Type" "application/json; charset=utf-8"
  raw (TLE.encodeUtf8 (TL.pack (encode val)))

view :: Html -> ActionM ()
view = html . TL.fromStrict . renderHtml
