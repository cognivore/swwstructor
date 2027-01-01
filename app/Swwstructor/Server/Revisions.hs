{-# LANGUAGE OverloadedStrings #-}

-- | Content-addressed preconditions for Studio. These are neither permissions
-- nor row ids. In particular, a section may be at a different index after a
-- move. Check its address AND its contents under the site lock at publication.
module Swwstructor.Server.Revisions
  ( siteRevision, siteMetaRevision, themeRevision, containerRevision, frameRevision
  , sectionRevision, newSectionRevision, pageTitleRevision, fingerprint, validRevision
  , pageUrl, sectionUrl, component
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString as BS
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types.URI (urlEncode)
import StickyWM (JSON (..), encode)
import Swwstructor.Content
import Swwstructor.Edit (containerTitle, sectionsOf)
import Swwstructor.Theme (Theme, themeToJSON)

fingerprint :: BS.ByteString -> Text
fingerprint bytes = T.pack (show (hash bytes :: Digest SHA256))

validRevision :: Text -> Bool
validRevision rev = T.length rev == 64 && T.all isHexDigit rev

stamp :: String -> [JSON] -> Text
stamp kind parts = fingerprint . TE.encodeUtf8 . T.pack . encode $
  JArr (JStr "studio-v1" : JStr kind : parts)

str :: Text -> JSON
str = JStr . T.unpack

siteRevision, siteMetaRevision :: SiteSpec -> Text
siteRevision site = stamp "snapshot" [siteSpecToJSON site]
siteMetaRevision site = stamp "site" [str (siteTitle site), str (siteDescription site)]

themeRevision :: Theme -> Text
themeRevision th = stamp "theme" [themeToJSON th]

-- Unrelated edits, even to a page using this image, leave the token valid.
frameRevision :: SiteSpec -> Text -> Text
frameRevision site url = stamp "frame" [str url, frameToJSON (frameFor site url)]

containerRevision :: SiteSpec -> Text -> Text
containerRevision site path = stamp "container"
  [str path, str (containerTitle path site), JArr (map sectionSpecToJSON (sectionsOf path site))]

sectionRevision :: Text -> Int -> SectionSpec -> Text
sectionRevision path i sec = stamp "section" [str path, JNum (fromIntegral i), sectionSpecToJSON sec]

newSectionRevision :: SiteSpec -> Text -> Text -> Text
newSectionRevision site path kind = stamp "new-section" [str (containerRevision site path), str kind]

pageTitleRevision :: Text -> Text -> Text
pageTitleRevision path title = stamp "title" [str path, str title]

-- Retain the readable leading slash used by existing editor links. All other
-- query delimiters are encoded, including those in legacy partial names.
component :: Text -> Text
component = T.replace "%2F" "/" . TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

pageUrl :: Text -> Text
pageUrl path = "/admin/page?path=" <> component path

sectionUrl :: Text -> Int -> Text
sectionUrl path i = "/admin/section?path=" <> component path <> "&i=" <> T.pack (show i)
