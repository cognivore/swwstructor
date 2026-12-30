{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The release carries its own client. No CDN, working-directory dependency
-- or access to arbitrary files inside the content or state directories.
module Swwstructor.Server.Admin.Assets (serveAsset) where

import qualified Data.ByteString.Lazy as BL
import Data.FileEmbed (embedFile)
import qualified Data.Text.Lazy as TL
import Network.HTTP.Types.Status (status404)
import Web.Scotty (ActionM, captureParam, raw, setHeader, status, text)

serveAsset :: ActionM ()
serveAsset = do
  name <- captureParam "asset" :: ActionM TL.Text
  setHeader "X-Content-Type-Options" "nosniff"
  setHeader "Cache-Control" "no-cache"
  let serve mime bytes = setHeader "Content-Type" mime >> raw (BL.fromStrict bytes)
      css = serve "text/css; charset=utf-8"
      js = serve "text/javascript; charset=utf-8"
  case name of
    "studio.woff2" -> serve "font/woff2" $(embedFile "admin/studio.woff2")
    "shell.css" -> css $(embedFile "admin/shell.css")
    "shell.js" -> js $(embedFile "admin/shell.js")
    "operations.css" -> css $(embedFile "admin/operations.css")
    "operations.js" -> js $(embedFile "admin/operations.js")
    "editor.css" -> css $(embedFile "admin/editor.css")
    "editor.js" -> js $(embedFile "admin/editor.js")
    "NOTICE.txt" -> serve "text/plain; charset=utf-8" $(embedFile "admin/NOTICE.txt")
    _ -> status status404 >> text "Unknown Studio asset"
