{-# LANGUAGE OverloadedStrings #-}

-- | Finished voucher PDFs, held in memory for an hour so the download is an
-- ordinary GET: phones re-fetch a file to save or share it, and a POST
-- answer cannot be fetched again. The address carries only the voucher code
-- and a random token, never what the buyer wrote; the PDF itself lives only
-- in this process, is never written to disk, and is bounded in number.
module Swwstructor.Server.VoucherDownloads
  ( VoucherDownloads
  , newVoucherDownloads
  , keepDownload
  , fetchDownload
  , downloadLifetime
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)
import Crypto.Random (getRandomBytes)

data Download = Download
  { dlCode :: !Text
  , dlPdf :: !ByteString
  , dlExpires :: !UTCTime
  }

newtype VoucherDownloads = VoucherDownloads (MVar (M.Map Text Download))

newVoucherDownloads :: IO VoucherDownloads
newVoucherDownloads = VoucherDownloads <$> newMVar M.empty

downloadLifetime :: NominalDiffTime
downloadLifetime = 3600

-- | At most this many PDFs are held; the oldest give way first.
maxDownloads :: Int
maxDownloads = 24

-- | Keep a finished PDF and return the token of its download address.
keepDownload :: VoucherDownloads -> UTCTime -> Text -> ByteString -> IO Text
keepDownload (VoucherDownloads var) now code pdf = do
  token <- TE.decodeUtf8 . convertToBase Base16 <$> (getRandomBytes 16 :: IO BS.ByteString)
  modifyMVar var $ \held -> do
    let live = M.filter ((> now) . dlExpires) held
        kept = M.fromList (take (maxDownloads - 1) (sortOn (Down . dlExpires . snd) (M.toList live)))
    pure (M.insert token (Download code pdf (addUTCTime downloadLifetime now)) kept, token)

-- | The PDF behind a download address, while it lasts and only for its own
-- voucher. The token is compared in constant time.
fetchDownload :: VoucherDownloads -> UTCTime -> Text -> Text -> IO (Maybe ByteString)
fetchDownload (VoucherDownloads var) now code token = do
  held <- readMVar var
  pure $ case [d | (t, d) <- M.toList held, BA.constEq (TE.encodeUtf8 t) (TE.encodeUtf8 token)] of
    d : _ | dlCode d == code && dlExpires d > now -> Just (dlPdf d)
    _ -> Nothing
