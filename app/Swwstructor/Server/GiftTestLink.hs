{-# LANGUAGE OverloadedStrings #-}

-- | The owner's secret link to a £1 test of the gift checkout. One link is
-- current at a time and the admin shows it; starting a checkout with it
-- replaces it, so a copy that leaks buys at most one test. The current
-- token lives in one private file, replaced atomically.
module Swwstructor.Server.GiftTestLink
  ( TestLinks
  , openTestLinks
  , currentTestToken
  , Spend (..)
  , spendTestToken
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (IOException, try)
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as BS
import Data.Char (isHexDigit, isLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Crypto.Random (getRandomBytes)
import System.Directory (doesFileExist, renameFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)

data TestLinks = TestLinks !FilePath !(MVar Text)

data Spend
  = Spent
  -- ^ the token was current and has been replaced on disk
  | NotCurrent
  -- ^ already used, or never issued
  | NotSaved
  -- ^ the replacement could not be saved; the token stays current
  deriving (Eq, Show)

-- | Read the current token, or issue the first one. A file that is not a
-- token is replaced rather than trusted.
openTestLinks :: FilePath -> IO TestLinks
openTestLinks path = do
  exists <- doesFileExist path
  saved <- if exists then Just . T.strip . TE.decodeUtf8With (\_ _ -> Just '?') <$> BS.readFile path else pure Nothing
  token <- case saved of
    Just t | wellFormed t -> pure t
    _ -> do
      fresh <- newToken
      written <- save path fresh
      either ioError (const (pure fresh)) written
  TestLinks path <$> newMVar token

currentTestToken :: TestLinks -> IO Text
currentTestToken (TestLinks _ var) = readMVar var

-- | Compare in constant time and, when current, replace the token before
-- answering, so two simultaneous uses cannot both succeed.
spendTestToken :: TestLinks -> Text -> IO Spend
spendTestToken (TestLinks path var) supplied = modifyMVar var $ \current ->
  if not (BA.constEq (TE.encodeUtf8 current) (TE.encodeUtf8 supplied))
    then pure (current, NotCurrent)
    else do
      fresh <- newToken
      written <- save path fresh
      pure $ case written of
        Right () -> (fresh, Spent)
        Left _ -> (current, NotSaved)

newToken :: IO Text
newToken = do
  bytes <- getRandomBytes 24 :: IO BS.ByteString
  pure (TE.decodeUtf8 (convertToBase Base16 bytes))

wellFormed :: Text -> Bool
wellFormed t = T.length t == 48 && T.all (\c -> isHexDigit c && (isDigit c || isLower c)) t

save :: FilePath -> Text -> IO (Either IOException ())
save path token = try $ do
  let tmp = path <> ".tmp"
  BS.writeFile tmp (TE.encodeUtf8 token)
  setFileMode tmp (ownerReadMode `unionFileModes` ownerWriteMode)
  renameFile tmp path
