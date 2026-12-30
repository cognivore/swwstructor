{-# LANGUAGE OverloadedStrings #-}

-- | The site lock is also the admission boundary for bookings. Never call
-- providers under this lock. Recheck mutable prerequisites here, then persist
-- the old bytes and the new content before making a new site visible.
module Swwstructor.Server.Store
  ( SiteStore, storeContentFile, newSiteStore, readSite, withSite
  , editSchedule, modifySite, publishSite, EditError (..), saveSiteFile
  , Version, versionId, versionTime, listVersions, readVersion
  , atomicReplace
  ) where

import Control.Concurrent.MVar (MVar, modifyMVarMasked, newMVar, readMVar, withMVar)
import Control.Exception (IOException, bracket, bracketOnError, finally, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime, parseTimeM)
import Swwstructor.Content (SiteSpec, siteSpecFromJSON, siteSpecToJSON)
import Swwstructor.Server.Loader (loadSite)
import Swwstructor.Server.Revisions (fingerprint, validRevision)
import StickyWM (decode, encode)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, hFlush, openBinaryTempFile)
import System.IO.Error (catchIOError)
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, handleToFd, openFd)
import System.Posix.Unistd (fileSynchronise)

-- Retain the exact original encoding until the next successful edit. This
-- also lets us refuse an out-of-band replacement without overwriting it.
data SiteStore = SiteStore
  { ssVar :: !(MVar (SiteSpec, BS.ByteString))
  , ssFile :: !FilePath
  }

data EditError
  = InvalidEdit !Text
  | StaleEdit !Text
  | StorageFault !IOException
  | DurabilityFault !IOException
  deriving Show

storeContentFile :: SiteStore -> FilePath
storeContentFile = ssFile

toBytes :: SiteSpec -> BS.ByteString
toBytes = TE.encodeUtf8 . T.pack . encode . siteSpecToJSON

fromBytes :: BS.ByteString -> Either String SiteSpec
fromBytes bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left "Site content is not valid UTF-8."
  Right src -> decode (T.unpack src) >>= siteSpecFromJSON

-- | Start-up must never rewrite an existing file or pretend that a seed
-- was installed after a write failure.
newSiteStore :: FilePath -> FilePath -> IO (Either String SiteStore)
newSiteStore contentFile seedDir = do
  opened <- tryIO $ do
    exists <- doesFileExist contentFile
    if exists
      then do
        bytes <- BS.readFile contentFile
        pure ((, bytes) <$> fromBytes bytes)
      else do
        seed <- loadSite seedDir
        case seed of
          Left e -> pure (Left e)
          Right site -> do
            let bytes = toBytes site
            atomicReplace contentFile bytes
            pure (Right (site, bytes))
  case opened of
    Left err -> pure (Left ("Opening the writable site failed: " <> show err))
    Right (Left err) -> pure (Left err)
    Right (Right snapshot') -> do
      var <- newMVar snapshot'
      pure (Right (SiteStore var contentFile))

readSite :: SiteStore -> IO SiteSpec
readSite store = fst <$> readMVar (ssVar store)

withSite :: SiteStore -> (SiteSpec -> IO a) -> IO a
withSite store f = withMVar (ssVar store) (f . fst)

-- | One local writer per content file. The caller must check draft, target
-- and schedule preconditions against this snapshot, never a preceding GET.
publishSite :: SiteStore -> (SiteSpec -> IO (Either EditError SiteSpec)) -> IO (Either EditError SiteSpec)
publishSite store decide = modifyMVarMasked (ssVar store) $ \old@(site, bytes) -> do
  result <- tryIO $ do
    candidate <- decide site
    case candidate of
      Left e -> pure (Left e)
      Right next -> do
        disk <- BS.readFile (ssFile store)
        if disk /= bytes
          then pure (Left (StaleEdit "The site file changed outside Studio. No changes were published. Ask the operator to reload it first."))
          else if next == site
            then pure (Right (old,Right ()))
            else do
              let encoded = toBytes next
              -- Check the same decoder that will be used after restart.
              -- Display-only projections must never be persisted.
              case fromBytes encoded of
                Right checked | checked == next -> do
                  snapshot store bytes
                  synced <- replaceAndSync (ssFile store) encoded
                  pure (Right ((next, encoded), synced))
                _ -> pure (Left (InvalidEdit "These changes could not be read back exactly. Nothing was published. Check the fields and try again."))
  pure $ case result of
    Left err -> (old, Left (StorageFault err))
    Right (Left e) -> (old, Left e)
    -- Once renamed, the new site is visible on disk. Keep the in-memory
    -- copy consistent even if the directory sync could not be confirmed.
    Right (Right (pair, Left err)) -> (pair, Left (DurabilityFault err))
    Right (Right (pair, Right ())) -> (pair, Right (fst pair))

editSchedule :: SiteStore -> (SiteSpec -> IO (Either Text SiteSpec)) -> IO (Either Text ())
editSchedule store decide = do
  result <- publishSite store $ \old -> either (Left . InvalidEdit) Right <$> decide old
  pure $ case result of
    Left (DurabilityFault _) -> Left "The schedule changed, but storage could not confirm it. Reload the schedule before making another change."
    Left (StorageFault _) -> Left "The schedule could not be saved. The previous dates are still on offer. Check storage and try again."
    Left (InvalidEdit msg) -> Left msg
    Left (StaleEdit msg) -> Left msg
    Right _ -> Right ()

modifySite :: SiteStore -> (SiteSpec -> SiteSpec) -> IO (Either Text ())
modifySite store f = editSchedule store (pure . Right . f)

saveSiteFile :: FilePath -> SiteSpec -> IO (Either Text ())
saveSiteFile path site = either (Left . T.pack . show) Right <$> tryIO (atomicReplace path (toBytes site))

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

-- | Never truncate an existing file. Flush and sync the private temporary
-- file, rename, then sync the containing directory before acknowledging.
atomicReplace :: FilePath -> BS.ByteString -> IO ()
atomicReplace path bytes = replaceAndSync path bytes >>= either ioError pure

-- Failure before rename throws. A directory sync failure after commit is
-- returned separately so the publisher cannot roll back only in memory.
replaceAndSync :: FilePath -> BS.ByteString -> IO (Either IOException ())
replaceAndSync path bytes = do
  bracketOnError (openBinaryTempFile (takeDirectory path) ".studio-write")
    (\(tmp, h) -> catchIOError (hClose h) (const (pure ())) `finally` removeFile tmp)
    (\(tmp, h) -> do
        BS.hPut h bytes
        hFlush h
        fd <- handleToFd h
        fileSynchronise fd `finally` closeFd fd
        renameFile tmp path)
  tryIO (bracket (openFd (takeDirectory path) ReadOnly defaultFileFlags) closeFd fileSynchronise)

-- | Immutable, content-checked pre-edit snapshots. Plain site JSON stays
-- readable by the previous server. No credentials, uploads or ticket state.
data Version = Version {versionId :: !Text, versionTime :: !UTCTime}

history :: SiteStore -> FilePath
history store = ssFile store <> ".history-v1"

stampFormat :: String
stampFormat = "%Y%m%d%H%M%S%q"

snapshot :: SiteStore -> BS.ByteString -> IO ()
snapshot store bytes = do
  now <- getCurrentTime
  let name = formatTime defaultTimeLocale stampFormat now <> "-" <> T.unpack (fingerprint bytes)
  createDirectoryIfMissing True (history store)
  atomicReplace (history store </> name) bytes

parseVersion :: Text -> Maybe Version
parseVersion name = do
  let (stamp, suffix) = T.splitAt 26 name
  rev <- T.stripPrefix "-" suffix
  unless (T.all isDigit stamp && validRevision rev) Nothing
  Version name <$> parseTimeM True defaultTimeLocale stampFormat (T.unpack stamp)

listVersions :: SiteStore -> IO [Version]
listVersions store = do
  present <- doesDirectoryExist (history store)
  if not present then pure [] else
    sortOn (Down . versionTime) . mapMaybe (parseVersion . T.pack) <$> listDirectory (history store)

-- | Parse before constructing the filename. Refuse missing or mutated copies.
readVersion :: SiteStore -> Text -> IO (Either EditError SiteSpec)
readVersion store name = case parseVersion name of
  Nothing -> pure (Left (InvalidEdit "Choose a version from the history list."))
  Just _ -> do
    bytes <- BS.readFile (history store </> T.unpack name)
    pure $ case fromBytes bytes of
      Right site | fingerprint bytes == T.drop 27 name -> Right site
      _ -> Left (InvalidEdit "This copy failed its integrity check. Choose a different version. The live site was left alone.")
