{-# LANGUAGE OverloadedStrings #-}

-- | Where visitor-insight records live: one JSON line per record in one file
-- per UTC day (@insights/2026-12-09.jsonl@ in the site's state directory).
-- The file name is the only time a record carries. Each day file has a byte
-- budget, so a flood of reports cannot fill the disk; files older than the
-- retention window are deleted.
module Swwstructor.Server.InsightsStore
  ( InsightsStore
  , newInsightsStore
  , Ingest (..)
  , recordSummary
  , Refusal (..)
  , noteRefusal
  , refusalCounts
  , loadDays
  , retentionDays
  , dailyBudgetBytes
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, addDays, showGregorian)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import StickyWM (decode, encode)
import Swwstructor.Server.Insights
  ( DayRecords (..)
  , Rejection
  , Summary
  , rejectionText
  , summaryFromJSON
  , summaryToJSON
  )
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, listDirectory, removeFile)
import System.FilePath (takeExtension, (</>))

data InsightsStore = InsightsStore
  { isDir :: !FilePath
  , isLock :: !(MVar (Maybe Day))
  -- ^ serialises appends; holds the last day old files were pruned for
  , isRejected :: !(IORef (Map Text Int))
  -- ^ reports refused since the service started, by reason
  }

-- | Days a record is kept.
retentionDays :: Integer
retentionDays = 90

-- | The most one day file may grow to. A record is a few hundred bytes, so
-- this is thousands of page views a day; beyond it reports are refused.
dailyBudgetBytes :: Integer
dailyBudgetBytes = 2 * 1024 * 1024

newInsightsStore :: FilePath -> IO InsightsStore
newInsightsStore dir = do
  createDirectoryIfMissing True dir
  InsightsStore dir <$> newMVar Nothing <*> newIORef M.empty

data Ingest
  = Recorded
  | OverBudget
  -- ^ today's file is full; the report was not kept
  | NotStored !IOException
  -- ^ the append failed; whether a partial line reached the file is unknown,
  -- and a torn line is skipped (and counted) when the day is read

-- | Append one record to today's file, pruning expired files on the first
-- write of each day.
recordSummary :: InsightsStore -> Day -> Summary -> IO Ingest
recordSummary store today summary =
  modifyMVar (isLock store) $ \pruned -> do
    when (pruned /= Just today) (pruneBefore store (addDays (negate retentionDays) today))
    let path = dayFile store today
        line = TE.encodeUtf8 (T.pack (encode (summaryToJSON summary))) <> "\n"
    result <- try $ do
      exists <- doesFileExist path
      size <- if exists then getFileSize path else pure 0
      if size + fromIntegral (BS.length line) > dailyBudgetBytes
        then pure OverBudget
        else Recorded <$ BS.appendFile path line
    pure (Just today, either NotStored id result)

-- | Why a report was not kept.
data Refusal
  = Refused !Rejection
  | OverDailyBudget
  | WriteFailed

refusalText :: Refusal -> Text
refusalText r = case r of
  Refused why -> rejectionText why
  OverDailyBudget -> "daily limit reached"
  WriteFailed -> "could not be saved"

-- | Count a report that was not kept. Reasons are a fixed vocabulary, so the
-- map stays small; the counts live until the service restarts.
noteRefusal :: InsightsStore -> Refusal -> IO ()
noteRefusal store r =
  atomicModifyIORef' (isRejected store) (\m -> (M.insertWith (+) (refusalText r) 1 m, ()))

refusalCounts :: InsightsStore -> IO (Map Text Int)
refusalCounts = readIORef . isRejected

-- | Read the day files from @from@ to @to@ inclusive, oldest first. A day
-- without a file is an empty day; unreadable lines are counted, not fatal.
loadDays :: InsightsStore -> Day -> Day -> IO (Either IOException [DayRecords])
loadDays store from to = try $ forM [from .. to] $ \day -> do
  let path = dayFile store day
  exists <- doesFileExist path
  if not exists
    then pure (DayRecords day [] 0)
    else do
      bytes <- BS.readFile path
      let parsed = map readLine (filter (not . BS.null) (BC.lines bytes))
      pure (DayRecords day [s | Right s <- parsed] (length [() | Left () <- parsed]))
  where
    readLine l = case TE.decodeUtf8' l of
      Left _ -> Left ()
      Right t -> case decode (T.unpack t) of
        Left _ -> Left ()
        Right j -> either (const (Left ())) Right (summaryFromJSON j)

dayFile :: InsightsStore -> Day -> FilePath
dayFile store day = isDir store </> (showGregorian day <> ".jsonl")

-- Delete day files older than the cutoff. Only names that parse as a day
-- file are touched; a failure leaves the file for the next day's attempt.
pruneBefore :: InsightsStore -> Day -> IO ()
pruneBefore store cutoff = do
  listed <- try (listDirectory (isDir store)) :: IO (Either IOException [FilePath])
  forM_ (either (const []) (mapMaybe dated) listed) $ \(name, day) ->
    when (day < cutoff) $ do
      _ <- try (removeFile (isDir store </> name)) :: IO (Either IOException ())
      pure ()
  where
    dated name
      | takeExtension name == ".jsonl" && length name == 16 =
          (,) name <$> parseTimeM False defaultTimeLocale "%Y-%m-%d" (take 10 name)
      | otherwise = Nothing
