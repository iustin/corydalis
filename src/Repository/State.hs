{-

Copyright (C) 2013 Iustin Pop

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

-}

{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The live state of the repository: the application context that
-- holds the current repository, the scan's status and the search
-- cache, and the functions that read and update them.
module Repository.State
  ( Ctx
  , initContext
  , SearchCache(..)
  , SearchEntry(..)
  , SearchStep(..)
  , SearchSteps(..)
  , updateRepo
  , newRepo
  , OwnershipChanged(..)
  , tryUpdateRepo
  , updateRepoStatus
  , tryUpdateRepoStatus
  , checkRepoOwnership
  , checkScanOwnership
  , getSearchResults
  , getRepo
  , getProgress
  , getRenderProgress
  , getCleanProgress
  , PhaseProgresses(..)
  , readProgresses
  , overallPercent
  ) where

import           Control.DeepSeq
import           Data.Cache.WeightedLRU  (WeightedLRU)
import qualified Data.Cache.WeightedLRU  as LRU
import qualified Data.Map.Strict         as Map
import           UnliftIO.Exception

import           Compat.Orphans          ()
import           Import.NoFoundation     hiding (fileName, fileSize, path)

import           Indexer.Atom            (Atom)
import           Repository

type Ctx = Context Repository SearchCache

-- TODO: move this to IO, so that callers don't have to know about
-- atomically? [cleanup]
initContext :: Config -> LogFn
            -> ToolLimits  -- ^ The limits of the tools building previews.
            -> ToolLimits  -- ^ The limits of the scan's exiftool runs.
            -> Int         -- ^ The size of the search cache (see
                           -- 'emptySearchCache').
            -> STM Ctx
initContext config logfn renderTools scanTools cacheSize =
  newContext config logfn renderTools scanTools startupRepository
             (emptySearchCache cacheSize)

-- | The search cache: the results of the latest searches, computed
-- from the current data of the repository (see 'getSearchResults').
data SearchCache = SearchCache
  { scGeneration :: !Int
    -- ^ The generation of the repository's data, increased each time
    -- new data is published (see 'flushSearchCache').
  , scResults    :: !(WeightedLRU Text SearchEntry)
    -- ^ The results, by search (see 'searchKey'). Each search has a
    -- weight, roughly the number of pictures it holds (see
    -- 'entryWeight').
  }

-- | The key of a search in the cache: the search itself, as its atoms
-- are shown, so that no two searches share their results.
searchKey :: Atom -> Text
searchKey = tshow

-- | What the cache keeps of a search: its results, and where it steps
-- to. The steps are not evaluated with the results: they are worked
-- out when a page first needs them, then kept for the pages after it.
data SearchEntry = SearchEntry
  { seResults :: !SearchResults
  , seSteps   :: Maybe SearchSteps
  }

-- | A search one step away from another, by the value of one of its
-- terms.
data SearchStep = SearchStep
  { stepLabel  :: !Text
    -- ^ The value it steps to, as its link names it.
  , stepSearch :: !Atom
    -- ^ The search, with that value in place of the other.
  } deriving (Show, Eq)

-- | Where a search steps to: the searches with the previous and the
-- next value of its stepping term that find something.
data SearchSteps = SearchSteps
  { stepsWhat :: !Text
    -- ^ What the stepping term steps through (e.g. "years").
  , stepsPrev :: Maybe SearchStep
  , stepsNext :: Maybe SearchStep
    -- ^ Both lazy: each is only looked for when it is needed.
  } deriving (Show, Eq)

-- | What a search weighs in the cache, under the given key: about the
-- number of pictures whose memory it takes. That is its number of
-- pictures, which is what its results' memory grows with, plus the
-- entry itself: measured on generated searches finding nothing, about
-- 250 bytes, and 1.3 more per character of the key (which a plain word
-- makes hundreds of characters long, as it searches every field). At
-- up to about 150 bytes a picture, that is two pictures, plus one per
-- hundred characters. Counting the entry keeps the cache's memory
-- bounded by its size also for searches finding nothing, which anyone
-- can make on a public site, with long texts.
--
-- The first picture of each folder is not counted: a search has at
-- most as many folders as pictures, so they would add at most as much
-- again.
entryWeight :: Text -> SearchEntry -> Int
entryWeight key entry =
  Map.size (fst (seResults entry)) + 2 + length key `div` 100

-- | An empty search cache of the given size. The size is the most that
-- its searches may weigh together (see 'entryWeight'), which is
-- roughly the number of pictures they hold. When a new search doesn't
-- fit, the least recently used ones are dropped. A search that weighs
-- more than the whole size is still kept, alone, so that its pages
-- don't search again. The size must not be negative.
emptySearchCache :: Int -> SearchCache
emptySearchCache = SearchCache 0 . LRU.empty LRU.KeepAlone

updateRepo :: Ctx -> Repository -> IO Bool
updateRepo ctx new = atomically $ do
  let rc = ctxRepo ctx
  -- Note: the below can't be replaced via stateTVar, since it does write
  -- to the search cache too, thus the transformation function is not
  -- pure.
  current <- readTVar rc
  let do_update = repoSerial current <= repoSerial new
  -- TODO: add logging for prevented overwrites.
  when do_update $ do
    writeTVar rc $! new
    flushSearchCache (ctxSearchCache ctx)
  return do_update

-- | Marks the repository as being rescanned: it keeps its data, with
-- an increased serial number and the starting status. Returns the new
-- serial, which identifies the scan that owns the repository from now
-- on (see 'updateRepo' and 'updateRepoStatus').
--
-- Only the serial is returned, not the repository, so that the scan
-- can't keep the previous data alive once it has published its own.
--
-- The logic here needs to be kept in sync with updateRepo and
-- updateRepoStatus.
newRepo :: TVar Repository -> STM Int
newRepo rc = do
  old <- readTVar rc
  let new = old { repoSerial = repoSerial old + 1
                , repoStatus = RepoStarting
                }
  -- Note: it is safe to update the repository without flushing the
  -- cache, as the image data has not been changed, only the serial
  -- and status; hence, not going through updateRepo.
  writeTVar rc $! new
  return $ repoSerial new

-- | The failure of a scan that no longer owns the repository, as a
-- newer one was started (see 'newRepo'). It is its own type so that it
-- can be told apart from the scan's real failures (see runScanAction
-- in "Repository.Scan").
data OwnershipChanged = OwnershipChanged

instance Show OwnershipChanged where
  show OwnershipChanged = "Repository ownership changed, aborting"

instance Exception OwnershipChanged

-- | Fails with 'OwnershipChanged'.
ownershipChanged :: IO a
ownershipChanged = throwIO OwnershipChanged

tryUpdateRepo :: Ctx -> Repository -> IO Repository
tryUpdateRepo ctx new = do
  owning <- updateRepo ctx new
  unless owning ownershipChanged
  return new

-- | Sets the status of the current repository, if the scan with the
-- given serial (see 'newRepo') still owns it, and returns the updated
-- repository if so.
--
-- Unlike 'updateRepo', the caller doesn't pass a repository, only the
-- status: it can't bring back data it read earlier, and has no reason
-- to keep the repository it started from (which, during a scan, is
-- the previous one, in full).
--
-- The search cache is not flushed: the status is not searched, and the
-- data doesn't change. (The cache can't hold results computed from
-- earlier data either: see 'getSearchResults'.)
updateRepoStatus :: Ctx -> Int -> RepoStatus -> IO (Maybe Repository)
updateRepoStatus ctx !serial status = do
  -- Evaluated here, so that the transaction doesn't do it, and so that
  -- the repository doesn't keep what the status is computed from.
  status' <- evaluate $ force status
  atomically $ do
    let rc = ctxRepo ctx
    current <- readTVar rc
    if repoSerial current == serial
      then do
        let new = current { repoStatus = status' }
        writeTVar rc $! new
        return $ Just new
      else return Nothing

-- | Like 'updateRepoStatus', but failing if the scan no longer owns
-- the repository.
tryUpdateRepoStatus :: Ctx -> Int -> RepoStatus -> IO Repository
tryUpdateRepoStatus ctx serial status =
  updateRepoStatus ctx serial status >>= maybe ownershipChanged return

checkRepoOwnership :: Ctx -> Repository -> IO ()
checkRepoOwnership ctx candidate = do
  current <- readTVarIO (ctxRepo ctx)
  unless (repoSerial current <= repoSerial candidate) ownershipChanged

-- | Fails if the scan with the given serial (see 'newRepo') no longer
-- owns the repository.
checkScanOwnership :: Ctx -> Int -> IO ()
checkScanOwnership ctx serial = do
  current <- readTVarIO (ctxRepo ctx)
  unless (repoSerial current == serial) ownershipChanged

-- | Returns the results of a search, under the given key, from the
-- cache if present, otherwise computed from the current repository,
-- and cached, with where the search steps to (see 'SearchEntry').
--
-- The results are computed, and fully evaluated, outside any
-- transaction, so that a long search doesn't keep the cache from
-- changing, nor is run again because it changed. They are only cached
-- if no new data was published meanwhile (see 'scGeneration'), so that
-- the cache never holds results computed from earlier data: these
-- would list pictures a scan removed, and miss those it found, until
-- they leave the cache.
--
-- If new data was published meanwhile, the search is done once more,
-- on that data; if that happens again, the second results are returned
-- without caching them. Two identical searches at the same time both
-- compute their results.
--
-- The cache is evaluated as well before being written, on a hit
-- (which changes the order of the entries) as on a miss: an
-- unevaluated one would keep the previous cache, and with it, on a
-- miss with a full cache, the results just dropped.
getSearchResults :: Ctx
                 -> (Repository -> SearchResults)  -- ^ The search.
                 -> (Repository -> Maybe SearchSteps)
                    -- ^ Where it steps to, from the same data.
                 -> Atom
                    -- ^ The search itself, which the cache keeps the
                    -- results by (see 'searchKey').
                 -> IO SearchEntry
getSearchResults ctx search steps atom = attempt True
  where
    key = searchKey atom
    cacheVar = ctxSearchCache ctx
    attempt again = do
      found <- atomically $ do
        cache <- readTVar cacheVar
        case LRU.lookup key (scResults cache) of
          Just (entry, entries) -> do
            writeTVar cacheVar $! cache { scResults = entries }
            return $ Right entry
          Nothing -> do
            -- Read in the same transaction as the generation, so that
            -- the generation is that of the data searched.
            repo <- readTVar (ctxRepo ctx)
            let !generation = scGeneration cache
            return $ Left (generation, repo)
      case found of
        Right entry -> return entry
        Left (generation, repo) -> do
          results <- evaluate . force $ search repo
          let entry = SearchEntry results (steps repo)
          stored <- atomically $ do
            cache <- readTVar cacheVar
            let current = scGeneration cache == generation
            when current $
              writeTVar cacheVar $!
                cache { scResults = LRU.insert key (entryWeight key entry) entry
                                                 (scResults cache) }
            return current
          if stored || not again
            then return entry
            else attempt False

-- | Empties the search cache, as new data is published, and increases
-- its generation (see 'getSearchResults'). This must be done in the
-- transaction that publishes the data.
flushSearchCache :: TVar SearchCache -> STM ()
flushSearchCache cacheVar = do
  cache <- readTVar cacheVar
  writeTVar cacheVar $! SearchCache (scGeneration cache + 1)
                                    (LRU.clear (scResults cache))

-- | Returns the current repository.
--
-- Nowadays this always returns the repository, which might be empty.
getRepo :: Ctx -> IO Repository
getRepo = readTVarIO . ctxRepo

-- | Returns the progress of the repository scanner.
--
-- If the scan has finished, this is the value of all files and
-- directories scanned (mildly interesting). If not, then this value
-- is the running state.
getProgress :: Ctx -> IO Progress
getProgress = readTVarIO . ctxScanProgress

-- | Returns the progress of the render thread.
getRenderProgress :: Ctx -> IO Progress
getRenderProgress = readTVarIO . ctxRenderProgress

getCleanProgress :: Ctx -> IO Progress
getCleanProgress = readTVarIO . ctxCleanProgress

-- | The progress of the phases of a rescan, see 'readProgresses'.
data PhaseProgresses = PhaseProgresses
  { phScan   :: !Progress
    -- ^ The scan of the files.
  , phCheck  :: !Progress
    -- ^ The rendering's first pass, checking which previews are
    -- stale; the images checked.
  , phRender :: !Progress
    -- ^ The rendering's second pass, building the stale previews;
    -- unset ('pgWorkProgress' is Nothing) until the check is done.
  , phClean  :: !Progress
    -- ^ The cleaning of the cache.
  }

-- | Reads the progress of the phases of a rescan, together.
readProgresses :: Ctx -> STM PhaseProgresses
readProgresses ctx =
  PhaseProgresses
    <$> readTVar (ctxScanProgress ctx)
    <*> readTVar (ctxRenderCheckProgress ctx)
    <*> readTVar (ctxRenderProgress ctx)
    <*> readTVar (ctxCleanProgress ctx)

-- | How far a rescan is overall, in percent, from the progress of its
-- phases (see 'readProgresses'), each phase taking a fixed share.
--
-- The rendering's share is split between its two passes, most of it
-- going to the builds: building previews takes far longer than checking
-- them, so as soon as a fair part of them is stale, the builds are most
-- of the rescan. The check still gets a small share, so that with the
-- previews up to date (the usual case), when it is nearly all of the
-- rendering, the percent still moves.
overallPercent :: RepoStatus -> PhaseProgresses -> Int
overallPercent RepoEmpty        _  = 0
overallPercent RepoStarting     _  = 5
overallPercent RepoScanning {}  ps =
  percentBetween pgProgress (phScan ps) scanStart renderStart
overallPercent RepoRendering {} ps
  | isJust (pgWorkProgress $ phRender ps) =
      percentBetween pgWorkProgress (phRender ps) buildStart cleanStart
  | otherwise =
      percentBetween pgProgress (phCheck ps) renderStart buildStart
overallPercent RepoCleaning {}  ps =
  percentBetween pgProgress (phClean ps) cleanStart 100
overallPercent RepoFinished {}  _  = 100
overallPercent RepoError {}     _  = 100

-- | The overall percent of a phase's progress, from where the phase
-- starts to where the next one starts.
percentBetween :: (Progress -> Maybe Double) -> Progress -> Int -> Int -> Int
percentBetween prog p low high
  | Just perc <- prog p =
      truncate (fromIntegral (high - low) * perc) + low
  | otherwise = low

-- | Where the phases of a rescan start, in percent of the whole; the
-- rendering's check starts at 'renderStart', and its builds at
-- 'buildStart'.
scanStart, renderStart, buildStart, cleanStart :: Int
scanStart = 10
renderStart = 50
buildStart = 55
cleanStart = 90
