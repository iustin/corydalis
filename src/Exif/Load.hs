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

{-# LANGUAGE CPP               #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | Loading the exif data of a folder's files: from the exif caches
-- (the binary one, behind its format version, see 'bExifCacheVersion',
-- then the raw one), or by running exiftool. The caches are written
-- for the files exiftool read, and the binary one again for those read
-- from the raw one.
module Exif.Load ( getExif
                 , ExifLoad (..)
                 , nameTooLongMessage
#ifdef TEST
                 , exifToolBatchSize
                 , chunkPaths
                 , exifToolArgs
                 , exifPath
                 , bExifPath
                 , encodeBExif
                 , decodeBExif
#endif
                 ) where

import qualified Data.Aeson
import           Data.Aeson                (eitherDecodeStrict')
import           Data.Bifunctor
import qualified Data.ByteString           as BS (ByteString, length, readFile)
import qualified Data.ByteString.Lazy      as BSL (null)
import qualified Data.Map.Strict           as Map
import           Data.Store                (PeekException, decodeWith)
import           Data.Store.Core           (unsafeEncodeWith)
import           Data.Store.Version        (decodeWithVersionQ,
                                            encodeWithVersionQ)
import qualified Data.Text                 as Text
import           System.Log.FastLogger     (toLogStr)
import           System.Process.Typed

import           Cache
import           Exif
import           Import.NoFoundation       hiding (path)
import           Utils.Timestamp           (Timestamp)
import           Utils.Tools               (decodeToolOutput, exifToolProcess,
                                            runToolToFile,
                                            withToolSlot)

-- TODO: make this saner/ensure it's canonical path.
buildPath :: FilePath -> FilePath -> FilePath
buildPath dir name = dir ++ "/" ++ name

-- | Encodes an exif value for the binary exif cache, behind its format
-- version (see 'bExifCacheVersion').
encodeBExif :: EExif -> ByteString
encodeBExif e =
  let (len, pokeIt) = $(encodeWithVersionQ bExifCacheVersion)
                        ((BExifRevision1, e) :: CachedExif)
  in unsafeEncodeWith pokeIt len

-- | Decodes a binary exif cache, failing if it has another format
-- version (or none).
decodeBExif :: ByteString -> Either PeekException EExif
decodeBExif encoded = snd <$> decodeCached encoded
  where decodeCached :: ByteString -> Either PeekException CachedExif
        decodeCached = decodeWith $(decodeWithVersionQ bExifCacheVersion)

-- | Writes the (binary) exif cache for a given file.
writeBExif :: Config -> FilePath -> EExif -> IO ()
writeBExif config path =
  writeCacheFile config path bExifPath . encodeBExif

-- | Tries to read the (binary) exif cache for a given file, given the
-- file's last change (see 'touchedAt').
--
-- The cache is used only if it is at least as new as the raw exif cache
-- (by their modification times, see 'modifiedAt'), itself at least as
-- new as the file; without the raw exif cache (missing or unreadable),
-- it isn't used. Nor is one that doesn't decode, e.g. one with another
-- format version (see 'bExifCacheVersion'), or from before versions;
-- 'getExif' then reads the raw exif cache, and writes the binary one
-- again.
readBExif :: Config -> Timestamp -> FilePath -> IO (Maybe EExif)
readBExif config fileTime path = do
  rawTime <- modifiedAt (exifPath config path)
  contents <- case rawTime of
                Just t | fileTime <= t -> readCacheFileSince (bExifPath config path) t
                _                      -> return Nothing
  return $ contents >>= either (const Nothing) Just . decodeBExif

-- | The file (relative to its folder) of an exiftool result.
rawExifPath :: ERawExif -> FilePath
rawExifPath = either freFilePath (Text.unpack . rExifSrcFile)

-- | Writes the exif caches (raw and binary) for a given file.
writeExifs :: Config -> FilePath -> ERawExif -> IO (FilePath, EExif)
writeExifs config dir er = do
  let rpath = rawExifPath er
      fpath = buildPath dir rpath
      ro    = either (fmap Data.Aeson.encode . freValue)
                     (Just . Data.Aeson.encode . rExifRaw) er
      e     = bimap freMessage (exifFromRaw config) er
  maybe (return ()) (writeCacheFile config fpath exifPath) ro
  writeBExif config fpath e
  return (rpath, e)

-- | Tries to read the (raw) exif cache for a given file, given the
-- file's last change (see 'touchedAt'): the cache is used only if it is
-- at least as new.
readExif :: Config -> Timestamp -> FilePath -> IO (Maybe (Either Text RawExif))
readExif config fileTime path = do
  contents <- readCacheFileSince (exifPath config path) fileTime
  return $ contents >>= Just . first Text.pack . eitherDecodeStrict'

-- | Insert an exif value after fully evaluating it so cache/JSON thunks
-- (especially a RawExif Object) can be garbage-collected.
--
-- The map is evaluated as well, as it would otherwise be a chain of
-- pending insertions, each holding its key unevaluated (an evaluated
-- map has evaluated keys).
insertForced :: Map Text EExif -> Text -> EExif -> IO (Map Text EExif)
insertForced m k e = do
  e' <- evaluate $ force e
  return $! Map.insert k e' m

-- | The exif data of a folder's files (see 'getExif').
data ExifLoad = ExifLoad
  { elExifRuns :: !Int
    -- ^ How many files exiftool read the exif data of. The files found
    -- too long for their caches only once exiftool ran on them aren't
    -- counted: they get no exif data, and are listed in 'elTooLong'.
  , elExifs    :: !(Map Text EExif)
    -- ^ The exif data of each file (relative to the folder), or why
    -- there is none.
  , elTooLong  :: ![FilePath]
    -- ^ The files (relative to the folder) whose names are too long
    -- for their exif caches (see 'nameTooLongMessage').
  }

-- | Why a file has no exif data when its name is too long for its exif
-- caches (see 'isNameTooLongError').
--
-- Such a file gets no exif data at all: it would otherwise be read by
-- exiftool at every scan, as its raw exif cache can't be written. Its
-- larger previews can't be cached either (their endings are longer
-- still), and fail as image errors.
nameTooLongMessage :: Text
nameTooLongMessage =
  "the file's name is too long for the cache, so it has no exif data " <>
  "(see 'Known limitations' in the manual)"

-- | Runs a cache operation for a file, giving 'Nothing' if the file's
-- name is too long for its cache files (see 'isNameTooLongError').
ifNameFits :: IO a -> IO (Maybe a)
ifNameFits = fmap (either (const Nothing) Just) . tryJust (guard . isNameTooLongError)

-- | Try to get an exif value for a path, either from cache or from filesystem.
--
-- The files are given (relative to the directory) with their last
-- change, the later of their modification and status change times (see
-- 'touchedAt'), as the scan found them: the caches older than that are
-- not used.
--
-- A file whose name is too long for its exif caches (found when reading
-- or writing one) gets no exif data, and is listed apart, for the scan
-- to report (see 'nameTooLongMessage'). This is checked at each step: a
-- name is found too long where it is first looked at, which depends on
-- the caches there are (e.g. while a folder's cache directory doesn't
-- exist yet, looking up a cache file finds it missing before its name
-- is checked, so a name is only found too long when the raw cache is
-- written) and on the lengths of their endings.
getExif :: LogFn
        -> ToolLimits  -- ^ The limits of the scan's exiftool runs.
        -> Config -> FilePath -> [(FilePath, Timestamp)]
        -> IO ExifLoad
getExif logfn tools config dir files = do
  logfn LevelDebug $ "getExif " <> toLogStr dir <> ": " <>
    toLogStr (show (length files)) <> " paths"
  (cache1, m1, long1) <- foldM (\(c, m, l) f@(p, ftime) -> do
                            let fpath = buildPath dir p
                            exif <- ifNameFits $ readBExif config ftime fpath
                            case exif of
                              Nothing -> return (c, m, p:l)
                              Just Nothing -> return (c, f:m, l)
                              Just (Just e) -> do
                                c' <- insertForced c (Text.pack p) e
                                return (c', m, l)
                        ) (Map.empty, [], []) files
  logfn LevelDebug $ "getExif " <> toLogStr dir <> ": bexif hits=" <>
    toLogStr (show (Map.size cache1)) <> " misses=" <>
    toLogStr (show (length m1))
  (cache2, m2, long2) <- foldM (\(c, m, l) (p, ftime) -> do
                            let fpath = buildPath dir p
                            exif <- ifNameFits $ readExif config ftime fpath
                            case exif of
                              Nothing -> return (c, m, p:l)
                              -- missing, unreadable, not a regular file, or stale.
                              Just Nothing -> return (c, p:m, l)
                              -- found file, but parsing might have failed.
                              Just (Just v) -> do
                                e <- evaluate $ force $ second (exifFromRaw config) v
                                written <- ifNameFits $ writeBExif config fpath e
                                case written of
                                  Nothing -> return (c, m, p:l)
                                  Just () -> do
                                    c' <- insertForced c (Text.pack p) e
                                    return (c', m, l)
                 ) (cache1, [], long1) m1
  logfn LevelDebug $ "getExif " <> toLogStr dir <> ": json hits=" <>
    toLogStr (show (Map.size cache2 - Map.size cache1)) <> " exiftool=" <>
    toLogStr (show (length m2))
  (cache3, long3) <- foldM (runExifToolBatch logfn tools config dir) (cache2, long2)
                       (chunkPaths m2)
  cache4 <- foldM (\c p -> insertForced c (Text.pack p) (Left nameTooLongMessage))
              cache3 long3
  return ExifLoad { elExifRuns = length m2 - (length long3 - length long2)
                  , elExifs    = cache4
                  , elTooLong  = reverse long3
                  }

-- | Max files per exiftool invocation.
--
-- @exiftool -json -l@ emits a @{num,val}@ object per tag, so a single
-- RAW can be 100KB+ of JSON. Parsing a whole folder at once retains
-- the ByteString, the Aeson tree, and a RawExif Object per file, which
-- OOMs even for a few thousand files.
exifToolBatchSize :: Int
exifToolBatchSize = 32

chunkPaths :: [a] -> [[a]]
chunkPaths [] = []
chunkPaths xs =
  let (h, t) = splitAt exifToolBatchSize xs
  in h : chunkPaths t

-- | Runs exiftool on a batch of files, within the given limits, and
-- adds their exif data to the given map, or the files to the given
-- list if their names are too long for their exif caches.
--
-- If the run fails (e.g. exiftool can't be started, is stopped for
-- running too long, or its output can't be parsed), all the files of
-- the batch get its error. They aren't retried one by one, which could
-- take as long again for each file. The error isn't cached either, as
-- it isn't about the files themselves, so the next scan runs exiftool
-- on them again (and, if the same file makes it fail again, fails the
-- whole batch again).
runExifToolBatch :: LogFn -> ToolLimits -> Config -> FilePath
                 -> (Map Text EExif, [FilePath])  -- ^ The exif data so far,
                                                 -- and the files whose
                                                 -- names are too long.
                 -> [FilePath] -> IO (Map Text EExif, [FilePath])
runExifToolBatch logfn tools config dir (acc, long) batch = do
  let failed msg = do
        logfn LevelError $ "exiftool batch failed in " <> toLogStr dir <>
          ": " <> toLogStr msg
        return $ Left msg
  -- TODO: fix this. It is very ugly, catches _all_
  -- exceptions, but it's the only way I found to
  -- reliably disable the slowloris protection. There a
  -- quite a few issues on the wai project regarding the
  -- timeout reaper, but without conclusive
  -- solutions. See
  -- https://github.com/yesodweb/wai/issues/351 for
  -- example.
  exifs <- (extractExifs logfn tools config dir batch >>=
              either failed (return . parseExifs)) `catch`
    (\e -> failed $ sformat shown (e :: SomeException))
  case exifs of
    -- The batch's error isn't written to the exif caches: it isn't
    -- about the files themselves, which the next scan tries again.
    Left msg -> do
      -- Evaluated, as it can hold the exception it was built from.
      msg' <- evaluate $ force msg
      acc' <- foldM (\m p -> insertForced m (Text.pack p) (Left msg')) acc batch
      return (acc', long)
    Right parsed -> do
      logfn LevelDebug $ "extractExifs: parsed " <> toLogStr (show (length parsed)) <>
        " results for " <> toLogStr dir
      foldM (\(m, l) r -> do
               written <- ifNameFits $ writeExifs config dir r
               case written of
                 Nothing -> return (m, rawExifPath r : l)
                 Just (path, e) -> do
                   m' <- insertForced m (Text.pack path) e
                   return (m', l)
            ) (acc, long) parsed

exifPath :: Config -> FilePath -> FilePath
exifPath config path =
  cachedBasename config path exifCacheEnding

bExifPath :: Config -> FilePath -> FilePath
bExifPath config path =
  cachedBasename config path bExifCacheEnding

-- | Builds the exiftool command line for paths relative to its working
-- directory.
--
-- The paths come from the file system, and a name starting with a dash
-- would otherwise be parsed as an option: @-Comment=x.jpg@ switches
-- exiftool to write mode, modifying the other files in the batch. The
-- paths must therefore always come after the end of options marker.
exifToolArgs :: [FilePath] -> [String]
exifToolArgs paths = [
  "-json",
  "-struct",
  "-l",
  "--"
  ] ++ paths

-- | Runs exiftool on the given files, in a slot of the given limits,
-- returning its (JSON) output, or why it failed (e.g. it couldn't be
-- run, or ran for too long).
--
-- The slot is taken first, so that the runs waiting for one don't hold
-- a temporary file. The output goes to that file, rather than being
-- kept in memory while exiftool runs. The file is in the cache's
-- temporary directory (see 'cacheTempDir'), as the other temporary
-- files: it is removed afterwards, and, if the application is killed
-- meanwhile, at the next start. It is named after the end of the
-- directory's path (its last 50 characters, at most 200 bytes, with
-- slashes replaced), which shows which folder is being read, while
-- leaving room for the rest of the name: the whole path could make the
-- name too long.
extractExifs :: LogFn -> ToolLimits -> Config -> FilePath -> [FilePath]
             -> IO (Either Text BS.ByteString)
extractExifs logfn tools config dir paths =
  withToolSlot tools $ \slot -> do
    tmpDir <- createCacheTempDir config
    withTempFile tmpDir (tmpName dir) $ \fpath fhandle -> do
      hClose fhandle
      let args = exifToolArgs paths
          pconfig = setWorkingDir dir $ exifToolProcess args
      logfn LevelDebug $ "extractExifs: spawning exiftool on " <>
        toLogStr (show (length paths)) <> " files in " <> toLogStr dir <>
        " -> " <> toLogStr fpath
      ran <- runToolToFile slot fpath pconfig
      case ran of
        Left msg -> return $ Left msg
        -- Note: exiftool exits with non-zero exit code if errors happened,
        -- but still generates valid JSON output. So we ignore the exit code
        -- completely, as we can't attribute the error to a specific
        -- file. That should be rather done via 'Error' entry in the object.
        Right (_, err) -> do
          unless (BSL.null err) . logfn LevelDebug $
            "extractExifs: exiftool messages for " <> toLogStr dir <> ": " <>
            toLogStr (decodeToolOutput err)
          logfn LevelDebug $ "extractExifs: exiftool exited, reading " <> toLogStr fpath
          bs <- BS.readFile fpath
          logfn LevelDebug $ "extractExifs: read " <> toLogStr (show (BS.length bs)) <>
            " bytes"
          return $ Right bs
  where tmpName = (++ "-exif.json") . reverse . take 50 . reverse
                  . map (\c -> if c == '/' then '_' else c)
