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

{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

module Exif.LoadSpec (spec) where

import           Exif
import           Exif.Load
import           TestImport
import           Utils.Timestamp (Timestamp (..), timestampFromPOSIX)

import           ClassyPrelude.Yesod
import           Data.Aeson
import           Data.Aeson.Types    (parseMaybe)
import qualified Data.ByteString     as BS
import qualified Data.Store
import           Data.Either         (isLeft, isRight)
import qualified Data.Map            as Map
import           Data.Time.Clock.POSIX (getPOSIXTime)
import           System.FilePath     (takeFileName)
import           System.Directory    (createDirectory, doesFileExist,
                                      listDirectory, removeFile, renameFile)
import           Control.Concurrent.STM.TSem (signalTSem, waitTSem)
import           Cache               (cacheTempDir)
import           Cache.Rename        (RenameCounts (..), renameCacheFiles)
import qualified System.IO
import           System.Posix.Files  (createNamedPipe, getFileStatus,
                                      setFileTimesHiRes,
                                      statusChangeTimeHiRes)
import           System.Process.Typed (createPipe, getStdin, getStdout, proc,
                                       setStdin, setStdout, withProcessWait)

-- | A 1x1 pixel JPEG, which exiftool is able to rewrite.
--
-- Generated with ImageMagick 7.1.1-43:
--
-- > convert -size 1x1 xc:white -strip jpeg:- | od -An -v -tx1
minimalJpeg :: ByteString
minimalJpeg = BS.pack
  [ 0xff, 0xd8, 0xff, 0xe0, 0x00, 0x10, 0x4a, 0x46, 0x49, 0x46, 0x00, 0x01
  , 0x01, 0x00, 0x00, 0x01, 0x00, 0x01, 0x00, 0x00, 0xff, 0xdb, 0x00, 0x43
  , 0x00, 0x03, 0x02, 0x02, 0x02, 0x02, 0x02, 0x03, 0x02, 0x02, 0x02, 0x03
  , 0x03, 0x03, 0x03, 0x04, 0x06, 0x04, 0x04, 0x04, 0x04, 0x04, 0x08, 0x06
  , 0x06, 0x05, 0x06, 0x09, 0x08, 0x0a, 0x0a, 0x09, 0x08, 0x09, 0x09, 0x0a
  , 0x0c, 0x0f, 0x0c, 0x0a, 0x0b, 0x0e, 0x0b, 0x09, 0x09, 0x0d, 0x11, 0x0d
  , 0x0e, 0x0f, 0x10, 0x10, 0x11, 0x10, 0x0a, 0x0c, 0x12, 0x13, 0x12, 0x10
  , 0x13, 0x0f, 0x10, 0x10, 0x10, 0xff, 0xc0, 0x00, 0x0b, 0x08, 0x00, 0x01
  , 0x00, 0x01, 0x01, 0x01, 0x11, 0x00, 0xff, 0xc4, 0x00, 0x14, 0x00, 0x01
  , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  , 0x00, 0x00, 0x00, 0x09, 0xff, 0xc4, 0x00, 0x14, 0x10, 0x01, 0x00, 0x00
  , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  , 0x00, 0x00, 0xff, 0xda, 0x00, 0x08, 0x01, 0x01, 0x00, 0x00, 0x3f, 0x00
  , 0x54, 0xdf, 0xff, 0xd9
  ]

-- | Creates files in the source directory, and returns the directory.
populateSourceDir :: Config -> [(FilePath, ByteString)] -> IO FilePath
populateSourceDir config files = do
  let dir = fromMaybe (error "No source directory") $
              headMay (cfgSourceDirs config)
  forM_ files $ \(name, contents) -> BS.writeFile (dir </> name) contents
  return dir

noLog :: LogFn
noLog _ _ = return ()

-- | Runs exiftool (as the scan does) on a picture and a pipe in the
-- given folder, returning the files in the cache's temporary directory
-- while it runs, and after it ran.
--
-- exiftool is kept running by the pipe: a shell opens it for writing,
-- which waits until exiftool opens it for reading, says so, and keeps
-- it open until told to go on.
tmpFilesWhileRunning :: Config -> FilePath -> IO ([FilePath], [FilePath])
tmpFilesWhileRunning config dir = do
  tools <- testToolLimits
  BS.writeFile (dir </> "normal.jpg") minimalJpeg
  let pipe = dir </> "pipe.jpg"
  createNamedPipe pipe 0o600
  -- Stopped (with exiftool) if the test fails before it finishes.
  withAsync (getExif noLog tools config dir (untimed ["normal.jpg", "pipe.jpg"])) $ \running -> do
    let writer = setStdin createPipe . setStdout createPipe $
                   proc "sh" ["-c", "exec 3>\"$0\"; echo open; read x", pipe]
    during <- withProcessWait writer $ \p -> do
      -- With a last resort time limit, in case exiftool never opens it.
      timeout (30 * 1000000) (System.IO.hGetLine (getStdout p)) `shouldReturn` Just "open"
      files <- listDirectory (cacheTempDir config)
      System.IO.hPutStrLn (getStdin p) "go on"
      hClose (getStdin p)
      return files
    timeout (30 * 1000000) (wait running) >>=
      maybe (expectationFailure "exiftool never finished") (const (return ()))
    afterwards <- listDirectory (cacheTempDir config)
    return (during, afterwards)

-- | Files given to 'getExif' without their last change: no exif cache
-- is older than that.
untimed :: [FilePath] -> [(FilePath, Timestamp)]
untimed = map (, Timestamp 0)

spec :: Spec
spec = parallel $ do
  describe "exiftool batching" $ do
    it "keeps a positive batch size" $
      exifToolBatchSize `shouldSatisfy` (> 0)
    it "does not split a batch-sized list" $
      chunkPaths [1..exifToolBatchSize] `shouldBe` [[1..exifToolBatchSize :: Int]]
    it "splits just over one batch into two" $ do
      let xs = [1..exifToolBatchSize + 1] :: [Int]
      chunkPaths xs `shouldBe` [[1..exifToolBatchSize], [exifToolBatchSize + 1]]
    it "returns no chunks for an empty list" $
      chunkPaths ([] :: [Int]) `shouldBe` []

  describe "exiftool arguments" $ do
    it "passes file names unchanged after the end of options" $
      exifToolArgs ["-Comment=x.jpg", "-Directory=/tmp/x.jpg", "sub/a.jpg"]
        `shouldBe` ["-json", "-struct", "-l", "--",
                    "-Comment=x.jpg", "-Directory=/tmp/x.jpg", "sub/a.jpg"]

  withConfig $ describe "exiftool file name handling" $ do
    it "does not interpret file names as options" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      let names = ["-Comment=x.jpg", "-Directory=moved.jpg", "normal.jpg"]
      dir <- populateSourceDir config $ map (, minimalJpeg) names
      ExifLoad readCount exifs _ <- getExif noLog tools config dir (untimed names)
      -- Nothing was renamed, moved or backed-up by a write mode run.
      (sort <$> listDirectory dir) `shouldReturn` sort names
      forM_ names $ \name ->
        BS.readFile (dir </> name) `shouldReturn` minimalJpeg
      readCount `shouldBe` length names
      Map.keys exifs `shouldBe` map pack (sort names)
      Map.filter isLeft exifs `shouldSatisfy` null

    it "keys per-file errors by the real file name" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      let names = ["-empty.jpg", "normal.jpg"]
      dir <- populateSourceDir config
               [("-empty.jpg", BS.empty), ("normal.jpg", minimalJpeg)]
      ExifLoad _ exifs _ <- getExif noLog tools config dir (untimed names)
      Map.keys exifs `shouldBe` map pack (sort names)
      (isLeft <$> lookup "-empty.jpg" exifs) `shouldBe` Just True
      (isRight <$> lookup "normal.jpg" exifs) `shouldBe` Just True

    it "gives no exif data to files whose names are too long for the cache" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      let ending f = length (takeFileName (f config "/x")) - 1
          (short, long) = (min (ending exifPath) (ending bExifPath),
                           max (ending exifPath) (ending bExifPath))
          -- Too long with either ending, and with only the longer one.
          -- The first scan, before the folder's cache directory exists,
          -- finds them when writing the raw cache, after exiftool ran;
          -- the next one when looking at the raw cache.
          tooLong = replicate 251 'a' ++ ".jpg"
          tooLongForOne = replicate (255 - short - 4) 'b' ++ ".jpg"
          names = [tooLong, tooLongForOne, "normal.jpg"]
      short `shouldSatisfy` (< long)
      dir <- populateSourceDir config $ map (, minimalJpeg) names
      ExifLoad firstRuns exifs listed <- getExif noLog tools config dir (untimed names)
      -- Only the normal one counts as read: exiftool also ran on the
      -- others, but they get no exif data.
      firstRuns `shouldBe` 1
      sort listed `shouldBe` sort [tooLong, tooLongForOne]
      lookup (pack tooLong) exifs `shouldBe` Just (Left nameTooLongMessage)
      lookup (pack tooLongForOne) exifs `shouldBe` Just (Left nameTooLongMessage)
      (isRight <$> lookup "normal.jpg" exifs) `shouldBe` Just True
      -- The next scan finds them again, without running exiftool.
      ExifLoad runs exifs' listed' <- getExif noLog tools config dir (untimed names)
      runs `shouldBe` 0
      sort listed' `shouldBe` sort listed
      exifs' `shouldBe` exifs

    it "stores the real file name in the raw exif cache" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
      rawCache <- BS.readFile (exifPath config (dir </> "normal.jpg"))
      let source = decodeStrict' rawCache >>=
                     parseMaybe (withObject "cached exif" (.: "SourceFile"))
      source `shouldBe` Just ("normal.jpg" :: Text)

    it "uses the exif caches only if not older than the file" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      ExifLoad initial _ _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
      initial `shouldBe` 1
      written <- getPOSIXTime
      -- Not changed since: read from the cache.
      ExifLoad fromCache exifs _ <- getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (written - 3600))]
      fromCache `shouldBe` 0
      (isRight <$> lookup "normal.jpg" exifs) `shouldBe` Just True
      -- Changed after the caches were written: read again.
      ExifLoad reread exifs' _ <- getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (written + 3600))]
      reread `shouldBe` 1
      (isRight <$> lookup "normal.jpg" exifs') `shouldBe` Just True

    it "doesn't use a binary exif cache older than the raw one" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
      now <- getPOSIXTime
      let picture = dir </> "normal.jpg"
          stale = Left "stale binary cache" :: EExif
          readAgain = getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (now - 7200))]
      -- A binary cache telling apart where the result comes from.
      BS.writeFile (bExifPath config picture) (encodeBExif stale)
      ExifLoad fromBinary exifs _ <- readAgain
      fromBinary `shouldBe` 0
      lookup "normal.jpg" exifs `shouldBe` Just stale
      -- The raw cache now newer than the binary one.
      let later = now + 3600
      setFileTimesHiRes (exifPath config picture) later later
      ExifLoad fromRaw exifs' _ <- readAgain
      -- Read from the raw cache, not by exiftool.
      fromRaw `shouldBe` 0
      (isRight <$> lookup "normal.jpg" exifs') `shouldBe` Just True

    it "uses the exif caches renamed from the names of older versions" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
      now <- getPOSIXTime
      let picture = dir </> "normal.jpg"
          old suffix = cfgCacheDir config ++ "/" ++ picture ++ suffix
          planted = Left "planted binary cache" :: EExif
      -- As an older version left them: the raw cache, then the binary
      -- one, which the rename then renames first.
      renameFile (exifPath config picture) (old "-exif")
      renameFile (bExifPath config picture) (old "-bexif")
      BS.writeFile (old "-bexif") (encodeBExif planted)
      counts <- renameCacheFiles False config (const $ return ())
      counts `shouldBe` RenameCounts { rcRenamed = 2, rcExisting = 0, rcTooLong = 0, rcFailed = 0 }
      ExifLoad runs exifs _ <-
        getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (now - 7200))]
      runs `shouldBe` 0
      lookup "normal.jpg" exifs `shouldBe` Just planted

    it "uses a binary exif cache whose raw one was renamed since" $ \config -> do
      requireExifTool
      tools <- testToolLimits
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
      now <- getPOSIXTime
      let picture = dir </> "normal.jpg"
          raw = exifPath config picture
          planted = Left "planted binary cache" :: EExif
      BS.writeFile (bExifPath config picture) (encodeBExif planted)
      -- The binary cache was written after the raw cache's contents,
      -- but the raw cache's status changed last, as when renamed:
      -- strictly later, so that comparing the status change times
      -- would refuse the binary cache, also with a coarse clock.
      setTimes (bExifPath config picture) (now - 100)
      let changedAt file = statusChangeTimeHiRes <$> getFileStatus file
          touchRaw = do
            setTimes raw (now - 200)
            later <- (<) <$> changedAt (bExifPath config picture) <*> changedAt raw
            unless later touchRaw
      touchRaw
      ExifLoad runs exifs _ <-
        getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (now - 7200))]
      runs `shouldBe` 0
      lookup "normal.jpg" exifs `shouldBe` Just planted

    let planted = Left "planted binary cache" :: EExif
    forM_ [ ("from before the format version", Data.Store.encode planted)
          , ("of another format version", otherCacheVersion (encodeBExif planted))
          ] $ \(name, contents) ->
      it ("rewrites a binary exif cache " ++ name ++ " from the raw one") $ \config -> do
        requireExifTool
        tools <- testToolLimits
        dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
        ExifLoad _ initial _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
        now <- getPOSIXTime
        let picture = dir </> "normal.jpg"
            expected = lookup "normal.jpg" initial
            readAgain = getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (now - 7200))]
        (isRight <$> expected) `shouldBe` Just True
        -- Telling apart where the result comes from.
        BS.writeFile (bExifPath config picture) contents
        ExifLoad fromRaw exifs _ <- readAgain
        -- Read from the raw cache, not by exiftool.
        fromRaw `shouldBe` 0
        lookup "normal.jpg" exifs `shouldBe` expected
        -- And the binary cache written again, with the version.
        rewritten <- BS.readFile (bExifPath config picture)
        either (const Nothing) Just (decodeBExif rewritten) `shouldBe` expected
        -- Which the next scan uses: with the raw cache now invalid, the
        -- result can only come from the binary one. That one is made
        -- newer, as it must be (only its times change, not what it
        -- holds), since writing the raw one changed its status time.
        let later = now + 3600
        BS.writeFile (exifPath config picture) "not JSON"
        setFileTimesHiRes (bExifPath config picture) later later
        ExifLoad fromBinary exifs' _ <- readAgain
        fromBinary `shouldBe` 0
        lookup "normal.jpg" exifs' `shouldBe` expected

    forM_ [("an hour ago", subtract 3600), ("at time 0", const 0)] $ \(name, timeOf) ->
      it ("doesn't use a binary exif cache without the raw one, for a file changed " ++
          name) $ \config -> do
        requireExifTool
        tools <- testToolLimits
        dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
        _ <- getExif noLog tools config dir (untimed ["normal.jpg"])
        now <- getPOSIXTime
        removeFile (exifPath config (dir </> "normal.jpg"))
        ExifLoad reread exifs _ <- getExif noLog tools config dir [("normal.jpg", timestampFromPOSIX (timeOf now))]
        reread `shouldBe` 1
        (isRight <$> lookup "normal.jpg" exifs) `shouldBe` Just True

    it "fails a batch which runs for too long, for all its files" $ \config -> do
      requireExifTool
      tools <- atomically $ newToolLimits 1 200000
      -- exiftool waits forever to read a pipe with no writer.
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      createNamedPipe (dir </> "pipe.jpg") 0o600
      -- With a last resort time limit, in case it isn't stopped.
      result <- timeout (30 * 1000000) $
                  getExif noLog tools config dir (untimed ["normal.jpg", "pipe.jpg"])
      case result of
        Nothing -> expectationFailure "exiftool wasn't stopped"
        Just (ExifLoad _ exifs _) -> do
          Map.keys exifs `shouldBe` ["normal.jpg", "pipe.jpg"]
          forM_ exifs $ \e -> e `shouldBeLeftWithMessage` "timed out"
      -- The error isn't cached, and the next scan tries again.
      forM_ ["normal.jpg", "pipe.jpg"] $ \name -> do
        doesFileExist (exifPath config (dir </> name)) `shouldReturn` False
        doesFileExist (bExifPath config (dir </> name)) `shouldReturn` False
      -- With the default limits: exiftool can take longer than the
      -- short one above to start, e.g. when the machine is busy.
      defaultTools <- testToolLimits
      ExifLoad _ retried _ <- getExif noLog defaultTools config dir (untimed ["normal.jpg"])
      (isRight <$> lookup "normal.jpg" retried) `shouldBe` Just True

    it "writes exiftool's output in the cache's temporary directory" $ \config -> do
      requireExifTool
      dir <- populateSourceDir config []
      (during, afterwards) <- tmpFilesWhileRunning config dir
      length during `shouldBe` 1
      -- Named after the folder, ending with "raw".
      during `shouldSatisfy` all ("_raw-exif" `isInfixOf`)
      -- And it is removed afterwards.
      afterwards `shouldBe` []
    it "names exiftool's output after the end of the folder's path only" $ \config -> do
      requireExifTool
      root <- populateSourceDir config []
      -- The whole path could make the name too long; the start of the
      -- path (above the folder) may contain other 'd's, but not in a
      -- row.
      let dir = root </> replicate 100 'd'
      createDirectory dir
      (during, _) <- tmpFilesWhileRunning config dir
      length during `shouldBe` 1
      during `shouldSatisfy` all (\name -> replicate 40 'd' `isInfixOf` name &&
                                         not (replicate 90 'd' `isInfixOf` name))
    it "waits for a slot of its limits" $ \config -> do
      requireExifTool
      tools <- atomically $ newToolLimits 1 defaultScanToolTimeout
      dir <- populateSourceDir config [("normal.jpg", minimalJpeg)]
      -- Taking the only slot, as a running exiftool would.
      atomically . waitTSem $ tlSlots tools
      -- Stopped if the test fails before it finishes.
      withAsync (getExif noLog tools config dir (untimed ["normal.jpg"])) $ \running -> do
        -- It does nothing else in STM, so it is then waiting for the slot.
        waitUntilBlockedInSTM (asyncThreadId running)
        doesFileExist (exifPath config (dir </> "normal.jpg")) `shouldReturn` False
        atomically . signalTSem $ tlSlots tools
        -- With a last resort time limit, in case it never finishes.
        result <- timeout (30 * 1000000) (wait running)
        case result of
          Just (ExifLoad _ exifs _) -> (isRight <$> lookup "normal.jpg" exifs) `shouldBe` Just True
          Nothing -> expectationFailure "exiftool never finished"

  describe "binary exif cache encoding" $ do
    let exif = def { exifCamera = Just (mkSym "D850 (#1234)")
                   , exifPeople = setFromList [mkSym "Ann"]
                   } :: Exif
        values = [Right exif, Left "no exif data"] :: [EExif]
    it "decodes what it encodes" $
      forM_ values $ \e -> decodeBExif (encodeBExif e) `shouldBe` Right e
    it "doesn't decode a cache from before the format version" $
      forM_ values $ \e -> decodeBExif (Data.Store.encode e) `shouldSatisfy` isLeft
    it "doesn't decode a cache with another format version" $
      forM_ values $ \e ->
        decodeBExif (otherCacheVersion (encodeBExif e)) `shouldSatisfy` isLeft
    it "doesn't decode a truncated cache, or one with more data" $
      forM_ values $ \e -> do
        let encoded = encodeBExif e
        decodeBExif (BS.take (BS.length encoded - 1) encoded) `shouldSatisfy` isLeft
        decodeBExif (encoded <> "x") `shouldSatisfy` isLeft
