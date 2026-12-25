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
{-# LANGUAGE LambdaCase        #-}

module PictureArchiveSpec (spec) where

import           Conduit                      (ConduitT, ResourceT, lengthCE,
                                               runConduit, runResourceT,
                                               sinkFile, takeC, (.|))
import           Control.Monad                (zipWithM, zipWithM_)
import qualified Data.ByteString              as BS
import qualified Data.Text                    as Text
import           Data.Time                    (getTimeZone, utcToLocalTime)
import           Data.Time.Clock.POSIX        (posixSecondsToUTCTime)
import           System.Directory             (createDirectoryIfMissing,
                                               removeFile)
import           System.FilePath              (takeDirectory)
import           System.Posix.Files           (createNamedPipe,
                                               createSymbolicLink,
                                               setFileSize)
import           System.Process.Typed         (proc, readProcessStdout_)

import           Pics                         (ImageError (..))
import           PictureArchive
import           Repository
import           Repository.State             (Ctx)
import           Settings                     (AppSettings (..))
import           TestImport
import           Utils.Timestamp

-- | A time of 2024, as a file's modification time.
someTime :: Timestamp
someTime = Timestamp 1717243445000000000

-- | The file of a folder in the output directory, as the scan finds it.
-- It doesn't exist yet.
outputFile :: Ctx -> Text -> Text -> File
outputFile ctx folder name = (simpleFile name)
  { fileParent = mkSym . pack $ outputDir ctx
  , fileDirs = mkSym folder
  , fileMTime = someTime
  }

-- | Writes a file, creating its folder.
fill :: File -> ByteString -> IO ()
fill f content = do
  createDirectoryIfMissing True . takeDirectory $ fileFullPath f
  writeFile (fileFullPath f) content

-- | Checks a file for the zip, without logging.
check :: Ctx -> Text -> File -> IO (Either Text ArchiveEntry)
check ctx name f = archiveEntry (\_ _ -> return ()) (ctxConfig ctx) (name, f)

-- | The entry of a file that must pass the check.
entryOf :: Ctx -> Text -> File -> IO ArchiveEntry
entryOf ctx name f =
  check ctx name f >>= either (throwIO . userError . unpack) return

-- | Checks that a file is refused, for a reason that contains the text,
-- and that the message names the file.
shouldRefuse :: Ctx -> Text -> File -> Text -> IO ()
shouldRefuse ctx name f reason = check ctx name f >>= \case
  Right _  -> expectationFailure $ "Not refused: " ++ unpack name
  Left err -> do
    err `shouldSatisfy` (name `isInfixOf`)
    err `shouldSatisfy` (reason `isInfixOf`)

-- | Runs an action with the zip of the entries, as a file.
withZip :: [ArchiveEntry] -> (FilePath -> IO a) -> IO a
withZip entries action = withSystemTempDirectory "corydalis-zip" $ \dir -> do
  let path = dir </> "test.zip"
  runResourceT . runConduit $ archiveSource entries .| sinkFile path
  action path

spec :: Spec
spec = do
  describe "archiveFiles" $ do
    it "takes the processed file of each image, under its folder, if it has one" $ do
      config <- appConfig <$> loadSettings
      let image folder name = exifImage config folder name id
          raw = image "2024-06-01 A" "raw"
          processed = (image "2024-06-01 A" "one")
            { imgJpegPath = [simpleFile "one.jpg", simpleFile "one-Edit.jpg"] }
          sourceJpeg = (image "2024-06-02 B" "one")
            { imgRawPath = Just $ simpleFile "one.jpeg"
            , imgFlags = Flags { flagsSoftMaster = True } }
      map (second fileName) (archiveFiles [raw, processed, sourceJpeg]) `shouldBe`
        [ ("2024-06-01 A/one.jpg", "one.jpg")
        , ("2024-06-02 B/one.jpeg", "one.jpeg") ]
  describe "archiveEntry" . withContext $ do
    it "gives the size and the time of the file" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
      fill f "12345"
      e <- entryOf ctx "trip/a.jpg" f
      aeSize e `shouldBe` 5
      let utcTime = posixSecondsToUTCTime 1717243445
      zone <- getTimeZone utcTime
      aeTime e `shouldBe` utcToLocalTime zone utcTime
    it "refuses a missing file" $ \ctx ->
      shouldRefuse ctx "trip/a.jpg" (outputFile ctx "trip" "a.jpg")
        "no longer there"
    it "refuses a symbolic link" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
          other = outputFile ctx "trip" "b.jpg"
      fill other "x"
      createSymbolicLink (fileFullPath other) (fileFullPath f)
      shouldRefuse ctx "trip/a.jpg" f "changed since the last scan"
    it "refuses a named pipe, without waiting for its writer" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
      fill (outputFile ctx "trip" "b.jpg") "x"
      createNamedPipe (fileFullPath f) 0o600
      shouldRefuse ctx "trip/a.jpg" f "The file can't be read"
    it "refuses a name with a backslash, in the folder or the file" $ \ctx -> do
      let inFolder = outputFile ctx "AC\\DC" "a.jpg"
          inFile = outputFile ctx "trip" "a\\b.jpg"
      fill inFolder "x"
      fill inFile "x"
      shouldRefuse ctx "AC\\DC/a.jpg" inFolder "backslash"
      shouldRefuse ctx "trip/a\\b.jpg" inFile "backslash"
    it "refuses a file of 4 GiB" $ \ctx -> do
      -- Sparse files, which take no space.
      let f = outputFile ctx "trip" "a.jpg"
      fill f ""
      setFileSize (fileFullPath f) 4294967294
      (aeSize <$> entryOf ctx "trip/a.jpg" f) `shouldReturn` 4294967294
      setFileSize (fileFullPath f) 4294967295
      shouldRefuse ctx "trip/a.jpg" f "4GiB"
  describe "archiveSource" . withContext $ do
    it "makes a zip that unzip reads" $ \ctx -> do
      -- Not ASCII only, and longer than one piece.
      let names = ["2024-06-01 Z\252rich/a.jpg", "2024-06-01 Z\252rich/b.jpg"]
          files = [ outputFile ctx folder name
                  | n <- names, let (folder, name) = second (drop 1) $ Text.breakOn "/" n ]
          contents = [BS.replicate 100000 7, "short"]
      zipWithM_ fill files contents
      entries <- zipWithM (entryOf ctx) names files
      withZip entries $ \path -> do
        listed <- readProcessStdout_ $ proc "unzip" ["-Z1", path]
        lines (decodeUtf8 $ toStrict listed) `shouldBe` names
        found <- forM names $ \n ->
          toStrict <$> readProcessStdout_ (proc "unzip" ["-p", path, unpack n])
        found `shouldBe` contents
        -- The dates, in the zip's own words.
        details <- decodeUtf8 . toStrict <$>
          readProcessStdout_ (proc "unzip" ["-ZT", "-l", path])
        let dates = map (pack . formatTime defaultTimeLocale "%Y%m%d.%H%M" . aeTime) entries
        forM_ (zip names dates) $ \(name, date) ->
          filter (name `isInfixOf`) (lines details) `shouldSatisfy` all (date `isInfixOf`)
    it "takes the current content of a file that changed after the check" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
      fill f "before"
      e <- entryOf ctx "trip/a.jpg" f
      fill f "after, and longer"
      withZip [e] $ \path ->
        readProcessStdout_ (proc "unzip" ["-p", path]) `shouldReturn` "after, and longer"
    it "fails if a file disappeared, or became a link, after the check" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
          other = outputFile ctx "trip" "b.jpg"
      forM_ [f, other] (`fill` "x")
      e <- entryOf ctx "trip/a.jpg" f
      removeFile $ fileFullPath f
      withZip [e] return `shouldThrow` isDoesNotExistError
      createSymbolicLink (fileFullPath other) (fileFullPath f)
      withZip [e] return `shouldThrow` \case
        ImageError err   -> "changed since the last scan" `isInfixOf` err
        ImageNotViewable -> False
    it "opens a file only when its turn comes, and closes the previous one" $ \ctx -> do
      let files = map (outputFile ctx "trip") ["a.jpg", "b.jpg", "c.jpg"]
      opened <- newIORef []
      entries <- forM files $ \f -> do
        fill f "x"
        e <- entryOf ctx "trip/x.jpg" f
        return e { aeOpen = do
          readIORef opened >>= mapM hIsClosed >>= (`shouldSatisfy` and)
          h <- aeOpen e
          h <$ modifyIORef opened (h :) }
      withZip entries (const $ return ())
      handles <- readIORef opened
      length handles `shouldBe` 3
      mapM hIsClosed handles `shouldReturn` [True, True, True]
    it "closes the file being read if the download ends early" $ \ctx -> do
      let f = outputFile ctx "trip" "a.jpg"
      fill f $ BS.replicate 1000000 7
      opened <- newIORef []
      e <- entryOf ctx "trip/a.jpg" f
      let watched = e { aeOpen = do
            h <- aeOpen e
            h <$ modifyIORef opened (h :) }
          source = archiveSource [watched] :: ConduitT () ByteString (ResourceT IO) ()
      -- The entry's header, and one piece of the file.
      sent <- runResourceT . runConduit $ source .| takeC 3 .| lengthCE
      sent `shouldSatisfy` (< (1000000 :: Int))
      readIORef opened >>= mapM hIsClosed >>= (`shouldBe` [True])
