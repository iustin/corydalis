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

{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module PicsSpec (spec) where

import qualified Data.ByteString.Lazy as BSL
import           Data.Default
import           Data.Either      (isLeft, isRight)
import qualified Data.Set         as Set
import qualified Data.Text        as T
import qualified Control.Exception
import           Control.Exception (AsyncException (ThreadKilled))
import           Control.Concurrent.STM.TSem (signalTSem, waitTSem)
import           System.Directory (createDirectoryIfMissing, doesDirectoryExist,
                                   doesFileExist, listDirectory, renameFile)
import           System.Exit      (ExitCode (..))
import           System.FilePath  (splitFileName, takeDirectory, takeFileName)
import           Data.Time.Clock.POSIX (getPOSIXTime)
import           System.Posix.Files (createNamedPipe, createSymbolicLink)
import           Control.Monad.Logger (LogLevel (..))
import           System.Log.FastLogger (fromLogStr)
import           System.Posix.IO   (OpenMode (..), closeFd, defaultFileFlags,
                                   openFd)
import qualified System.IO
import           System.Process.Typed (proc, readProcess, setCloseFds)
import           Test.QuickCheck  (choose, elements, forAll, property,
                                   (===))

import           Cache            (cacheTempDir)
import           Exif
import           Pics
import           Repository
import           Repository.Scan
import           Repository.State
import           Utils.Storage      (resolveStorageDirs)
import           Utils.Timestamp    (Timestamp (..), timestampFromPOSIX)
import           Utils.Tools        (decodeToolOutput, exifToolProcess,
                                     readToolProcess)
import           TestImport

-- | A modification time far in the future (in 2096), newer than any test
-- file, for cache files to always be outdated. After that year, the
-- tests using it will fail and it will need to be updated.
farFutureTime :: Timestamp
farFutureTime = timestampFromPOSIX 4000000000

-- | A small, valid SVG image.
--
-- It is harmless, and would be converted successfully if decoded as an
-- SVG; real attacks would instead reference other files.
svgDocument :: ByteString
svgDocument =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\">\n\
  \<rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" fill=\"red\"/>\n\
  \</svg>\n"

-- | A small, harmless PostScript program.
--
-- As for the SVG, it would be converted successfully if decoded as such.
postScriptDocument :: ByteString
postScriptDocument =
  "%!PS-Adobe-3.0\n\
  \/Times-Roman findfont 20 scalefont setfont\n\
  \10 10 moveto (harmless) show\n\
  \showpage\n"

-- | Writes a JPEG image large enough to be accepted as an embedded one.
writePreviewJpeg :: FilePath -> IO ()
writePreviewJpeg path =
  convertTestImage ["-size", "128x128", "gradient:red-blue", "jpeg:" ++ path]

-- | Writes a JPEG image as 'writePreviewJpeg' does, under a name that
-- convert might not use as given (e.g. one with format specifiers, in
-- the file's name or a folder's), creating its directory if needed:
-- convert writes it to its standard output, not to a named file.
writePreviewJpegAs :: FilePath -> IO ()
writePreviewJpegAs path = do
  (code, out, err) <- readProcess (proc "convert" ["-size", "128x128", "gradient:red-blue",
                                                   "jpeg:-"])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to create test image: " ++ show err)
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path (toStrict out)

-- | Returns a property of an image, as formatted by convert (without the
-- application's policy).
imageProperty :: FilePath -> String -> IO String
imageProperty path format = do
  (code, out, err) <- readProcess (proc "convert" [path, "-format", format, "info:"])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to read " ++ format ++ " of " ++ path ++ ": " ++ show err)
  return . unpack $ (decodeUtf8 (toStrict out) :: Text)

-- | The bytes every PNG image starts with (its signature): an image of
-- another format than the previews'.
pngMagic :: LByteString
pngMagic = BSL.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

-- | Whether a single-image file is red, judging by its centre.
isRedImage :: FilePath -> IO Bool
isRedImage path =
  (== "1") <$> imageProperty path
    "%[fx:p{w/2,h/2}.r>0.8&&p{w/2,h/2}.g<0.2&&p{w/2,h/2}.b<0.2]"

-- | Writes a file with the given embedded preview image.
--
-- This uses MIE (Meta Information Encapsulation), a metadata container
-- format designed by the exiftool author. It is not a camera format,
-- and Corydalis never sees such files in a library, but exiftool can
-- create one from scratch, including the preview image; in the real
-- formats (JPEG, NEF, DNG, etc.), exiftool can only update an existing
-- preview, so the tests would need real camera files instead. The file
-- extension doesn't matter, since the tests extract the preview
-- directly, not via a scan.
--
-- Exiftool checks that MIE previews are JPEGs, so this can't create a
-- file with a non-JPEG preview; that case is only tested via
-- 'checkEmbeddedImage'.
writeFileWithPreview :: FilePath -> FilePath -> IO ()
writeFileWithPreview preview path = do
  (code, _, err) <- readProcess (exifToolProcess ["-q", "-o", path,
                                                   "-PreviewImage<=" ++ preview, preview])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to create test file with preview: " ++ show err)

-- | Sets the orientation of an image (an EXIF orientation value, from 1
-- to 8).
setOrientation :: Int -> FilePath -> IO ()
setOrientation value path = do
  (code, _, err) <- readProcess (exifToolProcess ["-q", "-overwrite_original",
                                                   "-Orientation#=" ++ show value, path])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to set the orientation: " ++ show err)

-- | The orientation of an image, as exiftool reads it (a number, or
-- nothing if it has none).
readOrientation :: FilePath -> IO (Maybe Int)
readOrientation path = do
  (code, out, err) <- readProcess (exifToolProcess ["-s3", "-n", "-Orientation", path])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to read the orientation: " ++ show err)
  return . readMay . filter (/= '\n') . unpack . decodeUtf8 $ toStrict out

-- | Creates a (non-empty) directory where an output file is expected,
-- so that the file can't be written (moved) there.
blockOutput :: FilePath -> IO ()
blockOutput path = do
  createDirectoryIfMissing True path
  writeFile (path </> "file") ("" :: ByteString)

-- | A file name longer than allowed (255 bytes, on most file systems).
tooLongName :: FilePath
tooLongName = replicate 300 'x'

-- | Makes the cache directory of a file a regular file, so that its
-- cache files can't be checked or written.
blockCacheDir :: Config -> FilePath -> IO ()
blockCacheDir config path = do
  let dir = takeDirectory (embeddedImagePath config path)
  createDirectoryIfMissing True (takeDirectory dir)
  writeFile dir ("" :: ByteString)

-- | Writes a short movie, using ffmpeg.
writeMovie :: FilePath -> IO ()
writeMovie path = do
  (code, _, err) <- readProcess (proc "ffmpeg" ["-nostdin", "-loglevel", "error",
                                                "-f", "lavfi",
                                                "-i", "testsrc=duration=1:size=64x64:rate=1",
                                                "-c:v", "mpeg4", path])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to create test movie: " ++ show err)

-- | Builds the thumbnail of a file, returning the result.
buildThumbnail :: Config -> FilePath -> Either Text String
               -> IO (Either ImageError (Bool, MimeType, FilePath))
buildThumbnail config path decoder =
  try $ testToolLimits >>= \tools -> loadCachedOrBuild tools config path path decoder def "image/jpeg" (Timestamp 0)
          (ImageSize (cfgThumbnailSize config))

-- | Checks that building the thumbnail failed without creating it.
shouldFailToBuild :: Config -> FilePath
                  -> Either ImageError (Bool, MimeType, FilePath) -> IO ()
shouldFailToBuild config path result = do
  result `shouldSatisfy` isLeft
  doesFileExist (scaledImagePath config path (cfgThumbnailSize config))
    `shouldReturn` False

-- | A preview size that is not a thumbnail (so the preview is a JPEG).
previewSize :: ImageSize
previewSize = ImageSize 1920

-- | Builds a (non-thumbnail) preview of a JPEG file, returning the result.
buildPreview :: Config -> FilePath
             -> IO (Either ImageError (Bool, MimeType, FilePath))
buildPreview config path = buildPreviewOf config path "jpeg"

-- | Builds a (non-thumbnail) preview of a file, with the given decoder,
-- returning the result.
buildPreviewOf :: Config -> FilePath -> String
               -> IO (Either ImageError (Bool, MimeType, FilePath))
buildPreviewOf config path decoder = buildPreviewOriented config path decoder def

-- | Builds a (non-thumbnail) preview of a file, with the given decoder,
-- for a picture with the given (scanned) orientation, returning the
-- result.
buildPreviewOriented :: Config -> FilePath -> String -> Orientation
                     -> IO (Either ImageError (Bool, MimeType, FilePath))
buildPreviewOriented config path decoder orientation =
  try $ testToolLimits >>= \tools ->
    loadCachedOrBuild tools config path path (Right decoder) orientation "image/jpeg"
                      (Timestamp 0) previewSize

-- | Checks that a preview was built, as the only file in its directory
-- (so with no other output or temporary files next to it), and returns
-- its contents. The picture must be the only one with cache files in
-- that directory.
shouldBeOnlyPreview :: Either ImageError (Bool, MimeType, FilePath) -> FilePath
                    -> IO LByteString
shouldBeOnlyPreview result expected = do
  case result of
    Right (built, _, path) -> (built, path) `shouldBe` (True, expected)
    Left e -> expectationFailure ("Building the preview failed: " ++ show e)
  listDirectory (takeDirectory expected) `shouldReturn` [takeFileName expected]
  fromStrict <$> readFile expected

-- | The path of the preview built by 'buildPreview'.
previewPath :: Config -> FilePath -> IO FilePath
previewPath config path =
  case findBestSize previewSize (cfgAllImageSizes config) of
    Nothing  -> expectationFailure "expected a cached size for 1920" >> return ""
    Just res -> return $ scaledImagePath config path res

-- | Checks that the (non-thumbnail) preview of a picture was built, as a
-- JPEG and alone in its directory (see 'shouldBeOnlyPreview'), and
-- returns its path.
shouldBeOnlyPreviewOf :: Config -> FilePath
                      -> Either ImageError (Bool, MimeType, FilePath)
                      -> IO FilePath
shouldBeOnlyPreviewOf config path result = do
  expected <- previewPath config path
  preview <- shouldBeOnlyPreview result expected
  jpegMagic `BSL.isPrefixOf` preview `shouldBe` True
  return expected

-- | The coders that the shipped ImageMagick policy grants a right
-- (@read@ or @write@).
--
-- This is a simple text scan of the coder rules, one per line, with
-- their coders in braces, which is all the shipped policy uses.
policyCoders :: Text -> IO [Text]
policyCoders right = do
  policy <- readFileUtf8 "config/magick/policy.xml"
  return [ coder
         | line <- lines policy
         , "domain=\"coder\"" `isInfixOf` line
         , let granted = takeWhile (/= '"') . drop 1 . dropWhile (/= '"') .
                         snd $ T.breakOn "rights=" line
         , right `elem` words (omap (\c -> if c == '|' then ' ' else c) granted)
         , let coders = takeWhile (/= '}') . drop 1 . dropWhile (/= '{') $ line
         , coder <- splitElem ',' coders
         ]

-- | 'extractEmbedded', with the default tool limits.
extractEmbeddedT :: Config -> FilePath -> Timestamp -> String
                 -> IO (Either Text (MimeType, FilePath))
extractEmbeddedT config path mtime tag = do
  tools <- testToolLimits
  extractEmbedded tools config path def mtime [tag]

-- | 'extractFirstFrame', with the default tool limits.
extractFirstFrameT :: Config -> FilePath -> Timestamp
                   -> IO (Either Text (MimeType, FilePath))
extractFirstFrameT config path mtime = do
  tools <- testToolLimits
  extractFirstFrame tools config path mtime

-- | Runs something which runs a tool (given the limits to run it
-- within), checking that it waits for a tool slot before creating any
-- file: neither the given cache file's directory, nor a temporary file.
-- Returns its result, once given the slot.
waitsForSlotFirst :: Config -> FilePath -> (ToolLimits -> IO a)
                  -> IO (Either SomeException a)
waitsForSlotFirst config target run = do
  tools <- atomically $ newToolLimits 1 defaultRenderToolTimeout
  -- Taking the only slot, as a running tool would.
  atomically . waitTSem $ tlSlots tools
  -- Stopped if the test fails before it finishes (e.g. while it waits
  -- for the slot, which would then never be freed).
  withAsync (run tools) $ \running -> do
    -- It does nothing else in STM, so it is then waiting for the slot.
    waitUntilBlockedInSTM (asyncThreadId running)
    doesDirectoryExist (takeDirectory target) `shouldReturn` False
    tmpFiles <- doesDirectoryExist (cacheTempDir config) >>= \case
      True -> listDirectory (cacheTempDir config)
      False -> return []
    tmpFiles `shouldBe` []
    atomically . signalTSem $ tlSlots tools
    -- With a last resort time limit, in case it never finishes.
    timeout lastResort (waitCatch running) >>=
      maybe (expectationFailure "The run never finished" >> error "unreachable") return

spec :: Spec
spec = parallel $ do
  describe "image decoders" $ withConfig $ do
    forM_ [ ("a.jpg", "jpeg"), ("a.JPG", "jpeg"), ("dir/a.Jpeg", "jpeg")
          , ("a.heic", "heic"), ("a.tif", "tiff"), ("a.png", "png")] $ \(path, decoder) ->
      it ("finds the decoder for " ++ show path) $ \config ->
        imageDecoder config path `shouldBe` Right decoder
    forM_ ["a.svg", "a.ps", "a.nef", "a", "a.jpg.svg"] $ \path ->
      it ("has no decoder for " ++ show path) $ \config ->
        imageDecoder config path `shouldSatisfy` isLeft
    it "uses the configured decoders" $ \config -> do
      let config' = config { cfgImageDecoders = mapFromList [("dng", "dng")] }
      imageDecoder config' "a.DNG" `shouldBe` Right "dng"
      imageDecoder config' "a.jpg" `shouldSatisfy` isLeft
    it "names the extension when no decoder is found" $ \config ->
      imageDecoder config "a.xyz" `shouldBeLeftWithMessage` "'xyz'"

  describe "building previews" $ withConfig $ do
    it "doesn't give convert the application's open files" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
          succeeded = either (const False) (\(c, _, _) -> c == ExitSuccess)
      writePreviewJpeg path
      bracket (openFd path ReadOnly defaultFileFlags) closeFd $ \fd -> do
        pconfig <- convertProcess config ["jpeg:/dev/fd/" ++ show fd, "jpeg:" ++ path ++ ".out"]
        -- The file can be read by convert if it gets it.
        readToolProcess (setCloseFds False pconfig) >>= (`shouldSatisfy` succeeded)
        readToolProcess pconfig >>= (`shouldSatisfy` not . succeeded)
    it "builds the thumbnail of a JPEG" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.JPG"
      writeRealJpeg path
      result <- buildThumbnail config path (imageDecoder config path)
      case result of
        Left e -> expectationFailure ("Failed to build thumbnail: " ++ show e)
        Right (built, mime, thumb) -> do
          built `shouldBe` True
          mime `shouldBe` "image/jpeg"
          doesFileExist thumb `shouldReturn` True
    forM_ [("SVG", svgDocument), ("PostScript", postScriptDocument)] $ \(kind, contents) ->
      it ("does not decode a " ++ kind ++ " document named as a JPEG") $ \config -> do
        requireConvert
        let path = cfgCacheDir config </> "photo.jpg"
        writeFile path contents
        buildThumbnail config path (imageDecoder config path) >>=
          shouldFailToBuild config path
    it "does not run convert without a decoder" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
      writeRealJpeg path
      result <- buildThumbnail config path (Left "no decoder")
      shouldFailToBuild config path result
      case result of
        Left (ImageError msg) -> msg `shouldBe` "no decoder"
        _                     -> expectationFailure ("Unexpected result: " ++ show result)
    it "writes the orientation only into the scaled previews of TIFF pictures" $ \_ -> do
      forM_ ["tiff", "TIFF", "tif", "tiff64", "ptif"] $ \decoder -> do
        previewNeedsOrientation PreviewScaled decoder `shouldBe` True
        previewNeedsOrientation PreviewThumbnail decoder `shouldBe` False
      forM_ ["jpeg", "jpg", "png", "webp", "heic", "avif", "jxl"] $ \decoder ->
        forM_ [PreviewScaled, PreviewThumbnail] $ \kind ->
          previewNeedsOrientation kind decoder `shouldBe` False
    it "reads the first image from the standard input, and writes to the standard output" $ \_ ->
      forM_ [PreviewScaled, PreviewThumbnail] $ \kind -> do
        let args = previewArgs kind "tiff" 800
        headMay args `shouldBe` Just "tiff:/dev/fd/0[0]"
        lastMay args `shouldBe` Just "jpeg:/dev/fd/1"
        -- Never enlarged.
        args `shouldSatisfy` elem "800x800>"
    it "removes the picture's path from thumbnails, and fixes their quality" $ \_ -> do
      let pairs xs = zip xs (drop 1 xs)
          thumbnail = previewArgs PreviewThumbnail "jpeg" 64
          scaled = previewArgs PreviewScaled "jpeg" 800
      -- After -thumbnail, which records it.
      dropWhile (/= "-thumbnail") thumbnail `shouldSatisfy` (("+set", "Thumb::URI") `elem`) . pairs
      thumbnail `shouldSatisfy` (("-quality", "92") `elem`) . pairs
      scaled `shouldSatisfy` notElem "-thumbnail"
      scaled `shouldSatisfy` notElem "-quality"
    it "accepts JPEG previews" $ \_ ->
      checkPreviewImage jpegMagic `shouldBe` Right ()
    it "refuses empty previews" $ \_ ->
      checkPreviewImage "" `shouldSatisfy` isLeft
    it "refuses previews of another format" $ \_ ->
      checkPreviewImage pngMagic `shouldBeLeftWithMessage` "JPEG"
    it "refuses previews with only part of the signature" $ \_ ->
      checkPreviewImage (BSL.take 2 jpegMagic) `shouldSatisfy` isLeft
    it "checks the preview file written by convert" $ \config -> do
      let path = cfgCacheDir config </> "preview"
          check contents = do
            writeFile path (toStrict contents)
            checkPreviewFile path
      check (jpegMagic <> "rest") `shouldReturn` Right ()
      check "" >>= (`shouldSatisfy` isLeft)
      check (BSL.take 2 jpegMagic) >>= (`shouldSatisfy` isLeft)
      check (pngMagic <> "rest") >>= (`shouldSatisfy` isLeft)
    describe "with a stand-in for convert" $ do
      -- A shell script, which gets the picture as its standard input,
      -- and writes the preview to its standard output.
      -- The orientation to write, if any, is given too.
      let buildTagged config tag script = do
            tools <- testToolLimits
            let target = cfgCacheDir config </> "dir" </> "preview"
                picture = cfgCacheDir config </> "picture"
            writeFile picture ("the picture" :: ByteString)
            result <- try . buildPreviewFile tools config target picture tag $
                        proc "sh" ["-c", script]
            return (target, result :: Either ImageError ())
          build config = buildTagged config Nothing
          failsWithTagged config tag script check = do
            (target, result) <- buildTagged config tag script
            case result of
              Left (ImageError msg) -> msg `shouldSatisfy` check
              _ -> expectationFailure ("Unexpected result: " ++ show result)
            -- No file is left behind either: neither the cache file nor
            -- the temporary one.
            listDirectory (takeDirectory target) `shouldReturn` []
            listDirectory (cacheTempDir config) `shouldReturn` []
          failsWith config = failsWithTagged config Nothing
      it "caches the preview, if it is of the expected format" $ \config -> do
        (target, result) <- build config "printf '\\377\\330\\377rest'"
        result `shouldSatisfy` isRight
        readFile target `shouldReturn` "\255\216\255rest"
        listDirectory (takeDirectory target) `shouldReturn` [takeFileName target]
      it "gives the picture as the standard input" $ \config -> do
        (target, result) <- build config "printf '\\377\\330\\377'; cat"
        result `shouldSatisfy` isRight
        readFile target `shouldReturn` "\255\216\255the picture"
      it "refuses to cache an empty preview, with the tool's messages" $ \config ->
        failsWith config "echo 'wrote it elsewhere' >&2"
          (\msg -> "wrote it elsewhere" `isInfixOf` msg && not ("\n" `isSuffixOf` msg))
      it "refuses to cache a preview whose orientation can't be written" $ \config -> do
        requireExifTool
        -- A JPEG by its signature only, which exiftool can't rewrite.
        failsWithTagged config (Just OrientationRightTop) "printf '\\377\\330\\377rest'"
          ("orientation" `isInfixOf`)
      it "refuses to cache a preview of another format" $ \config ->
        failsWith config "printf GIF89a" ("JPEG" `isInfixOf`)
      it "names the exit code of a failed tool" $ \config ->
        failsWith config "exit 3" (tshow (ExitFailure 3) `isInfixOf`)
      it "refuses a preview that looks right, from a failed tool" $ \config ->
        failsWith config "printf '\\377\\330\\377partial'; exit 1"
          (tshow (ExitFailure 1) `isInfixOf`)
      it "refuses a picture that isn't a regular file, without waiting" $ \config -> do
        tools <- testToolLimits
        let target = cfgCacheDir config </> "dir" </> "preview"
            picture = cfgCacheDir config </> "pipe"
        -- Opening a pipe for reading would wait for a writer.
        createNamedPipe picture 0o600
        -- The time limit is only a last resort, so that a regression
        -- fails the test instead of blocking the whole test suite.
        result <- timeout lastResort . try . buildPreviewFile tools config target picture Nothing $
                    proc "sh" ["-c", "cat"]
        case result of
          Just (Left (ImageError msg)) -> msg `shouldSatisfy` (pack picture `isInfixOf`)
          Nothing -> expectationFailure "Building the preview blocked"
          _ -> expectationFailure ("Unexpected result: " ++ show result)
        listDirectory (takeDirectory target) `shouldReturn` []
      it "lets a cancellation through, stopping the tool" $ \config -> do
        tools <- testToolLimits
        let target = cfgCacheDir config </> "dir" </> "preview"
            picture = cfgCacheDir config </> "picture"
            started = cfgCacheDir config </> "started"
        writeFile picture ("the picture" :: ByteString)
        -- The tool says it started through a pipe, then waits; opened
        -- for both reading and writing, the pipe doesn't wait for the
        -- tool.
        createNamedPipe started 0o600
        withBinaryFile started ReadWriteMode $ \h -> do
          -- Also stopped if the test fails before cancelling it.
          withAsync (buildPreviewFile tools config target picture Nothing $
                       proc "sh" ["-c", "echo started > \"$0\"; exec sleep 1000", started]) $
            \running -> do
              -- With a last resort time limit, in case the tool never runs.
              timeout lastResort (System.IO.hGetLine h) `shouldReturn` Just "started"
              cancel running
              waitCatch running >>= \case
                Left e -> (fromException e :: Maybe ImageError) `shouldSatisfy` isNothing
                Right () -> expectationFailure "The build wasn't cancelled"
        -- No file is left behind: neither the cache file nor the
        -- temporary one.
        listDirectory (takeDirectory target) `shouldReturn` []
        listDirectory (cacheTempDir config) `shouldReturn` []
      it "waits for a slot before creating any file" $ \config -> do
        let target = cfgCacheDir config </> "dir" </> "preview"
            picture = cfgCacheDir config </> "picture"
        writeFile picture ("the picture" :: ByteString)
        result <- waitsForSlotFirst config target $ \tools ->
          buildPreviewFile tools config target picture Nothing $
            proc "sh" ["-c", "printf '\\377\\330\\377rest'"]
        result `shouldSatisfy` isRight
        readFile target `shouldReturn` "\255\216\255rest"
      it "names a picture that can't be read" $ \config -> do
        tools <- testToolLimits
        let target = cfgCacheDir config </> "dir" </> "preview"
            picture = cfgCacheDir config </> "missing"
        result <- try . buildPreviewFile tools config target picture Nothing $
                    proc "sh" ["-c", "cat"]
        case result of
          Left (ImageError msg) -> msg `shouldSatisfy` (pack picture `isInfixOf`)
          _ -> expectationFailure ("Unexpected result: " ++ show result)
    describe "tryImageError" $ do
      it "returns the message of an image error" $ \_ ->
        tryImageError (throwIO (ImageError "the message")) `shouldReturn` Left "the message"
      it "returns other exceptions, shown" $ \_ ->
        tryImageError (throwIO (userError "disk on fire")) >>= (`shouldBeLeftWithMessage` "disk on fire")
      it "returns success" $ \_ ->
        tryImageError (return ()) `shouldReturn` Right ()
      it "doesn't catch asynchronous exceptions" $ \_ ->
        -- Thrown as is: UnliftIO's throwIO would make it synchronous.
        tryImageError (Control.Exception.throwIO ThreadKilled) `shouldThrow` (== ThreadKilled)
    forM_ ["jpeg", "png", "tiff", "webp", "heic"] $ \decoder ->
      it ("builds the preview of a " ++ decoder ++ " image") $ \config -> do
        requireConvert
        when (decoder == "heic") requireHeic
        let path = cfgCacheDir config </> "picture"
        convertTestImage ["-size", "64x64", "gradient:red-blue", decoder ++ ":" ++ path]
        buildPreviewOf config path decoder >>= void . shouldBeOnlyPreviewOf config path
    -- Some formats with several images that convert can write. libheif
    -- makes the first image it writes the primary one, so this only
    -- checks that the first image of a HEIC file is used; that
    -- ImageMagick returns the primary image first, even when it isn't
    -- the first one, is not tested.
    forM_ [ ("tiff", "the pages of a TIFF")
          , ("webp", "the frames of a WebP")
          , ("heic", "the images of a HEIC file")
          ] $ \(decoder, what) ->
      it ("builds the preview from the first of " ++ what) $ \config -> do
        requireConvert
        when (decoder == "heic") requireHeic
        let path = cfgCacheDir config </> "picture"
            frame colour = ["-size", "64x64", "xc:" ++ colour]
        convertTestImage (frame "red" ++ frame "blue" ++ [decoder ++ ":" ++ path])
        preview <- buildPreviewOf config path decoder >>= shouldBeOnlyPreviewOf config path
        isRedImage preview `shouldReturn` True
        -- Once built, the preview is reused, not built again.
        buildPreviewOf config path decoder >>= \case
          Right (built, _, cached) -> (built, cached) `shouldBe` (False, preview)
          Left e -> expectationFailure ("Reusing the preview failed: " ++ show e)
        listDirectory (takeDirectory preview) `shouldReturn` [takeFileName preview]
    it "builds the preview of an animated WebP with many frames" $ \config -> do
      requireConvert
      -- ImageMagick decodes all the frames of an animated WebP, even
      -- with [0], so this fails if the policy limits how many images
      -- it reads from a file (list-length) to fewer than there are.
      -- The frames all differ, so that none is merged into another.
      let path = cfgCacheDir config </> "animation"
          frame :: Int -> [String]
          frame i = ["-size", "32x32", "xc:rgb(" ++ show (i * 8) ++ ",0,255)"]
      convertTestImage (["-size", "32x32", "xc:red"] ++ concatMap frame [1 .. 29] ++
                        ["webp:" ++ path])
      -- Each frame prints the number of frames.
      frames <- readMay . takeWhile (/= '\n') <$> imageProperty path "%n\n"
      frames `shouldBe` Just (30 :: Int)
      preview <- buildPreviewOf config path "webp" >>= shouldBeOnlyPreviewOf config path
      isRedImage preview `shouldReturn` True
    it "keeps the picture's shape in its thumbnail, a JPEG" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "wide.png"
          thumb = scaledImagePath config path size
          size = cfgThumbnailSize config
      -- Larger than any thumbnail, so always scaled down.
      convertTestImage ["-size", show (size * 4) ++ "x" ++ show (size * 2), "xc:red", "png:" ++ path]
      result <- buildThumbnail config path (Right "png")
      contents <- shouldBeOnlyPreview result thumb
      contents `shouldSatisfy` (jpegMagic `BSL.isPrefixOf`)
      imageProperty thumb "%wx%h" `shouldReturn` (show size ++ "x" ++ show (size `div` 2))
      isRedImage thumb `shouldReturn` True
    it "writes thumbnails at quality 92" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
      -- A picture of another quality, which convert would otherwise keep
      -- (for other pictures, its default is 92 already).
      convertTestImage ["-size", "512x512", "plasma:", "-quality", "75", "jpeg:" ++ path]
      buildThumbnail config path (Right "jpeg") >>= void . (`shouldBeOnlyPreview` thumb)
      imageProperty thumb "%Q" `shouldReturn` "92"
    it "doesn't enlarge a picture smaller than the thumbnails" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "small.png"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
      convertTestImage ["-size", "64x32", "xc:red", "png:" ++ path]
      result <- buildThumbnail config path (Right "png")
      contents <- shouldBeOnlyPreview result thumb
      contents `shouldSatisfy` (jpegMagic `BSL.isPrefixOf`)
      imageProperty thumb "%wx%h" `shouldReturn` "64x32"
    it "builds the next larger size for a request between two sizes" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
          sizes = Set.toList (cfgAllImageSizes config)
      -- The two largest sizes, the larger one maybe built only on demand.
      (lower, upper) <- maybe (expectationFailure "Expected two sizes" >> return (0, 0))
                          return (lastMay (zip sizes (drop 1 sizes)))
      writePreviewJpeg path
      result <- try $ testToolLimits >>= \tools ->
        loadCachedOrBuild tools config path path (Right "jpeg") def "image/jpeg"
                          (Timestamp 0) (ImageSize (lower + 1))
      void $ shouldBeOnlyPreview result (scaledImagePath config path upper)
    forM_ ([((4000, 100), (1920, 48)), ((64, 32), (64, 32))] :: [((Int, Int), (Int, Int))]) $
      \((w, h), expected) ->
      it ("scales a " ++ show w ++ "x" ++ show h ++ " picture down, but never up") $ \config -> do
        requireConvert
        let path = cfgCacheDir config </> "picture.png"
            showSize (a, b) = show a ++ "x" ++ show b
        convertTestImage ["-size", showSize (w, h), "xc:red", "png:" ++ path]
        preview <- buildPreviewOf config path "png" >>= shouldBeOnlyPreviewOf config path
        imageProperty preview "%wx%h" `shouldReturn` showSize expected
    it "builds a single thumbnail for a file with several images" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "multi.tif"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
      convertTestImage ["-size", "64x64", "xc:red", "xc:blue", "tiff:" ++ path]
      result <- buildThumbnail config path (Right "tiff")
      -- Without the [0], convert would try to write each image to a
      -- numbered file (/dev/fd/1-0, …), and fail.
      void $ shouldBeOnlyPreview result thumb
      isRedImage thumb `shouldReturn` True
    it "turns thumbnails as their picture's orientation says" $ \config -> do
      requireConvert
      requireExifTool
      let path = cfgCacheDir config </> "photo.jpg"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
          size = cfgThumbnailSize config
      -- A wide picture, taken upright: its thumbnail is tall, and has no
      -- orientation left for browsers to turn it again by. (Larger than
      -- any thumbnail, so always scaled down.)
      convertTestImage ["-size", show (size * 4) ++ "x" ++ show (size * 2), "xc:red", "jpeg:" ++ path]
      setOrientation 6 path
      result <- buildThumbnail config path (Right "jpeg")
      void $ shouldBeOnlyPreview result thumb
      imageProperty thumb "%wx%h" `shouldReturn` (show (size `div` 2) ++ "x" ++ show size)
      readOrientation thumb `shouldReturn` Nothing
    it "keeps the orientation of the picture in its scaled preview" $ \config -> do
      requireConvert
      requireExifTool
      -- Browsers turn the preview as this says.
      let path = cfgCacheDir config </> "photo.jpg"
      writePreviewJpeg path
      setOrientation 6 path
      preview <- buildPreview config path >>= shouldBeOnlyPreviewOf config path
      readOrientation preview `shouldReturn` Just 6
    it "writes the orientation of a TIFF picture into its scaled preview" $ \config -> do
      requireConvert
      requireExifTool
      -- ImageMagick doesn't copy the TIFF tag into the JPEG: the preview
      -- would have none.
      let path = cfgCacheDir config </> "photo.tif"
      convertTestImage ["-size", "128x64", "xc:red", "tiff:" ++ path]
      setOrientation 6 path
      preview <- buildPreviewOriented config path "tiff" OrientationRightTop
                   >>= shouldBeOnlyPreviewOf config path
      readOrientation preview `shouldReturn` Just 6
    it "writes no orientation into the scaled previews of other pictures" $ \config -> do
      requireConvert
      requireExifTool
      -- The picture has none, as if the scan's was wrong: the preview
      -- is left as convert wrote it.
      let path = cfgCacheDir config </> "photo.jpg"
      writePreviewJpeg path
      preview <- buildPreviewOriented config path "jpeg" OrientationRightTop
                   >>= shouldBeOnlyPreviewOf config path
      readOrientation preview `shouldReturn` Nothing
    it "doesn't record the path of the picture in its thumbnail" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
      writePreviewJpeg path
      result <- buildThumbnail config path (Right "jpeg")
      contents <- toStrict <$> shouldBeOnlyPreview result thumb
      -- -thumbnail records the name of its input in the Thumb::URI
      -- property, which a format with text chunks (PNG) would hold.
      contents `shouldSatisfy` not . ("Thumb::URI" `isInfixOf`)
      contents `shouldSatisfy` not . (encodeUtf8 (pack (cfgCacheDir config)) `isInfixOf`)
    it "writes no metadata in thumbnails" $ \config -> do
      requireConvert
      requireExifTool
      let path = cfgCacheDir config </> "photo.jpg"
          thumb = scaledImagePath config path (cfgThumbnailSize config)
      writePreviewJpeg path
      -- Exif data and a comment, which a scaled preview would keep.
      (code, _, err) <- readProcess (exifToolProcess ["-q", "-overwrite_original",
                                                       "-Artist=Someone", "-Make=Maker",
                                                       "-Comment=A comment", path])
      unless (code == ExitSuccess) $
        expectationFailure ("Failed to set the exif data: " ++ show err)
      result <- buildThumbnail config path (Right "jpeg")
      void $ shouldBeOnlyPreview result thumb
      let metadata file = do
            (tagCode, tags, tagErr) <- readProcess (exifToolProcess
              ["-s3", "-EXIF:all", "-XMP:all", "-IPTC:all", "-Comment", file])
            unless (tagCode == ExitSuccess) $
              expectationFailure ("Failed to read the metadata of " ++ file ++ ": " ++
                                  show tagErr)
            return (decodeUtf8 (toStrict tags) :: Text)
      -- The same reading finds the picture's.
      found <- metadata path
      forM_ ["Someone", "Maker", "A comment"] $ \tag ->
        found `shouldSatisfy` isInfixOf tag
      metadata thumb `shouldReturn` ""
    it "reads the given file, and names the preview after the picture" $ \config -> do
      requireConvert
      -- As for a raw file, whose preview is built from its extracted
      -- embedded image.
      let picture = cfgCacheDir config </> "raw" </> "photo.nef"
          extracted = cfgCacheDir config </> "extracted" </> "embedded.jpg"
      createDirectoryIfMissing True (takeDirectory extracted)
      writePreviewJpeg extracted
      tools <- testToolLimits
      result <- try $ loadCachedOrBuild tools config picture extracted (Right "jpeg")
                        def "image/jpeg" (Timestamp 0) previewSize
      void $ shouldBeOnlyPreviewOf config picture result
    it "fails if the picture can't be read, naming it" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "missing.jpg"
      result <- buildThumbnail config path (Right "jpeg")
      shouldFailToBuild config path result
      case result of
        Left (ImageError msg) -> msg `shouldSatisfy` (pack path `isInfixOf`)
        _ -> expectationFailure ("Unexpected result: " ++ show result)
    it "reports convert failing to decode the picture" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
      writeFile path ("not a JPEG image" :: ByteString)
      result <- buildThumbnail config path (Right "jpeg")
      shouldFailToBuild config path result
      case result of
        Left (ImageError msg) -> msg `shouldSatisfy` ("convert" `isInfixOf`)
        _ -> expectationFailure ("Unexpected result: " ++ show result)
    it "fails with an image error if the preview can't be written" $ \config -> do
      requireConvert
      -- A valid name, but not with the suffix of the cache file. Any
      -- other exception would escape 'buildPreview', failing the test.
      let path = cfgCacheDir config </> take 248 tooLongName ++ ".jpg"
      writePreviewJpegAs path
      buildPreview config path >>= \case
        -- The error names where the preview was to be written.
        Left (ImageError msg) -> msg `shouldSatisfy` (pack (cfgCacheDir config) `isInfixOf`)
        result -> expectationFailure ("Unexpected result: " ++ show result)
    -- convert expands format specifiers in file names (with an image
    -- selected, in input names too), whether of the file or of a
    -- folder; as it gets no path, none applies. The others are guards:
    -- convert also gives brackets and other percent signs a meaning.
    forM_ ["100%d.jpg", "d%d/photo.jpg", "photo[1].jpg", "50%.jpg"] $ \name ->
      it ("builds the preview of a file named " ++ name) $ \config -> do
        requireConvert
        let path = cfgCacheDir config </> name
        writePreviewJpegAs path
        buildPreview config path >>= void . shouldBeOnlyPreviewOf config path

  describe "ImageMagick policy" $ withConfig $ do
    it "is used by the test configuration" $ \config ->
      cfgMagickPolicyDir config `shouldBe` Just "config/magick"
    it "is loaded by ImageMagick" $ \config -> do
      requireConvert
      checkMagickPolicy config `shouldReturn` Right ()
    it "sets the resource limits" $ \config -> do
      requireConvert
      pconfig <- convertProcess config ["-list", "resource"]
      result <- readToolProcess pconfig
      case result of
        Right (ExitSuccess, out, _) -> do
          let limits = decodeToolOutput out
          forM_ ["Area: 256MP", "Memory: 1GiB", "Map: 2GiB", "Disk: 2GiB"] $ \limit ->
            limits `shouldSatisfy` (limit `isInfixOf`)
          -- ImageMagick versions show these as 32KP or 32000P.
          forM_ ["Width", "Height"] $ \name ->
            limits `shouldSatisfy` \l -> any (`isInfixOf` l)
              [name <> ": 32KP", name <> ": 32000P"]
        _ -> expectationFailure ("Unexpected result: " ++ show result)
    it "does not need checking if not configured" $ \config ->
      checkMagickPolicy config { cfgMagickPolicyDir = Nothing } `shouldReturn` Right ()
    it "fails the check if the policy file is missing" $ \config -> do
      let config' = config { cfgMagickPolicyDir = Just (cfgCacheDir config) }
      checkMagickPolicy config' >>= (`shouldBeLeftWithMessage` "not found")
    it "allows reading with all the default decoders" $ \_ -> do
      readable <- map toUpper <$> policyCoders "read"
      forM_ (setFromList (toList defaultImageDecoders) :: Set Text) $ \decoder ->
        readable `shouldContain` [toUpper decoder]
    it "refuses other decoders, even if passed explicitly" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "document.ps"
      writeFile path postScriptDocument
      buildThumbnail config path (Right "ps") >>= shouldFailToBuild config path
    it "allows writing only JPEG, the format of the previews" $ \_ ->
      policyCoders "write" `shouldReturn` ["JPEG"]
    it "allows writing JPEG previews" $ \config -> do
      requireConvert
      let path = cfgCacheDir config </> "photo.jpg"
      writePreviewJpeg path
      result <- buildPreview config path
      expected <- previewPath config path
      case result of
        Right r -> r `shouldBe` (True, "image/jpeg", expected)
        Left e  -> expectationFailure ("Building the preview failed: " ++ show e)
      contents <- readFile expected
      jpegMagic `BSL.isPrefixOf` fromStrict contents `shouldBe` True
    it "leaves no preview behind if writing it is refused" $ \config -> do
      requireConvert
      -- A policy that allows reading JPEG files, but not writing them.
      let policyDir = cfgCacheDir config </> "read-only-policy"
          config' = config { cfgMagickPolicyDir = Just policyDir }
          path = cfgCacheDir config </> "photo.jpg"
      createDirectoryIfMissing True policyDir
      writeFile (policyDir </> "policy.xml")
        ("<policymap>\n\
         \  <policy domain=\"coder\" rights=\"none\" pattern=\"*\"/>\n\
         \  <policy domain=\"coder\" rights=\"read\" pattern=\"{JPEG,JPG}\"/>\n\
         \</policymap>\n" :: ByteString)
      writePreviewJpeg path
      result <- buildPreview config' path
      result `shouldSatisfy` isLeft
      expected <- previewPath config path
      doesFileExist expected `shouldReturn` False
      -- Nor any temporary file.
      listDirectory (takeDirectory expected) `shouldReturn` []

  describe "embedded images" $ do
    it "passes the path to exiftool after the options" $ do
      embeddedArgs "PreviewImage" "-x.nef" `shouldBe`
        ["-b", "-PreviewImage", "--", "-x.nef"]
    it "passes the extracted image to exiftool after the options" $
      orientationArgs OrientationRightTop "-x.jpg" `shouldBe` Just
        [ "-if", "not defined $IFD0:Orientation", "-IFD0:Orientation#=6"
        , "-overwrite_original", "--", "-x.jpg" ]
    it "writes the EXIF value of each orientation, but the normal one" $
      -- The value after "-IFD0:Orientation#=", for each orientation.
      map (\o -> mapMaybe (stripPrefix "-IFD0:Orientation#=") <$> orientationArgs o "x.jpg")
          [minBound .. maxBound]
        `shouldBe` Nothing : map (Just . (: []) . show) [2 .. 8 :: Int]
    it "accepts a copied orientation, and an image keeping its own" $ do
      checkOrientationCopy ExitSuccess "" `shouldBe` Right ()
      checkOrientationCopy (ExitFailure 2) "1 files failed condition" `shouldBe` Right ()
    it "returns the error of a failed orientation copy" $ do
      let result = checkOrientationCopy (ExitFailure 1) "tool error"
      result `shouldBeLeftWithMessage` "orientation"
      result `shouldBeLeftWithMessage` "tool error"
    let largeEnough = BSL.replicate 1024 0
        -- Checks an image extracted as a whole.
        check code image = checkEmbeddedImage "PreviewImage" code
                             (BSL.length image) (BSL.take 3 image)
    it "starts all JPEG images with the JPEG magic" $
      withConfig' $ \config -> do
        requireConvert
        let path = cfgCacheDir config </> "real.jpg"
        writeRealJpeg path
        contents <- readFile path
        jpegMagic `BSL.isPrefixOf` fromStrict contents `shouldBe` True
    it "accepts JPEG images" $ \_ -> do
      check ExitSuccess (jpegMagic <> largeEnough) "" `shouldBe` Right ()
    it "refuses images which are not JPEGs" $ \_ ->
      check ExitSuccess ("\x89PNG\r\n" <> largeEnough) ""
        `shouldBeLeftWithMessage` "PreviewImage is not a JPEG"
    it "refuses too small images" $ \_ ->
      check ExitSuccess jpegMagic ""
        `shouldBeLeftWithMessage` "PreviewImage is too small (3 bytes)"
    it "reports a missing embedded image" $ \_ ->
      check ExitSuccess "" ""
        `shouldBeLeftWithMessage` "No embedded image PreviewImage found"
    it "returns the error of a failed extraction" $ \_ -> do
      let result = check (ExitFailure 1) (jpegMagic <> largeEnough) "tool error"
      result `shouldBeLeftWithMessage` "PreviewImage"
      result `shouldBeLeftWithMessage` "tool error"
    it "extracts an embedded JPEG image" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        writeFileWithPreview preview path
        result <- extractEmbeddedT config path (Timestamp 0) "PreviewImage"
        case result of
          Left msg -> expectationFailure ("Failed to extract the preview: " ++ show msg)
          Right (mime, extracted) -> do
            mime `shouldBe` "image/jpeg"
            expected <- readFile preview
            readFile extracted `shouldReturn` asByteString expected
    -- The preview's own orientation, the file's, and the one the
    -- extracted preview should have.
    forM_ [ ("gives the extracted image the orientation of its file",
             Nothing, OrientationRightTop, Just 6)
          , ("keeps the extracted image's own orientation",
             Just 3, OrientationRightTop, Just 3)
          , ("gives no orientation from a file with the normal one",
             Nothing, OrientationTopLeft, Nothing)
          ] $ \(what, own, file, expected) ->
      it what $
        withConfig' $ \config -> do
          requireExifTool
          requireConvert
          let preview = cfgCacheDir config </> "preview.jpg"
              path = cfgCacheDir config </> "photo.mie"
          writePreviewJpeg preview
          forM_ own (`setOrientation` preview)
          writeFileWithPreview preview path
          tools <- testToolLimits
          extractEmbedded tools config path file (Timestamp 0) ["PreviewImage"] >>= \case
            Left msg -> expectationFailure ("Failed to extract the preview: " ++ show msg)
            Right (_, extracted) -> do
              readOrientation extracted `shouldReturn` expected
              -- Unchanged if nothing is written.
              when (expected == own) $ do
                original <- readFile preview
                readFile extracted `shouldReturn` asByteString original
              -- Nothing is left behind by exiftool's rewrite.
              listDirectory (cacheTempDir config) `shouldReturn` []
    it "gives the orientation to a preview whose thumbnail has one" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            thumbnail = cfgCacheDir config </> "thumbnail.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        convertTestImage ["-size", "8x8", "xc:red", "jpeg:" ++ thumbnail]
        -- The orientation of the preview's own thumbnail (IFD1) only.
        (code, _, err) <- readProcess (exifToolProcess ["-q", "-overwrite_original",
                                                         "-ThumbnailImage<=" ++ thumbnail,
                                                         "-IFD1:Orientation#=1", preview])
        unless (code == ExitSuccess) $
          expectationFailure ("Failed to add the thumbnail: " ++ show err)
        writeFileWithPreview preview path
        tools <- testToolLimits
        extractEmbedded tools config path OrientationRightTop (Timestamp 0) ["PreviewImage"] >>= \case
          Left msg -> expectationFailure ("Failed to extract the preview: " ++ show msg)
          Right (_, extracted) -> do
            (code', out, err') <- readProcess (exifToolProcess ["-s3", "-n", "-IFD0:Orientation",
                                                                  extracted])
            unless (code' == ExitSuccess) $
              expectationFailure ("Failed to read the orientation: " ++ show err')
            out `shouldBe` "6\n"
    it "returns an error if the image can't be written" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "blocked" </> "photo.mie"
        createDirectoryIfMissing True (takeDirectory path)
        writePreviewJpeg preview
        writeFileWithPreview preview path
        blockOutput (embeddedImagePath config path)
        result <- extractEmbeddedT config path farFutureTime "PreviewImage"
        result `shouldSatisfy` isLeft
    it "returns an error if the image's cache directory is a file" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        writeFileWithPreview preview path
        blockCacheDir config path
        result <- extractEmbeddedT config path (Timestamp 0) "PreviewImage"
        result `shouldSatisfy` isLeft
    it "waits for a slot before creating any file" $
      withConfig' $ \config -> do
        -- What matters is that nothing is created while it waits for
        -- the slot (see 'waitsForSlotFirst'), not its result: the
        -- picture doesn't exist, so it fails once it runs, and needs
        -- neither exiftool nor a real picture.
        let path = cfgCacheDir config </> "photo.mie"
        _ <- waitsForSlotFirst config (embeddedImagePath config path) $ \tools ->
          extractEmbedded tools config path def (Timestamp 0) ["PreviewImage"]
        return ()
    it "fails if there is no embedded image" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        writeFileWithPreview preview path
        result <- extractEmbeddedT config path (Timestamp 0) "JpgFromRaw"
        result `shouldBeLeftWithMessage` "No embedded image JpgFromRaw found"
        -- Nor is any (temporary) file left behind.
        let output = embeddedImagePath config path
        doesFileExist output `shouldReturn` False
        listDirectory (takeDirectory output) `shouldReturn` []
    it "tries the next tag if a tag gives no image" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        writeFileWithPreview preview path
        tools <- testToolLimits
        -- The file has no JpgFromRaw, but has a PreviewImage.
        extractEmbedded tools config path def (Timestamp 0) ["JpgFromRaw", "PreviewImage"] >>= \case
          Left msg -> expectationFailure ("Failed to extract the preview: " ++ show msg)
          Right (_, extracted) -> do
            expected <- readFile preview
            readFile extracted `shouldReturn` asByteString expected
    it "returns the errors of all the tags if none gives an image" $
      withConfig' $ \config -> do
        requireExifTool
        requireConvert
        let preview = cfgCacheDir config </> "preview.jpg"
            path = cfgCacheDir config </> "photo.mie"
        writePreviewJpeg preview
        writeFileWithPreview preview path
        tools <- testToolLimits
        result <- extractEmbedded tools config path def (Timestamp 0) ["JpgFromRaw", "OtherImage"]
        result `shouldBeLeftWithMessage` "JpgFromRaw: No embedded image JpgFromRaw found"
        result `shouldBeLeftWithMessage` "OtherImage: No embedded image OtherImage found"
    it "uses an image extracted while it waited for the slot" $
      withConfig' $ \config -> do
        let path = cfgCacheDir config </> "photo.mie"
            output = embeddedImagePath config path
        tools <- atomically $ newToolLimits 1 defaultRenderToolTimeout
        -- Taking the only slot, as another extraction would.
        atomically . waitTSem $ tlSlots tools
        withAsync (extractEmbedded tools config path def (Timestamp 0) ["PreviewImage"]) $
          \running -> do
            -- It does nothing else in STM, so it is then waiting for the slot.
            waitUntilBlockedInSTM (asyncThreadId running)
            -- The other extraction: the file doesn't even exist, so this
            -- one would fail if it ran.
            createDirectoryIfMissing True (takeDirectory output)
            writeFile output ("extracted" :: ByteString)
            atomically . signalTSem $ tlSlots tools
            timeout lastResort (wait running) `shouldReturn` Just (Right ("image/jpeg", output))
            readFile output `shouldReturn` ("extracted" :: ByteString)
    forM_ [(False, "reuses an up to date", Timestamp 0), (True, "rebuilds an outdated", farFutureTime)] $
      \(rebuilt, what, mtime) ->
        it (what ++ " embedded image") $
          withConfig' $ \config -> do
            requireExifTool
            requireConvert
            let preview = cfgCacheDir config </> "preview.jpg"
                path = cfgCacheDir config </> "photo.mie"
            writePreviewJpeg preview
            writeFileWithPreview preview path
            expected <- readFile preview
            extractEmbeddedT config path (Timestamp 0) "PreviewImage" >>= \case
              Left msg -> expectationFailure ("Failed to extract the preview: " ++ show msg)
              Right (_, extracted) -> do
                writeFile extracted ("old" :: ByteString)
                _ <- extractEmbeddedT config path mtime "PreviewImage"
                readFile extracted `shouldReturn`
                  (if rebuilt then expected else "old")

  describe "movie frames" $ withConfig $ do
    it "extracts the first frame as a JPEG" $ \config -> do
      requireFfmpeg
      let path = cfgCacheDir config </> "movie.mp4"
      writeMovie path
      result <- extractFirstFrameT config path (Timestamp 0)
      case result of
        Left msg -> expectationFailure ("Failed to extract the frame: " ++ show msg)
        Right (mime, frame) -> do
          mime `shouldBe` "image/jpeg"
          contents <- readFile frame
          jpegMagic `BSL.isPrefixOf` fromStrict contents `shouldBe` True
    it "extracts the first frame of an AVI movie" $ \config -> do
      requireFfmpeg
      let path = cfgCacheDir config </> "movie.avi"
      writeMovie path
      extractFirstFrameT config path (Timestamp 0) >>= \case
        Left msg -> expectationFailure ("Failed to extract the frame: " ++ show msg)
        Right (_, frame) -> do
          contents <- readFile frame
          jpegMagic `BSL.isPrefixOf` fromStrict contents `shouldBe` True
    it "refuses a movie whose format doesn't match its extension" $ \config -> do
      requireFfmpeg
      let avi = cfgCacheDir config </> "real.avi"
          path = cfgCacheDir config </> "fake.mp4"
      writeMovie avi
      renameFile avi path
      result <- extractFirstFrameT config path (Timestamp 0)
      result `shouldSatisfy` isLeft
      doesFileExist (embeddedImagePath config path) `shouldReturn` False
    it "refuses a concat script named as a movie" $ \config -> do
      requireFfmpeg
      -- ffmpeg itself would accept this script (it only refuses
      -- absolute paths and the like), and read the other movie.
      let dir = cfgCacheDir config
          path = dir </> "script.mp4"
      writeMovie (dir </> "other.mp4")
      writeFile path ("ffconcat version 1.0\nfile 'other.mp4'\n" :: ByteString)
      result <- extractFirstFrameT config path (Timestamp 0)
      result `shouldSatisfy` isLeft
      doesFileExist (embeddedImagePath config path) `shouldReturn` False
    it "returns an error if the frame's cache file name is too long" $ \config -> do
      requireFfmpeg
      -- The movie's name is valid, but not with the cache suffix.
      let path = cfgCacheDir config </> take 248 tooLongName ++ ".mp4"
      writeMovie path
      -- The cache directory exists, as once other files in the folder
      -- have cache files; otherwise, checking the cache file only finds
      -- that its directory is missing.
      createDirectoryIfMissing True (takeDirectory (embeddedImagePath config path))
      result <- extractFirstFrameT config path (Timestamp 0)
      result `shouldSatisfy` isLeft
    it "returns an error if the frame's cache directory is a file" $ \config -> do
      requireFfmpeg
      let path = cfgCacheDir config </> "movie.mp4"
      writeMovie path
      blockCacheDir config path
      result <- extractFirstFrameT config path (Timestamp 0)
      result `shouldSatisfy` isLeft
    it "leaves no file behind on failure" $ \config -> do
      requireFfmpeg
      let dir = cfgCacheDir config </> "sub"
          path = dir </> "broken.mp4"
      createDirectoryIfMissing True dir
      writeFile path ("not a movie" :: ByteString)
      extractFirstFrameT config path (Timestamp 0) >>= (`shouldSatisfy` isLeft)
      let (outDir, _) = splitFileName (embeddedImagePath config path)
      outputs <- listDirectory outDir
      outputs `shouldSatisfy` all (\f -> not ("broken.mp4-" `isPrefixOf` f))
      listDirectory (cacheTempDir config) `shouldReturn` []
    it "reports only ffmpeg's errors" $ \config -> do
      requireFfmpeg
      let path = cfgCacheDir config </> "broken.mp4"
      writeFile path ("not a movie" :: ByteString)
      result <- extractFirstFrameT config path (Timestamp 0)
      case result of
        -- Without its banner (which starts with "ffmpeg version").
        Left msg -> do
          msg `shouldSatisfy` (not . null)
          msg `shouldSatisfy` (not . ("ffmpeg version" `isInfixOf`))
        Right _ -> expectationFailure "A broken movie was accepted"
    it "asks ffmpeg for errors only, reading the movie as a local file" $ \_ -> do
      let args = firstFrameArgs "mov" "/p/a:b.mov" "/c/out"
      args `shouldSatisfy` (["-loglevel", "error"] `isInfixOf`)
      args `shouldSatisfy` (["-f", "mov", "-i", "file:/p/a:b.mov"] `isInfixOf`)
      lastMay args `shouldBe` Just "/c/out"
    it "returns an error if the frame can't be written" $ \config -> do
      requireFfmpeg
      let path = cfgCacheDir config </> "blocked" </> "movie.mp4"
      createDirectoryIfMissing True (takeDirectory path)
      writeMovie path
      blockOutput (embeddedImagePath config path)
      result <- extractFirstFrameT config path farFutureTime
      result `shouldSatisfy` isLeft
    it "waits for a slot before creating any file" $ \config -> do
      -- What matters is that nothing is created while it waits for the
      -- slot (see 'waitsForSlotFirst'), not its result: the movie
      -- doesn't exist, so it fails once it runs, and needs neither
      -- ffmpeg nor a real movie.
      let path = cfgCacheDir config </> "movie.mp4"
      _ <- waitsForSlotFirst config (embeddedImagePath config path) $ \tools ->
        extractFirstFrame tools config path (Timestamp 0)
      return ()
    it "refuses movies without a configured demuxer" $ \config -> do
      let path = cfgCacheDir config </> "movie.xyz"
      writeFile path ("whatever" :: ByteString)
      result <- extractFirstFrameT config path (Timestamp 0)
      result `shouldBeLeftWithMessage` "No movie demuxer configured for extension 'xyz'"
    forM_ [(False, "reuses an up to date", Timestamp 0), (True, "rebuilds an outdated", farFutureTime)] $
      \(rebuilt, what, mtime) ->
        it (what ++ " frame") $ \config -> do
          requireFfmpeg
          let path = cfgCacheDir config </> "movie.mp4"
          writeMovie path
          extractFirstFrameT config path (Timestamp 0) >>= \case
            Left msg -> expectationFailure ("Failed to extract the frame: " ++ show msg)
            Right (_, frame) -> do
              writeFile frame ("old" :: ByteString)
              _ <- extractFirstFrameT config path mtime
              contents <- readFile frame
              jpegMagic `BSL.isPrefixOf` fromStrict contents `shouldBe` rebuilt

  describe "bestMovie" $ withConfig $ do
    let movie = simpleFile "a.mp4"
        master = simpleFile "a.mov"
        withMovies config movs mmaster =
          (mkImage config "a" "folder" Nothing Nothing [simpleFile "a.jpg"]
             Nothing [] [] Nothing MediaImage def)
            { imgMovs = movs, imgMasterMov = mmaster }
    it "prefers the processed movies" $ \config ->
      bestMovie (withMovies config [movie] (Just master)) `shouldBe` Just movie
    it "falls back to the master movie" $ \config ->
      bestMovie (withMovies config [] (Just master)) `shouldBe` Just master
    it "returns nothing for images without movies" $ \config ->
      bestMovie (withMovies config [] Nothing) `shouldBe` Nothing

  describe "findBestSize" $ do
    let sizes = Set.fromList [64, 1024, 1920]
    it "returns a size equal to the request" $
      findBestSize (ImageSize 1024) sizes `shouldBe` Just 1024
    it "steps up when the request is between sizes" $
      findBestSize (ImageSize 1000) sizes `shouldBe` Just 1024
    it "returns the smallest size when the request is below all sizes" $
      findBestSize (ImageSize 32) sizes `shouldBe` Just 64
    it "returns Nothing when the request is above all sizes" $
      findBestSize (ImageSize 2000) sizes `shouldBe` Nothing
    it "returns the smallest size not below the request, if any" $
      property $ \given wanted ->
        let all' = Set.fromList given
        in case findBestSize (ImageSize wanted) all' of
             Just size -> size `Set.member` all' && size >= wanted &&
                          all (\s -> s < wanted || s >= size) all'
             Nothing   -> all (< wanted) all'

  withConfig $ describe "previewSizeFor" $ do
    let above config = ImageSize (Set.findMax (cfgAllImageSizes config) + 1)
    it "serves the original above all sizes for the images browsers show" $ \config ->
      forM_ ("IMAGE/JPEG" : browserImageTypes) $ \mime ->
        previewSizeFor config mime (above config) `shouldBe` Nothing
    it "serves the largest size above all sizes for other images" $ \config ->
      forM_ ["image/tiff", "image/heic", "image/x-nikon-nef"] $ \mime ->
        previewSizeFor config mime (above config)
          `shouldBe` Just (Set.findMax (cfgAllImageSizes config))
    it "serves the smallest size not below the request, whatever the type" $ \config ->
      let sizes = cfgAllImageSizes config
      in forAll (choose (0, Set.findMax sizes)) $ \wanted ->
           forAll (elements ("image/tiff" : browserImageTypes)) $ \mime ->
             previewSizeFor config mime (ImageSize wanted) ===
               findBestSize (ImageSize wanted) sizes

  withConfig $ do
    describe "cache file names" $ do
      let picture = "/p/a.nef"
          -- The picture's absolute path, after the cache directory.
          named config ending = cfgCacheDir config ++ "/" ++ picture ++ ending
      it "names the thumbnails, up to the thumbnail size, as JPEG" $ \config -> do
        let size = cfgThumbnailSize config
        scaledImagePath config picture size
          `shouldBe` named config (".thumb" ++ show size ++ ".jpg")
        scaledImagePath config picture 1
          `shouldBe` named config ".thumb1.jpg"
      it "names the larger previews as scaled JPEG" $ \config -> do
        let size = cfgThumbnailSize config + 1
        scaledImagePath config picture size
          `shouldBe` named config (".scaled" ++ show size ++ ".jpg")
      it "names the viewable versions as JPEG" $ \config ->
        embeddedImagePath config picture `shouldBe` named config ".viewable.jpg"
      it "names the repository cache by its format" $ \config ->
        repoCachePath config `shouldBe` cfgCacheDir config </> "repository.bin"

    describe "scaled cache freshness" $ do
      it "treats a missing cache file as needing a rebuild" $ \config ->
        cacheFileNeedsBuild (cfgCacheDir config </> "missing") (Timestamp 0) `shouldReturn` True
      it "treats an older cache file as needing a rebuild" $ \config -> do
        let path = cfgCacheDir config </> "stale"
        touchFile path
        cacheFileNeedsBuild path farFutureTime `shouldReturn` True
      it "treats a newer cache file as up to date" $ \config -> do
        let path = cfgCacheDir config </> "fresh"
        writeNonEmpty path
        cacheFileNeedsBuild path (Timestamp 0) `shouldReturn` False
      it "treats a cache file in a non-directory as needing a rebuild" $ \config -> do
        let parent = cfgCacheDir config </> "file"
        writeNonEmpty parent
        cacheFileNeedsBuild (parent </> "preview") (Timestamp 0) `shouldReturn` True
      it "treats a cache file with a too long name as needing a rebuild" $ \config ->
        cacheFileNeedsBuild (cfgCacheDir config </> tooLongName) (Timestamp 0) `shouldReturn` True
      it "treats an empty cache file as needing a rebuild" $ \config -> do
        -- E.g. as left behind by a failed conversion in older versions.
        let path = cfgCacheDir config </> "empty"
        touchFile path
        cacheFileNeedsBuild path (Timestamp 0) `shouldReturn` True
      it "does not need a scaled cache when no configured size applies" $ \config ->
        -- Larger than all the sizes: the original is served.
        scaledCacheNeedsBuild config "x.jpg" (Timestamp 0)
          (ImageSize (Set.findMax (cfgAllImageSizes config) + 1)) `shouldReturn` False
      it "needs a rebuild when the scaled cache is missing" $ \config ->
        -- Note: this works as long as a size of 1920 or more is in the
        -- test sizes.
        scaledCacheNeedsBuild config (cfgCacheDir config </> "src.jpg") (Timestamp 0) (ImageSize 1920)
          `shouldReturn` True
      it "is up to date when the scaled cache is newer than the source" $ \config -> do
        -- Note: again, the size needs to be in sync with the image sizes
        -- set for the test config.
        let orig = cfgCacheDir config </> "src.jpg"
            size = ImageSize 1920
        case findBestSize size (cfgAllImageSizes config) of
          Nothing -> expectationFailure "expected a cached size for 1920"
          Just res -> do
            writeNonEmpty (scaledImagePath config orig res)
            scaledCacheNeedsBuild config orig (Timestamp 0) size `shouldReturn` False

    describe "writeViaTempFile" $ do
      let target config = cfgCacheDir config </> "sub" </> "file"
          entries = listDirectory . takeDirectory
      it "creates the file, and its directory" $ \config -> do
        writeViaTempFile config (target config) $ \tmp ->
          writeFile tmp ("contents" :: ByteString)
        readFile (target config) `shouldReturn` ("contents" :: ByteString)
        entries (target config) `shouldReturn` ["file"]
        listDirectory (cacheTempDir config) `shouldReturn` []
      it "writes to another file, in the cache's temporary directory" $ \config -> do
        writeViaTempFile config (target config) $ \tmp -> do
          takeDirectory tmp `shouldBe` cacheTempDir config
          doesFileExist (target config) `shouldReturn` False
          writeFile tmp ("x" :: ByteString)
      it "replaces an existing file" $ \config -> do
        writeNonEmpty (target config)
        writeViaTempFile config (target config) $ \tmp ->
          writeFile tmp ("new" :: ByteString)
        readFile (target config) `shouldReturn` ("new" :: ByteString)
      it "leaves nothing behind on failure, and rethrows" $ \config -> do
        let failing tmp = do
              writeFile tmp ("partial" :: ByteString)
              throwIO (ImageError "conversion failed")
        writeViaTempFile config (target config) failing
          `shouldThrow` (\case ImageError msg -> msg == "conversion failed"
                               _ -> False)
        entries (target config) `shouldReturn` []
        listDirectory (cacheTempDir config) `shouldReturn` []
      it "writes a file whose name is near the length limit" $ \config -> do
        -- 251 bytes: valid, but too long once the temporary file's
        -- random part is added to it.
        let long = cfgCacheDir config </> "sub" </> (replicate 235 'a' ++ ".jpg.thumb64.png")
        writeViaTempFile config long $ \tmp ->
          writeFile tmp ("contents" :: ByteString)
        readFile long `shouldReturn` ("contents" :: ByteString)
      it "refuses a name too long, without running the writing action" $ \config -> do
        let long = cfgCacheDir config </> "sub" </> replicate 256 'a'
        ran <- newIORef False
        writeViaTempFile config long (\_ -> writeIORef ran True)
          `shouldThrow` (\case ImageError msg -> msg == cacheNameTooLongMessage long
                               _ -> False)
        readIORef ran `shouldReturn` False
      it "keeps files of the same name, written at once, apart" $ \config -> do
        -- The temporary files of all the directories are in the same
        -- one, so files of the same name must still get their own.
        let one = cfgCacheDir config </> "x" </> "a.jpg.thumb64.png"
            two = cfgCacheDir config </> "y" </> "a.jpg.thumb64.png"
        writeViaTempFile config one $ \tmp1 -> do
          writeFile tmp1 ("first" :: ByteString)
          writeViaTempFile config two $ \tmp2 -> do
            tmp2 `shouldNotBe` tmp1
            writeFile tmp2 ("second" :: ByteString)
        readFile one `shouldReturn` ("first" :: ByteString)
        readFile two `shouldReturn` ("second" :: ByteString)

    describe "fileLastTouch" $ do
      it "is the later of the modification and change times" $ \_ ->
        property $ \m c ->
          fileLastTouch ((simpleFile "a.jpg") { fileMTime = Timestamp m
                                               , fileCTime = Timestamp c })
            `shouldBe` Timestamp (max m c)
      it "follows the change time when the modification time is older" $ \_ -> do
        -- E.g. a file copied with its times kept (cp -p, rsync -t).
        let f = (simpleFile "a.jpg") { fileMTime = timestampFromPOSIX 1e9
                                     , fileCTime = timestampFromPOSIX 2e9 }
        fileLastTouch f `shouldBe` timestampFromPOSIX 2e9

    describe "displaySizeForImage" $ do
      let sized w h o = def { exifWidth = Just w, exifHeight = Just h, exifOrientation = o }
          jpeg e = (simpleFile "a.jpg") { fileExif = e }
          raw e = (simpleFile "a.nef") { fileExif = e }
          image config r js =
            mkImage config "a" "test" r Nothing js Nothing [] [] Nothing MediaImage def
      it "is unknown without a file to view, or without both dimensions" $ \config -> do
        displaySizeForImage (simpleUntrackedImage config "test" "a") `shouldBe` Nothing
        displaySizeForImage (simpleRawImage config) `shouldBe` Nothing
        displaySizeForImage (image config Nothing [jpeg def { exifWidth = Just 10 }])
          `shouldBe` Nothing
        displaySizeForImage (image config Nothing [jpeg def { exifHeight = Just 10 }])
          `shouldBe` Nothing
      it "is unknown if a dimension isn't positive" $ \config ->
        -- Such a size has no aspect ratio.
        forM_ [(0, 10), (10, 0), (-10, 10), (10, -10)] $ \(w, h) ->
          displaySizeForImage (image config Nothing [jpeg $ sized w h OrientationTopLeft])
            `shouldBe` Nothing
      it "is the size of the file to view" $ \config -> do
        let rawFile = raw $ sized 600 400 OrientationTopLeft
        displaySizeForImage (image config (Just rawFile) []) `shouldBe` Just (600, 400)
        -- The jpeg is the one shown, as in the viewer.
        displaySizeForImage
          (image config (Just rawFile) [jpeg $ sized 300 200 OrientationTopLeft])
          `shouldBe` Just (300, 200)
      it "keeps the size for the orientations that don't turn the image on its side" $ \config ->
        forM_ [ OrientationTopLeft, OrientationTopRight
              , OrientationBotRight, OrientationBotLeft ] $ \o ->
          displaySizeForImage (image config Nothing [jpeg $ sized 600 400 o])
            `shouldBe` Just (600, 400)
      it "swaps the size for the orientations that turn the image on its side" $ \config ->
        forM_ [ OrientationLeftTop, OrientationRightTop
              , OrientationRightBot, OrientationLeftBot ] $ \o ->
          displaySizeForImage (image config Nothing [jpeg $ sized 600 400 o])
            `shouldBe` Just (400, 600)

    describe "viewableAsIs" $ do
      it "matches configured viewable extensions" $ \config -> do
        viewableAsIs "photo.jpg" config `shouldBe` True
        viewableAsIs "photo.png" config `shouldBe` True
        viewableAsIs "photo.nef" config `shouldBe` False

  withUnscannedContext $ do
    describe "upToDateCacheFile" $ do
      it "gives the time of an up to date cache file, from one look" $ \ctx -> do
        let path = cfgCacheDir (ctxConfig ctx) </> "cached"
        upToDateCacheFile path (Timestamp 0) `shouldReturn` Nothing
        writeFile path ("" :: ByteString)
        -- Empty files are never valid images.
        upToDateCacheFile path (Timestamp 0) `shouldReturn` Nothing
        writeNonEmpty path
        -- Its modification time (as filePathModified), not the time of
        -- its last status change: a rename doesn't make it newer.
        modified <- filePathModified path
        upToDateCacheFile path (Timestamp 0) `shouldReturn` Just modified
        -- Older than its source.
        upToDateCacheFile path farFutureTime `shouldReturn` Nothing

    describe "imageViewSource" $ do
      it "picks the file an image is viewed from, and how" $ \ctx -> do
        let config = ctxConfig ctx
            nef = simpleFile "r.nef"
            png = simpleFile "r.png"
            jpg = simpleFile "r.jpg"
            mov = simpleFile "m.mov"
            image raw jpegs movie =
              mkImage config "r" "folder" raw Nothing jpegs movie [] [] Nothing
                MediaImage
            source = fmap (first fileName) . imageViewSource config
        source (image (Just nef) [jpg] Nothing def) `shouldBe` Just ("r.jpg", ViewAsIs)
        source (image (Just nef) [] Nothing def) `shouldBe` Just ("r.nef", ViewEmbedded)
        source (image (Just png) [] Nothing def) `shouldBe` Just ("r.png", ViewAsIs)
        source (image (Just nef) [] Nothing def { flagsSoftMaster = True })
          `shouldBe` Just ("r.nef", ViewAsIs)
        source (image Nothing [] (Just mov) def) `shouldBe` Just ("m.mov", ViewMovie)
        source (simpleUntrackedImage config "folder" "u") `shouldBe` Nothing

    describe "imagePendingSizes" $ do
      let noLog _ _ = return ()
          rawFile ctx = (simpleFile "r.nef") { fileParent = mkSym (pack $ sourceDir ctx) }
          rawImage ctx raw = mkImage (ctxConfig ctx) "r" "folder" (Just raw) Nothing []
                               Nothing [] [] Nothing MediaImage def
          movieFile ctx = (simpleFile "m.mov") { fileParent = mkSym (pack $ outputDir ctx) }
          movieImage ctx m = mkImage (ctxConfig ctx) "m" "folder" Nothing Nothing []
                               (Just m) [] [] Nothing MediaMovie def
          pendingOf ctx img = do
            dirs <- resolveStorageDirs noLog (ctxConfig ctx)
            imagePendingSizes noLog (ctxConfig ctx) dirs img (autoSizeList ctx)
          shouldPend ctx img expected = pendingOf ctx img >>= \case
            Right sizes -> sizes `shouldBe` expected
            Left err    -> expectationFailure $ "unexpected error: " ++ show err
      it "leaves extracting a missing preview or frame to the build" $ \ctx -> do
        let config = ctxConfig ctx
            raw = rawFile ctx
            movie = movieFile ctx
        -- Neither is valid, so an extraction would fail; but none is
        -- tried, and all the sizes are pending.
        forM_ [ (raw, rawImage ctx raw), (movie, movieImage ctx movie) ] $ \(f, img) -> do
          writeFile (fileFullPath f) ("not a picture" :: ByteString)
          shouldPend ctx img (autoSizeList ctx)
          doesFileExist (embeddedImagePath config (fileFullPath f)) `shouldReturn` False
      it "checks the previews against an up to date extracted preview" $ \ctx -> do
        let config = ctxConfig ctx
            raw = rawFile ctx
            path = fileFullPath raw
            sizes = autoSizeList ctx
        writeFile path ("raw" :: ByteString)
        writeNonEmpty (embeddedImagePath config path)
        shouldPend ctx (rawImage ctx raw) sizes
        mapM_ (writeNonEmpty . scaledImagePath config path) sizes
        shouldPend ctx (rawImage ctx raw) []
      it "keeps the previews of an extracted preview renamed since" $ \ctx -> do
        let config = ctxConfig ctx
            raw = rawFile ctx
            path = fileFullPath raw
            sizes = autoSizeList ctx
            extracted = embeddedImagePath config path
        sizes `shouldNotBe` []
        writeFile path ("raw" :: ByteString)
        writeNonEmpty extracted
        mapM_ (writeNonEmpty . scaledImagePath config path) sizes
        -- The previews were written after the extracted preview's
        -- contents, but its status changed last, as when renamed.
        now <- getPOSIXTime
        forM_ sizes $ \size -> setTimes (scaledImagePath config path size) (now - 100)
        setTimes extracted (now - 200)
        shouldPend ctx (rawImage ctx raw) []
      it "rebuilds everything from a stale extracted preview" $ \ctx -> do
        let config = ctxConfig ctx
            -- Changed after the extracted preview and previews below.
            raw = (rawFile ctx) { fileMTime = timestampFromPOSIX 4e9 }
            path = fileFullPath raw
            sizes = autoSizeList ctx
        writeFile path ("raw" :: ByteString)
        writeNonEmpty (embeddedImagePath config path)
        mapM_ (writeNonEmpty . scaledImagePath config path) sizes
        shouldPend ctx (rawImage ctx raw) sizes
      it "refuses an image without a viewable file" $ \ctx -> do
        res <- pendingOf ctx (simpleUntrackedImage (ctxConfig ctx) "folder" "u")
        case res of
          Left ImageNotViewable -> return ()
          other -> expectationFailure $ "expected ImageNotViewable, got " ++ show other
      it "doesn't rebuild an up to date raw file" $ \ctx -> do
        repo <- getRepo ctx
        let config = ctxConfig ctx
            raw = rawFile ctx
            path = fileFullPath raw
            sizes = autoSizeList ctx
            dirs = addImageToRepo (repoDirs repo) (rawImage ctx raw)
            repo' = repo { repoDirs = dirs }
        writeFile path ("raw" :: ByteString)
        writeNonEmpty (embeddedImagePath config path)
        mapM_ (writeNonEmpty . scaledImagePath config path) sizes
        pg <- forceBuildThumbCaches ctx repo'
        pgNoop pg `shouldBe` length sizes
        pgGoal pg `shouldBe` 0
        pgNumErrors pg `shouldBe` 0
      it "counts an image that can't be checked as errors" $ \ctx -> do
        -- A picture outside the picture folders fails the storage checks.
        let jpeg = (jpegFile ctx) { fileParent = mkSym (pack . cfgCacheDir $ ctxConfig ctx) }
        writeFile (fileFullPath jpeg) ("" :: ByteString)
        (repo, img) <- insertJpeg ctx jpeg
        pendingOf ctx img >>= \case
          Left (ImageError _) -> return ()
          other -> expectationFailure $ "expected the check to fail, got " ++ show other
        pg <- forceBuildThumbCaches ctx repo
        pgGoal pg `shouldBe` length (autoSizeList ctx)
        pgNoop pg `shouldBe` 0
        pgNumErrors pg `shouldBe` length (autoSizeList ctx)
      it "rejects a picture replaced by a symbolic link" $ \ctx -> do
        let jpeg = jpegFile ctx
            secret = cfgCacheDir (ctxConfig ctx) </> "secret.jpg"
        writeFile secret ("" :: ByteString)
        createSymbolicLink secret (fileFullPath jpeg)
        (repo, img) <- insertJpeg ctx jpeg
        pendingOf ctx img >>= \case
          Left (ImageError _) -> return ()
          other -> expectationFailure $ "expected the check to fail, got " ++ show other
        pg <- forceBuildThumbCaches ctx repo
        pgNumErrors pg `shouldBe` length (autoSizeList ctx)
      it "builds from an already extracted preview or frame" $ \ctx -> do
        let config = ctxConfig ctx
            raw = rawFile ctx
            movie = movieFile ctx
        forM_ [ (raw, rawImage ctx raw), (movie, movieImage ctx movie) ] $ \(f, img) -> do
          let epath = embeddedImagePath config (fileFullPath f)
          writeFile (fileFullPath f) ("not a picture" :: ByteString)
          writeNonEmpty epath
          -- The extracted file is up to date, so it is used as is.
          res <- imageAtRes (ctxRenderToolLimits ctx) noLog config img Nothing
          case res of
            Right (built, mime, path) -> do
              built `shouldBe` False
              mime `shouldBe` "image/jpeg"
              path `shouldBe` epath
            Left err -> expectationFailure $ "unexpected error: " ++ show err
      it "serves the previews of an extracted preview renamed since" $ \ctx -> do
        let config = ctxConfig ctx
            raw = rawFile ctx
            path = fileFullPath raw
            epath = embeddedImagePath config path
        case autoSizeList ctx of
          [] -> expectationFailure "expected automatic sizes"
          size:_ -> do
            let preview = scaledImagePath config path size
            writeFile path ("not a picture" :: ByteString)
            writeNonEmpty epath
            writeNonEmpty preview
            -- The preview was written after the extracted preview's
            -- contents, but its status changed last, as when renamed:
            -- the preview is served as it is (it isn't a picture, so
            -- building it again would fail).
            now <- getPOSIXTime
            setTimes preview (now - 100)
            setTimes epath (now - 200)
            imageAtRes (ctxRenderToolLimits ctx) noLog config (rawImage ctx raw)
                       (Just (ImageSize size)) >>= \case
              Right (built, _, served) -> (built, served) `shouldBe` (False, preview)
              Left err -> expectationFailure $ "unexpected error: " ++ show err
      it "gives the extracted preview the orientation of the scanned file" $ \ctx -> do
        requireExifTool
        requireConvert
        let config = ctxConfig ctx
            -- The orientation comes from the scan's exif data only: the
            -- file itself has none.
            raw = (rawFile ctx) { fileExif = def { exifOrientation = OrientationRightTop } }
            preview = cfgCacheDir config </> "preview.jpg"
            written = cfgCacheDir config </> "written.mie"
        writePreviewJpeg preview
        -- Exiftool writes a file of the type its extension names.
        writeFileWithPreview preview written
        renameFile written (fileFullPath raw)
        imageAtRes (ctxRenderToolLimits ctx) noLog config (rawImage ctx raw) Nothing >>= \case
          Right (_, _, path) -> readOrientation path `shouldReturn` Just 6
          Left err -> expectationFailure $ "unexpected error: " ++ show err
      it "writes the orientation of the scanned TIFF file into its scaled preview" $ \ctx -> do
        requireExifTool
        requireConvert
        let config = ctxConfig ctx
            -- The orientation comes from the scan's exif data only: the
            -- file itself has none.
            tif = (simpleFile "r.tif") { fileParent = mkSym (pack $ sourceDir ctx)
                                       , fileExif = def { exifOrientation = OrientationRightTop } }
        convertTestImage ["-size", "128x64", "xc:red", "tiff:" ++ fileFullPath tif]
        imageAtRes (ctxRenderToolLimits ctx) noLog config (rawImage ctx tif) (Just previewSize) >>= \case
          Right (_, mime, path) -> do
            mime `shouldBe` "image/jpeg"
            readOrientation path `shouldReturn` Just 6
          Left err -> expectationFailure $ "unexpected error: " ++ show err
      it "counts a failed extraction as an error of the build" $ \ctx -> do
        repo <- getRepo ctx
        let movie = movieFile ctx
            dirs = addImageToRepo (repoDirs repo) (movieImage ctx movie)
            repo' = repo { repoDirs = dirs }
        writeFile (fileFullPath movie) ("not a movie" :: ByteString)
        pg <- forceBuildThumbCaches ctx repo'
        pgGoal pg `shouldBe` length (autoSizeList ctx)
        pgNoop pg `shouldBe` 0
        pgNumErrors pg `shouldBe` length (autoSizeList ctx)

    describe "ensureStorageFile" $ do
      let isChangedError (ImageError msg) =
            "changed since the last scan" `isInfixOf` msg
          isChangedError _ = False
      it "accepts a file within the picture folders" $ \ctx -> do
        let jpeg = jpegFile ctx
        writeFile (fileFullPath jpeg) ("" :: ByteString)
        ensureStorageFile (\_ _ -> return ()) (ctxConfig ctx) jpeg
      it "rejects, and logs, a file replaced by a symbolic link" $ \ctx -> do
        let jpeg = jpegFile ctx
            path = fileFullPath jpeg
            secret = cfgCacheDir (ctxConfig ctx) </> "secret.txt"
        writeFile secret ("" :: ByteString)
        createSymbolicLink secret path
        logs <- newIORef []
        let logfn level msg = modifyIORef logs ((level, fromLogStr msg) :)
        ensureStorageFile logfn (ctxConfig ctx) jpeg
          `shouldThrow` isChangedError
        logged <- readIORef logs
        case logged of
          [(level, msg)] -> do
            level `shouldBe` LevelWarn
            msg `shouldSatisfy` (encodeUtf8 (pack path) `isInfixOf`)
            msg `shouldSatisfy` ("has changed since the last scan" `isInfixOf`)
          _ -> expectationFailure $ "Expected one log message, got: " ++
                 show logged

    describe "movieToServe" $ do
      let noLog _ _ = return ()
          movieFile ctx = (simpleFile "a.mp4")
            { fileParent = mkSym (pack $ outputDir ctx) }
          withMovies ctx movs =
            (mkImage (ctxConfig ctx) "a" "folder" Nothing Nothing
               [jpegFile ctx] Nothing [] [] Nothing MediaImage def)
              { imgMovs = movs }
      it "returns the movie file" $ \ctx -> do
        let movie = movieFile ctx
        writeFile (fileFullPath movie) ("" :: ByteString)
        result <- movieToServe noLog (ctxConfig ctx) (withMovies ctx [movie])
        either (Left . show) Right result `shouldBe` Right movie
      it "rejects images without movies" $ \ctx -> do
        result <- movieToServe noLog (ctxConfig ctx) (withMovies ctx [])
        case result of
          Left ImageNotViewable -> return ()
          _ -> expectationFailure $ "Unexpected result: " ++ show result
      it "rejects a movie replaced by a symbolic link" $ \ctx -> do
        let movie = movieFile ctx
            secret = cfgCacheDir (ctxConfig ctx) </> "secret.txt"
        writeFile secret ("" :: ByteString)
        createSymbolicLink secret (fileFullPath movie)
        result <- movieToServe noLog (ctxConfig ctx) (withMovies ctx [movie])
        case result of
          Left (ImageError _) -> return ()
          _ -> expectationFailure $ "Unexpected result: " ++ show result
