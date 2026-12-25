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

{-# LANGUAGE CPP                 #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns        #-}

-- | Previews and viewing: building the cached previews of images and
-- movies, and choosing the file to serve for an image.
module Pics
  ( ImageError(..)
  , ImageSize(..)
  , fileLastTouch
  , cacheFileEndings
  , imagePendingSizes
  , loadCachedOrBuild
  , checkMagickPolicy
  , bestMovie
  , ensureStorageFile
  , imageAtRes
  , imageProcessedFile
  , movieToServe
  , openRegularFile
  , displaySizeForImage
  , viewableEnding
#ifdef TEST
  , filePathModified
  , findBestSize
  , previewSizeFor
  , browserImageTypes
  , embeddedImagePath
  , scaledImagePath
  , cacheFileNeedsBuild
  , upToDateCacheFile
  , scaledCacheNeedsBuild
  , buildPreviewFile
  , previewNeedsOrientation
  , PreviewFormat(..)
  , previewArgs
  , checkPreviewImage
  , checkPreviewFile
  , tryImageError
  , writeViaTempFile
  , cacheNameTooLongMessage
  , convertProcess
  , jpegMagic
  , checkEmbeddedImage
  , embeddedArgs
  , orientationArgs
  , checkOrientationCopy
  , extractEmbedded
  , viewableAsIs
  , firstFrameArgs
  , extractFirstFrame
  , imageDecoder
  , movieDemuxer
  , ViewKind(..)
  , imageViewSource
#endif
  ) where

import           Control.Applicative
import qualified Data.ByteString         as BS (hGet)
import qualified Data.ByteString.Lazy    as BSL (append, isPrefixOf, length, null,
                                                pack)
import           Data.Semigroup
import qualified Data.Set                as Set
import qualified Data.Text               as Text
import qualified Data.Text.Short         as TS
import           System.Directory        hiding (isSymbolicLink)
import qualified System.Environment
import qualified System.IO
import           System.Exit
import           System.FilePath
import           System.Log.FastLogger   (toLogStr)
import qualified System.Posix.Files      (fileSize)
import           System.Posix.Files      hiding (fileSize)
import           System.Posix.IO         (OpenFileFlags (..), OpenMode (..),
                                          closeFd, defaultFileFlags,
                                          fdToHandle, openFd)
import           System.Process.Typed
import           UnliftIO.Exception


import           Cache
import           Compat.Orphans          ()
import           Exif
import           Import.NoFoundation     hiding (fileName, fileSize, path)
import           Utils.Tools
import           Utils.Storage           (ResolvedStorageDirs,
                                          isCanonicalStoragePath,
                                          isCanonicalStoragePathIn)
import           Utils.Timestamp

import           Repository

data ImageError = ImageNotViewable
                | ImageError Text
  deriving (Show, Typeable)

instance Exception ImageError

-- | Represents a scaled down image size.
newtype ImageSize = ImageSize Int

-- | Return the last time a file has been touched (latest of ctime/mtime).
fileLastTouch :: File -> Timestamp
fileLastTouch f = fileMTime f `max` fileCTime f

-- | Returns the modification time of a cache file (see 'modifiedAt').
filePathModified :: FilePath -> IO Timestamp
filePathModified p = statusMTime <$> getSymbolicLinkStatus p

-- | The endings of the cache files' names in use: those of the
-- previews of the configured sizes, of the viewable versions (see
-- 'viewableEnding') and of the exif caches, each with the dot before it
-- (see 'cachedBasename'). The dot is included, so that it isn't added
-- again for each cache file the cleanup checks.
--
-- A new kind of cache file must be added here, as the cache cleanup
-- deletes the files with any other ending. The repository cache (see
-- "Repository.Scan") isn't, as it is at the root of the cache
-- directory, which the cleanup doesn't visit.
cacheFileEndings :: Config -> [Text]
cacheFileEndings config =
  map (Text.pack . ('.':)) $
    viewableEnding :
    map (previewEnding config) (Set.toList (cfgAllImageSizes config)) ++
    [exifCacheEnding, bExifCacheEnding]

-- | The smallest of the given sizes that is at least as large as the
-- requested one, if any (see 'previewSizeFor').
findBestSize :: ImageSize -> Set Int -> Maybe Int
findBestSize (ImageSize i) = Set.lookupGE i

-- | The preview size that serves a request for an image of the given
-- size, whose viewable file has the given MIME type: the smallest
-- configured size that is at least as large, so that a preview is
-- never smaller than asked for when a size allows it (e.g. the viewer
-- asks for its canvas' longest side).
--
-- A request larger than all the sizes gets the original file (Nothing)
-- if browsers can show it (see 'browserImageTypes'), so that the viewer
-- can show a large picture in full detail without its sizes being
-- configured; other files (e.g. TIFF, HEIC) get the largest size.
previewSizeFor :: Config -> MimeType -> ImageSize -> Maybe Int
previewSizeFor config mime size =
  case findBestSize size sizes of
    Nothing | Text.toLower mime `notElem` browserImageTypes -> Set.lookupMax sizes
    found -> found
  where sizes = cfgAllImageSizes config

-- | The MIME types of the images that browsers show (see
-- 'previewSizeFor').
browserImageTypes :: [MimeType]
browserImageTypes = ["image/jpeg", "image/png", "image/webp", "image/gif", "image/avif"]

-- | The ending of the cache files holding the viewable versions of
-- files that can't be shown as they are: the images extracted from raw
-- files, and the first frames of movies (see 'embeddedImagePath').
viewableEnding :: String
viewableEnding = "viewable.jpg"

embeddedImagePath :: Config -> FilePath -> String
embeddedImagePath config path =
  cachedBasename config path viewableEnding

-- | The kind of the previews of a size: thumbnails up to the
-- @thumbnailsize@ setting, scaled-down images above it.
previewFormatFor :: Config -> Int -> PreviewFormat
previewFormatFor config res
  | res <= cfgThumbnailSize config = PreviewThumbnail
  | otherwise                      = PreviewScaled

-- | The ending of the cache files holding the previews of a size: what
-- they are and their size, then the extension of their format, e.g.
-- @thumb192.jpg@ or @scaled1024.jpg@.
previewEnding :: Config -> Int -> String
previewEnding config res =
  case previewFormatFor config res of
    PreviewThumbnail -> "thumb" ++ show res ++ ".jpg"
    PreviewScaled    -> "scaled" ++ show res ++ ".jpg"

scaledImagePath :: Config -> FilePath -> Int -> String
scaledImagePath config path res =
  cachedBasename config path (previewEnding config res)

-- | Whether a cache file is missing, empty, or older (by its
-- modification time) than the given time of its source.
--
-- An empty file is never a valid image. Such files were left behind by
-- failed conversions (before previews were written via a temporary
-- file), and by convert succeeding without writing the file it was
-- given (before previews were checked, see 'buildPreviewFile'); they
-- are rebuilt.
--
-- A file that can't be checked at all (e.g. as its name is too long,
-- or its parent directory is a regular file) also needs building, so
-- that the build reports the problem, the way its callers report
-- errors, instead of the check throwing.
cacheFileNeedsBuild :: FilePath -> Timestamp -> IO Bool
cacheFileNeedsBuild fpath mtime = isNothing <$> upToDateCacheFile fpath mtime

-- | The modification time of an up to date cache file (see
-- 'filePathModified'), or 'Nothing' if it needs building (see
-- 'cacheFileNeedsBuild'), from a single look at the file, so that it
-- can't change in between.
upToDateCacheFile :: FilePath -> Timestamp -> IO (Maybe Timestamp)
upToDateCacheFile fpath mtime = do
  stat <- tryIO $ getFileStatus fpath
  return $ case stat of
    Right st | statusMTime st >= mtime,
               System.Posix.Files.fileSize st /= 0 ->
      Just $ statusMTime st
    _ -> Nothing

-- | Whether a scaled preview for this request size needs generating.
--
-- Snaps @size@ through 'findBestSize' onto 'cfgAllImageSizes' so the
-- check uses the same cache path as 'loadCachedOrBuild'. For auto
-- sizes (already in that set, the only ones it is asked about) the
-- snap is identity. Returns 'False' when no cached size applies
-- (request larger than every configured size).
scaledCacheNeedsBuild :: Config -> FilePath -> Timestamp -> ImageSize -> IO Bool
scaledCacheNeedsBuild config origPath mtime size =
  case findBestSize size (cfgAllImageSizes config) of
    Nothing  -> return False
    Just res -> cacheFileNeedsBuild (scaledImagePath config origPath res) mtime

-- | The sizes, among the given ones, whose previews of this image need
-- (re)building, checking only the cache files.
--
-- No tool is run (hence no 'ToolLimits'): for a raw file or a movie
-- whose viewable version must be extracted (see 'imageViewSource'), a
-- missing or stale extracted file means all the sizes need building,
-- and the extraction is left to the build. Otherwise, each size needs
-- building if its preview is missing, or older than the viewable file.
--
-- The configured directories are given resolved (see
-- 'resolveStorageDirs'), as this checks many images in a row.
imagePendingSizes :: LogFn -> Config -> ResolvedStorageDirs -> Image -> [Int]
                  -> IO (Either ImageError [Int])
imagePendingSizes logfn config storageDirs img sizes = try $ do
  (f, kind) <- maybe (throwIO ImageNotViewable) return $ imageViewSource config img
  ensureStorageFileWith (isCanonicalStoragePathIn storageDirs config) logfn f
  let path = fileFullPath f
      staleSizes mtime =
        filterM (scaledCacheNeedsBuild config path mtime . ImageSize) sizes
  case kind of
    ViewAsIs -> staleSizes (fileLastTouch f)
    _ -> upToDateCacheFile (embeddedImagePath config path) (fileLastTouch f)
           >>= maybe (return sizes) staleSizes

-- | Generate a preview for an image.
--
-- In this context, a preview is a smaller version of an image, for
-- faster/optimised use on a lower-powered device (mobile, etc.). It
-- is done using imagemagick's convert tool.
--
-- TODO: add loging of failures.
-- TODO: improve path manipulation \/ concatenation.
-- The decoder is passed explicitly to convert, since otherwise
-- ImageMagick picks it based on the file contents, e.g. running a
-- PostScript or SVG document named @photo.jpg@ as such. If no decoder
-- is known for the file (the 'Left' case), the preview can't be built.
--
-- The orientation is the one of the picture, as read by the scan; it is
-- written into the previews that would lose it (see
-- 'previewNeedsOrientation').
loadCachedOrBuild :: ToolLimits -> Config -> FilePath -> FilePath -> Either Text String
                  -> Orientation -> MimeType -> Timestamp -> ImageSize
                  -> IO (Bool, MimeType, FilePath)
loadCachedOrBuild tools config origPath bytesPath decoder orientation mime mtime size = do
  let res = previewSizeFor config mime size
  case res of
    Nothing -> return (False, mime, bytesPath)
    Just res' -> do
      let fpath = scaledImagePath config origPath res'
          kind = previewFormatFor config res'
      -- Note: this calls getFileStatus not getSymbolicLinkStatus
      -- since this is a file, not a directory, so symlinks to
      -- somewhere else are OK-ish; we do not recurse into the target
      -- directory.
      needsGen <- cacheFileNeedsBuild fpath mtime
      when needsGen $ do
        decoder' <- either (throwIO . ImageError) return decoder
        let tag = if previewNeedsOrientation kind decoder'
                    then Just orientation
                    else Nothing
        buildPreviewFile tools config fpath bytesPath tag
          =<< convertProcess config (previewArgs kind decoder' res')
      return (needsGen, previewMimeType, fpath)

-- | Builds a preview into the given cache file, running the given tool
-- with the picture as its standard input, and its standard output going
-- to a temporary file (see 'previewArgs').
--
-- The tool's slot is taken first (see 'withToolSlot'), so that the
-- builds waiting for one hold neither the temporary file nor the
-- picture open.
--
-- The temporary file is moved in place only if the tool succeeded and
-- the file starts with the JPEG signature (see 'checkPreviewImage'): a
-- failed, empty or partial preview must not be served. If the tool
-- fails, or its preview is refused, its error output is added to the
-- error.
--
-- If an orientation is given, it is then written into the preview, if
-- it has none, by exiftool, in the same slot (see 'copyOrientation'
-- and 'previewNeedsOrientation').
--
-- All failures are thrown as an 'ImageError', which is what the
-- callers expect: any other exception (e.g. if the temporary file
-- can't be created, as the picture's name is too long once the cache
-- ending is added) would fail the request, or stop the rendering of
-- all the other pictures (see 'toImageError').
buildPreviewFile :: ToolLimits -> Config
                 -> FilePath  -- ^ The cache file to build.
                 -> FilePath  -- ^ The picture.
                 -> Maybe Orientation  -- ^ The orientation to write, if any.
                 -> ProcessConfig stdin stdout stderr  -- ^ The tool.
                 -> IO ()
buildPreviewFile tools config fpath input tag pconfig =
  either (throwIO . toImageError) return =<<
  tryAny (withToolSlot tools $ \slot -> writeViaTempFile config fpath $ \tmpPath -> do
    let openInput = openRegularFile input `catchIO`
          (throwIO . ImageError . sformat ("Cannot read the image to scale: " % shown))
    (exitCode, err) <- either (throwIO . ImageError) return =<<
      bracket openInput System.IO.hClose (\h ->
        runToolToFile slot tmpPath (setStdin (useHandleOpen h) pconfig))
    let output = Text.strip $ decodeToolOutput err
        withOutput msg | Text.null output = msg
                       | otherwise = msg <> ": " <> output
    unless (exitCode == ExitSuccess) . throwIO . ImageError . withOutput $
      sformat ("convert failed (" % shown % ")") exitCode
    checkPreviewFile tmpPath >>= either (throwIO . ImageError . withOutput) return
    forM_ tag $ \orientation -> copyOrientation slot orientation tmpPath)

-- | Whether a preview must get the orientation of its picture written
-- into it, as it would otherwise lose it.
--
-- Only scaled previews of TIFF files do: their orientation is a tag of
-- the TIFF file itself, not EXIF data, and ImageMagick doesn't write it
-- into the JPEG, nor apply it to the pixels, so browsers would show the
-- preview on its side. The other pictures keep theirs: ImageMagick 7
-- copies the EXIF data of JPEG, PNG and WebP files (with its
-- orientation) into their previews (ImageMagick 6 doesn't for PNG and
-- WebP files, which isn't worked around), and HEIF decoders turn the
-- pixels; the previews extracted from raw files already got the
-- orientation (see 'extractEmbedded'). Thumbnails aren't tagged, as
-- they are turned instead (see 'previewArgs'), which works for TIFF
-- files too.
--
-- The decoder is the ImageMagick one used for the picture (see
-- 'imageDecoder'), named in any case.
previewNeedsOrientation :: PreviewFormat -> String -> Bool
previewNeedsOrientation PreviewScaled decoder =
  toLower decoder `elem` ["tiff", "tif", "tiff64", "ptif"]
previewNeedsOrientation PreviewThumbnail _ = False

-- | Opens a regular file for reading, refusing anything else.
--
-- The file is opened without waiting: opening a pipe for reading would
-- otherwise wait for a writer, with no time limit (e.g. if a picture
-- was replaced by one after the scan). Its type is then checked on the
-- open file itself, so that it can't be replaced in between.
--
-- The handle is in binary mode, as 'fdToHandle' makes it. Asynchronous
-- exceptions are masked throughout, so that the file descriptor is
-- closed exactly once: here if the handle wasn't made, and otherwise by
-- the handle, which owns it. (Opening and checking the file are system
-- calls, which can't be interrupted anyway, and don't wait.)
openRegularFile :: FilePath -> IO System.IO.Handle
openRegularFile path = mask_ $ do
  fd <- openFd path ReadOnly defaultFileFlags { nonBlock = True, cloexec = True }
  (do status <- getFdStatus fd
      unless (isRegularFile status) . throwIO $
        mkIOError userErrorType "" Nothing (Just path)
          `ioeSetErrorString` "not a regular file"
      fdToHandle fd) `onException` closeFd fd

-- | The kinds of previews built by convert, both JPEG images scaled
-- down (never enlarged), keeping the picture's shape: they differ in
-- how they are built (see 'previewArgs').
data PreviewFormat
  = PreviewThumbnail  -- ^ A thumbnail, for the lists of pictures: built
                      -- quickly, turned upright, without metadata.
  | PreviewScaled     -- ^ A scaled-down image, for browsing and viewing.
  deriving (Show, Eq)

-- | The ImageMagick coder for the previews' output.
--
-- This is the canonical coder name, as the ImageMagick policy lists
-- them: ImageMagick 6 checks the name as given, so e.g. @jpg@ would be
-- refused by a policy allowing only @JPEG@.
previewCoder :: String
previewCoder = "jpeg"

-- | The MIME type of the previews.
previewMimeType :: MimeType
previewMimeType = "image/jpeg"

-- | The convert arguments for building a preview, reading the picture
-- from the standard input, and writing the preview to the standard
-- output (see 'buildPreviewFile').
--
-- Only the first image of the input is used (the @[0]@): files can
-- hold several (e.g. the pages of a TIFF, the frames of an animated
-- WebP, or the images of a HEIC file, which ImageMagick returns with
-- the primary image first), and convert would otherwise try to write
-- each of them, to numbered files. (For an animated WebP, ImageMagick
-- still decodes all the frames, so the policy must not limit how many
-- images it reads from a file; see config\/magick\/policy.xml.)
--
-- No path is named on the command line, so that convert has none to
-- interpret: it expands format specifiers in file names (e.g. the @%d@
-- of a picture named @100%d.jpg@, or of a folder name), in the output
-- name, and, once an image is selected, in the input name too; and
-- for several images, it writes numbered files next to the output file
-- it was given, not that file. Telling it to use the names as given
-- (@filename:literal@) is no fix, as ImageMagick 7.1.2 then also takes
-- the @[0]@ as part of the name.
--
-- The standard input and output are named as @\/dev\/fd\/0@ and
-- @\/dev\/fd\/1@, which convert opens as ordinary files. Not @-@: with
-- it, convert first copies the whole input to a temporary file (left
-- behind if it is killed). The output must be a file, not a pipe, to
-- which convert fails to write. @\/dev\/stdout@ would work too, but was
-- seen as a regular file, not a link, in a container whose
-- @\/dev\/fd@ was fine. systemd's @PrivateDevices@ keeps @\/dev\/fd@.
--
-- Thumbnails are built by @-thumbnail@: a resize made for small
-- images, which first samples a large picture down cheaply, and drops
-- its metadata profiles (EXIF, XMP, IPTC), keeping its colour profile.
-- They are shown many at a time, in the lists of pictures, so they
-- should be small. It also records the name of its input in the
-- thumbnail (its @Thumb::URI@ property, which a JPEG image doesn't
-- hold anyway); here, it only names @\/dev\/fd\/0@, but it is
-- removed, as it would disclose the picture's path to anyone who can
-- see the thumbnails if a path were ever given and written.
--
-- Thumbnails get a fixed quality, 92: without one, ImageMagick uses the
-- estimated quality of a JPEG picture, as for the scaled previews, and
-- below 90, it also halves the resolution of the colours (which a JPEG
-- picture's thumbnail takes from the picture instead). They keep the
-- picture's shape: the lists show them in a box of their own, which
-- crops or fits them (see the style sheet). A picture's transparent
-- areas lose their transparency, as JPEG images have none (as in the
-- scaled previews): they come out black if the picture is scaled down,
-- and otherwise in the colour stored under them.
--
-- @-thumbnail@ also drops the picture's EXIF profile, the binary data
-- with the orientation by which browsers turn an image, so thumbnails
-- are turned by @-auto-orient@; scaled previews keep it, and are turned
-- by the browser (those of TIFF files, whose orientation ImageMagick
-- doesn't carry over, get it written once built, see
-- 'previewNeedsOrientation'). Thumbnails are turned once scaled down,
-- which is much faster than turning the whole picture: ImageMagick
-- keeps the image's orientation (read from the profile, or the TIFF
-- tag) after dropping the profile.
previewArgs :: PreviewFormat  -- ^ The kind of preview.
            -> String         -- ^ The decoder for the input.
            -> Int            -- ^ The size to scale down to (if larger).
            -> [String]
previewArgs kind decoder size =
  [decoder ++ ":/dev/fd/0[0]"] ++ operators ++ [previewCoder ++ ":/dev/fd/1"]
  where geom = show size ++ "x" ++ show size ++ ">"
        operators = case kind of
          PreviewThumbnail -> ["-thumbnail", geom, "-auto-orient",
                               "+set", "Thumb::URI", "-quality", "92"]
          PreviewScaled    -> ["-resize", geom]

-- | Checks a preview written by convert, from its first bytes.
--
-- A safeguard: convert has been seen to succeed without writing the
-- file it was given (for several images, before only the first was
-- used, see 'previewArgs'); an empty preview, or one that doesn't
-- start with the signature of the format it is served as, must not be
-- cached.
checkPreviewImage :: LByteString  -- ^ The preview's first bytes (as many
                                  -- as 'jpegMagic' has, or all of them
                                  -- if it is shorter).
                  -> Either Text ()
checkPreviewImage start
  | BSL.null start = Left "Building the preview produced no image"
  | not (jpegMagic `BSL.isPrefixOf` start) =
      Left $ sformat ("Building the preview produced something other than a " %
                      string % " image") (toUpper previewCoder)
  | otherwise = Right ()

-- | Checks the preview written by convert to the given file (see
-- 'checkPreviewImage').
checkPreviewFile :: FilePath -> IO (Either Text ())
checkPreviewFile path =
  checkPreviewImage . snd <$> readFileStart path (BSL.length jpegMagic)

-- | The 'ImageError' for a failure to build a cache file: the exception
-- itself if it is one, or else the exception, shown after \"Failed to
-- write the cache file: \" (e.g. if the temporary file couldn't be
-- created).
toImageError :: SomeException -> ImageError
toImageError e =
  fromMaybe (ImageError $ sformat ("Failed to write the cache file: " % shown) e)
            (fromException e)

-- | Runs an action writing a cache file, returning the message of its
-- failure, if any (see 'toImageError').
--
-- Only synchronous exceptions are caught ('tryAny'), so that e.g. a
-- cancelled request still stops the action.
tryImageError :: IO () -> IO (Either Text ())
tryImageError action = do
  result <- tryAny action
  return $ case result of
    Left e -> Left $ case toImageError e of
      ImageError msg   -> msg
      ImageNotViewable -> "The image is not viewable"
    Right () -> Right ()

-- | Returns the size of a file and its first bytes: the given number of
-- them, or the whole file if it is shorter.
readFileStart :: FilePath -> Int64 -> IO (Integer, LByteString)
readFileStart path n =
  System.IO.withBinaryFile path System.IO.ReadMode $ \h ->
    (,) <$> System.IO.hFileSize h
        <*> (fromStrict <$> BS.hGet h (fromIntegral n))

-- | Creates a cache file by writing it to a temporary file in the
-- cache's temporary directory (see 'cacheTempDir'), then renaming it to
-- its final name, so that the file only appears once fully written.
-- Both directories are created first, if needed; as the file is
-- renamed, it must be on the cache directory's filesystem.
--
-- The temporary file is named after the start of the file's name (its
-- first 50 characters, at most 200 bytes), which shows what is being
-- written, while leaving room for the random part added to it: with
-- the whole name, a file whose name is valid, but near the length
-- limit, couldn't be written.
--
-- If the writing action fails, the temporary file is removed, and the
-- exception is rethrown. The file gets the default permissions (subject
-- to the umask), as a newly created file would; if it replaces an
-- existing file, it does not keep that file's permissions (the cache
-- files are all created by this code, so they have the default ones).
--
-- A file whose name is too long for the file system (see
-- 'isNameTooLongError') fails with an 'ImageError' before the writing
-- action runs: renaming the temporary file would fail only once the
-- tool writing it had finished, each time the file is asked for (e.g.
-- at each scan's rendering).
writeViaTempFile :: Config -> FilePath -> (FilePath -> IO ()) -> IO ()
writeViaTempFile config path write = do
  let (dir, name) = splitFileName path
  createDirectoryIfMissing True dir
  -- Checked once the directory exists: before, looking up the file
  -- finds its directory missing, before its name is checked.
  existing <- tryIO $ getSymbolicLinkStatus path
  case existing of
    Left e | isNameTooLongError e -> throwIO . ImageError $ cacheNameTooLongMessage path
    _ -> return ()
  tmpDir <- createCacheTempDir config
  bracketOnError
    (do (tmpPath, h) <- System.IO.openTempFileWithDefaultPermissions tmpDir
                          (take 50 name ++ ".tmp")
        System.IO.hClose h
        return tmpPath)
    (void . tryIO . removeFile)
    (\tmpPath -> write tmpPath >> renameFile tmpPath path)

-- | Why a cache file can't be written when its name is too long (see
-- 'writeViaTempFile'), naming the cache file.
cacheNameTooLongMessage :: FilePath -> Text
cacheNameTooLongMessage =
  sformat ("The name of the cache file " % string % " is too long " %
           "(see 'Known limitations' in the manual)")

-- | Builds the process configuration for running ImageMagick's convert.
--
-- If a policy directory is configured, ImageMagick is pointed to it via
-- the MAGICK_CONFIGURE_PATH environment variable. convert gets none of
-- Corydalis' other open files.
convertProcess :: Config -> [String] -> IO (ProcessConfig () () ())
convertProcess config args = do
  let pconfig = setCloseFds True $ proc "convert" args
      var = "MAGICK_CONFIGURE_PATH"
  case cfgMagickPolicyDir config of
    Nothing -> return pconfig
    Just dir -> do
      env <- System.Environment.getEnvironment
      return $ setEnv ((var, dir) : filter ((/= var) . fst) env) pconfig

-- | Checks that ImageMagick uses the configured policy.
--
-- ImageMagick silently ignores a policy it can't find, so this checks
-- that the policy file exists, and that ImageMagick lists it among the
-- policies it loaded. Without a configured policy directory, there is
-- nothing to check.
checkMagickPolicy :: Config -> IO (Either Text ())
checkMagickPolicy config =
  case cfgMagickPolicyDir config of
    Nothing -> return $ Right ()
    Just dir -> do
      let policyFile = dir </> "policy.xml"
          failWith = return . Left
      found <- doesFileExist policyFile
      if not found
        then failWith $ sformat ("ImageMagick policy file " % string % " not found") policyFile
        else do
          expected <- canonicalizePath policyFile
          pconfig <- convertProcess config ["-list", "policy"]
          result <- readToolProcess pconfig
          case result of
            Left msg -> failWith msg
            Right (ExitSuccess, out, _) -> do
              let loaded = [ Text.unpack (Text.strip path)
                           | line <- Text.lines (decodeToolOutput out)
                           , Just path <- [Text.stripPrefix "Path:" (Text.strip line)] ]
              loaded' <- mapM canonicalizePath loaded
              return $ if expected `elem` loaded'
                then Right ()
                else Left $ sformat ("ImageMagick did not load the policy file " % string) policyFile
            Right (_, out, err) ->
              failWith $ "Failed to list the ImageMagick policies: " <>
                decodeToolOutput (err `BSL.append` out)

-- | Ordered list of tags that represent embedded images.
previewTags :: [String]
previewTags = ["JpgFromRaw", "PreviewImage"]

-- | Minimum thumbnail size to consider it a valid image.
minImageSize :: Int64
minImageSize = 512

-- | The bytes every JPEG image starts with.
--
-- A JPEG stream must start with the start of image (SOI) marker, @FF
-- D8@, followed by another marker (e.g. an application or table
-- segment); all markers, and the fill bytes allowed before them, start
-- with @FF@.
jpegMagic :: LByteString
jpegMagic = BSL.pack [0xFF, 0xD8, 0xFF]

-- | Checks the result of extracting an embedded image with exiftool.
--
-- Succeeds if the extraction succeeded, and the image is a JPEG large
-- enough to be a real image. Exiftool already checks this for most,
-- but not all, embedded images it knows about. Note that exiftool
-- succeeds, without any output, if the image doesn't have the
-- requested embedded image.
checkEmbeddedImage :: String       -- ^ The embedded image's tag.
                   -> ExitCode     -- ^ Exiftool's exit code.
                   -> Int64        -- ^ The image's size.
                   -> LByteString  -- ^ The image's first bytes (at least
                                   -- as many as 'jpegMagic' has).
                   -> LByteString  -- ^ Exiftool's error output.
                   -> Either Text ()
checkEmbeddedImage tag exitCode size start err
  | exitCode /= ExitSuccess =
      Left $ sformat ("Failed to extract the embedded image " % string % " (" %
                      shown % "): " % stext) tag exitCode (decodeToolOutput err)
  | size == 0 =
      Left $ sformat ("No embedded image " % string % " found") tag
  | size < minImageSize =
      Left $ sformat ("The embedded image " % string % " is too small (" % int %
                      " bytes)") tag size
  | not (jpegMagic `BSL.isPrefixOf` start) =
      Left $ sformat ("The embedded image " % string % " is not a JPEG") tag
  | otherwise = Right ()

-- | The exiftool arguments for extracting the given embedded image.
--
-- The path comes after @--@, so that it is never taken as an option,
-- even if it starts with a dash (the paths we pass are absolute, but
-- this makes it independent of that, as for the scan).
embeddedArgs :: String -> FilePath -> [String]
embeddedArgs tag path = ["-b", "-" ++ tag, "--", path]

-- | The exiftool arguments for giving an image extracted from a file,
-- or a preview of it, the orientation of that file, if it has none of
-- its own; nothing for the normal orientation, which an image without
-- one already has.
--
-- Cameras usually write the orientation of a raw picture only in the
-- raw file, not in the preview embedded in it, whose pixels are as the
-- sensor saw them. Browsers rotate an image by its own orientation
-- only, so without this the previews of pictures taken upright were
-- shown on their side; the same goes for the scaled previews of TIFF
-- files (see 'previewNeedsOrientation'). A preview with an orientation
-- of its own is left as it is (exiftool's exit code is then 2, see
-- 'checkOrientationCopy').
--
-- The orientation is the one the scan read from the file (see
-- 'copyOrientation'), written as a value: the file is not given to
-- exiftool's @-TagsFromFile@, which takes its argument as a pattern if
-- it holds anything like a format code (e.g. the @%d@ of a folder
-- named @100%d@), with no way to escape it, and then fails to read the
-- file while still exiting with success.
--
-- Only the orientation of the main image (in the @IFD0@ group) is
-- checked and written: the one browsers use. A preview can hold a
-- thumbnail of its own, with an orientation (in @IFD1@) that plain
-- @Orientation@ would also match.
--
-- The image is overwritten in place: it is the temporary file of the
-- extraction (see 'extractEmbedded') or of the preview (see
-- 'buildPreviewFile'), not yet in the cache. It comes after @--@, as in
-- 'embeddedArgs'.
orientationArgs :: Orientation  -- ^ The orientation of the file.
                -> FilePath     -- ^ The extracted image, or preview.
                -> Maybe [String]
orientationArgs OrientationTopLeft _ = Nothing
orientationArgs orientation image = Just
  [ "-if", "not defined $IFD0:Orientation"
    -- The constructors are in the order of the EXIF values, from 1.
  , "-IFD0:Orientation#=" ++ show (fromEnum orientation + 1)
  , "-overwrite_original"
  , "--", image
  ]

-- | Checks the result of 'orientationArgs': success, or exit code 2,
-- which exiftool uses when the file didn't meet the @-if@ condition
-- (the image already had an orientation).
checkOrientationCopy :: ExitCode
                     -> LByteString  -- ^ Exiftool's output (both streams).
                     -> Either Text ()
checkOrientationCopy exitCode output
  | exitCode == ExitSuccess || exitCode == ExitFailure 2 = Right ()
  | otherwise =
      Left $ sformat ("Failed to set the orientation of the image (" %
                      shown % "): " % stext) exitCode (decodeToolOutput output)

-- | Gives an extracted image, or a preview, the orientation of its
-- file, if it has none (see 'orientationArgs').
--
-- The orientation is the one in the file's exif data, as read by the
-- scan: the file isn't read again for it. (If the scan couldn't parse
-- the file's exif data, it has the normal orientation, as everywhere
-- else in the application.)
--
-- Exiftool rewrites the image through a file of its own, named after
-- it, which is removed here if exiftool didn't (e.g. if it was killed
-- on a timeout), as 'writeViaTempFile' only removes the image itself.
copyOrientation :: ToolSlot
                -> Orientation  -- ^ The orientation of the file.
                -> FilePath     -- ^ The extracted image, or preview.
                -> IO ()
copyOrientation slot orientation image =
  forM_ (orientationArgs orientation image) $ \args -> do
    ran <- runTool slot (exifToolProcess args)
             `finally` void (tryIO (removeFile (image ++ "_exiftool_tmp")))
    (exitCode, out, err) <- either (throwIO . ImageError) return ran
    either (throwIO . ImageError) return $
      checkOrientationCopy exitCode (err `BSL.append` out)

-- | Extracts and saves the first valid image embedded in a file, of
-- the given tags, tried in order.
--
-- The extracted image is required to be a JPEG, otherwise it is not
-- saved, and the next tag is tried; if none gives one, the errors of
-- all of them are returned. A previously extracted image is reused,
-- unless it is older than the given time of the source file (its last
-- change, see 'fileLastTouch'). The image gets the given orientation
-- of the file, if it has none (see 'copyOrientation').
--
-- All the tags are tried in one tool slot, so that they share its time
-- limit (see 'withToolSlot'): after a tag's extraction was stopped at
-- the end of the limit, the next ones aren't tried. Once the slot is
-- taken, the extracted image is checked again: another request may
-- have extracted it while this one waited for the slot, and it would
-- otherwise be extracted again, also making the previews just built
-- from it look older than it (see 'loadCachedOrBuild').
extractEmbedded :: ToolLimits -> Config -> FilePath -> Orientation -> Timestamp
                -> [String]  -- ^ The tags of the embedded images.
                -> IO (Either Text (MimeType, FilePath))
extractEmbedded tools config path orientation mtime tags = do
  let outputPath = embeddedImagePath config path
      goodRet = ("image/jpeg", outputPath)
  needsBuild <- cacheFileNeedsBuild outputPath mtime
  if needsBuild
    then fmap (const goodRet) <$> withToolSlot tools (\slot -> do
      stillNeeded <- cacheFileNeedsBuild outputPath mtime
      if stillNeeded
        then tryTags slot outputPath tags []
        else return $ Right ())
    else
      return $ Right goodRet
  where
    tryTags _ _ [] errors = return . Left $ case reverse errors of
      []        -> "No tags available"
      [(_, e)]  -> e
      errors'   -> Text.intercalate "; " [ pack tag <> ": " <> e | (tag, e) <- errors' ]
    tryTags slot outputPath (tag:rest) errors =
      extractTag slot outputPath tag >>=
        either (\e -> tryTags slot outputPath rest ((tag, e):errors))
               (return . Right)
    -- Exiftool writes the image straight to a temporary file, moved in
    -- place only if it is a valid image, with the orientation of the
    -- file (see 'copyOrientation'); otherwise, or if the extraction is
    -- interrupted, it is removed, so that no partial, invalid or
    -- unrotated image is served as the preview.
    extractTag slot outputPath tag = tryImageError .
      writeViaTempFile config outputPath $ \tmpPath -> do
        ran <- runToolToFile slot tmpPath (exifToolProcess (embeddedArgs tag path))
        (exitCode, err) <- either (throwIO . ImageError) return ran
        (size, start) <- readFileStart tmpPath (BSL.length jpegMagic)
        either (throwIO . ImageError) return $
          checkEmbeddedImage tag exitCode (fromIntegral size) start err
        copyOrientation slot orientation tmpPath

-- | Extract the first valid thumbnail from an image (see
-- 'extractEmbedded').
bestEmbedded :: ToolLimits -> Config -> FilePath -> Orientation -> Timestamp
             -> IO (Either Text (MimeType, FilePath))
bestEmbedded tools config path orientation mtime =
  extractEmbedded tools config path orientation mtime previewTags

-- | Checks is a file is directly viewable.
viewableAsIs :: ShortText -> Config -> Bool
viewableAsIs (TS.toText -> path) (cfgViewableImages -> exts)  =
  any (`Text.isSuffixOf` path) exts

-- | The ffmpeg arguments for extracting the first frame of a movie, as
-- a JPEG.
--
-- The demuxer is passed explicitly, since otherwise ffmpeg guesses the
-- format from the file contents, and some formats (e.g. playlists, or
-- concat scripts) make it read other files; it also only reads local
-- files, and the "file:" prefix ensures the path is read as a file
-- name, even if it contains a colon.
firstFrameArgs :: String    -- ^ The demuxer (see 'movieDemuxer').
               -> FilePath  -- ^ The movie.
               -> FilePath  -- ^ The output file.
               -> [String]
firstFrameArgs demuxer path output = [
  "-nostdin",
  -- Only errors in its output, which is shown when the extraction
  -- fails: by default, ffmpeg also writes its banner, the details of
  -- the streams, and its progress.
  "-loglevel", "error",
  "-y",
  "-protocol_whitelist", "file",
  "-f", demuxer,
  "-i", "file:" ++ path,
  "-r", "1",
  "-frames", "1",
  "-f", "image2",
  -- Use the output name as given, not as a pattern (e.g. if it
  -- contains '%').
  "-update", "1",
  -- The output file has no extension, so ffmpeg would use the default
  -- codec of the muxer, which happens to be mjpeg; set it explicitly
  -- instead.
  "-c:v", "mjpeg",
  output
  ]

-- | Extracts and saves the first frame from a movie, as a JPEG.
--
-- As for embedded images, a previously extracted frame is reused,
-- unless it is older than the given time of the movie.
extractFirstFrame :: ToolLimits -> Config -> FilePath -> Timestamp
                  -> IO (Either Text (MimeType, FilePath))
extractFirstFrame tools config path mtime =
  case movieDemuxer config path of
    Left msg -> return $ Left msg
    Right demuxer -> do
      let outputPath = embeddedImagePath config path
          mime = "image/jpeg"
          goodRet = Right (mime, outputPath)
      needsBuild <- cacheFileNeedsBuild outputPath mtime
      if needsBuild
        then do
          -- ffmpeg can leave a partial file behind when it fails (or is
          -- interrupted), so it writes to a temporary file, moved in
          -- place only on success.
          result <- tryImageError . withToolSlot tools $ \slot ->
            writeViaTempFile config outputPath $ \tmpPath -> do
              let pconfig =
                    setStdin closed
                    . setCloseFds True
                    $ proc "ffmpeg" (firstFrameArgs demuxer path tmpPath)
              ran <- runTool slot pconfig
              case ran of
                Left msg -> throwIO $ ImageError msg
                Right (exitCode, out, err) ->
                  unless (exitCode == ExitSuccess) .
                    throwIO . ImageError . decodeToolOutput $ out `BSL.append` err
          return (const goodRet =<< result)
        else
          return goodRet

-- | Compute a presumed jpeg's mime type.
jpegMimeType :: File -> MimeType
jpegMimeType = fileMimeType "image/jpeg"

-- | The ImageMagick decoder for a file, based on its extension.
imageDecoder :: Config -> FilePath -> Either Text String
imageDecoder config path =
  let ext = Text.toLower . Text.pack . drop 1 . takeExtension $ path
  in case lookup ext (cfgImageDecoders config) of
       Just decoder -> Right (Text.unpack decoder)
       Nothing -> Left $ sformat ("No image decoder configured for extension '" % stext %
                                  "' (see the imagedecoders setting)") ext

-- | The ffmpeg demuxer for a movie, based on its extension.
movieDemuxer :: Config -> FilePath -> Either Text String
movieDemuxer config path =
  let ext = Text.toLower . Text.pack . drop 1 . takeExtension $ path
  in case lookup ext (cfgMovieDemuxers config) of
       Just demuxer -> Right (Text.unpack demuxer)
       Nothing -> Left $ sformat ("No movie demuxer configured for extension '" % stext %
                                  "' (see the moviedemuxers setting)") ext

-- | The ImageMagick decoder for images extracted by Corydalis.
--
-- Both embedded previews and movie frames are extracted as JPEGs.
extractedDecoder :: Either Text String
extractedDecoder = Right "jpeg"

-- | Select best movie for an image.
bestMovie :: Image -> Maybe File
bestMovie img =
  case imgMovs img of
    m:_ -> Just m
    _   -> imgMasterMov img

-- | Ensures that a file can be read, i.e. it's still within the
-- configured picture directories, without symbolic links.
--
-- The scan skips symbolic links, but a file could have been replaced
-- by one (or one of its parent directories) since then.
--
-- The error shown to users is generic, since a rescan fixes it (the
-- file is then either used normally, or skipped and listed as a scan
-- error); the exact reason is logged.
ensureStorageFile :: LogFn -> Config -> File -> IO ()
ensureStorageFile logfn config =
  ensureStorageFileWith (isCanonicalStoragePath config) logfn

-- | Checks a file as 'ensureStorageFile' does, but with the given check
-- of its path (e.g. one with the configured directories resolved
-- beforehand, see 'isCanonicalStoragePathIn').
ensureStorageFileWith :: (FilePath -> IO Bool) -> LogFn -> File -> IO ()
ensureStorageFileWith isCanonical logfn f = do
  let path = fileFullPath f
  ok <- isCanonical path
  unless ok $ do
    logfn LevelWarn $ "File " <> toLogStr path <> " has changed since " <>
      "the last scan: it is no longer within the picture folders, or its " <>
      "path now contains a symbolic link"
    throwIO $ ImageError
      "The file has changed since the last scan; a rescan will update it."

-- | The processed file of an image, if it has one (the first, if
-- several). A file of a processed type in a source directory, with no
-- raw file next to it, counts too: it needs no processing.
imageProcessedFile :: Image -> Maybe File
imageProcessedFile img
  | j:_ <- imgJpegPath img         = Just j
  | flagsSoftMaster (imgFlags img) = imgRawPath img
  | otherwise                      = Nothing

-- | How the viewable version of an image is obtained from its file
-- (see 'imageViewSource').
data ViewKind
  = ViewAsIs     -- ^ The file itself (a JPEG, or a viewable raw file).
  | ViewEmbedded -- ^ A preview embedded in the (raw) file.
  | ViewMovie    -- ^ A movie's embedded preview, or else its first frame.
  deriving (Show, Eq)

-- | The file an image is viewed from, and how its viewable version is
-- obtained from it: a processed file is used directly; for a raw file,
-- its embedded preview is extracted (unless browsers can show it as it
-- is); for a movie, its embedded preview or first frame.
--
-- This only picks the file; 'getViewableVersion' does the extraction,
-- and 'imagePendingSizes' only checks what it would need.
imageViewSource :: Config -> Image -> Maybe (File, ViewKind)
imageViewSource config img
  | Just j <- imageProcessedFile img = Just (j, ViewAsIs)
  | Just r <- imgRawPath img =
      Just (r, if fileName r `viewableAsIs` config then ViewAsIs else ViewEmbedded)
  | Just m <- bestMovie img = Just (m, ViewMovie)
  | otherwise = Nothing

-- | Returns a viewable version of an image (see 'imageViewSource'),
-- extracting it if needed. Also returns the ImageMagick decoder to use
-- for the viewable file.
getViewableVersion :: ToolLimits -> LogFn -> Config -> Image
                   -> IO (File, FilePath, Either Text String, MimeType, Timestamp)
getViewableVersion tools logfn config img = do
  (f, kind) <- maybe (throwIO ImageNotViewable) return $ imageViewSource config img
  ensureStorageFile logfn config f
  let path = fileFullPath f
      orientation = exifOrientation (fileExif f)
      extracted = either (throwIO . ImageError) $ \(mime, epath) -> do
        -- The file can disappear meanwhile (e.g. removed from the cache
        -- directory by hand): a failure for this image only.
        mtime <- either (const . throwIO $ ImageError "The extracted preview can't be read") return
                   =<< tryIO (filePathModified epath)
        return (f, epath, extractedDecoder, mime, mtime)
  case kind of
    ViewAsIs ->
      return (f, path, imageDecoder config path, jpegMimeType f, fileLastTouch f)
    ViewEmbedded ->
      extracted =<< bestEmbedded tools config path orientation (fileLastTouch f)
    ViewMovie -> do
      embedded <- bestEmbedded tools config path orientation (fileLastTouch f)
      extracted =<< case embedded of
        Left _  -> extractFirstFrame tools config path (fileLastTouch f)
        Right e -> return (Right e)

-- | Return the path (on the filesystem) to a specific size rendering of an image.
--
-- If there was no specific size requested, return the path to an
-- unscaled variant. If a size was requested, return the smallest
-- rendering at a size larger-or-equal than the requested one, or above
-- them all, the unscaled variant if browsers show it (see
-- 'previewSizeFor').
--
-- In case the image requested doesn't already have a valid jpeg
-- variant, try to extract an embedded preview from one of the raw
-- files, and use that as substitute full-size version, before scaling
-- down (as needed).
--
-- TODO: handle and meaningfully return errors.
imageAtRes :: ToolLimits -> LogFn -> Config -> Image -> Maybe ImageSize -> IO (Either ImageError (Bool, MimeType, FilePath))
imageAtRes tools logfn config img size = try $ do
  (origFile, path, decoder, mime, mtime) <- getViewableVersion tools logfn config img
  case size of
    Nothing -> return (False, mime, path)
    Just s  -> loadCachedOrBuild tools config (fileFullPath origFile) path decoder
                 (exifOrientation (fileExif origFile)) mime mtime s

-- | Returns the movie file to serve for an image, after checking that
-- it can be read (see 'ensureStorageFile').
movieToServe :: LogFn -> Config -> Image -> IO (Either ImageError File)
movieToServe logfn config img = try $
  case bestMovie img of
    Just f  -> f <$ ensureStorageFile logfn config f
    Nothing -> throwIO ImageNotViewable

-- | The width and height at which a browser shows an image, if
-- known: the dimensions of the file to view, swapped if its
-- orientation turns it on its side. The image grid shows the previews
-- directly, as images; the previews keep the orientation of the
-- picture as metadata, and browsers apply it to an image they show.
--
-- This is only a good guess, good enough to lay out a page before the
-- pictures load: what is actually shown can be a preview embedded in a
-- raw file, with its own dimensions and orientation. An image with
-- only a movie has no file to view, so no known size.
--
-- Both dimensions are positive, so that the size has an aspect ratio.
-- The exif reader already drops other values; this covers exif data
-- not built by it (e.g. by hand, as tests do).
displaySizeForImage :: Image -> Maybe (Int, Int)
displaySizeForImage img = do
  exif <- fileExif <$> fileToView img
  width <- exifWidth exif
  height <- exifHeight exif
  guard $ width > 0 && height > 0
  return $ if orientationTurnsSideways (exifOrientation exif)
             then (height, width)
             else (width, height)

fileToView :: Image -> Maybe File
fileToView img =
  case imgJpegPath img of
    f:_ -> Just f
    []  -> imgRawPath img
