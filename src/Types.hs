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

{-# LANGUAGE BangPatterns               #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE NoImplicitPrelude          #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE RecordWildCards            #-}

module Types ( Config(..)
             , defaultImageDecoders
             , defaultMaxFolderDepth
             , defaultMaxRangeSize
             , parseImageDecoders
             , defaultMovieDemuxers
             , safeMovieDemuxers
             , parseMovieDemuxers
             , Regex
             , reRegex
             , reString
             , mkRegex
             , FolderClass(..)
             , showFolderClass
             , parseFolderClass
             , FlagScope(..)
             , ImageStatus(..)
             , showImageStatus
             , parseImageStatus
             , ImageShape(..)
             , showImageShape
             , parseImageShape
             , ImageAspect(..)
             , showImageAspect
             , parseImageAspect
             , RoleName(..)
             , showRoleName
             , parseRoleName
             , ImageName(..)
             , JSDiffTime(..)
             , UrlParams
             , pathSep
             , LazyText
             , LogFn
             , ProgressError(..)
             , Progress(..)
             , pgTotal
             , pgNumErrors
             , pgWork
             , pgWorkRemaining
             , pgProgress
             , pgWorkProgress
             , incErrors
             , incNoop
             , incDone
             , incProgress
             , WorkStart(..)
             , WorkResults(..)
             , Context
             , ctxConfig
             , ctxRepo
             , ctxScanner
             , ctxScanProgress
             , ctxRenderProgress
             , ctxRenderCheckProgress
             , ctxCleanProgress
             , ctxSearchCache
             , ctxLogger
             , ctxRenderToolLimits
             , ctxScanToolLimits
             , newContext
             , ToolLimits(..)
             , defaultRenderToolTimeout
             , defaultScanToolTimeout
             , defaultToolSlots
             , newToolLimits
             , defaultSearchCacheSize
             , ViewMode(..)
             , FoldersView(..)
             , formatFoldersView
             , parseFoldersView
             , FolderView(..)
             , formatFolderView
             , parseFolderView
             , formatViewMode
             , parseViewMode
             , SymbolizedItem(..)
             , unknownSymbol
             , mkSymbolizedItem
             , deSymbolizeItem
             , deSymbolizeItem'
             , maybeDesymbolizeItem
             , maybeDesymbolizeItem'
             , lookupSymbolized
             , EventKind(..)
             , EventCategory(..)
             , categoryKeyword
             , categoryKinds
             , KindDef(..)
             , kindDef
             , eventKindKeyword
             , kindPhrase
             , isKeyword
             , readKindKeyword
             , readFileKind
             , dayToDayKeyword
             , Event(..)
             , EventCuration(..)
             , taggedEvent
             , curationFile
             , EventFileError(..)
             , EventDecl(..)
             , eventDeclYaml
             , curationFromDecl
             , EventHint(..)
             , hintKind
             ) where

import           Control.Applicative
import           Control.Concurrent.Async
import           Control.Concurrent.STM
import           Control.Concurrent.STM.TSem
import           GHC.Conc                   (numCapabilities)
import           Control.DeepSeq
import           Control.Monad
import           Data.Aeson
import           Data.Char                  (isAlphaNum, isAscii, isSpace)
import           Data.Data                  (Constr, Data (..), DataType,
                                             Fixity (Prefix), mkConstr,
                                             mkDataType)
import           Data.Default               (Default, def)
import           Data.Functor.Contravariant (contramap)
import qualified Data.Set                   as Set
import           Data.Store
import qualified Data.Text                  as Text
import qualified Data.Text.Lazy             as TextL
import           Data.Text.Short            (ShortText)
import qualified Data.Text.Short            as TS
import           Data.Time.Clock
import           Data.Time.LocalTime
import           Database.Persist.Sql       (PersistFieldSql)
import           Symbolize
import qualified Symbolize.Textual          as ST
import           System.FilePath            (isAbsolute, pathSeparator)
import           System.Log.FastLogger      (LogStr)
import           Text.Blaze                 (ToMarkup (..))
import qualified Text.Regex.TDFA            as TDFA
import           Yesod


-- Note: Can't import Import, cycle. So directly import ClassyPrelude.
import           ClassyPrelude
import           Compat.Orphans             ()
import qualified Data.YAML                  as HSY
import qualified Data.YAML.Event            as HSY (ScalarStyle (Plain))
import qualified Data.YAML.Schema           as HSY (schemaEncoderScalar,
                                                    setScalarStyle)
import qualified Data.YAML.Token            as HSY (Encoding (UTF8))

data Regex = Regex
    { reString :: Text
    , reRegex  :: TDFA.Regex
    }

mkRegex :: MonadFail m => Text -> m Regex
mkRegex txt =
  case TDFA.makeRegexM (Text.unpack txt) of
    Nothing -> fail $ "Invalid regex pattern: " <> Text.unpack txt
    Just r  -> return $ Regex txt r

instance Show Regex where
  show = show . reString

instance Eq Regex where
  (==) = (==) `on` reString

instance FromJSON Regex where
  parseJSON = withText "Regex" mkRegex

instance Store Regex where
  size = case (size::Size Text) of
           ConstSize n -> ConstSize n -- Unlikely :)
           VarSize f   -> VarSize (f . reString)
  poke = poke . reString
  peek = peek >>= mkRegex

-- | Describes a regex as its pattern, which is what 'Store' writes. It
-- is meant for the repository cache's format version (see
-- "Repository.Encoding"), not for generic traversals. The version
-- hashes the constructor's name and its field's type: if the 'Store'
-- instance changes, change one of them (or 'Repository.CacheRevision').
instance Data Regex where
  gfoldl k z r = z regexFromPattern `k` reString r
  gunfold k z _ = k (z regexFromPattern)
  toConstr _ = regexConstr
  dataTypeOf _ = regexDataType

-- | Rebuilds a regex from a pattern that is known to be valid.
regexFromPattern :: Text -> Regex
regexFromPattern txt =
  fromMaybe (error $ "Invalid regex pattern: " <> Text.unpack txt) (mkRegex txt)

regexConstr :: Constr
regexConstr = mkConstr regexDataType "Regex" [] Prefix

regexDataType :: DataType
regexDataType = mkDataType "Types.Regex" [regexConstr]

-- | Wrapper over NominalDiffTime so that we can add our FromJSON
-- instance without orphan instances warning (sigh).
newtype JSDiffTime = JSDiffTime NominalDiffTime
  deriving (Show, Eq)

instance FromJSON JSDiffTime where
  parseJSON = withScientific "JSDiffTime" $
    return . JSDiffTime . fromRational . toRational

-- | Helper for text version of 'pathSeparator'.
pathSep :: Text
pathSep = Text.singleton pathSeparator

-- | Type alias for readabiliy.
type LazyText = TextL.Text

data Config = Config
    { cfgSourceDirs      :: [FilePath]
    , cfgOutputDirs      :: [FilePath]
    , cfgBlacklistedDirs :: [FilePath]
    , cfgCacheDir        :: FilePath
    , cfgThumbnailSize   :: Int
    , cfgBrowsingSize    :: Maybe Int -- ^ The deprecated browsingsize
                                      -- setting, if given: only added to
                                      -- the automatic sizes, and reported
                                      -- (see "Settings").
    , cfgAutoImageSizes  :: Set Int
    , cfgOnDemandSizes   :: Set Int
    , cfgAllImageSizes   :: Set Int
    , cfgPageSize        :: Int
    , cfgRawExts         :: [FilePath]
    , cfgRawExtsSet      :: Set Text
    , cfgJpegExts        :: Set Text
    , cfgSidecarExts     :: Set Text
    , cfgOtherImgExts    :: [FilePath]
    , cfgMovieExts       :: Set Text
    , cfgAllMediaExts    :: Set Text  -- ^ Union of raw/jpeg/sidecar/movie extensions.
    , cfgDirRegex        :: Regex
    , cfgRangeRegex      :: Regex
    , cfgCopyRegex       :: Regex
    , cfgPeoplePrefix    :: Text
    , cfgIgnorePrefix    :: Text
    , cfgViewableImages  :: [Text]        -- ^ Images directly viewable in browser.
    , cfgImageDecoders   :: Map Text Text -- ^ ImageMagick decoder for each
                                          -- (lower-case) extension.
    , cfgMovieDemuxers   :: Map Text Text -- ^ ffmpeg demuxer for each
                                          -- (lower-case) extension.
    , cfgMagickPolicyDir :: Maybe FilePath -- ^ Directory holding the
                                           -- ImageMagick policy to use.
    , cfgMaxFolderDepth  :: Int  -- ^ How deep below a source or output
                                 -- directory picture folders are looked for.
    , cfgMaxRangeSize    :: Int  -- ^ The most names a composite image's
                                 -- range can have.
    } deriving (Eq, Show, Generic, Data)

instance Store Config

-- | Default ImageMagick decoders, by (lower-case) file extension.
defaultImageDecoders :: Map Text Text
defaultImageDecoders = mapFromList
  [ ("jpg",  "jpeg")
  , ("jpeg", "jpeg")
  , ("heic", "heic")
  , ("heif", "heic")
  , ("tif",  "tiff")
  , ("tiff", "tiff")
  , ("png",  "png")
  , ("webp", "webp")
  ]

-- | ImageMagick decoders that must not be used for pictures.
--
-- These interpret their input as a program or document, and can read
-- other files, run external tools, or access the network. This is only
-- a guard against configuration mistakes: the decoder names are also
-- restricted to plain names, and the ImageMagick policy is what
-- enforces the allowed set.
unsafeImageDecoders :: Set Text
unsafeImageDecoders = setFromList
  [ "ai", "epdf", "epi", "eps", "eps2", "eps3", "epsf", "epsi", "ept"
  , "ept2", "ept3", "pdf", "pdfa", "ps", "ps2", "ps3", "xps", "pcl"
  , "svg", "svgz", "msvg", "rsvg", "mvg", "msl", "text", "txt", "html"
  , "shtml", "url", "http", "https", "ftp", "file", "ephemeral"
  , "inline", "label", "caption", "pango", "show", "win", "x", "vid"
  ]

-- | Parses and validates a map from file extensions to the decoders
-- (or demuxers) of an external tool, given the name of the setting, a
-- description of the values, and whether a value may be used.
--
-- Extensions and values are case-insensitive, and stored lower-case.
-- Both must be plain names (ASCII letters and digits), so that they
-- can't be read by the tool as anything else (e.g. a file name or an
-- option).
parseExtensionMap :: MonadFail m
                  => String         -- ^ Name of the setting, for errors.
                  -> String         -- ^ What the values are, for errors.
                  -> (Text -> Bool) -- ^ Whether a value is allowed.
                  -> Map Text Text
                  -> m (Map Text Text)
parseExtensionMap setting what allowed entries = do
  let lowered = mapFromList . map (bimap Text.toLower Text.toLower) $
                  mapToList entries
      plainName t = not (Text.null t) && Text.all (\c -> isAscii c && isAlphaNum c) t
  when (length lowered /= length entries) $
    fail $ "Duplicate extensions (ignoring case) in " <> setting
  ClassyPrelude.forM_ (mapToList lowered) $ \(ext, value) -> do
    unless (plainName ext) $
      fail $ "Invalid extension in " <> setting <> ": " <> show ext
    unless (plainName value) $
      fail $ "Invalid " <> what <> " for extension " <> show ext <> ": " <> show value
    unless (allowed value) $
      fail $ "Unsafe " <> what <> " for extension " <> show ext <> ": " <> show value
  return lowered

-- | Checks that a directory (from the named setting) is an absolute
-- path.
--
-- The picture and cache directories must be absolute: relative ones
-- would depend on the current directory, which differs between the
-- server and the other tools reading the same settings (e.g. the
-- scanner), and their paths are stored, compared and shown.
absoluteDir :: MonadFail m => String -> FilePath -> m FilePath
absoluteDir setting dir
  | isAbsolute dir = return dir
  | otherwise = fail $ "The " <> setting <>
                  " setting must use absolute paths, but has " <> show dir

-- | Checks that a numeric setting is positive (e.g. the page size, as
-- no images could be shown with zero per page).
positiveSetting :: MonadFail m => String -> Int -> m Int
positiveSetting setting n
  | n > 0 = return n
  | otherwise = fail $ "The " <> setting <> " setting must be positive, but is " <> show n

-- | The default depth, below a source or output directory, down to
-- which picture folders are looked for (see 'cfgMaxFolderDepth').
defaultMaxFolderDepth :: Int
defaultMaxFolderDepth = 4

-- | The default for the most names a composite image's range can have
-- (see 'cfgMaxRangeSize').
defaultMaxRangeSize :: Int
defaultMaxRangeSize = 1024

-- | Parses and validates the extension to ImageMagick decoder map.
parseImageDecoders :: MonadFail m => Map Text Text -> m (Map Text Text)
parseImageDecoders =
  parseExtensionMap "imagedecoders" "decoder" (`notMember` unsafeImageDecoders)

-- | Default ffmpeg demuxers, by (lower-case) file extension.
defaultMovieDemuxers :: Map Text Text
defaultMovieDemuxers = mapFromList
  [ ("mp4",  "mov")
  , ("m4v",  "mov")
  , ("mov",  "mov")
  , ("3gp",  "mov")
  , ("avi",  "avi")
  , ("mkv",  "matroska")
  , ("webm", "matroska")
  , ("mts",  "mpegts")
  , ("m2ts", "mpegts")
  , ("mpg",  "mpeg")
  , ("mpeg", "mpeg")
  ]

-- | The ffmpeg demuxers that can be used for movies.
--
-- Unlike for ImageMagick, this lists the allowed demuxers, rather than
-- the unsafe ones: ffmpeg has many demuxers that read other files or
-- access the network (e.g. hls, concat, image2, lavfi, and the network
-- formats), and more get added. These are plain container formats,
-- which only read the given file.
safeMovieDemuxers :: Set Text
safeMovieDemuxers = setFromList
  ["mov", "avi", "matroska", "mpegts", "mpeg", "asf", "ogg"]

-- | Parses and validates the extension to ffmpeg demuxer map.
parseMovieDemuxers :: MonadFail m => Map Text Text -> m (Map Text Text)
parseMovieDemuxers =
  parseExtensionMap "moviedemuxers" "demuxer" (`member` safeMovieDemuxers)

instance FromJSON Config where
  parseJSON = withObject "Config" $ \v ->
    let autosizes = Set.fromList <$>
          ((\t b a -> t : maybeToList b ++ a) <$> thumbsize <*> browsingsize <*> v .: "autoimgsizes")
        thumbsize = v .: "thumbnailsize"
        -- No longer used, but still added to the automatic sizes for
        -- some months, as configurations may rely on it for a size
        -- they don't list (the sample did, for 1024).
        browsingsize = v .:? "browsingsize"
        demandsizes = Set.fromList <$> v .: "demandimgsizes"
        demandsizes' = Set.difference <$> demandsizes <*> autosizes
        allsizes = Set.union <$> autosizes <*> demandsizes
        rawexts = v .: "rawexts"
        rawextsset = Set.fromList . map Text.pack <$> rawexts
        jpegexts = v .: "jpegexts"
        sidecarexts = v .: "sidecarexts"
        movieexts = v .: "movieexts"
        allmediaexts = Set.unions <$> sequenceA [rawextsset, jpegexts, sidecarexts, movieexts]
        viewableimages = v .: "viewableimages"
        viewableimageslist = map (Text.pack . ('.':)) <$> viewableimages
        imagedecoders = v .:? "imagedecoders" .!= defaultImageDecoders >>= parseImageDecoders
        moviedemuxers = v .:? "moviedemuxers" .!= defaultMovieDemuxers >>= parseMovieDemuxers
    in
    Config <$>
         (v .: "sourcedirs" >>= mapM (absoluteDir "sourcedirs")) <*>
         (v .: "outputdirs" >>= mapM (absoluteDir "outputdirs")) <*>
         v .: "blacklisteddirs" <*>
         (v .: "cachedir" >>= absoluteDir "cachedir") <*>
         thumbsize              <*>
         browsingsize           <*>
         autosizes              <*>
         demandsizes'           <*>
         allsizes               <*>
         (v .: "pagesize" >>= positiveSetting "pagesize") <*>
         rawexts                <*>
         rawextsset             <*>
         jpegexts               <*>
         sidecarexts            <*>
         v .: "otherexts"       <*>
         movieexts              <*>
         allmediaexts           <*>
         v .: "dirregex"        <*>
         v .: "rangeregex"      <*>
         v .: "copyregex"       <*>
         v .: "peopleprefix"    <*>
         v .: "ignoreprefix"    <*>
         viewableimageslist     <*>
         imagedecoders          <*>
         moviedemuxers          <*>
         v .:? "magickpolicydir" <*>
         (v .:? "maxfolderdepth" .!= defaultMaxFolderDepth >>=
            positiveSetting "maxfolderdepth") <*>
         (v .:? "maxrangesize" .!= defaultMaxRangeSize >>=
            positiveSetting "maxrangesize")

data ImageStatus = ImageOrphaned
                 | ImageStandalone
                 | ImageUnprocessed
                 | ImageProcessed
                   deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store ImageStatus

instance NFData ImageStatus where
  rnf = rwhnf

showImageStatus :: ImageStatus -> Text
showImageStatus ImageOrphaned    = "orphaned"
showImageStatus ImageStandalone  = "standalone"
showImageStatus ImageUnprocessed = "unprocessed"
showImageStatus ImageProcessed   = "processed"

parseImageStatus :: Text -> Maybe ImageStatus
parseImageStatus "orphaned"    = Just ImageOrphaned
parseImageStatus "unprocessed" = Just ImageUnprocessed
parseImageStatus "standalone"  = Just ImageStandalone
parseImageStatus "processed"   = Just ImageProcessed
parseImageStatus _             = Nothing

-- | Whose flagged images something is about.
data FlagScope = MyFlags   -- ^ Those the current user flagged.
               | AllFlags  -- ^ Those anyone flagged.
               deriving (Show, Read, Eq, Bounded, Enum)

instance PathPiece FlagScope where
  toPathPiece MyFlags  = "mine"
  toPathPiece AllFlags = "all"
  fromPathPiece s = find ((== s) . toPathPiece) [minBound..maxBound]

-- | Custom yesod instance for ImageStatus.
instance PathPiece ImageStatus where
  toPathPiece = showImageStatus
  fromPathPiece = parseImageStatus

-- | The shape that an image is shown in: taller than wide, wider
-- than tall, or with both sides nearly equal (see
-- 'Repository.imageShape').
data ImageShape = ShapePortrait
                | ShapeLandscape
                | ShapeSquare
                  deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store ImageShape

instance NFData ImageShape where
  rnf = rwhnf

showImageShape :: ImageShape -> Text
showImageShape ShapePortrait  = "portrait"
showImageShape ShapeLandscape = "landscape"
showImageShape ShapeSquare    = "square"

parseImageShape :: Text -> Maybe ImageShape
parseImageShape "portrait"  = Just ShapePortrait
parseImageShape "landscape" = Just ShapeLandscape
parseImageShape "square"    = Just ShapeSquare
parseImageShape _           = Nothing

-- | The aspect ratio that an image is shown in: its longer side to
-- its shorter side, as the nearest of five named ratios, or as one
-- of two groups of wide pictures (see 'Repository.imageAspect'). A
-- picture on its side has the ratio that it has upright.
data ImageAspect = Aspect1x1
                 | Aspect5x4
                 | Aspect4x3
                 | Aspect3x2
                 | Aspect16x9
                 | AspectWide
                   -- ^ Wider than 16:9, up to three times as long as
                   -- it is short.
                 | AspectUltraWide
                   -- ^ The longer side is at least three times the
                   -- shorter.
                   deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store ImageAspect

instance NFData ImageAspect where
  rnf = rwhnf

showImageAspect :: ImageAspect -> Text
showImageAspect Aspect1x1       = "1:1"
showImageAspect Aspect5x4       = "5:4"
showImageAspect Aspect4x3       = "4:3"
showImageAspect Aspect3x2       = "3:2"
showImageAspect Aspect16x9      = "16:9"
showImageAspect AspectWide      = "wide"
showImageAspect AspectUltraWide = "ultra-wide"

-- | Reads an aspect ratio as 'showImageAspect' writes it. A ratio is
-- also read with its shorter side first (@2:3@ is @3:2@), as the
-- ratio of an upright picture can be written.
parseImageAspect :: Text -> Maybe ImageAspect
parseImageAspect "1:1"        = Just Aspect1x1
parseImageAspect "5:4"        = Just Aspect5x4
parseImageAspect "4:5"        = Just Aspect5x4
parseImageAspect "4:3"        = Just Aspect4x3
parseImageAspect "3:4"        = Just Aspect4x3
parseImageAspect "3:2"        = Just Aspect3x2
parseImageAspect "2:3"        = Just Aspect3x2
parseImageAspect "16:9"       = Just Aspect16x9
parseImageAspect "9:16"       = Just Aspect16x9
parseImageAspect "wide"       = Just AspectWide
parseImageAspect "ultra-wide" = Just AspectUltraWide
parseImageAspect _            = Nothing

-- | The role that an image has with composite images: a standard
-- image, a composite image or a component of one. It is the name of
-- the role alone, without the links that 'Repository.ImageRole'
-- holds.
data RoleName = PlainRole
                -- ^ A standard image: neither a composite image nor
                -- a component.
              | CompositeRole
              | ComponentRole
                deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store RoleName

instance NFData RoleName where
  rnf = rwhnf

showRoleName :: RoleName -> Text
showRoleName PlainRole     = "plain"
showRoleName CompositeRole = "composite"
showRoleName ComponentRole = "component"

parseRoleName :: Text -> Maybe RoleName
parseRoleName "plain"     = Just PlainRole
parseRoleName "composite" = Just CompositeRole
parseRoleName "component" = Just ComponentRole
parseRoleName _           = Nothing

-- | Newtype wrapper for image names.
newtype ImageName = ImageName { unImageName :: ShortText }
  deriving (Show, Read, Eq, Ord, IsString, NFData,
            ToJSON, PersistField, PersistFieldSql,
            Generic, Data)

instance ToMarkup ImageName where
  toMarkup = toMarkup . TS.toText . unImageName
instance Store ImageName

instance PathMultiPiece ImageName where
  fromPathMultiPiece = Just . ImageName . TS.fromText . Text.intercalate "/"
  toPathMultiPiece = Text.splitOn "/" . TS.toText . unImageName

data FolderClass = FolderEmpty
                 | FolderRaw
                 | FolderStandalone
                 | FolderUnprocessed
                 | FolderProcessed
                 | FolderMixed
                   deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store FolderClass

instance NFData FolderClass where
  rnf = rwhnf

showFolderClass :: FolderClass -> Text
showFolderClass FolderEmpty       = "empty"
showFolderClass FolderRaw         = "raw"
showFolderClass FolderStandalone  = "standalone"
showFolderClass FolderUnprocessed = "unprocessed"
showFolderClass FolderProcessed   = "processed"
showFolderClass FolderMixed       = "mixed"

parseFolderClass :: Text -> Maybe FolderClass
parseFolderClass "empty"       = Just FolderEmpty
parseFolderClass "raw"         = Just FolderRaw
parseFolderClass "standalone"  = Just FolderStandalone
parseFolderClass "unprocessed" = Just FolderUnprocessed
parseFolderClass "processed"   = Just FolderProcessed
parseFolderClass "mixed"       = Just FolderMixed
parseFolderClass _             = Nothing

-- | Custom yesod instance for FolderClass. This really could use some TH.
instance PathPiece FolderClass where
  toPathPiece = showFolderClass
  fromPathPiece = parseFolderClass

-- | Type alias for query (URL) params.
type UrlParams = [(Text, Text)]

type LogFn = LogLevel -> LogStr -> IO ()

-- | Represents an error during processing.
data ProgressError = ProgressError
  { peItem  :: !Text
  , peError :: !Text
  } deriving (Show, Generic, Data)

instance Store ProgressError

instance NFData ProgressError where
  rnf (ProgressError a b) = rnf a `seq` rnf b

-- | Progress of a work item.
data Progress = Progress
  { pgErrors :: ![ProgressError] -- ^ Work that was attempted but failed.
  , pgNoop   :: !Int             -- ^ Work that was skipped.
  , pgDone   :: !Int             -- ^ Work that was attempted and succeeded.
  , pgGoal   :: !Int             -- ^ Target work goal.
  }
  deriving (Show, Generic, Data)

instance Default Progress where
  def = Progress [] 0 0 0

instance Store Progress

instance NFData Progress where
  rnf (Progress a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

pgNumErrors :: Progress -> Int
pgNumErrors = length . pgErrors

pgTotal :: Progress -> Int
pgTotal p = pgNumErrors p + pgNoop p + pgDone p

pgWork :: Progress -> Int
pgWork p = pgNumErrors p + pgDone p

pgWorkRemaining :: Progress -> Int
pgWorkRemaining p = max 0 (pgGoal p - pgWork p)

-- | Returns progress as a ratio, or Nothing if no goal.
--
-- At most 1: goals counted in advance (e.g. of the files to scan) can
-- be exceeded, if files are added meanwhile.
pgProgress :: Progress -> Maybe Double
pgProgress p@Progress{..} =
  if pgGoal == 0
  then Nothing
  else Just . min 1 $ fromIntegral (pgTotal p) / fromIntegral pgGoal

-- | Progress toward a work-only goal. Noops are informational and are
-- not part of the ratio. 'Nothing' means the pending work is not known
-- yet (goal still unset).
pgWorkProgress :: Progress -> Maybe Double
pgWorkProgress p@Progress{..}
  | pgGoal > 0 = Just . min 1 $ fromIntegral (pgWork p) / fromIntegral pgGoal
  | pgNoop > 0 || pgWork p > 0 = Just 1
  | otherwise = Nothing

-- | Adds an error to a progress.
--
-- The error is evaluated along with the progress, as otherwise it
-- keeps whatever its texts are computed from (e.g. an image, for its
-- name) for as long as the progress is kept.
incErrors :: Text -> Text -> Progress -> Progress
incErrors item err p@Progress { pgErrors = old } =
  let !e = ProgressError item err
  in p { pgErrors = e:old  }

incNoop :: Progress -> Progress
incNoop p@Progress { pgNoop = old } =
  p { pgNoop = old + 1 }

incDone :: Progress -> Progress
incDone p@Progress { pgDone = old } =
  p { pgDone = old + 1 }

-- | Adds errors, skipped work and done work to a progress.
--
-- The errors are evaluated along with the progress, as for
-- 'incErrors'. A progress's errors have no defined order, and these
-- are added as is cheapest: with a strict left fold, each in front.
incProgress :: [ProgressError] -> Int -> Int -> Progress -> Progress
incProgress e n d p@Progress{..} =
  p { pgErrors = foldl' (\acc !x -> x : acc) pgErrors e
    , pgNoop = pgNoop + n
    , pgDone = pgDone + d
    }

newtype WorkStart = WorkStart { wsStart :: ZonedTime }
  deriving (Show, Generic, Data)

instance Store WorkStart

instance NFData WorkStart where
  rnf (WorkStart s) = rnf s

data WorkResults = WorkResults
  { wrStart :: !ZonedTime
  , wrEnd   :: !ZonedTime
  , wrDone  :: !Progress
  }
  deriving (Show, Generic, Data)

instance Store WorkResults

instance NFData WorkResults where
  rnf (WorkResults a b c) =
    rnf a `seq` rnf b `seq` rnf c


-- | Limits for running external tools: those which build the previews
-- (ImageMagick, ffmpeg and exiftool), whether requested by users or by
-- the scan's rendering, and, separately, the scan's exiftool runs,
-- which read the files' metadata.
--
-- They read untrusted files, so a crafted file could make them run for
-- very long; and many requests for previews which aren't built yet, or
-- the scan of many folders at once, could run many of them at once.
data ToolLimits = ToolLimits
  { tlSlots   :: !TSem
    -- ^ How many tools may run at once; further runs wait.
  , tlTimeout :: !Int
    -- ^ How long a tool may run, in microseconds, before it is killed;
    -- the tools run one after the other in one slot share it (see
    -- 'Utils.Tools.withToolSlot').
  }

-- | The default number of tools which may run at once (see the
-- render-tool-slots and scan-tool-slots settings): one per processor
-- used by the runtime (with @+RTS -N@, as the application is built,
-- all of them).
defaultToolSlots :: Int
defaultToolSlots = numCapabilities

-- | The default time limit for a tool run (see the render-tool-timeout
-- setting): five minutes, as building a preview of a very large image
-- on a slow machine can take a while.
defaultRenderToolTimeout :: Int
defaultRenderToolTimeout = 300 * 1000000

-- | The default time limit for a run of exiftool reading the metadata
-- during the scan (see the scan-tool-timeout setting): ten minutes, as
-- it reads a batch of up to 32 files (exifToolBatchSize in Exif.Load), which
-- can be large, on a possibly slow (e.g. network) filesystem.
defaultScanToolTimeout :: Int
defaultScanToolTimeout = 600 * 1000000

-- | The default number of pictures the search cache may hold (see the
-- search-cache-size setting): at up to about 150 bytes a picture
-- (measured on generated libraries), up to some 75 MB.
defaultSearchCacheSize :: Int
defaultSearchCacheSize = 500000

-- | Creates the tool limits.
--
-- At least one tool may run, and for at least a microsecond: no slots
-- would block all the tools forever, and a zero time limit would stop
-- them right away.
newToolLimits :: Int  -- ^ The number of tools which may run at once.
              -> Int  -- ^ The time limit, in microseconds.
              -> STM ToolLimits
newToolLimits slots limit = do
  sem <- newTSem (fromIntegral (max 1 slots))
  return $ ToolLimits sem (max 1 limit)

-- | Data representing the entirety of the application state.
--
-- It is parametrized only because "Repository", which defines the
-- repository, imports this module, so 'Context' can't name its types.
data Context a b = Context
  { ctxConfig         :: !Config
  , ctxRepo           :: !(TVar a)
  , ctxScanner        :: !(TVar (Maybe (Async a)))
  , ctxScanProgress   :: !(TVar Progress)
  , ctxRenderProgress :: !(TVar Progress)
  , ctxRenderCheckProgress :: !(TVar Progress)
    -- ^ The images checked by the rendering's first pass, which finds
    -- what needs rendering (see 'forceBuildThumbCaches').
  , ctxCleanProgress  :: !(TVar Progress)
  -- TODO: this really shouldn't be parametrised…
  , ctxSearchCache    :: !(TVar b)
  , ctxLogger         :: !LogFn
  , ctxRenderToolLimits :: !ToolLimits
    -- ^ The limits of the tools building previews.
  , ctxScanToolLimits :: !ToolLimits
    -- ^ The limits of the scan's exiftool runs, reading the metadata.
  }

newContext :: Config -> LogFn
           -> ToolLimits  -- ^ The limits of the tools building previews.
           -> ToolLimits  -- ^ The limits of the scan's exiftool runs.
           -> a -> b -> STM (Context a b)
newContext config logfn renderTools scanTools a b = do
  ta <- newTVar a
  tb <- newTVar b
  scanner <- newTVar Nothing
  scanProg <- newTVar def
  renderProg <- newTVar def
  renderCheckProg <- newTVar def
  cleanProg <- newTVar def
  return $ Context { ctxConfig         = config
                   , ctxRepo           = ta
                   , ctxScanner        = scanner
                   , ctxScanProgress   = scanProg
                   , ctxRenderProgress = renderProg
                   , ctxRenderCheckProgress = renderCheckProg
                   , ctxCleanProgress  = cleanProg
                   , ctxSearchCache    = tb
                   , ctxLogger         = logfn
                   , ctxRenderToolLimits = renderTools
                   , ctxScanToolLimits = scanTools
                   }

-- | The views of a search's pictures, as kept in the last-view
-- cookie: one by one, the grid or the list.
data ViewMode = ViewSingleImage
              | ViewImagesGrid
              | ViewImagesList
  deriving (Eq, Show, Enum, Bounded)

-- | Poor man's view mode encoding.
formatViewMode :: ViewMode -> ByteString
formatViewMode ViewSingleImage = "images-view"
formatViewMode ViewImagesGrid  = "images-grid"
formatViewMode ViewImagesList  = "images-list"

-- | Poor man's view mode decoding.
parseViewMode :: Text -> Maybe ViewMode
parseViewMode "images-view"  = Just ViewSingleImage
parseViewMode "images-grid"  = Just ViewImagesGrid
parseViewMode "images-list"  = Just ViewImagesList
parseViewMode _              = Nothing

-- | The views of the folders list: the folders as covers, grouped by
-- year and month, or as a table.
data FoldersView = FoldersCovers
                 | FoldersList
  deriving (Eq, Show, Enum, Bounded)

-- | The name of a view of the folders list, as kept in its cookie.
formatFoldersView :: FoldersView -> ByteString
formatFoldersView FoldersCovers = "covers"
formatFoldersView FoldersList   = "list"

-- | The view of the folders list with the given name.
parseFoldersView :: Text -> Maybe FoldersView
parseFoldersView "covers" = Just FoldersCovers
parseFoldersView "list"   = Just FoldersList
parseFoldersView _        = Nothing

-- | The views of a folder's page: its pictures as a grid or as a
-- table, or what is known about the folder itself.
data FolderView = FolderGrid
                | FolderList
                | FolderDetails
  deriving (Eq, Show, Enum, Bounded)

-- | The name of a view of a folder's page, as kept in its cookie.
formatFolderView :: FolderView -> ByteString
formatFolderView FolderGrid    = "grid"
formatFolderView FolderList    = "list"
formatFolderView FolderDetails = "details"

-- | The view of a folder's page with the given name.
parseFolderView :: Text -> Maybe FolderView
parseFolderView "grid"    = Just FolderGrid
parseFolderView "list"    = Just FolderList
parseFolderView "details" = Just FolderDetails
parseFolderView _         = Nothing

newtype SymbolizedItem = SymbolizedItem { siSymbol :: Symbol }
  deriving (Show, Eq, Ord, Generic)

instance Store SymbolizedItem where
  size = contramap (unintern . siSymbol) (size :: Size Text)
  poke (SymbolizedItem s) = poke (unintern s::Text)
  peek = mkSymbolizedItem <$> (peek::Peek Text)

-- | Describes a symbolized item as its text, which is what 'Store'
-- writes. As for 'Regex', it is meant for the format versions of the
-- repository cache and of the binary exif cache, not for generic
-- traversals: if the 'Store' instance changes, change the
-- constructor's name or its field's type (or both
-- 'Repository.CacheRevision' and 'Exif.BExifRevision').
instance Data SymbolizedItem where
  gfoldl k z s = z symbolizedFromText `k` deSymbolizeItem s
  gunfold k z _ = k (z symbolizedFromText)
  toConstr _ = symbolizedItemConstr
  dataTypeOf _ = symbolizedItemDataType

-- | 'mkSymbolizedItem' at the type 'Data' needs.
symbolizedFromText :: Text -> SymbolizedItem
symbolizedFromText = mkSymbolizedItem

symbolizedItemConstr :: Constr
symbolizedItemConstr =
  mkConstr symbolizedItemDataType "SymbolizedItem" [] Prefix

symbolizedItemDataType :: DataType
symbolizedItemDataType =
  mkDataType "Types.SymbolizedItem" [symbolizedItemConstr]

instance ToJSON SymbolizedItem where
  toJSON (SymbolizedItem s) = String (unintern s)

instance NFData SymbolizedItem where
  rnf (SymbolizedItem s) = rnf s

instance ToMarkup SymbolizedItem where
  toMarkup = toMarkup . deSymbolizeItem

unknownSymbol :: SymbolizedItem
unknownSymbol = mkSymbolizedItem ("unknown"::Text)

-- | Convert any 'Textual' instance to a 'SymbolizedItem' by interning it.
mkSymbolizedItem :: ST.Textual a => a -> SymbolizedItem
mkSymbolizedItem = SymbolizedItem . intern

-- | Convert a 'SymbolizedItem' back to 'Text' by uninterning it.
deSymbolizeItem :: SymbolizedItem -> Text
deSymbolizeItem = deSymbolizeItem'

-- | Convert a 'SymbolizedItem' back any 'Textual' by uninterning it.
deSymbolizeItem' :: ST.Textual a => SymbolizedItem -> a
deSymbolizeItem' (SymbolizedItem s) = unintern s

-- | Convert a 'Maybe SymbolizedItem' back to 'Maybe Text' by uninterning it.
maybeDesymbolizeItem :: Maybe SymbolizedItem -> Maybe Text
maybeDesymbolizeItem = fmap deSymbolizeItem

-- | Convert a 'Maybe SymbolizedItem' back to 'Maybe Textual' by uninterning it.
maybeDesymbolizeItem' :: (ST.Textual a) => Maybe SymbolizedItem -> Maybe a
maybeDesymbolizeItem' = fmap deSymbolizeItem'

-- | Potentially return a symbolized item if already internet.
lookupSymbolized :: (ST.Textual str, MonadIO m) => str -> m (Maybe SymbolizedItem)
lookupSymbolized s = Symbolize.lookup s <&> fmap SymbolizedItem

-- | The kinds of folder events. A generic event is one of no narrower
-- kind, and what an event is when its file names no kind. The pages,
-- the file and the searches call it an occasion (see 'kindDef'): the
-- constructor says what the kind is for the code, the fallback.
--
-- The kinds are in order, from the smallest event to the biggest,
-- and this is the one order of the kinds: every list of them follows
-- it, forwards or backwards (see 'Handler.FolderGroups.folderKinds').
data EventKind
  = GenericEvent
  | AnniversaryEvent
  | BirthdayEvent
  | WorkTripEvent
  | GetawayEvent
  | VacationEvent
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, Data)

instance Store EventKind

instance NFData EventKind where
  rnf = rwhnf

-- | The categories of the kinds of event: a category groups the
-- kinds that the code may treat alike. A kind is in one category or
-- in none (see 'kdCategory'), and a category is no kind: an event is
-- declared with its kind, and its category follows.
--
-- The categories are in the order of their kinds (see 'EventKind').
data EventCategory
  = YearlyCategory
    -- ^ The events that come back every year.
  | TripCategory
    -- ^ The events that happened somewhere else.
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The name of a category where it is written or read as text: a
-- value of the @kind@ search atom, next to the keywords of the kinds
-- (see 'kdKeyword'), and read as leniently as they are.
categoryKeyword :: EventCategory -> Text
categoryKeyword YearlyCategory = "yearly"
categoryKeyword TripCategory   = "trip"

-- | All that is known about a kind of event, stated once.
data KindDef = KindDef
  { kdKeyword     :: !Text
    -- ^ The name of the kind where it is written as text, and the
    -- one it is read by (but for the older ones that a file may
    -- have, see 'kdOldKeywords'): in a @corydalis.yaml@, as a value
    -- of the @kind@ search atom, and in the data of the pages. A
    -- file and a search read it leniently (see 'readFileKind' and
    -- 'readKindKeyword'); the pages' data is compared as it is.
  , kdOldKeywords :: ![Text]
    -- ^ The keywords that the kind had before, which a
    -- @corydalis.yaml@ may still have. They are read there only (see
    -- 'readFileKind'), and never written.
  , kdLabel       :: !Text
    -- ^ The name of the kind on the pages, for one event.
  , kdPlural      :: !Text
    -- ^ The name of the kind on the pages, for a set of events.
  , kdIcon        :: !Text
    -- ^ The icon of the kind, as Font Awesome classes.
  , kdCategory    :: !(Maybe EventCategory)
    -- ^ The category of the kind, if it is in one.
  }

-- | The definition of each kind. One equation per kind, so that the
-- compiler reports a kind without a definition.
kindDef :: EventKind -> KindDef
kindDef GenericEvent = KindDef
  { kdKeyword     = "occasion"
  , kdOldKeywords = ["generic"]
  , kdLabel       = "Occasion"
  , kdPlural      = "Occasions"
  , kdIcon        = "fa-regular fa-calendar-check"
  , kdCategory    = Nothing
  }
kindDef AnniversaryEvent = KindDef
  { kdKeyword     = "anniversary"
  , kdOldKeywords = []
  , kdLabel       = "Anniversary"
  , kdPlural      = "Anniversaries"
  , kdIcon        = "fa-solid fa-champagne-glasses"
  , kdCategory    = Just YearlyCategory
  }
kindDef BirthdayEvent = KindDef
  { kdKeyword     = "birthday"
  , kdOldKeywords = []
  , kdLabel       = "Birthday"
  , kdPlural      = "Birthdays"
  , kdIcon        = "fa-solid fa-cake-candles"
  , kdCategory    = Just YearlyCategory
  }
kindDef WorkTripEvent = KindDef
  { kdKeyword     = "work-trip"
  , kdOldKeywords = []
  , kdLabel       = "Work trip"
  , kdPlural      = "Work trips"
  , kdIcon        = "fa-solid fa-briefcase"
  , kdCategory    = Just TripCategory
  }
kindDef GetawayEvent = KindDef
  { kdKeyword     = "getaway"
  , kdOldKeywords = []
  , kdLabel       = "Getaway"
  , kdPlural      = "Getaways"
  , kdIcon        = "fa-solid fa-car-side"
  , kdCategory    = Just TripCategory
  }
kindDef VacationEvent = KindDef
  { kdKeyword     = "vacation"
  , kdOldKeywords = ["grand-vacation"]
  , kdLabel       = "Vacation"
  , kdPlural      = "Vacations"
  , kdIcon        = "fa-solid fa-mountain-sun"
  , kdCategory    = Just TripCategory
  }

-- | The keyword of a kind (see 'kdKeyword').
eventKindKeyword :: EventKind -> Text
eventKindKeyword = kdKeyword . kindDef

-- | The kinds of a category.
categoryKinds :: EventCategory -> [EventKind]
categoryKinds category =
  filter ((== Just category) . kdCategory . kindDef) [minBound .. maxBound]

-- | A kind as a sentence names one event of it: its label in lower
-- case after its article (@a work trip@, @an occasion@).
kindPhrase :: EventKind -> Text
kindPhrase kind = article <> " " <> name
  where
    name = Text.toLower (kdLabel (kindDef kind))
    article = if Text.take 1 name `elem` ["a", "e", "i", "o", "u"] then "an" else "a"

-- | The keyword that says a folder is no event, where the kind of an
-- event would be.
dayToDayKeyword :: Text
dayToDayKeyword = "day-to-day"

-- | A keyword as keywords are compared: with its case, white space,
-- dashes and underscores ignored, so that @Work trip@, @work_trip@
-- and @worktrip@ are the keyword @work-trip@.
plainKeyword :: Text -> Text
plainKeyword =
  Text.filter (\c -> not (isSpace c) && c /= '-' && c /= '_') . Text.toLower

-- | Whether a text is a given keyword, read as 'plainKeyword' says.
isKeyword :: Text -> Text -> Bool
isKeyword keyword text = plainKeyword text == plainKeyword keyword

-- | The kind that a text names by its keyword of now, if any, read
-- as 'plainKeyword' says: what a search reads. A @corydalis.yaml@ is
-- read by 'readFileKind', which also knows the keywords of before.
readKindKeyword :: Text -> Maybe EventKind
readKindKeyword text =
  find ((`isKeyword` text) . eventKindKeyword) [minBound .. maxBound]

-- | The kind that a text names in a @corydalis.yaml@, if any: by
-- its keyword, as 'readKindKeyword' reads it, or else by one of the
-- keywords that a kind had before (see 'kdOldKeywords'), read as
-- 'plainKeyword' says.
readFileKind :: Text -> Maybe EventKind
readFileKind text =
  readKindKeyword text <|> find hadKeyword [minBound .. maxBound]
  where
    hadKeyword = any (`isKeyword` text) . kdOldKeywords . kindDef

-- | A folder's event, as declared in its @corydalis.yaml@.
data Event = Event
  { eventKind   :: !EventKind
  , eventName   :: !ShortText
  , eventPeople :: ![ShortText]
  } deriving (Show, Eq, Generic, Data)

instance Store Event

instance NFData Event where
  rnf ev = rnf (eventName ev) `seq`
           rnf (eventPeople ev)

-- | What the user said about a folder's event, in its
-- @corydalis.yaml@. Only this is stored: what the folder looks like
-- is a hint ('EventHint'), computed when needed.
data EventCuration
  = Unreviewed                -- ^ The folder has no usable @corydalis.yaml@
                              -- (none, or one that was ignored).
  | DayToDay !ShortText       -- ^ The full path of the file, which says
                              -- the folder is no event.
  | Tagged !ShortText !Event  -- ^ The full path of the file, and the event it declares.
  deriving (Show, Eq, Generic, Data)

instance Store EventCuration

instance NFData EventCuration where
  rnf Unreviewed    = ()
  rnf (DayToDay p)  = rnf p
  rnf (Tagged p ev) = rnf p `seq` rnf ev

-- | The event a folder declares, if any.
taggedEvent :: EventCuration -> Maybe Event
taggedEvent (Tagged _ ev) = Just ev
taggedEvent DayToDay {}   = Nothing
taggedEvent Unreviewed    = Nothing

-- | The full path of the @corydalis.yaml@ a folder's curation comes
-- from, if any.
curationFile :: EventCuration -> Maybe ShortText
curationFile (Tagged p _) = Just p
curationFile (DayToDay p) = Just p
curationFile Unreviewed   = Nothing

-- | Something wrong with one of a folder's @corydalis.yaml@ files.
-- Kept with the folder; most folders have none.
data EventFileError
  = EventFileIgnored !ShortText !Text
    -- ^ A file the scan ignored (its full path), and why.
  | EventFileUnused !ShortText
    -- ^ A file the folder doesn't use (its full path), as another of
    -- its directories has one too (see
    -- 'Repository.Build.pickCuration').
  deriving (Show, Eq, Generic, Data)

instance Store EventFileError

instance NFData EventFileError where
  rnf (EventFileIgnored p r) = rnf p `seq` rnf r
  rnf (EventFileUnused p)    = rnf p

-- | What a @corydalis.yaml@ declares: that the folder is no event, or
-- an event, whose name may be left out.
data EventDecl
  = DeclDayToDay
  | DeclEvent !EventKind !(Maybe ShortText) ![ShortText]
  deriving (Show, Eq)

-- | What a folder's @corydalis.yaml@ says, given the folder's name
-- (the event's name if the file gives none) and the file's full path.
curationFromDecl :: ShortText -> ShortText -> EventDecl -> EventCuration
curationFromDecl _ path DeclDayToDay = DayToDay path
curationFromDecl folder path (DeclEvent kind name people) =
  Tagged path Event { eventKind = kind
                    , eventName = fromMaybe folder name
                    , eventPeople = people
                    }

-- | Why a folder looks like an event (see
-- 'Repository.Build.folderHint'), which only matters if it declares
-- nothing.
data EventHint
  = SeveralDays   -- ^ Its pictures span more than two days.
  | AWeekOrMore   -- ^ Its pictures span a week or more.
  | ManyPictures  -- ^ It has many pictures (see 'Repository.Build.hintMinPics').
  deriving (Show, Eq, Enum, Bounded, Generic, Data)

instance NFData EventHint where
  rnf = rwhnf

-- | The kind of event a hint suggests.
hintKind :: EventHint -> EventKind
hintKind SeveralDays  = GetawayEvent
hintKind AWeekOrMore  = VacationEvent
hintKind ManyPictures = GenericEvent

-- | Reads a @corydalis.yaml@: a @kind@ (the keyword of a kind of
-- event, see 'readFileKind', a generic event being the default; or
-- @day-to-day@ for a folder that is no event, read the same way),
-- and for an event an optional @name@ (an empty one counts as none)
-- and @people@ (empty ones are dropped); spaces around them are
-- dropped. A day-to-day folder's name and people are ignored. Any
-- other key is an error, so that a misspelled key doesn't silently
-- declare a generic event.
instance HSY.FromYAML EventDecl where
  parseYAML = HSY.withMap "Event" $ \o -> do
    let keyName (HSY.Scalar _ (HSY.SStr k)) = k
        keyName _                          = "(not text)"
        unknownKeys = filter (`notElem` eventDeclKeys) . map keyName $ keys o
    unless (null unknownKeys) $
      fail $ "Unknown key(s) " <> Text.unpack (Text.intercalate ", " unknownKeys) <>
             "; the known ones are " <> Text.unpack (Text.intercalate ", " eventDeclKeys)
    nameRaw <- o HSY..:? "name"
    kindRaw <- o HSY..:? "kind"
    peopleRaw <- o HSY..:? "people" HSY..!= []

    let nonEmpty = mfilter (not . Text.null) . Just . Text.strip
        name = TS.fromText <$> (nonEmpty =<< nameRaw)
        people = map TS.fromText (mapMaybe nonEmpty peopleRaw)
        event kind = pure $ DeclEvent kind name people

    case kindRaw of
      Nothing -> event GenericEvent
      Just text
        | isKeyword dayToDayKeyword text -> pure DeclDayToDay
        | Just kind <- readFileKind text -> event kind
        | otherwise -> fail $ "Unknown event kind: " <> Text.unpack text

-- | Writes a @corydalis.yaml@, as the 'HSY.FromYAML' instance reads
-- it: the kind, and for an event its name and people, unless none.
instance HSY.ToYAML EventDecl where
  toYAML DeclDayToDay = HSY.mapping ["kind" HSY..= dayToDayKeyword]
  toYAML (DeclEvent kind name people) =
    HSY.mapping $
      ["kind" HSY..= eventKindKeyword kind] ++
      [ "name" HSY..= TS.toText n | Just n <- [name] ] ++
      [ "people" HSY..= map TS.toText people | not (null people) ]

-- | The @corydalis.yaml@ of a declaration (see its 'HSY.ToYAML'),
-- with the kinds plain, as the manual spells them (YAML's core schema
-- encoder would quote @day-to-day@ and @work-trip@, as it quotes any
-- text with a dash).
eventDeclYaml :: EventDecl -> Text
eventDeclYaml decl =
  decodeUtf8 . toStrict $
    HSY.encodeNode' encoder HSY.UTF8 [HSY.Doc (HSY.toYAML decl)]
  where
    keywords = dayToDayKeyword : map eventKindKeyword [minBound .. maxBound]
    core = HSY.schemaEncoderScalar HSY.coreSchemaEncoder
    plain (tag, _, text) = (tag, HSY.Plain, text)
    style scalar@(HSY.SStr text)
      | text `elem` keywords = plain <$> core scalar
    style scalar = core scalar
    encoder = HSY.setScalarStyle style HSY.coreSchemaEncoder

-- | The keys a @corydalis.yaml@ may have.
eventDeclKeys :: [Text]
eventDeclKeys = ["kind", "name", "people"]
