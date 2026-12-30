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

{-# LANGUAGE DeriveDataTypeable  #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns        #-}

-- | The repository of pictures: the types it is made of (files,
-- images, folders, statistics), and the pure functions on them. It
-- also defines what the repository cache holds ('CachedRepo'), and
-- pins its format version ('repoCacheVersion'; see
-- "Repository.Encoding").
module Repository
  ( MimeType
  , File(..)
  , fileFullPath
  , fileRelPath
  , fileMimeType
  , Flags(..)
  , emptyFlags
  , MediaType(..)
  , ImageRange(..)
  , ImageRole(..)
  , imageRange
  , roleName
  , compositeComponents
  , isHiddenComponent
  , displaySizeForImage
  , bestMovie
  , imageShape
  , imageAspect
  , Image(..)
  , InodeInfo(..)
  , inodeFullName
  , localDateToYear
  , dayYear
  , epochDate
  , imageYear
  , imageYearMonth
  , imageLocalDate
  , ImageTimeKey
  , imageTimeKey
  , mkImageStatus
  , mkImage
  , PicDir(..)
  , folderDaySpan
  , folderDayCount
  , RepoDirs
  , RepoStatus(..)
  , repoStatusBusy
  , Repository(repoStats, repoStatus, repoSerial)
  , repoDirs
  , repoDirsByDay
  , setRepoDirs
  , repoExif
  , setRepoExif
  , repoValueIndex
  , FoldersByDay
  , folderDayKey
  , startupRepository
  , StoredRepository(..)
  , toStored
  , fromStored
  , rescanningRepository
  , Stats(..)
  , RepoStats(..)
  , SearchResultsPics
  , ResultKey
  , resultKey
  , SearchResults
  , zeroStats
  , totalStatsSize
  , totalStatsCount
  , statusCount
  , typeCount
  , shapeCount
  , aspectCount
  , roleCount
  , sumStats
  , updateStatsWithPic
  , computeImagesStats
  , addUntrackedFiles
  , computeFolderStats
  , StrictPair(..)
  , StrictTriple(..)
  , computeRepoStats
  , repoGlobalExif
  , ImageNeighbours(..)
  , imageNeighbours
  , numRawPics
  , numPics
  , numUnprocessedPics
  , numProcessedPics
  , numStandalonePics
  , hasViewablePics
  , folderClass
  , folderClassFromStats
  , buildGroupExif
  , buildTimeSort
  , filterImagesByClass
  , filterImagesBy
  , countImagesBy
  , imageDateRange
  , filterFoldersBy
  , imageHasImages
  , imageHasMovies
  , imageHasUntracked
  , allImageFiles
  , allViewableImageFiles
  , allRepoFiles
  , imgProblems
  , pdProblems
  , repoProblems
  , CacheRevision(..)
  , CachedRepo
  , repoCacheVersion
  ) where

import           Control.Applicative
import           Control.DeepSeq
import           Data.Data               (Data)
import qualified Data.Foldable
import           Data.List.NonEmpty      (NonEmpty, nonEmpty)
import qualified Data.Map.Strict         as Map
import           Data.Semigroup
import qualified Data.Set                as Set
import           Data.Store              (Store)
import           Data.Store.Version      (VersionConfig, hashedVersionConfig)
import           Data.Char               (isAlphaNum, isAscii)
import qualified Data.Text               as Text
import qualified Data.Text.Short         as TS
import           Data.Time.Calendar
import           Data.Time.LocalTime
import           System.FilePath
import           System.Posix.Types

import           Compat.Orphans          ()
import           Exif
import           Import.NoFoundation     hiding (fileName, fileSize, path)
import           Repository.ValueIndex
import           Stats                   (CameraInfo (..), DateRange,
                                          Occurrence (..), mergeMinMaxPair,
                                          ocFromSize)
import           Utils.Timestamp

-- Readability alias.
type MimeType = Text

data File = File
  { fileName   :: !ShortText
  , fileDirs   :: !SymbolizedItem
  , fileCTime  :: {-# UNPACK #-} !Timestamp
  , fileMTime  :: {-# UNPACK #-} !Timestamp
  , fileSize   :: !FileOffset
  , fileParent :: !SymbolizedItem
  , fileExif   :: !Exif
  } deriving (Show, Eq, Generic, Data)

instance Store File

instance NFData File where
  rnf File{..} =
    rnf fileName   `seq`
    rnf fileDirs   `seq`
    rnf fileCTime  `seq`
    rnf fileMTime  `seq`
    fileSize       `seq` -- plain type, weak form is enough
    rnf fileParent `seq`
    rnf fileExif

-- | The full path for a file.
fileFullPath :: File -> FilePath
fileFullPath File{..} =
  System.FilePath.joinPath [deSymbolizeItem' fileParent, deSymbolizeItem' fileDirs, TS.toString fileName]

-- | The relative path for a file, under its parent.
fileRelPath :: File -> FilePath
fileRelPath File{..} =
  System.FilePath.joinPath [deSymbolizeItem' fileDirs, TS.toString fileName]

-- | Try to find a valid mime type for a file.
--
-- The type found by exiftool is derived from the file's contents, which
-- can be anything, e.g. an SVG or HTML document named @photo.jpg@; served
-- with its real type, such a document would run scripts in the context of
-- the site. Hence the type is only used if it is an image or video type
-- that browsers do not treat as a document, and the default otherwise.
fileMimeType :: Text -> File -> Text
fileMimeType d f =
  case deSymbolizeItem <$> exifMimeType (fileExif f) of
    Just t | isSafeMediaType t -> t
    _                          -> d

-- | Whether a MIME type is a plain image or video type.
--
-- SVG is excluded since it can contain scripts, and so is anything that is
-- not a simple type token, which also rules out header injection.
isSafeMediaType :: Text -> Bool
isSafeMediaType t =
  Text.all validChar t &&
  (("image/" `Text.isPrefixOf` lower && not ("image/svg" `Text.isPrefixOf` lower)) ||
   "video/" `Text.isPrefixOf` lower)
  where lower = Text.toLower t
        validChar c = isAscii c && (isAlphaNum c || c `elem` ("+-./" :: String))

-- | Flags (on an image or a directory) showing exceptional
-- statuses.
{-# ANN Flags ("HLint: ignore Use newtype instead of data"::String) #-}
data Flags = Flags
  { flagsSoftMaster :: !Bool
  } deriving (Show, Eq, Generic, Data)

instance Store Flags

instance NFData Flags where
  rnf Flags{..} = rnf flagsSoftMaster

instance Default Flags where
  def = emptyFlags

emptyFlags :: Flags
emptyFlags = Flags {
  flagsSoftMaster = False
  }

-- | Media type for an image.
--
-- Note the order of constructors matter, as we rely on the Ord
-- instance for promotion.
data MediaType = MediaUnknown
               | MediaImage
               | MediaMovie
               deriving (Show, Eq, Ord, Generic, Data)

instance Store MediaType

instance NFData MediaType where
  rnf = rwhnf

-- | The range in a composite image's name, as the range regex reads
-- it: @d_01-03@ has the root @d_@, the numbers 1 and 3, padded to two
-- digits. The root includes the directory part of the name, for a
-- picture in a sub-directory of its folder.
--
-- The last number is below the first for a camera counter that
-- wrapped (both numbers of four digits): @dsc_9998-0002@ runs up to
-- 9999, then from 1 (see 'Repository.Names.rangeNames').
data ImageRange = ImageRange
  { irRoot  :: !ShortText
  , irFirst :: !Int
  , irLast  :: !Int
  , irWidth :: !Int  -- ^ The width of the first number as written,
                     -- leading zeros included, which all names are
                     -- padded to.
  } deriving (Show, Eq, Generic, Data)

instance Store ImageRange

instance NFData ImageRange where
  rnf = rwhnf

-- | How an image relates to composite images, as linked by name in
-- its folder: a composite image lists its components, and a component
-- lists the composite images that cover it. An image is never both: a
-- composite image is never linked as another one's component.
data ImageRole
  = PlainImage
    -- ^ Neither a composite image nor a component.
  | CompositeOf !ImageRange ![ImageName]
    -- ^ A composite image: the range read from its name, and the
    -- components that exist in its folder, in the order of the range
    -- (maybe none).
  | ComponentOf !(NonEmpty ImageName)
    -- ^ A component of the composite images listed.
  deriving (Show, Eq, Generic, Data)

instance Store ImageRole

instance NFData ImageRole where
  rnf PlainImage         = ()
  rnf (CompositeOf r ns) = rnf r `seq` rnf ns
  rnf (ComponentOf ns)   = rnf ns

data Image = Image
    { imgName        :: !ImageName
    , imgParent      :: !ShortText
    , imgRawPath     :: !(Maybe File)
    , imgSidecarPath :: !(Maybe File)
    , imgJpegPath    :: ![File]
    , imgMasterMov   :: !(Maybe File)
    , imgMovs        :: ![File]
    , imgUntracked   :: ![File]
    , imgRole        :: !ImageRole  -- ^ The links are only set once
                                    -- its folder is finished; before,
                                    -- a composite image lists no
                                    -- components, and the other
                                    -- images are 'PlainImage'.
    , imgExif        :: !Exif
    , imgType        :: !MediaType
    , imgStatus      :: !ImageStatus
    , imgFlags       :: !Flags
    } deriving (Show, Eq, Generic, Data)

instance Store Image

instance NFData Image where
  rnf Image{..} = rnf imgName        `seq`
                  rnf imgParent      `seq`
                  rnf imgRawPath     `seq`
                  rnf imgSidecarPath `seq`
                  rnf imgJpegPath    `seq`
                  rnf imgMasterMov   `seq`
                  rnf imgMovs        `seq`
                  rnf imgUntracked   `seq`
                  rnf imgRole        `seq`
                  rnf imgExif        `seq`
                  rnf imgType        `seq`
                  rnf imgStatus      `seq`
                  rnf imgFlags

data InodeInfo = InodeInfo
  { inodeName  :: !FilePath    -- | The basename of the file.
  , inodeDirs  :: ![FilePath]  -- | The directories leading to the file, in reverse order.
                               --   Not all path elements are represented,
                               --   only ones under which we recurse.
  , inodeIsDir :: !Bool
  , inodeMTime :: {-# UNPACK #-} !Timestamp
  , inodeCTime :: {-# UNPACK #-} !Timestamp
  , inodeSize  :: !FileOffset
  }

-- | Return the full path for an inode, including the sub-directories.
inodeFullName  :: InodeInfo -> FilePath
inodeFullName InodeInfo{..} =
  System.FilePath.joinPath . reverse $ inodeName : inodeDirs

instance NFData InodeInfo where
  rnf InodeInfo{..} = rnf inodeName   `seq`
                      rnf inodeDirs   `seq`
                      rnf inodeIsDir  `seq`
                      inodeMTime      `seq`
                      inodeCTime      `seq`
                      inodeSize       `seq`
                      ()

-- | The date of a folder with nothing to date it by, and of a folder
-- that isn't finished yet (see 'Repository.Build.finishFolder'): the
-- day that the times of files count from.
epochDate :: Day
epochDate = fromGregorian 1970 1 1

-- | The year of a day.
dayYear :: Day -> Integer
dayYear d = let (y, _, _) = toGregorian d in y

-- | Extracts the year from a timestamp
localDateToYear :: LocalTime -> Integer
localDateToYear = dayYear . localDay

-- | The year of the image, as determined from Exif data.
imageYear :: Image -> Maybe Integer
imageYear img = do
  let exif = imgExif img
  date <- exifLocalCreateDate exif
  return $ localDateToYear date

-- | The year of the image, as determined from Exif data.
imageYearMonth :: Image -> Maybe (Int, Int)
imageYearMonth img = do
  let exif = imgExif img
  date <- exifLocalCreateDate exif
  let day = localDay date
      (y, m, _) = toGregorian day
  -- Let's hope the year/month stay sane here.
  return (fromIntegral y, fromIntegral m)

imageLocalDate :: Image -> Maybe LocalTime
imageLocalDate = exifLocalCreateDate . imgExif

type ImageTimeKey = (Maybe LocalTime, ImageName)

-- | The range of a composite image (read from its name), if it is one.
imageRange :: Image -> Maybe ImageRange
imageRange img = case imgRole img of
  CompositeOf range _ -> Just range
  _                   -> Nothing

-- | The components of a composite image that are among the given
-- images (those of its folder), in the order of its range.
-- 'Exif.fillCompositeExif' fills the composite image's exif from
-- them. None for an image that is not a composite image, or when none
-- of its components is among the images.
compositeComponents :: Map ImageName Image -> Image -> Maybe (NonEmpty Image)
compositeComponents images img = case imgRole img of
  CompositeOf _ names -> nonEmpty (mapMaybe (`Map.lookup` images) names)
  _                   -> Nothing

-- | The name of the role of an image, without its links. A composite
-- image is one also when none of its components exist. A component
-- is one whether it is hidden or not (see 'isHiddenComponent').
roleName :: ImageRole -> RoleName
roleName PlainImage        = PlainRole
roleName (CompositeOf _ _) = CompositeRole
roleName (ComponentOf _)   = ComponentRole

-- | Whether an image is hidden when browsing: a component (covered by
-- a composite image, even one without an output yet) that has no JPEG
-- of its own ('imgJpegPath', which also holds a camera JPEG next to a
-- raw, as for the statuses).
--
-- Browsing and the viewer leave it out. A search for pictures doesn't
-- look at it, unless the search is about the files (see
-- 'Indexer.searchLooksAt'). Its composite images are found by what
-- they take from it (see 'Exif.fillCompositeExif'). It is a folder's
-- cover only for a search about the files, and the preview rendering
-- after a scan skips it. The statistics, the folder's image table and
-- the image pages list it as any image.
isHiddenComponent :: Image -> Bool
isHiddenComponent img = case imgRole img of
  ComponentOf _ -> null (imgJpegPath img)
  _             -> False

-- | The width and height at which a browser shows an image, if
-- known: the dimensions of the file to view, swapped if its
-- orientation turns it on its side. The image grid shows the previews
-- directly, as images; the previews keep the orientation of the
-- picture as metadata, and browsers apply it to an image they show.
--
-- An image with only a movie is shown as a frame of the movie, so it
-- has the size that the movie plays in, which is the size that the
-- exif data of a movie has (see 'Exif.exifFromRaw').
--
-- This is only a good guess: what is actually shown can be a preview
-- embedded in a raw file or in a movie, with its own dimensions and
-- orientation. The guess is good enough to lay out a page before the
-- pictures load, and to tell the shape ('imageShape') and the aspect
-- ratio ('imageAspect') of a picture.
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

-- | The file that gives an image its shown size: the first processed
-- file, else the raw file, else the movie that is played
-- ('bestMovie'). An image with only a movie is shown as a frame of
-- that movie.
fileToView :: Image -> Maybe File
fileToView img =
  listToMaybe (imgJpegPath img) <|> imgRawPath img <|> bestMovie img

-- | The movie that is played for an image: its first processed movie,
-- else its master movie.
bestMovie :: Image -> Maybe File
bestMovie img =
  case imgMovs img of
    m:_ -> Just m
    _   -> imgMasterMov img

-- | The shape of an image as browsing shows it, from its shown size
-- ('displaySizeForImage'): a square, a landscape (wider than tall)
-- or a portrait (taller than wide). A picture that is nearly square
-- is a square, see 'nearlySquare'.
--
-- An image whose shown size isn't known has no shape: a file that
-- gives no size, or an image without a file to show.
imageShape :: Image -> Maybe ImageShape
imageShape img = shapeOf <$> displaySizeForImage img
  where shapeOf size@(width, height)
          | nearlySquare size = ShapeSquare
          | width > height    = ShapeLandscape
          | otherwise         = ShapePortrait

-- | Whether a size is nearly square: its longer side is at most a
-- tenth longer than its shorter side. So a picture of 1100 by 1000
-- pixels is a square, and one of 1101 by 1000 is not.
nearlySquare :: (Int, Int) -> Bool
nearlySquare (width, height) = 10 * (long - short) <= short
  -- As 'Integer's: ten times the difference doesn't fit an 'Int' for
  -- every size that an 'Int' holds.
  where long = toInteger (max width height)
        short = toInteger (min width height)

-- | The aspect ratio of an image as browsing shows it, from its shown
-- size ('displaySizeForImage'): the ratio of its longer side to its
-- shorter side, whichever of them is the width.
--
-- The values are bands that follow one another without a gap, so
-- every picture of a known size has one:
--
-- * A nearly square picture has the ratio 1:1 ('nearlySquare'), so
--   these are the pictures whose shape is a square ('imageShape').
-- * A picture up to three times as long as it is short has the
--   nearest of the ratios 5:4, 4:3, 3:2, 16:9 and 2:1, where 2:1
--   stands for the wide pictures ('AspectWide'). Two ratios meet at
--   their geometric middle, which is as far from the one as from the
--   other in proportion: 5:4 and 4:3 at about 1.29, 4:3 and 3:2 at
--   about 1.41, 3:2 and 16:9 at about 1.63, 16:9 and the wide
--   pictures at about 1.89.
-- * A longer picture is ultra-wide, as a panorama of many frames is.
--
-- An image whose shown size isn't known has no aspect ratio, as it
-- has no shape.
imageAspect :: Image -> Maybe ImageAspect
imageAspect img = aspectOf <$> displaySizeForImage img
  where
    aspectOf size@(width, height)
      | nearlySquare size       = Aspect1x1
      | below (5, 4) (4, 3)     = Aspect5x4
      | below (4, 3) (3, 2)     = Aspect4x3
      | below (3, 2) (16, 9)    = Aspect3x2
      | below (16, 9) (2, 1)    = Aspect16x9
      | long < 3 * short        = AspectWide
      | otherwise               = AspectUltraWide
      where
        -- As 'Integer's: the products below don't fit an 'Int' for
        -- every size that an 'Int' holds.
        long = toInteger (max width height)
        short = toInteger (min width height)
        -- Whether long:short is below the geometric middle of two
        -- ratios: its square is below their product. In whole
        -- numbers, so that no rounding decides a picture near a
        -- border.
        below :: (Integer, Integer) -> (Integer, Integer) -> Bool
        below (more, less) (more', less') =
          long * long * less * less' < short * short * more * more'

imageTimeKey :: Image -> ImageTimeKey
imageTimeKey img = (imageLocalDate img, imgName img)

-- | Computes the status of an image given the files that back it
-- (raw, jpeg, sidecar).
mkImageStatus :: Config
              -> Maybe File  -- ^ Raw file
              -> [File]      -- ^ Jpeg file(s)
              -> Maybe File  -- ^ Sidecar file
              -> Bool        -- ^ Has movies or untracked files
              -> ImageStatus
mkImageStatus _ Nothing  []    Nothing   False =
  error "imageStatus - neither raw nor standalone nor orphaned nor movies"
mkImageStatus _ Nothing  []    Nothing   True  = ImageProcessed
mkImageStatus _ Nothing  []    (Just _)  _     = ImageOrphaned
mkImageStatus _ Nothing  (_:_) (Just _)  _     = ImageStandalone
  --error "imageStatus - orphaned + jpeg?"
mkImageStatus _ (Just _) []    _         _     = ImageUnprocessed
mkImageStatus _ Nothing  (_:_) _         _     = ImageStandalone
mkImageStatus _ (Just _) (_:_) _         _     = ImageProcessed

mkImage :: Config
        -> ImageName          -- ^ Name
        -> ShortText          -- ^ Parent
        -> Maybe File         -- ^ Raw path
        -> Maybe File         -- ^ Sidecar path
        -> [File]             -- ^ Jpegs
        -> Maybe File         -- ^ Master movie
        -> [File]             -- ^ Movies
        -> [File]             -- ^ Untracked files
        -> Maybe ImageRange   -- ^ Range
        -> MediaType          -- ^ Media type
        -> Flags              -- ^ Flags
        -> Image
mkImage config name parent raw sidecar jpegs mmov movs untrk range mtype =
  let status = mkImageStatus config raw jpegs sidecar
                 (isJust mmov || not (null movs) || not (null untrk))
      exif = promoteFileExif
               (fileExif <$> raw)
               (fileExif <$> sidecar)
               (map fileExif jpegs)
               (fileExif <$> mmov)
               (map fileExif movs)
      role = maybe PlainImage (`CompositeOf` []) range
  in Image name parent raw sidecar jpegs mmov movs untrk role exif mtype status

-- | A picture folder. The values derived from its images (the time
-- index, year, end year, date, group exif, stats and cover
-- candidates) are computed once all its directories are merged, by
-- 'Repository.Build.finishFolder'; until then they are empty. The
-- images' roles, and the statuses and exif that depend on them, are
-- also only final then.
data PicDir = PicDir
  { pdName      :: !ShortText
  , pdMainPath  :: !ShortText
  , pdSecPaths  :: ![ShortText]
  , pdImages    :: !(Map ImageName Image)
  , pdTimeSort  :: !(Set ImageTimeKey)
  , pdUntracked :: ![File]           -- ^ Files of unknown type, not treated as images.
  , pdYear      :: !Integer          -- ^ The year of 'pdDate'.
  , pdEndYear   :: !Integer          -- ^ The year of the folder's latest
                                     -- dated picture, else 'pdYear'
                                     -- (the year of the end of
                                     -- 'folderDaySpan'). With
                                     -- 'pdYear', it bounds the years
                                     -- of its pictures, for the
                                     -- searches by year.
  , pdDate      :: !Day              -- ^ The folder's date: the day of
                                     -- its earliest picture, else of its
                                     -- name, else a guess (see
                                     -- 'Repository.Build.chooseFolderDate').
  , pdExif      :: !GroupExif
  , pdStats     :: !Stats
  , pdCoverCandidates :: ![ImageName]
    -- ^ The images that stand out as the folder's cover, best first
    -- (see 'Repository.Build.coverCandidates'). Names, not images, so
    -- that the cache doesn't hold a second copy of each.
  , pdEvent     :: !EventCuration
  , pdEventErrors :: ![EventFileError]
    -- ^ What is wrong with the folder's @corydalis.yaml@ files.
  } deriving (Show, Generic, Data)

instance Store PicDir

instance NFData PicDir where
  rnf PicDir{..} = rnf pdName      `seq`
                   rnf pdMainPath  `seq`
                   rnf pdSecPaths  `seq`
                   rnf pdImages    `seq`
                   rnf pdTimeSort  `seq`
                   rnf pdUntracked `seq`
                   rnf pdYear      `seq`
                   rnf pdEndYear   `seq`
                   rnf pdDate      `seq`
                   rnf pdExif      `seq`
                   rnf pdStats     `seq`
                   rnf pdCoverCandidates `seq`
                   rnf pdEvent     `seq`
                   rnf pdEventErrors

-- | The days of a folder's first and last dated picture, or the
-- folder's own day (see 'pdDate') twice, when no picture has a date.
folderDaySpan :: PicDir -> (Day, Day)
folderDaySpan dir =
  maybe (day, day) (bimap localDay localDay) (sDateRange (pdStats dir))
  where day = pdDate dir

-- | The number of days a folder spans (see 'folderDaySpan'), the first
-- and the last included.
folderDayCount :: PicDir -> Integer
folderDayCount dir =
  let (start, end) = folderDaySpan dir
  in diffDays end start + 1

type RepoDirs = Map ShortText PicDir

-- | Status of a repository.
data RepoStatus = RepoEmpty    -- ^ Only to be used at application
                               -- startup time!
                | RepoStarting -- ^ Denotes a repository about to be
                               -- rescanned; it still holds the
                               -- previous data (or none, at startup).
                | RepoScanning
                  { rsScanGoal :: !WorkStart
                  }
                | RepoRendering
                  { rsScanResults :: !WorkResults
                  , rsRenderGoal  :: !WorkStart
                  }
                | RepoCleaning
                  { rsScanResults   :: !WorkResults
                  , rsRenderResults :: !WorkResults
                  , rsCleanGoal     :: !WorkStart
                  }
                | RepoFinished
                  { rsScanResults   :: !WorkResults
                  , rsRenderResults :: !WorkResults
                  , rsCleanResults  :: !WorkResults
                  }
                | RepoError !Text
  deriving (Show, Generic, Data)

instance Store RepoStatus

instance NFData RepoStatus where
  rnf RepoEmpty            = ()
  rnf RepoStarting         = ()
  rnf (RepoScanning ws)    = rnf ws
  rnf (RepoRendering s r)  = rnf s `seq` rnf r
  rnf (RepoCleaning s r c) = rnf s `seq` rnf r `seq` rnf c
  rnf (RepoFinished s r c) = rnf s `seq` rnf r `seq` rnf c
  rnf (RepoError t)        = rnf t

instance Default RepoStatus where
  def = RepoEmpty

-- | Whether the repository is being (re)scanned: its status still
-- changes, until it is finished or failed.
repoStatusBusy :: RepoStatus -> Bool
repoStatusBusy RepoEmpty        = True
repoStatusBusy RepoStarting     = True
repoStatusBusy RepoScanning {}  = True
repoStatusBusy RepoRendering {} = True
repoStatusBusy RepoCleaning {}  = True
repoStatusBusy RepoFinished {}  = False
repoStatusBusy RepoError {}     = False

-- | The folders in the order of the folders' views: by day, then by
-- name.
type FoldersByDay = Map (Day, ShortText) PicDir

-- | A folder's place in that order.
folderDayKey :: PicDir -> (Day, ShortText)
folderDayKey dir = (pdDate dir, pdName dir)

data Repository = Repository
  { foldersByName :: !RepoDirs
  , foldersByDay  :: !FoldersByDay
    -- ^ The same folders in another order: see 'setRepoDirs'.
  , repoStats     :: !RepoStats
  , libraryExif   :: !GroupExif
    -- ^ The statistics of all the pictures: see 'setRepoExif'.
  , libraryValues :: !ValueIndex
    -- ^ The distinct values of the text fields, from the folders and
    -- from the statistics: see 'repoValueIndex'.
  , repoStatus    :: !RepoStatus
  , repoSerial    :: !Int
  } deriving (Show)

-- | The folders by name.
repoDirs :: Repository -> RepoDirs
repoDirs = foldersByName

-- | The folders by day, then by name.
repoDirsByDay :: Repository -> FoldersByDay
repoDirsByDay = foldersByDay

-- | Sets the folders of a repository, in both orders, and their names
-- and those of their events, with their counts, in the index of
-- values. This is the only way to set them. The folders must be keyed
-- by their names ('pdName'), as 'Repository.Build.addDirToRepo' keys
-- them: the folders by day are keyed by those names too.
setRepoDirs :: RepoDirs -> Repository -> Repository
setRepoDirs dirs repo =
  repo { foldersByName = dirs
       , foldersByDay =
           Map.fromList [ (folderDayKey dir, dir) | dir <- folders ]
       , libraryValues =
           indexEventNames (Map.toList events) .
           indexFolderNames [ (pdName dir, numPics dir) | dir <- folders ] $
             libraryValues repo
       }
  where
    folders = Map.elems dirs
    -- Each name once, with how many folders declare the event.
    events = Map.fromListWith (+)
               [ (eventName event, 1 :: Int)
               | dir <- folders
               , Just event <- [taggedEvent (pdEvent dir)] ]

-- | The statistics of all the pictures of the library.
repoExif :: Repository -> GroupExif
repoExif = libraryExif

-- | Sets the statistics of all the pictures of the library, and their
-- values in the index of values. This is the only way to set them.
-- They are to be those of its folders ('repoGlobalExif'), which
-- searches rely on (see 'Indexer.findsInLibrary').
setRepoExif :: GroupExif -> Repository -> Repository
setRepoExif exif repo =
  repo { libraryExif   = exif
       , libraryValues = indexStatistics exif (libraryValues repo)
       }

-- | The distinct values of the text fields of the library, for a
-- search that asks whether any value of a field contains a text, and
-- for the values that are offered while a search is typed.
--
-- The index is always that of the library's folders and statistics:
-- 'setRepoDirs' and 'setRepoExif' are the only ways to set those, and
-- each sets its part of the index. It is not kept in the repository
-- cache: a library read from there gets it from the same two.
repoValueIndex :: Repository -> ValueIndex
repoValueIndex = libraryValues

instance NFData Repository where
  rnf Repository{..} =
    rnf foldersByName `seq`
    -- The values are those of the map by name, so only the keys are
    -- left.
    Map.foldrWithKey (\key _ rest -> rnf key `seq` rest) () foldersByDay `seq`
    rnf repoStats `seq`
    rnf libraryExif `seq`
    rnf libraryValues `seq`
    rnf repoStatus `seq`
    rnf repoSerial

-- | Value to be set at application startup time.
--
-- This will allow differentiation from "in progess of rescanning".
startupRepository :: Repository
startupRepository =
   Repository { foldersByName = Map.empty
              , foldersByDay  = Map.empty
              , repoStats     = def
              , libraryExif   = def
              , libraryValues = def
              , repoStatus    = def
              , repoSerial    = 0
              }

-- | What the repository cache holds of a repository: all of it but the
-- folders by day and the index of values, which 'fromStored' builds
-- again from the folders by name and from the statistics. A new field
-- of 'Repository' is stored only if it gets a field here too;
-- 'fromStored' names every field of 'Repository', so that the
-- compiler asks where a new one comes from.
data StoredRepository = StoredRepository
  { srDirs   :: !RepoDirs
  , srStats  :: !RepoStats
  , srExif   :: !GroupExif
  , srStatus :: !RepoStatus
  , srSerial :: !Int
  } deriving (Show, Generic, Data)

instance Store StoredRepository

-- | A repository as the cache holds it.
toStored :: Repository -> StoredRepository
toStored repo =
  StoredRepository { srDirs   = repoDirs repo
                   , srStats  = repoStats repo
                   , srExif   = repoExif repo
                   , srStatus = repoStatus repo
                   , srSerial = repoSerial repo
                   }

-- | The repository that the cache holds, with its folders by day and
-- its index of values.
fromStored :: StoredRepository -> Repository
fromStored stored =
  -- Every field is named, so that the compiler asks for a new one.
  setRepoExif (srExif stored) . setRepoDirs (srDirs stored) $
    Repository { foldersByName = Map.empty
               , foldersByDay  = Map.empty
               , repoStats     = srStats stored
               , libraryExif   = def
               , libraryValues = def
               , repoStatus    = srStatus stored
               , repoSerial    = srSerial stored
               }

-- | Changes an existing repository into starting state.
rescanningRepository :: Repository -> Repository
rescanningRepository repo = repo { repoStatus = RepoStarting }

type FolderClassStats = Map FolderClass Int

-- | Counts of the folders that declare an event, grouped by its
-- kind.
type EventKindStats = Map EventKind Int

-- | Data type holding per-folder picture statistics.
data Stats = Stats
  { sRaw            :: !Int
  , sStandalone     :: !Int
  , sProcessed      :: !Int
  , sOrphaned       :: !Int
  , sUntracked      :: !Int
  , sMovies         :: !Int
  , sRawSize        :: !FileOffset
  , sProcSize       :: !FileOffset
  , sStandaloneSize :: !FileOffset
  , sSidecarSize    :: !FileOffset
  , sUntrackedSize  :: !FileOffset
  , sMovieSize      :: !FileOffset
  , sByCamera       :: !(Map SymbolizedItem (Occurrence CameraInfo))
  , sByLens         :: !(Map SymbolizedItem (Occurrence LensInfo))
  , sPeople         :: !(Set SymbolizedItem)
  , sDateRange      :: !(Maybe DateRange)
  , sShapes         :: !(Map (Maybe ImageShape) Int)
    -- ^ The number of images of each shape (see 'imageShape'), and
    -- under 'Nothing' the number of images that have no shape. A key
    -- that no image has is left out.
  , sAspects        :: !(Map (Maybe ImageAspect) Int)
    -- ^ The number of images of each aspect ratio (see
    -- 'imageAspect'), and under 'Nothing' the number of images that
    -- have none. A key that no image has is left out.
  , sRoles          :: !(Map RoleName Int)
    -- ^ The number of images of each role (see 'roleName'), hidden
    -- components included; a role that no image has is left out.
  } deriving (Show, Generic, Data)

instance Store Stats

instance NFData Stats where
  rnf Stats{..} = rnf sByCamera  `seq`
                  rnf sByLens    `seq`
                  rnf sPeople    `seq`
                  rnf sDateRange `seq`
                  rnf sShapes    `seq`
                  rnf sAspects   `seq`
                  rnf sRoles

data RepoStats = RepoStats
  { rsPicStats   :: !Stats
  , rsFCStats    :: !FolderClassStats
  , rsEventStats :: !EventKindStats
  } deriving (Show, Generic, Data)

instance Store RepoStats

instance NFData RepoStats where
  rnf RepoStats{..} = rnf rsPicStats `seq`
                      rnf rsFCStats `seq`
                      rnf rsEventStats

instance Default RepoStats where
  def = RepoStats def def def

-- | The place of a picture among the results of a search: that of its
-- folder in the order of the folders' views (see 'folderDayKey'),
-- then its own in the folder, by time (see 'imageTimeKey').
type ResultKey = ((Day, ShortText), ImageTimeKey)

-- | A picture's place among the results of a search, given its folder.
resultKey :: PicDir -> Image -> ResultKey
resultKey dir img = (folderDayKey dir, imageTimeKey img)

-- | The pictures a search finds, in their order (see 'ResultKey').
type SearchResultsPics = Map ResultKey Image

-- | Overall search results: the pictures, and the first picture of
-- each of their folders, keyed by the folder's place in the order of
-- the folders' views (see 'folderDayKey').
type SearchResults = (SearchResultsPics, Map (Day, ShortText) Image)

-- | The empty (zero) stats.
zeroStats :: Stats
zeroStats =
  Stats 0 0 0 0 0 0 0 0 0 0 0 0 Map.empty Map.empty Set.empty Nothing Map.empty
        Map.empty Map.empty

instance Default Stats where
  def = zeroStats

-- | The total recorded size in a `Stats` structure.
totalStatsSize :: Stats -> FileOffset
totalStatsSize stats =
  sRawSize stats + sProcSize stats + sStandaloneSize stats +
           sSidecarSize stats + sUntrackedSize stats +
           sMovieSize stats

-- | The total file count in a a `Stats` structure.
totalStatsCount :: Stats -> Int
totalStatsCount stats =
  sRaw stats + sStandalone stats + sProcessed stats
         + sOrphaned stats + sUntracked stats
         + sMovies stats

-- | The number of pictures of a status in the statistics. Movies and
-- entries of unknown type are not counted by status (see
-- 'updateStatsWithPic').
statusCount :: ImageStatus -> Stats -> Int
statusCount ImageOrphaned    = sOrphaned
statusCount ImageStandalone  = sStandalone
statusCount ImageUnprocessed = sRaw
statusCount ImageProcessed   = sProcessed

-- | The number of entries of a type in the statistics: the pictures
-- of every status, the movies, or the entries of unknown type together
-- with the untracked files of the folders (see 'addUntrackedFiles').
typeCount :: MediaType -> Stats -> Int
typeCount MediaImage   stats = sum [ statusCount s stats | s <- [minBound .. maxBound] ]
typeCount MediaMovie   stats = sMovies stats
typeCount MediaUnknown stats = sUntracked stats

-- | The number of images of a shape in the statistics (see
-- 'imageShape'), or with 'Nothing' the number of images that have no
-- shape.
shapeCount :: Maybe ImageShape -> Stats -> Int
shapeCount shape = Map.findWithDefault 0 shape . sShapes

-- | The number of images of an aspect ratio in the statistics (see
-- 'imageAspect'), or with 'Nothing' the number of images that have
-- none.
aspectCount :: Maybe ImageAspect -> Stats -> Int
aspectCount aspect = Map.findWithDefault 0 aspect . sAspects

-- | The number of images of a role in the statistics (see
-- 'roleName').
roleCount :: RoleName -> Stats -> Int
roleCount role = Map.findWithDefault 0 role . sRoles

sumStats :: Stats -> Stats -> Stats
sumStats (Stats r1 s1 p1 h1 u1 m1 rs1 ps1 ss1 sd1 us1 ms1 sc1 sl1 sp1 sdr1 sh1
                ar1 ro1)
         (Stats r2 s2 p2 h2 u2 m2 rs2 ps2 ss2 sd2 us2 ms2 sc2 sl2 sp2 sdr2 sh2
                ar2 ro2) =
  Stats (r1 + r2) (s1 + s2) (p1 + p2) (h1 + h2) (u1 + u2) (m1 + m2)
        (rs1 + rs2) (ps1 + ps2) (ss1 + ss2) (sd1 + sd2) (us1 + us2) (ms1 + ms2)
        sc sl sp sdr sh ar ro

  where sc = Map.unionWith mappend sc1 sc2
        sl = Map.unionWith (<>) sl1 sl2
        sp = Set.union sp1 sp2
        sdr = mergeMinMaxPair sdr1 sdr2
        sh = Map.unionWith (+) sh1 sh2
        ar = Map.unionWith (+) ar1 ar2
        ro = Map.unionWith (+) ro1 ro2

updateStatsWithPic :: Stats -> Image -> Stats
updateStatsWithPic orig img =
  let status = imgStatus img
      stats = case imgType img of
        MediaMovie   -> orig { sMovies    = sMovies orig    + 1 }
        MediaUnknown -> orig { sUntracked = sUntracked orig + 1 }
        MediaImage   -> case status of
          ImageUnprocessed -> orig { sRaw        = sRaw orig        + 1 }
          ImageStandalone  -> orig { sStandalone = sStandalone orig + 1 }
          ImageProcessed   -> orig { sProcessed  = sProcessed orig  + 1 }
          ImageOrphaned    -> orig { sOrphaned   = sOrphaned orig   + 1 }
      rs = sRawSize stats
      rs' = case imgRawPath img of
              Nothing -> rs
              Just f  -> rs + fileSize f
      jpeg_size = foldl' (\s f -> s + fileSize f) 0 (imgJpegPath img)
      ps = sProcSize stats
      ps' = if status == ImageProcessed
              then ps + jpeg_size
              else ps
      ss = sStandaloneSize stats
      ss' = case status of
              ImageStandalone -> ss + jpeg_size
              _               -> ss
      cs = sSidecarSize stats
      cs' = cs + maybe 0 fileSize (imgSidecarPath img)
      exif = imgExif img
      ymdate = imageYearMonth img
      camera = fromMaybe unknownSymbol $ exifCamera exif
      xsize = case imgRawPath img of
               Just f -> fileSize f
               Nothing -> case imgJpegPath img of
                            x:_ -> fileSize x
                            _   -> 0
      doubleUp x = (x, x)
      shutterCount = doubleUp <$> exifShutterCount exif
      -- TODO: do we want local time here, or to push forward the zone
      -- as well?
      captureDate = doubleUp <$> exifLocalCreateDate exif
      ocBuilder i = ocFromSize xsize i ymdate captureDate
      lens = exifLens exif
      lensOcc = ocBuilder lens
      cameraOcc = ocBuilder (CameraInfo camera shutterCount)
      ms = foldl' (\s f -> s + fileSize f) 0 (maybeToList (imgMasterMov img) ++ imgMovs img)
      ms' = sMovieSize orig + ms
      us = sum . map fileSize . imgUntracked $ img
      us' = sUntrackedSize orig + us
      people = sPeople stats `Set.union` exifPeople exif
      shapes = Map.insertWith (+) (imageShape img) 1 (sShapes orig)
      aspects = Map.insertWith (+) (imageAspect img) 1 (sAspects orig)
      roles = Map.insertWith (+) (roleName (imgRole img)) 1 (sRoles orig)
  in stats { sRawSize = rs'
           , sProcSize = ps'
           , sStandaloneSize = ss'
           , sSidecarSize = cs'
           , sMovieSize = ms'
           , sUntrackedSize = us'
           , sByCamera = Map.insertWith (<>) camera cameraOcc (sByCamera orig)
           , sByLens = Map.insertWith (<>) (liName lens) lensOcc (sByLens orig)
           , sPeople = people
           , sDateRange = mergeMinMaxPair (sDateRange orig) captureDate
           , sShapes = shapes
           , sAspects = aspects
           , sRoles = roles
           }

computeImagesStats :: (Foldable a) => a Image -> Stats
computeImagesStats = Data.Foldable.foldl' updateStatsWithPic zeroStats

addUntrackedFiles :: [File] -> Stats -> Stats
addUntrackedFiles files stats =
  stats
    { sUntracked = sUntracked stats + length files
    , sUntrackedSize = sUntrackedSize stats + sum (map fileSize files)
    }

computeFolderStats :: PicDir -> Stats
computeFolderStats dir =
  addUntrackedFiles (pdUntracked dir) (computeImagesStats (pdImages dir))

-- | A pair whose parts are evaluated when it is built. For the
-- accumulator of a strict fold: with a plain pair, only the pair is
-- evaluated at each step, and its parts become chains of pending
-- updates, as long as what is folded over.
data StrictPair a b = StrictPair !a !b

-- | A triple whose parts are evaluated when it is built (see
-- 'StrictPair').
data StrictTriple a b c = StrictTriple !a !b !c

computeRepoStats :: RepoDirs -> RepoStats
computeRepoStats =
  (\(StrictTriple a b c) -> RepoStats a b c) .
  Map.foldl' (\(StrictTriple picstats fcstats eventstats) dir ->
                let stats = pdStats dir
                    fc = folderClassFromStats stats
                    picstats' = sumStats picstats stats
                    fcstats' = Map.insertWith (+) fc 1 fcstats
                    eventstats' = case taggedEvent (pdEvent dir) of
                      Just event -> Map.insertWith (+) (eventKind event) 1 eventstats
                      Nothing    -> eventstats
                in StrictTriple picstats' fcstats' eventstats'
             ) (StrictTriple zeroStats Map.empty Map.empty)

repoGlobalExif :: RepoDirs -> GroupExif
repoGlobalExif =
  Map.foldl' (\e f -> e <> pdExif f) def

-- | The images around a given image in search results, as used for
-- navigating between them.
data ImageNeighbours = ImageNeighbours
  { nbFirst      :: Image         -- ^ The first image in the results.
  , nbPrevFolder :: Maybe Image   -- ^ The first image of the previous folder.
  , nbPrev       :: Maybe Image   -- ^ The previous image.
  , nbNext       :: Maybe Image   -- ^ The next image.
  , nbNextFolder :: Maybe Image   -- ^ The first image of the next folder.
  , nbLast       :: Image         -- ^ The last image in the results.
  } deriving (Show, Eq)

-- | Computes the neighbours of an image in the given search results,
-- given the image's folder.
--
-- Images are ordered by folder, then by their time key (date, then
-- name, so images without a date come first in their folder), and
-- folders as the folders' views order them, by day and then by name
-- (see 'ResultKey'). The image need not be part of the results: the
-- previous and next items are found by its position in that order. If
-- the results are empty, the first and last images are the image itself.
imageNeighbours :: SearchResults -> PicDir -> Image -> ImageNeighbours
imageNeighbours (images, folders) dir img =
  ImageNeighbours
    { nbFirst      = maybe img snd $ Map.lookupMin images
    , nbPrevFolder = snd <$> Map.lookupLT folder folders
    , nbPrev       = snd <$> Map.lookupLT key images
    , nbNext       = snd <$> Map.lookupGT key images
    , nbNextFolder = snd <$> Map.lookupGT folder folders
    , nbLast       = maybe img snd $ Map.lookupMax images
    }
  where key@(folder, _) = resultKey dir img

-- | Compute the number of pictures with an associated raw file.
numRawPics :: PicDir -> Int
numRawPics (pdStats -> s) =
  sRaw s + sProcessed s

numPics :: PicDir -> Int
numPics = Map.size . pdImages

numUnprocessedPics :: PicDir -> Int
numUnprocessedPics = sRaw . pdStats

numProcessedPics :: PicDir -> Int
numProcessedPics = sProcessed . pdStats

numStandalonePics :: PicDir -> Int
numStandalonePics = sStandalone . pdStats

hasViewablePics :: PicDir -> Bool
hasViewablePics folder =
  numProcessedPics folder > 0 ||
  numStandalonePics folder > 0

-- | The class of a folder, from its stats (final once the folder is
-- finished: see 'Repository.Build.finishFolder').
folderClass :: PicDir -> FolderClass
folderClass = folderClassFromStats . pdStats

folderClassFromStats :: Stats -> FolderClass
folderClassFromStats stats@Stats {..} =
  let npics = sRaw + sStandalone + sProcessed + sOrphaned
      has_pics       = npics /= 0
      has_unproc     = sRaw /= 0
      has_standalone = sStandalone /= 0
      all_unproc     = sRaw == npics
      has_raw        = sRaw /= 0 || sProcessed /= 0
      has_orphaned   = sOrphaned /= 0
      has_movies     = sMovies /= 0
      conditions = (has_pics, all_unproc, has_unproc,
                    has_standalone, has_raw, has_orphaned,
                    has_movies)
  in case conditions of
       -- pics all_u  has_u  has_s  has_r  has_or has_m
       -- folder with no pics is empty
       (False, True , False, False, False, False, False) -> FolderEmpty
       -- folder with just movies is Processed, otherwise we don't care about movies.
       (False, True,  False, False, False, False, True)  -> FolderProcessed
       -- folder with all unprocessed is raw
       (True,  True , True , False, _    , False, _)     -> FolderRaw
       -- folder with some unprocessed (and maybe other types) is unprocessed
       (True,  False, True , _    , _    , _    , _)     -> FolderUnprocessed
       -- folder with no raw files is standalone
       (True,  False, False, True , False, False, _)     -> FolderStandalone
       -- folder with both standalone and some raw is mixed
       (True,  False, False, True , True , False, _)     -> FolderMixed
       -- folder with orphaned pictures is mixed
       (True,  False, _    , _    , _    , True,  _ )    -> FolderMixed
       -- othewise, folder is perfect - has only processed files
       (True,  False, False, False, True , False, _)     -> FolderProcessed
       _ -> error $ "Wrong computation in folderClass: stats=" ++ show stats
                    ++ ", conditions=" ++ show conditions

buildGroupExif :: Map ImageName Image -> GroupExif
buildGroupExif =
  Map.foldl' (\e img -> addExifToGroup e (imgExif img)) def

buildTimeSort :: Map ImageName Image -> Set ImageTimeKey
buildTimeSort = Set.fromList . map imageTimeKey . Map.elems

filterImagesByClass :: [ImageStatus] -> Repository -> [Image]
filterImagesByClass classes =
  filterImagesBy (\p -> imgStatus p `elem` classes)

filterImagesBy :: (Image -> Bool) -> Repository -> [Image]
filterImagesBy flt =
  foldl' (\pics folder ->
            Map.foldl' (\l img -> if flt img
                                  then img:l
                                  else l) pics (pdImages folder)
         ) [] . Map.elems . repoDirs

-- | Counts images by an attribute, skipping the images without it.
--
-- Returns the counts and their attributes, the most frequent first (and,
-- for equal counts, the attributes in descending order).
countImagesBy :: Ord a => (Image -> Maybe a) -> [Image] -> [(Int64, a)]
countImagesBy attr =
  sortBy (comparing Down) . map (\(a, b) -> (b, a)) . Map.toList .
  foldl' (\m i -> maybe m (\a -> Map.insertWith (+) a 1 m) (attr i)) Map.empty

-- | The earliest and the latest of the images with a creation date,
-- each with its date and the given attribute.
--
-- Images with the same creation time are ordered by the attribute.
imageDateRange :: Ord a => (Image -> a) -> [Image]
               -> Maybe ((ExifTime, a), (ExifTime, a))
imageDateRange attr images =
  let dated = sort [ (cd, attr i) | i <- images
                                  , Just cd <- [exifCreateDate (imgExif i)] ]
  in fromNullable dated >>= (\nn -> Just (head nn, last nn))

filterFoldersBy :: (PicDir -> Bool) -> Repository -> RepoDirs
filterFoldersBy flt = Map.filter flt . repoDirs

imageHasImages :: Image -> Bool
imageHasImages Image{..} =
  isJust imgRawPath || isJust imgSidecarPath || not (null imgJpegPath)

imageHasMovies :: Image -> Bool
imageHasMovies img =
  isJust (imgMasterMov img) || (not . null . imgMovs) img

imageHasUntracked :: Image -> Bool
imageHasUntracked =
  not . null . imgUntracked

allImageFiles :: Image -> [File]
allImageFiles Image{..} =
  catMaybes [imgRawPath, imgSidecarPath, imgMasterMov] ++
  imgJpegPath ++ imgMovs ++ imgUntracked

-- | Returns the list of (likely, but not guaranteed) viewable files
-- for an image.
allViewableImageFiles :: Image -> [File]
allViewableImageFiles Image{..} =
  imgJpegPath ++ catMaybes [imgRawPath, imgMasterMov] ++ imgMovs

addDirFiles :: PicDir -> [File] -> [File]
addDirFiles dir =
  flip (Map.foldl' (\fs img -> allImageFiles img ++ fs)) (pdImages dir)

allRepoFiles :: Repository -> [File]
allRepoFiles =
  Map.foldl' (flip addDirFiles) [] . repoDirs

-- | The problems of an image: those of its exif's warnings.
imgProblems :: Image -> Set ShortText
imgProblems =
  Set.map exifProblem . exifWarning . imgExif

-- | The name of the problem of an exif warning.
exifProblem :: ShortText -> ShortText
exifProblem = ("exif: " <>)

-- | The problems of a folder's images, with the number of images that
-- have each, and that of the images without any under 'Nothing'.
pdProblems :: PicDir -> NameStats ShortText
pdProblems = problemStats . pdExif

-- | The problems of the library's images, counted as 'pdProblems'.
repoProblems :: Repository -> NameStats ShortText
repoProblems = problemStats . repoExif

-- | The problems named by the warnings in exif statistics. The same
-- prefix before every warning keeps the keys distinct and in their
-- order, as 'Map.mapKeysMonotonic' needs.
problemStats :: GroupExif -> NameStats ShortText
problemStats = Map.mapKeysMonotonic (fmap exifProblem) . gExifWarnings

-- | A revision marker for the repository cache. 'Store' writes nothing
-- for it, but the name of its constructor is part of the shape that
-- 'repoCacheVersion' hashes. Rename the constructor (to the next
-- number) when an encoding changes in a way the shape doesn't show,
-- so that older caches are ignored: a change to a hand-written 'Store'
-- instance (that of 'ShortText' in "Compat.Orphans", or those of
-- 'Regex' and 'SymbolizedItem'), or to a library's encoding of a type
-- whose name stays the same. For a type that 'Exif' uses too (such as
-- 'ShortText' and 'SymbolizedItem'), rename 'Exif.BExifRevision' as
-- well, for the binary exif cache.
--
-- Rename it as well when a value derived while building the folders
-- and the repository is computed differently from the same files
-- (such as the folders' statistics), so that the values of an older
-- cache aren't loaded: the folders' are computed again when loading
-- it (see 'Repository.Build.restoreSharing'), but the repository's
-- own ('repoStats' and 'repoExif', and the errors the scan recorded,
-- such as 'Repository.Build.guessedDates') are loaded as they are,
-- and wouldn't match them. (A change to how a file's exif is read
-- needs a new 'Exif.BExifRevision' too, as a scan reads the binary
-- exif cache first.) The folders by day and the index of values
-- aren't stored, but built again on every load, so a change to
-- 'folderDayKey' or to "Repository.ValueIndex" needs no renaming.
data CacheRevision = CacheRevision6
  deriving (Show, Eq, Generic, Data)

instance Store CacheRevision

-- | What the repository cache holds: the revision marker, the
-- configuration the repository was built with, and the stored form of
-- the repository.
type CachedRepo = (CacheRevision, Config, StoredRepository)

-- | The expected format version of the repository cache, which
-- "Repository.Encoding" uses. The version written to the cache is a
-- hash of the shape of 'CachedRepo' (the names of its types,
-- constructors and fields, and the types of the fields), computed when
-- compiling; the hash here is only checked against it, and the build
-- fails when they differ. Then check that the change is the intended
-- one, and copy the computed hash here: in the build error, it is the
-- one called \"expected\", the one called \"specified\" being this one.
-- It is defined here, not in "Repository.Encoding", because a value
-- used at compile time can't come from the module that uses it.
repoCacheVersion :: VersionConfig CachedRepo
repoCacheVersion = hashedVersionConfig "GFCpl8EcvOUHuXX8CMz8Bv1YiTk="
