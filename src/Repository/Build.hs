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
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE MultiWayIf          #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}

-- | Building images and folders from scanned files, and merging the
-- directories of a folder.
module Repository.Build
  ( addDirToRepo
  , isKnownMediaInode
  , buildFolderFromInodes
  , finishFolder
  , restoreSharing
  , eventFileConflicts
  , leadingDate
  , FolderDateSource(..)
  , nameDate
  , chooseFolderDate
  , guessedDates
  , isUnderSourceDir
  , folderHint
  , folderHighlighted
  , coverCandidates
  , maxCoverCandidates
  , isRejectedPicture
  , folderCoverOrder
  , eventHint
  , hintFromDateRange
  , hintFromPicCount
  , hintMinPics
#ifdef TEST
  , linkComposites
  , linkedStatus
  , linkedExif
  , isBetterMaster
  , selectMasterFile
  , mergePictures
  , mergeFolders
  , splitPathExt
  , mkFileFromInode
  , loadImage
#endif
  ) where

import           Control.Applicative
import           Control.DeepSeq
import           Data.Char               (isDigit)
import           Data.List.NonEmpty      (NonEmpty (..))
import qualified Data.Map.Strict         as Map
import qualified Data.Set                as Set
import qualified Data.Text               as Text
import qualified Data.Text.Short         as TS
import           Data.Time.Calendar
import           Data.Time.Clock.POSIX   (posixSecondsToUTCTime)
import           Data.Time.LocalTime
import           System.FilePath

import           Compat.Orphans          ()
import           Exif
import           Import.NoFoundation     hiding (fileName, fileSize, path)
import           Stats                   (DateRange)

import           Repository
import           Repository.Names
import           Repository.Share
import           Utils.Timestamp         (timestampToPOSIX)

-- | Selects the best master file between two masters.
--
-- We select in the order of extensions as defined in the
-- config. Normally both files should have a raw extension, but we
-- should also handle the \"impossible\" cases: no matching extensions
-- for either file. If the extensions are the same, this will still
-- chew through the list. In both these cases, we (randomly) choose
-- the first file.
isBetterMaster :: [FilePath] -> FilePath -> FilePath -> Bool
isBetterMaster []     _ _ = True
isBetterMaster (e:_ ) a _ | e == a     = True
isBetterMaster (e:_ ) _ b | e == b     = False
isBetterMaster (_:es) a b = isBetterMaster es a b

-- | Selects the best master file when merging images.
--
-- This simply chooses the first hard master file, and returns updated
-- soft master flag and potentially a demoted (usually soft) master to
-- jpeg. It can also be there are two of what we consider real master
-- files, in which case use the config order to select between
-- these. Usually one is really a derivation of the other.
selectMasterFile :: [FilePath] -> (Image -> Maybe File)
                 -> Image -> Image
                 -> (Maybe File, Bool, [File])
selectMasterFile rexts pathfn x y =
  let xsoft = flagsSoftMaster $ imgFlags x
      ysoft = flagsSoftMaster $ imgFlags y
      xraw = pathfn x
      yraw = pathfn y
  in case (xraw, yraw) of
       (Just xf, Just yf)  -> case (xsoft, ysoft) of
                              -- Easy cases: only one is a real master.
                              (False, True)  -> (xraw, False, [yf])
                              (True, False)  -> (yraw, False, [xf])
                              -- Also easy: two soft masters, choose
                              -- either.
                              (True, True)   -> (xraw, True, [yf])
                              -- Hard case: two seemingly real
                              -- masters, let's choose in order of
                              -- priority.
                              (False, False) ->
                                -- TODO: move extension into the file structure.
                                let ext_extract = drop 1 . takeExtension . TS.toString . fileName
                                    x_ext = ext_extract xf
                                    y_ext = ext_extract yf
                                in if isBetterMaster rexts x_ext y_ext
                                     then (xraw, False, [yf])
                                     else (yraw, False, [xf])
       (Just _, Nothing)   -> (xraw, xsoft, [])
       (Nothing, Just _)   -> (yraw, ysoft, [])
       _                   -> (Nothing, False, [])

-- | Merges two images of the same name, from different files. This
-- is only for images not linked yet (see 'finishFolder').
mergePictures :: Config -> Image -> Image -> Image
mergePictures c x y =
  let (rawPath, softmaster, extrajpeg) = selectMasterFile (cfgRawExts c) imgRawPath x y
      -- FIXME: softmaster flag is not really per image… but seems rather per file.
      (masterMov, _, extramovs) = selectMasterFile (cfgRawExts c) imgMasterMov x y
      -- FIXME: we lose here sidecar files.
      sidecarPath = imgSidecarPath x `mplus` imgSidecarPath y
      jpegPath = imgJpegPath x ++ imgJpegPath y ++ extrajpeg
      movs = imgMovs x ++ imgMovs y ++ extramovs
      ityp = imgType x `max` imgType y
      untrk = imgUntracked x ++ imgUntracked y
      status = mkImageStatus c rawPath jpegPath sidecarPath (ityp /= MediaImage)
      exif = promoteFileExif
                (fileExif <$> rawPath) (fileExif <$> sidecarPath)
                (map fileExif jpegPath)
                (fileExif <$> masterMov) (map fileExif movs)
  in force $ x { imgRawPath     = rawPath
               , imgSidecarPath = sidecarPath
               , imgJpegPath    = jpegPath
               , imgFlags       = (imgFlags x) { flagsSoftMaster = softmaster }
               , imgMasterMov   = masterMov
               , imgMovs        = movs
               , imgUntracked   = untrk
               , imgType        = ityp
               -- Only part of the role matters here:
               -- - whether the image is a composite image, and its
               --   range, must be carried forward: 'finishFolder'
               --   reads them from the role, and never sets them. It
               --   is one if either file brings a range (both have the
               --   same name, so the same range);
               -- - but a movie never is, even if another file of the
               --   same name (e.g. a poster) brings a range;
               -- - the links (a composite image's components, and
               --   'ComponentOf') don't matter: 'finishFolder'
               --   recomputes them all, so they start empty here.
               , imgRole        = case (ityp, imageRange x <|> imageRange y) of
                                    (MediaMovie, _) -> PlainImage
                                    (_, Just range) -> CompositeOf range []
                                    (_, Nothing)    -> PlainImage
               , imgStatus      = status
               , imgExif        = exif
               }

-- | Merges two directories of the same folder. The values derived
-- from the images are left as they are (empty, for directories just
-- built): 'finishFolder' computes them once all are merged.
mergeFolders :: Config -> PicDir -> PicDir -> PicDir
mergeFolders c x y =
  force $
  x { pdMainPath = pdMainPath bestMainPath
    , pdSecPaths = pdSecPaths x ++ pdMainPath otherMainPath:pdSecPaths y
    , pdImages = newimages
    , pdUntracked = newuntracked
    , pdEvent = curation
    , pdEventErrors = pdEventErrors x ++ pdEventErrors y ++ unused
    }
  where
    (curation, unused) = pickCuration c (pdEvent x) (pdEvent y)
    -- The main path is that of the directory with more pictures with
    -- a master, then with more pictures.
    (bestMainPath, otherMainPath) =
      case (compare `on` (\z -> (numMasters z, numPics z))) x y of
                                     GT -> (x, y)
                                     _  -> (y, x)
    numMasters = Map.foldl' (\n img -> if isJust (imgRawPath img) then n + 1 else n)
                            (0 :: Int) . pdImages
    newimages = Map.unionWith (mergePictures c) (pdImages x) (pdImages y)
    newuntracked = pdUntracked x ++ pdUntracked y

-- | Picks what a folder's @corydalis.yaml@ says, from two directories
-- of the folder: the one with a file, and if both have one, the one in
-- a source directory (either, if both are). More than one file is an
-- error: the other file is returned as unused, and the scan reports it
-- (see 'eventFileConflicts').
pickCuration :: Config -> EventCuration -> EventCuration
             -> (EventCuration, [EventFileError])
pickCuration _ Unreviewed b = (b, [])
pickCuration _ a Unreviewed = (a, [])
pickCuration c a b
  | not (inSource a) && inSource b = (b, unusedFile a)
  | otherwise                      = (a, unusedFile b)
  where
    inSource = maybe False (isUnderSourceDir c . TS.toString) . curationFile
    unusedFile = map EventFileUnused . maybeToList . curationFile

-- | Whether a path is under one of the source directories (not merely
-- named like one: @\/src-old@ isn't under @\/src@).
isUnderSourceDir :: Config -> FilePath -> Bool
isUnderSourceDir c p =
  any (\d -> addTrailingPathSeparator d `isPrefixOf` p) (cfgSourceDirs c)

-- | The folders (merged, see 'mergeFolders') with more than one
-- @corydalis.yaml@, as scan errors naming the files: the one used
-- first.
eventFileConflicts :: [PicDir] -> [ProgressError]
eventFileConflicts dirs =
  [ ProgressError (TS.toText (pdName d))
      ("more than one corydalis.yaml: " <> Text.intercalate ", " (map TS.toText files))
  | d <- dirs
  , let unused = [ f | EventFileUnused f <- pdEventErrors d ]
  , not (null unused)
  , let files = maybeToList (curationFile (pdEvent d)) ++ unused ]

-- | A date (@YYYY-MM-DD@, a day that exists) at the start of a text,
-- and the rest of the text. Ten characters followed by a digit are
-- part of a longer number, and no date.
leadingDate :: Text -> Maybe (Day, Text)
leadingDate t = do
  let (date, rest) = Text.splitAt 10 t
  [year, month, day] <- Just $ Text.splitOn "-" date
  guard $ map Text.length [year, month, day] == [4, 2, 2]
  guard $ Text.all isDigit (year <> month <> day)
  guard $ not (maybe False (isDigit . fst) (Text.uncons rest))
  valid <- fromGregorianValid <$> readMay year <*> readMay month <*> readMay day
  (, rest) <$> valid

-- | The first date in a folder's name, wherever it stands (see
-- 'leadingDate'). Ten characters with a digit right before or after
-- them are part of a longer number, and no date.
nameDate :: Text -> Maybe Day
nameDate name = listToMaybe
  [ day
  | (before, rest) <- zip (Text.inits name) (Text.tails name)
  , not (endsWithDigit before)
  , Just (day, _) <- [leadingDate rest] ]
  where
    endsWithDigit = maybe False (isDigit . snd) . Text.unsnoc

-- | Where a folder's date comes from.
data FolderDateSource
  = DateFromPictures  -- ^ The earliest exif date of its pictures.
  | DateFromName      -- ^ A date in its name (see 'nameDate').
  | DateGuessed       -- ^ The times of its files: a guess, which the
                      -- scan reports (see 'guessedDates').
  | DateUnknown       -- ^ None of these, for a folder without files:
                      -- 'epochDate', which the scan reports too.
  deriving (Show, Eq)

-- | A folder's date and where it comes from, given the folder's name,
-- the earliest day among its pictures, if any has a date, and all its
-- files. The first of these that gives a date wins: the pictures, the
-- name, then the day of the earliest time (modification or change) of
-- the files, in UTC; a folder without files is dated 'epochDate'.
chooseFolderDate :: ShortText -> Maybe Day -> [File]
                 -> (Day, FolderDateSource)
chooseFolderDate name pictures files
  | Just day <- pictures = (day, DateFromPictures)
  | Just day <- nameDate (TS.toText name) = (day, DateFromName)
  | Just time <- minimumMay times = (fileDay time, DateGuessed)
  | otherwise = (epochDate, DateUnknown)
  where
    times = concatMap (\f -> [fileMTime f, fileCTime f]) files
    fileDay = utctDay . posixSecondsToUTCTime . timestampToPOSIX

-- | The date of a folder whose images and statistics are finished (see
-- 'finishFolder'), and where it comes from. The statistics hold the
-- earliest date among the pictures.
finishedDate :: PicDir -> (Day, FolderDateSource)
finishedDate dir =
  chooseFolderDate (pdName dir) (localDay . fst <$> sDateRange (pdStats dir))
                   (concatMap allImageFiles (Map.elems (pdImages dir)) ++
                    pdUntracked dir)

-- | The folders (finished, see 'finishFolder') whose date is a guess
-- or unknown, as scan errors.
guessedDates :: [PicDir] -> [ProgressError]
guessedDates dirs =
  [ ProgressError (TS.toText (pdName d)) (prefix <> reason)
  | d <- dirs
  , (date, source) <- [finishedDate d]
  , let day = pack (showGregorian date)
  , reason <- case source of
      DateGuessed -> [": dated " <> day <> " by the times of its files"]
      DateUnknown -> [", and it has no files: dated " <> day]
      DateFromPictures -> []
      DateFromName -> [] ]
  where
    prefix = "no picture has a date and the name holds none"

addDirToRepo :: Config -> PicDir -> RepoDirs -> RepoDirs
addDirToRepo config dir =
  Map.insertWith (mergeFolders config) (pdName dir) dir

-- | Strict application of the 'Just' constructor. This is useful as
-- the Maybe type is not strict in its contained value.
strictJust :: a -> Maybe a
strictJust !a = Just a

addImg :: Config -> Map ImageName Image -> Image -> Map ImageName Image
addImg config m i = Map.insertWith (mergePictures config) (imgName i) i m

-- | Split a path into basename and extension without the leading dot.
splitPathExt :: FilePath -> (FilePath, Text)
splitPathExt path =
  let (stem, ext') = splitExtension path
      ext = Text.pack $ case ext' of
        '.':v -> v
        _     -> ext'
  in (stem, ext)

isKnownMediaExt :: Config -> Text -> Bool
isKnownMediaExt config = (`Set.member` cfgAllMediaExts config)

isKnownMediaInode :: Config -> InodeInfo -> Bool
isKnownMediaInode config =
  isKnownMediaExt config . snd . splitPathExt . inodeFullName

-- | Builds a `File` object from its base `Inode` and other data.
mkFileFromInode :: SymbolizedItem -> InodeInfo -> Exif -> File
mkFileFromInode parent ii exif =
  File { fileName   = TS.fromString $ inodeName ii
        -- TODO: keep reverse, forward, symbolize?
        , fileDirs   = mkSymbolizedItem . System.FilePath.joinPath . reverse $ inodeDirs ii
        , fileCTime  = inodeCTime ii
        , fileMTime  = inodeMTime ii
        , fileSize   = inodeSize ii
        , fileParent = parent
        , fileExif   = exif
        }

-- | Whether a folder looks like an event, whatever it declares (which
-- 'folderHighlighted' takes into account): see 'eventHint'. It is computed when needed, from the values
-- the folder keeps anyway, and never stored, so the rules can change
-- without changing the repository cache. It needs a finished folder
-- (see 'finishFolder'): until then, its date range is empty.
folderHint :: PicDir -> Maybe EventHint
folderHint dir = eventHint (sDateRange (pdStats dir)) (Map.size (pdImages dir))

-- | Whether a folder is highlighted as an event: if it declares one,
-- or if it declares nothing (neither an event nor day-to-day) and
-- looks like one ('folderHint').
folderHighlighted :: PicDir -> Bool
folderHighlighted dir =
  case pdEvent dir of
    Tagged {}   -> True
    DayToDay {} -> False
    Unreviewed  -> isJust (folderHint dir)

-- | What makes a picture stand out as its folder's cover, compared
-- from the first value on, each only breaking the ties of the ones
-- before it, bigger being better: its rating (an unrated picture
-- counts as rated 0, a rejected one is rated below 0, see
-- 'isRejectedPicture'), how many people are named in it, how many
-- keywords it has, and whether it has a title or a caption.
coverSignals :: Image -> (Int, Int, Int, Bool)
coverSignals img =
  let exif = imgExif img
  in ( fromMaybe 0 (exifRating exif)
     , Set.size (exifPeople exif)
     , Set.size (exifKeywords exif)
     , isJust (exifTitle exif) || isJust (exifCaption exif)
     )

-- | Whether a picture was rejected: rated below 0, as several
-- programs write a rejection.
isRejectedPicture :: Image -> Bool
isRejectedPicture = maybe False (< 0) . exifRating . imgExif

-- | The images of a folder that stand out most as its cover, at most
-- 'maxCoverCandidates' of them: those with any of the 'coverSignals',
-- best first, equal ones in the order of their names. A rejected
-- picture is never one, whatever else it has, as its rating compares
-- first. Neither is a hidden component (see 'isHiddenComponent'),
-- which is never a cover: its composite images stand out by their own
-- values, which include the people and keywords of their components
-- (see 'fillCompositeExif'). So the folder's images must be linked
-- already (as 'finishFolder' does).
coverCandidates :: Map ImageName Image -> [ImageName]
coverCandidates =
  take maxCoverCandidates . map imgName . sortOn (Down . coverSignals) .
    filter (\img -> coverSignals img > noSignals && not (isHiddenComponent img)) .
    Map.elems
  where noSignals = (0, 0, 0, False)

-- | How many cover candidates a folder keeps at most, so that they
-- take little memory however many of its pictures stand out. A search
-- that finds all of a folder's pictures (the common case) only needs
-- the first that can be shown; a few more make up for those that
-- can't (such as a rated sidecar whose raw file is gone). A search
-- that finds none of them falls back to the order of the names.
maxCoverCandidates :: Int
maxCoverCandidates = 10

-- | A folder's images, in the order in which they are tried as its
-- cover: its cover candidates ('pdCoverCandidates'), then all its
-- images in the order of their names, the rejected ones last. So a
-- candidate comes twice, which changes nothing for the first image
-- that fits. It needs a finished folder (see 'finishFolder'): until
-- then, it has no candidates.
folderCoverOrder :: PicDir -> [Image]
folderCoverOrder dir =
  let images = pdImages dir
      candidates = mapMaybe (`Map.lookup` images) (pdCoverCandidates dir)
      (rejected, others) = partition isRejectedPicture (Map.elems images)
  in candidates ++ others ++ rejected

-- | Whether a folder looks like an event, from the dates its pictures
-- span and from how many they are. The dates come first, as they say
-- more about the kind of event; so the count only matters for
-- pictures of a short span, or without dates: that many were most
-- likely taken on an occasion (an outing, a party), unlike the few of
-- an ordinary day.
eventHint :: Maybe DateRange -> Int -> Maybe EventHint
eventHint range npics = hintFromDateRange range <|> hintFromPicCount npics

-- | The hint from the dates a folder's pictures span: several days if
-- the last one's date is more than two days after the first one's
-- (e.g. the 1st to the 4th), a week or more if at least seven days
-- after.
hintFromDateRange :: Maybe DateRange -> Maybe EventHint
hintFromDateRange range = do
  (start, end) <- range
  let days = diffDays (localDay end) (localDay start)
  guard $ days > 2
  pure $ if days >= 7 then AWeekOrMore else SeveralDays

-- | The least number of pictures from which a folder looks like an
-- event by their number alone (see 'hintFromPicCount').
hintMinPics :: Int
hintMinPics = 52

-- | The hint from the number of pictures of a folder: from
-- 'hintMinPics' pictures.
hintFromPicCount :: Int -> Maybe EventHint
hintFromPicCount npics = do
  guard $ npics >= hintMinPics
  pure ManyPictures

-- | Classifies a scanned inode into an image.
loadImage :: Config
          -> ShortText           -- ^ Folder name.
          -> SymbolizedItem      -- ^ Parent directory path.
          -> Bool                -- ^ Whether the file comes from a source directory.
          -> Map Text EExif      -- ^ Exif cache keyed by inode full name.
          -> InodeInfo           -- ^ Filesystem inode to classify.
          -> Image
loadImage config tname parent isSource lcache ii =
  let rawe = cfgRawExtsSet config
      side = cfgSidecarExts config
      jpeg = cfgJpegExts config
      move = cfgMovieExts config
      ewarn txt = def { exifWarning = Set.singleton txt }
      file_name = inodeFullName ii
      file_text = Text.pack file_name
      (base_full, ext) = splitPathExt file_name
      (base_name, name_range) = parseImageName config base_full
      base_name_text = Text.pack base_name
      exif = case file_text `Map.lookup` lcache of
               Nothing         -> ewarn "Internal error: exif not read"
               Just (Left msg) -> ewarn $ "Cannot read exif: " `TS.append` TS.fromText msg
               Just (Right e)  -> e
      file_obj = mkFileFromInode parent ii exif
      just_file = strictJust file_obj
      isSoftMaster = is_jpeg && isSource
      raw_file =
        if ext `Set.member` rawe || isSoftMaster
        then just_file
        else Nothing
      sidecar_file =
        if ext `Set.member` side
        then just_file
        else Nothing
      is_jpeg = ext `Set.member` jpeg
      is_mov = ext `Set.member` move
      m_mov = if is_mov && isSource
                then just_file
                else Nothing
      jpeg_file = [file_obj | is_jpeg && not isSource]
      p_mov = [file_obj | is_mov && not isSource]
      -- A movie is never a composite image: its name is read as for
      -- the other files, but it has no range.
      range = if is_mov then Nothing else name_range
      flags = Flags {
        flagsSoftMaster = isSoftMaster
        }
      mtype = if | is_mov     -> MediaMovie
                 | null untrk -> MediaImage
                 | otherwise  -> MediaUnknown
      untrk = case (raw_file, jpeg_file, sidecar_file, m_mov, p_mov) of
        (Nothing, [], Nothing, Nothing, []) -> [file_obj]
        _                                   -> []
  in force $
       mkImage config (ImageName (TS.fromText base_name_text)) tname
       raw_file sidecar_file jpeg_file m_mov p_mov
       untrk range mtype flags

-- | Builds a folder from already-scanned inodes and exif data.
buildFolderFromInodes :: Config
                      -> String              -- ^ Folder name.
                      -> FilePath            -- ^ Folder path on disk.
                      -> Bool                -- ^ Whether the folder is under a source directory.
                      -> [InodeInfo]         -- ^ Inodes belonging to the folder.
                      -> Map Text EExif      -- ^ Exif cache keyed by inode full name.
                      -> EventCuration       -- ^ What the folder's @corydalis.yaml@ says, if any.
                      -> PicDir
buildFolderFromInodes config name path isSource contents lcache curation =
  let tname = TS.fromString name
      dirpath = TS.fromString path
      parent = mkSymbolizedItem dirpath
      (known, otherFiles) = partition (isKnownMediaInode config) contents
      images = foldl' (\images' f ->
                         addImg config images' (loadImage config tname parent isSource lcache f)
                      ) Map.empty known
      untracked = map (\ii -> mkFileFromInode parent ii def) otherFiles
  -- The derived values are left empty, and the date is 'epochDate':
  -- 'finishFolder' computes them, once the folder's directories are
  -- merged.
  in PicDir { pdName = tname
            , pdMainPath = dirpath
            , pdSecPaths = []
            , pdImages = images
            , pdTimeSort = Set.empty
            , pdUntracked = untracked
            , pdYear = dayYear epochDate
            , pdEndYear = dayYear epochDate
            , pdDate = epochDate
            , pdExif = def
            , pdStats = zeroStats
            , pdCoverCandidates = []
            , pdEvent = curation
            , pdEventErrors = [] }

-- | Links the composite images of a folder to their components, by
-- name: a composite image (an image with a range) lists the images of
-- its range that exist, in order, and each of them lists the composite
-- images covering it. A composite image is never linked as a
-- component (with the sample regexes, a name can't be both, but the
-- regexes can be changed), and neither is a movie, as movies are not
-- part of composite images.
linkComposites :: Map ImageName Image -> Map ImageName Image
linkComposites images =
  Map.mapWithKey (\name img -> img { imgRole = role name img }) images
  where
    -- Each composite image, with the names of its range that are
    -- components (a map of names to lists of names). For each image,
    -- 'imageRange' gives Nothing if it is not a composite image, and
    -- 'Map.mapMaybe' drops it; otherwise, inside the Just ('fmap'),
    -- the names of the range are listed and only the components kept.
    -- E.g. @d_01-03@ gives @[d_01, d_03]@ when @d_02@ is missing.
    composites = Map.mapMaybe (fmap (filter canBeComponent . rangeNames) . imageRange) images
    -- Whether a name can be a component: an image of the folder that
    -- is neither a composite image itself nor a movie.
    canBeComponent name =
      maybe False (\img -> isNothing (imageRange img) && imgType img /= MediaMovie)
            (Map.lookup name images)
    -- The reverse of 'composites': each component, with the composite
    -- images covering it, in the order of their names. It is built
    -- from all the (component, composite) pairs, merging the lists of
    -- the same component. 'Map.fromListWith' calls its function as
    -- @f new old@: going through the composite images in descending
    -- order, and putting the new one first, gives ascending lists, at
    -- a constant cost per pair (as '<>' walks only its left side).
    coveredBy = Map.fromListWith (<>)
                  [ (component, composite :| [])
                  | (composite, components) <- Map.toDescList composites
                  , component <- components ]
    -- A composite image keeps its range, and gets its components from
    -- 'composites'. That lookup can't fail, as 'composites' has an
    -- entry for every image with a range, but the types can't say so:
    -- the default is never used.
    role name img =
      case imgRole img of
        CompositeOf range _ -> CompositeOf range (Map.findWithDefault [] name composites)
        _                   -> maybe PlainImage ComponentOf (Map.lookup name coveredBy)

-- | The status of an image once its folder's links are known. A
-- component with a master and no output of its own (unprocessed)
-- counts as processed, as soon as a composite image covers it (even
-- one without an output yet). A composite image with an output and no
-- master (standalone) counts as processed when any of its components
-- has a master. Other images keep the status their files give.
linkedStatus :: Map ImageName Image -> Image -> ImageStatus
linkedStatus images img =
  case (imgRole img, imgStatus img) of
    (ComponentOf _, ImageUnprocessed) -> ImageProcessed
    (CompositeOf _ components, ImageStandalone)
      | any hasMaster components -> ImageProcessed
    (_, status) -> status
  where hasMaster name = maybe False (isJust . imgRawPath) (Map.lookup name images)

-- | Fills in a composite image's exif from its components' (see
-- 'fillCompositeExif'). Other images are left as they are.
linkedExif :: Map ImageName Image -> Image -> Exif
linkedExif images img =
  case compositeComponents images img of
    Just components -> fillCompositeExif (imgExif <$> components) (imgExif img)
    Nothing         -> imgExif img

-- | Restores, in a folder read from the repository cache, the sharing
-- between its values that a scan builds, and that reading the cache
-- loses, as each value is decoded on its own, as a copy. Without it, a
-- repository read from the cache takes more memory than the one the
-- scan built, e.g. an image's exif is then a copy of what it takes
-- from its files' exif, and the time index holds copies of the images'
-- names and of the parts of their dates.
--
-- Each image's exif is computed again from its files' exif, as a scan
-- does ('promoteFileExif', as in 'mkImage' and 'mergePictures'), the
-- images are keyed by their own names and get the folder's name as
-- their parent's (as a scan gives them), and the folder is finished
-- again ('finishFolder'). That shares the equal exif values of the
-- files and images, which decoding also loses, and builds the links,
-- the composite images' exif and the values derived from the images.
-- Finishing a folder a second time gives the same folder, so
-- the result is equal to the folder read, except that the cameras and
-- lenses that movies got from other images are gone: as they depend on
-- the whole library, they must be filled in again once all folders are
-- restored (see 'Repository.Equipment.fillEquipment').
restoreSharing :: PicDir -> PicDir
restoreSharing dir =
  let fromFiles img =
        img { imgParent = pdName dir
            , imgExif = promoteFileExif (fileExif <$> imgRawPath img)
                                        (fileExif <$> imgSidecarPath img)
                                        (map fileExif (imgJpegPath img))
                                        (fileExif <$> imgMasterMov img)
                                        (map fileExif (imgMovs img)) }
      -- Keyed by the images' own names, not by the decoded keys, which
      -- are copies of them. As each key equals its image's name, the
      -- list is still in ascending order.
      images = Map.fromDistinctAscList
                 [ (imgName img, fromFiles img) | (_, img) <- Map.toAscList (pdImages dir) ]
  in finishFolder dir { pdImages = images }

-- | Finishes a folder, once all its directories are merged: shares
-- the equal exif values of its files and images ('shareFolder'), links
-- the composite images and their components, sets the statuses and the
-- composite images' exif that depend on the links, and computes the
-- values derived from the images, once, from the final images. Until
-- then, these values are empty (see 'buildFolderFromInodes' and
-- 'mergeFolders').
--
-- The sharing comes first, so that the composite images' exif and the
-- derived values (e.g. the time index's local times) are built from
-- the values kept, and don't hold on to the copies it drops.
finishFolder :: PicDir -> PicDir
finishFolder unshared =
  let dir = shareFolder unshared
      linked = linkComposites (pdImages dir)
      images = Map.map (\img -> img { imgStatus = linkedStatus linked img
                                    , imgExif = linkedExif linked img
                                    }) linked
      stats = addUntrackedFiles (pdUntracked dir) (computeImagesStats images)
      (date, _) = finishedDate dir { pdImages = images, pdStats = stats }
      finished = dir { pdImages = images
                     , pdTimeSort = buildTimeSort images
                     , pdYear = dayYear date
                     , pdDate = date
                     , pdExif = buildGroupExif images
                     , pdStats = stats
                     , pdCoverCandidates = coverCandidates images
                     }
  in finished { pdEndYear = dayYear (snd (folderDaySpan finished)) }
