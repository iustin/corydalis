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
{-# LANGUAGE RecordWildCards   #-}

-- | Where an image's exif comes from: its files' exif (and, for a
-- composite image, what its components give), the merge of them, and
-- which of them each field was taken from, as the image page shows
-- them; and which fields of a movie come from none of them, but from
-- other images (see "Repository.Equipment"). Computed for one image
-- when its page is asked for; the repository keeps none of it (see
-- 'Exif.mergeFileExifs').
module Handler.ExifSources
  ( SourceRole(..)
  , roleLabel
  , ExifSource(..)
  , ImageExifSources(..)
  , imageExifSources
  , sourcesOfFields
  , FieldRow(..)
  , fieldRows
  , RowGroup(..)
  , rowGroup
  , fieldLabel
  , fieldText
  , fieldHtml
  , orientationText
  ) where

import           Control.Monad.Trans.Writer.Strict (runWriter, tell)
import           Data.List.NonEmpty                (NonEmpty)
import qualified Data.List.NonEmpty                as NonEmpty
import qualified Data.Set                          as Set
import qualified Data.Text                         as Text
import qualified Data.Text.Short                   as TS

import           Exif
import           Handler.Utils                     (formatFlashSource,
                                                    showExifTime)
import           Import
import           Repository

-- | What a source of an image's exif is: one of its files, by its
-- place in the image, or the components of a composite image, taken
-- together.
data SourceRole
  = RoleRaw
  | RoleSidecar
  | RoleProcessed
  | RoleMasterMovie
  | RoleMovie
  | RoleComponents
  deriving (Show, Eq)

-- | How a source's role is shown.
roleLabel :: SourceRole -> Text
roleLabel RoleRaw         = "Raw"
roleLabel RoleSidecar     = "Sidecar"
roleLabel RoleProcessed   = "Processed"
roleLabel RoleMasterMovie = "Master movie"
roleLabel RoleMovie       = "Movie"
roleLabel RoleComponents  = "Components"

-- | A source of an image's exif.
data ExifSource = ExifSource
  { srcRole :: !SourceRole
  , srcName :: !Text
    -- ^ The file's path in its folder, or the names of the first and
    -- of the last component.
  , srcFile :: !(Maybe File)
    -- ^ The file; none for the components.
  , srcExif :: !Exif
    -- ^ The file's exif, or what the components give
    -- ('Exif.componentsExif').
  } deriving (Show, Eq)

-- | The sources of an image's exif, and what was taken from which.
data ImageExifSources = ImageExifSources
  { iesSources :: ![ExifSource]
    -- ^ The sources, in the order the merge prefers them (see
    -- 'Exif.filePreferenceOrder'), and the components last.
  , iesExif    :: !Exif
    -- ^ The image's exif, merged from them (and for a movie, with the
    -- camera and lens filled in).
  , iesNotes   :: ![(ExifField, ExifSource)]
    -- ^ Each field with the sources it was taken from, as the merge
    -- noted them (see 'Exif.mergeFileExifs'): one for most fields,
    -- each one adding to them for the people, keywords and warnings,
    -- and none for a field no source has, for the MIME type, or for
    -- a field filled in.
  , iesFilledIn :: ![ExifField]
    -- ^ The fields of a movie's camera and lens that were not taken
    -- from its files, but filled in from other images (see
    -- 'Repository.Equipment.fillEquipment').
  }

-- | How the components of a composite image are named as a source:
-- the first and the last of them, or the only one.
componentsName :: NonEmpty Image -> Text
componentsName found
  | firstName == lastName = firstName
  | otherwise             = firstName <> " to " <> lastName
  where nameOf = TS.toText . unImageName . imgName
        firstName = nameOf (NonEmpty.head found)
        lastName = nameOf (NonEmpty.last found)

-- | Merges an image's exif again, as the scan does, noting where each
-- field comes from: from the image's files, and, for a composite
-- image, from its components among the given images (those of its
-- folder). What a movie's files don't say of its camera and lens
-- depends on the whole library, so it is not worked out again, but
-- taken from the movie's exif.
imageExifSources :: Map ImageName Image -> Image -> ImageExifSources
imageExifSources images img =
  let fromFile role file =
        ExifSource role (pack (fileRelPath file)) (Just file) (fileExif file)
      raw = fromFile RoleRaw <$> imgRawPath img
      sidecar = fromFile RoleSidecar <$> imgSidecarPath img
      processed = map (fromFile RoleProcessed) (imgJpegPath img)
      masterMovie = fromFile RoleMasterMovie <$> imgMasterMov img
      movies = map (fromFile RoleMovie) (imgMovs img)
      components = componentsSource <$> compositeComponents images img
      componentsSource found =
        ExifSource RoleComponents (componentsName found) Nothing
                   (componentsExif (imgExif <$> found))
      note field source = tell [(field, source)]
      (exif, notes) = runWriter $ do
        merged <- mergeFileExifs note srcExif raw sidecar processed masterMovie movies
        case components of
          Just c  -> fillCompositeExifWith note c (srcExif c) merged
          Nothing -> return merged
      -- The merged exif, with the fields that 'fillEquipment' fills in.
      result
        | imgType img == MediaMovie =
            exif { exifCamera = exifCamera (imgExif img)
                 , exifSerial = exifSerial (imgExif img)
                 , exifLens   = exifLens (imgExif img) }
        | otherwise = exif
      -- A keyword of a file that names a person of a component is no
      -- keyword of the image (see 'fillCompositeExifWith'). The merge
      -- of the files, which comes first, doesn't know these people:
      -- its note of the keywords is dropped for a file that has no
      -- other keyword.
      givesKeyword FieldKeywords source =
        not (exifKeywords (srcExif source) `Set.isSubsetOf` exifPeople result)
      givesKeyword _ _ = True
      filledIn = [ field | field <- [minBound .. maxBound]
                         , fieldText field result /= fieldText field exif ]
  in ImageExifSources
       { iesSources = filePreferenceOrder raw sidecar processed masterMovie movies ++
                      maybeToList components
       , iesExif = result
       , iesNotes = filter (\(field, source) -> field `notElem` filledIn &&
                                                 givesKeyword field source) notes
       , iesFilledIn = filledIn
       }

-- | The sources that the given fields were taken from, in the order of
-- the sources, each once.
sourcesOfFields :: ImageExifSources -> [ExifField] -> [ExifSource]
sourcesOfFields ies fields =
  let used = [ source | (field, source) <- iesNotes ies, field `elem` fields ]
  in filter (`elem` used) (iesSources ies)

-- | A field of an image's exif, compared between its sources.
data FieldRow = FieldRow
  { frField  :: !ExifField
  , frResult :: !(Maybe Text)
    -- ^ The image's value.
  , frFrom   :: ![ExifSource]
    -- ^ The sources it was taken from.
  , frCells  :: ![(ExifSource, Maybe Text)]
    -- ^ Each source's own value, in the order of the sources. A
    -- composite image doesn't take every value that its components
    -- give (see 'Exif.fillCompositeExif'): the values it doesn't take
    -- are there, but not taken.
  , frFilledIn :: !Bool
    -- ^ Whether the image's value was filled in from other images (see
    -- 'iesFilledIn').
  }

-- | The rows comparing each field of an image's exif between its
-- sources, in the order of the fields.
fieldRows :: ImageExifSources -> [FieldRow]
fieldRows ImageExifSources{..} =
  [ FieldRow { frField = field
             , frResult = fieldText field iesExif
             , frFrom = [ source | (f, source) <- iesNotes, f == field ]
             , frCells = [ (source, sourceText field source) | source <- iesSources ]
             , frFilledIn = field `elem` iesFilledIn
             }
  | field <- [minBound .. maxBound] ]

-- | A source's own value of a field, as text. The components of a
-- composite image give no orientation. Every exif has one, so the
-- exif of what they give ('Exif.componentsExif') has the default one,
-- which says nothing of them.
sourceText :: ExifField -> ExifSource -> Maybe Text
sourceText FieldOrientation ExifSource{srcRole = RoleComponents} = Nothing
sourceText field source = fieldText field (srcExif source)

-- | How a field compares between the sources, from the groups the image
-- page shows first to the last. 'GroupInNone' stays last: the page only
-- names its fields, after the groups.
data RowGroup
  = GroupFilledIn
    -- ^ The image's value is from other images, not from the sources.
  | GroupDiffer
    -- ^ The sources have different values.
  | GroupMissingInSome
    -- ^ The sources that have a value agree, but some have none.
  | GroupSameInAll
    -- ^ All sources have the same value.
  | GroupNotMerged
    -- ^ Each file's own (the MIME type), never merged.
  | GroupInNone
    -- ^ No source has a value.
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | How a field compares between the sources. The components' value
-- counts only if the composite image took it.
rowGroup :: FieldRow -> RowGroup
rowGroup FieldRow{..}
  | frFilledIn = GroupFilledIn
  | frField == FieldMimeType = GroupNotMerged
  | otherwise =
      case catMaybes counted of
        [] -> GroupInNone
        present@(value:others)
          | any (/= value) others -> GroupDiffer
          | length present < length counted -> GroupMissingInSome
          | otherwise -> GroupSameInAll
  where
    counted = [ value
              | (source, value) <- frCells
              , srcRole source /= RoleComponents || source `elem` frFrom ]

-- | How a field is named on the image page.
fieldLabel :: ExifField -> Text
fieldLabel field =
  case field of
    FieldPeople       -> "People"
    FieldKeywords     -> "Keywords"
    FieldCountry      -> "Country"
    FieldProvince     -> "Province"
    FieldCity         -> "City"
    FieldLocation     -> "Location"
    FieldCamera       -> "Camera"
    FieldModel        -> "Camera model"
    FieldSerial       -> "Camera serial"
    FieldMake         -> "Camera make"
    FieldLensName     -> "Lens"
    FieldLensSpec     -> "Lens specification"
    FieldLensFL       -> "Lens focal length"
    FieldLensAperture -> "Lens aperture"
    FieldLensSerial   -> "Lens serial"
    FieldLensMake     -> "Lens make"
    FieldCreateDate   -> "Capture time"
    FieldTitle        -> "Title"
    FieldCaption      -> "Caption"
    FieldAperture     -> "Aperture"
    FieldFocalLength  -> "Focal length"
    FieldFL35mm       -> "Focal length (35 mm)"
    FieldISO          -> "ISO"
    FieldSSpeedDesc   -> "Shutter speed"
    FieldSSpeedVal    -> "Exposure time"
    FieldShutterCount -> "Shutter count"
    FieldOrientation  -> "Orientation"
    FieldRating       -> "Rating"
    FieldFlashSource  -> "Flash"
    FieldFlashMode    -> "Flash mode"
    FieldWidth        -> "Width"
    FieldHeight       -> "Height"
    FieldMegapixels   -> "Megapixels"
    FieldMimeType     -> "MIME type"
    FieldWarnings     -> "Warnings"

-- | A field's value in an exif, as text; none if the exif doesn't have
-- the field (it has the default value). Every exif has an orientation.
fieldText :: ExifField -> Exif -> Maybe Text
fieldText field Exif{..} =
  case field of
    FieldPeople       -> names exifPeople
    FieldKeywords     -> names exifKeywords
    FieldCountry      -> symbol exifCountry
    FieldProvince     -> symbol exifProvince
    FieldCity         -> symbol exifCity
    FieldLocation     -> symbol exifLocation
    FieldCamera       -> symbol exifCamera
    FieldModel        -> symbol exifModel
    FieldSerial       -> symbol exifSerial
    FieldMake         -> symbol exifMake
    FieldLensName     -> known (liName exifLens) (liName unknownLens)
    FieldLensSpec     -> known (liSpec exifLens) (liSpec unknownLens)
    FieldLensFL       -> lensFocalLength <$> liFL exifLens
    FieldLensAperture -> lensAperture <$> liAp exifLens
    FieldLensSerial   -> symbol (liSerial exifLens)
    FieldLensMake     -> symbol exifLensMake
    FieldCreateDate   -> showExifTime <$> exifCreateDate
    FieldTitle        -> symbol exifTitle
    FieldCaption      -> symbol exifCaption
    FieldAperture     -> sformat (fixed 1) <$> exifAperture
    FieldFocalLength  -> sformat (fixed 1 % " mm") <$> exifFocalLength
    FieldFL35mm       -> sformat (fixed 1 % " mm") <$> exifFL35mm
    FieldISO          -> sformat int <$> exifISO
    FieldSSpeedDesc   -> sformat (stext % " s") . deSymbolizeItem <$> exifSSpeedDesc
    FieldSSpeedVal    -> sformat (shortest % " s") <$> exifSSpeedVal
    FieldShutterCount -> sformat int <$> exifShutterCount
    FieldOrientation  -> Just (orientationText exifOrientation)
    FieldRating       -> rating <$> exifRating
    FieldFlashSource  -> formatFlashSource . Just <$> fiSource exifFlashInfo
    FieldFlashMode    -> symbol (fiMode exifFlashInfo)
    FieldWidth        -> sformat int <$> exifWidth
    FieldHeight       -> sformat int <$> exifHeight
    FieldMegapixels   -> sformat (fixed 1 % " MP") <$> exifMegapixels
    FieldMimeType     -> symbol exifMimeType
    FieldWarnings     -> joined (map TS.toText (toList exifWarning))
  where
    symbol = fmap deSymbolizeItem
    known value unknownValue
      | value == unknownValue = Nothing
      | otherwise = Just (deSymbolizeItem value)
    names = joined . map deSymbolizeItem . toList
    joined [] = Nothing
    joined xs = Just (Text.intercalate ", " xs)
    lensFocalLength (Prime fl)   = sformat (fixed 0 % " mm") fl
    lensFocalLength (Zoom lo hi) = sformat (fixed 0 % "-" % fixed 0 % " mm") lo hi
    lensAperture (FixedAperture f)       = sformat (fixed 1) f
    lensAperture (VariableAperture lo hi) = sformat (fixed 1 % "-" % fixed 1) lo hi
    -- A rating of 0 means none, but is still a value a file can give.
    rating :: Int -> Text
    rating 0 = "unrated (0)"
    rating 1 = "1 star"
    rating n = sformat (int % " stars") n

-- | A field's value as shown: an aperture as an f-number.
fieldHtml :: ExifField -> Text -> Html
fieldHtml FieldAperture     = fNumber
fieldHtml FieldLensAperture = fNumber
fieldHtml _                 = toHtml

-- | What an orientation does to the picture, in words (as the exif
-- standard describes its values).
orientationText :: Orientation -> Text
orientationText o =
  case o of
    OrientationTopLeft  -> "normal"
    OrientationTopRight -> "mirrored horizontally"
    OrientationBotRight -> "rotated 180°"
    OrientationBotLeft  -> "mirrored vertically"
    OrientationLeftTop  -> "mirrored horizontally, rotated 270° clockwise"
    OrientationRightTop -> "rotated 90° clockwise"
    OrientationRightBot -> "mirrored horizontally, rotated 90° clockwise"
    OrientationLeftBot  -> "rotated 270° clockwise"
