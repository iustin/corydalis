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

{-# LANGUAGE CPP                #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE NoImplicitPrelude  #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE RecordWildCards    #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Exif ( Exif(..)
            , GroupExif(..)
            , LensInfo(..)
            , LensFocalLength(..)
            , LensAperture(..)
            , LensType(..)
            , ExifTime(..)
            , FlashSource(..)
            , FlashInfo(..)
            , NameStats
            , EExif
            , BExifRevision(..)
            , CachedExif
            , bExifCacheVersion
            , RawExif(rExifSrcFile, rExifRaw)
            , ERawExif
            , FailRExif(..)
            , cameraName
            , exifFromRaw
            , parseExifs
            , exifLocalCreateDate
            , ExifField(..)
            , filePreferenceOrder
            , mergeFileExifs
            , promoteFileExif
            , componentsExif
            , fillCompositeExif
            , fillCompositeExifWith
            , addExifToGroup
            , unknown
            , unknownLens
            , lensDisplayName
            , fNumber
            , lensShortName
            , lensType
            , formatPerson
            , Orientation(..)
            , orientationTurnsSideways
#ifdef DEVELOPMENT
            , parseFlashSource
#endif
#ifdef TEST
            , parseValOrList
            , parseIsoString
            , readInt
            , parseSingletonList
#endif
            ) where

import           Control.Applicative
import           Control.DeepSeq
import           Control.Monad              (fail, mfilter, msum)
import           Control.Monad.Trans.State.Strict
import           Data.Aeson
import           Data.Aeson.Types           (Parser, modifyFailure, parseEither,
                                             parseMaybe, typeMismatch)
import           Data.Data                  (Data)
import qualified Data.ByteString            as BS (ByteString)
import           Data.Default
import           Data.List.NonEmpty         (NonEmpty (..))
import qualified Data.Map.Strict            as Map
import           Data.Scientific            (toBoundedInteger)
import           Data.Semigroup
import qualified Data.Set                   as Set
import           Data.Store
import           Data.Store.Version         (VersionConfig, hashedVersionConfig)
import qualified Data.Text                  as Text
import qualified Data.Text.Read             as Text
import qualified Data.Text.Short            as TS
import           Data.Time.Format
import           Data.Time.LocalTime

import           Compat.Orphans             ()
import           Exif.EquivalentFocalLength (EquivalentFocalLength,
                                             equivalentFocalLength)
import           Exif.Exposure              (ApertureStop, IsoStop, ShutterStop,
                                             apertureStop, isoStop, shutterStop)
import           Exif.MegapixelCount        (MegapixelCount, megapixelCount)
import           Import.NoFoundation        hiding (Key, get)
import           Text.Blaze                 (ToMarkup (..))
import qualified Text.Blaze.Html5           as H

-- | Shutter counts this high are unlikely, but they do appear in
-- corrupted/wrong exif data.
tooHighShutterCount :: Integer
tooHighShutterCount = 10_000_000

data Orientation
  = OrientationTopLeft
  | OrientationTopRight
  | OrientationBotRight
  | OrientationBotLeft
  | OrientationLeftTop
  | OrientationRightTop
  | OrientationRightBot
  | OrientationLeftBot
  deriving (Show, Eq, Generic, Enum, Bounded, Data)

instance Default Orientation where
  def = OrientationTopLeft

instance Store Orientation

instance NFData Orientation where
  rnf = rwhnf

instance ToJSON Orientation where
  toJSON OrientationTopLeft  = Number 1
  toJSON OrientationTopRight = Number 2
  toJSON OrientationBotRight = Number 3
  toJSON OrientationBotLeft  = Number 4
  toJSON OrientationLeftTop  = Number 5
  toJSON OrientationRightTop = Number 6
  toJSON OrientationRightBot = Number 7
  toJSON OrientationLeftBot  = Number 8

instance FromJSON Orientation where
  parseJSON = withScientific "ExifOrientation" $ \n ->
    case toBoundedInteger n::Maybe Int of
      Just 1  -> return OrientationTopLeft
      Just 2  -> return OrientationTopRight
      Just 3  -> return OrientationBotRight
      Just 4  -> return OrientationBotLeft
      Just 5  -> return OrientationLeftTop
      Just 6  -> return OrientationRightTop
      Just 7  -> return OrientationRightBot
      Just 8  -> return OrientationLeftBot
      Just v  ->
        fail $ formatToString ("Invalid orientation value '" % int % "'") v
      Nothing ->
        fail $ formatToString ("Non-integer orientation value '" % shown % "'") n

extractRaw :: (FromJSON a) => Key -> Value -> Parser a
extractRaw t =
  modifyFailure (\s -> "Parsing " ++ desc ++ ": " ++ s) .
  withObject (desc ++ "/num|val") (\o -> o .: "num" <|> o .: "val")
  where desc = show t

extractParsed :: (FromJSON a) => Key -> Value -> Parser a
extractParsed t =
  modifyFailure (\s -> "Parsing " ++ desc ++ ": " ++ s) .
  withObject (desc ++ "/val") (.: "val")
  where desc = show t

-- | Extracts a required value from the object.
rawValue :: (FromJSON a) => Object -> Key -> Parser a
rawValue parent key =
  parent .: key >>= extractRaw key

-- | Extracts a required value from the object.
(.!:) :: (FromJSON a) => Object -> Key -> Parser a
(.!:) = rawValue

-- | Extracts a value from the object via a parser.
parsedValue :: (FromJSON a) => Object -> Key -> Parser a
parsedValue parent key =
  parent .: key >>= extractParsed key

-- | Extracts a value from the object via a parser.
(.~:) :: (FromJSON a) => Object -> Key -> Parser a
(.~:) = parsedValue

-- | Extracts an optional value from the object.
optRawValue :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
optRawValue parent key = do
  e <- parent .:? key
  case e of
    Nothing -> return Nothing
    Just e' -> Just <$> extractRaw key e'

-- | Extracts an optional value from the object.
(.!:?) :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
(.!:?) = optRawValue

optParsedValue :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
optParsedValue parent key = do
  e <- parent .:? key
  case e of
    Nothing -> return Nothing
    Just e' -> Just <$> extractParsed key e'

-- | Reads an optional, parsed value.
(.~:?) :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
(.~:?) = optParsedValue

data LensFocalLength
  = Prime !Double
  | Zoom !Double !Double
  deriving (Show, Eq, Ord, Generic, Data)

instance Store LensFocalLength

instance ToJSON LensFocalLength where
  toJSON (Prime focal) = object
    [ "type" .= ("prime" :: Text)
    , "focal" .= focal
    ]
  toJSON (Zoom minFocal maxFocal) = object
    [ "type" .= ("zoom" :: Text)
    , "minFocal" .= minFocal
    , "maxFocal" .= maxFocal
    ]

instance NFData LensFocalLength where
  rnf (Prime x)  = rnf x
  rnf (Zoom x y) = rnf x `seq` rnf y

data LensAperture
  = FixedAperture !Double
  | VariableAperture !Double !Double
  deriving (Show, Eq, Ord, Generic, Data)

instance Store LensAperture

instance ToJSON LensAperture where
  toJSON (FixedAperture aperture) = object
    [ "type" .= ("fixed" :: Text)
    , "aperture" .= aperture
    ]
  toJSON (VariableAperture minAperture maxAperture) = object
    [ "type" .= ("variable" :: Text)
    , "minAperture" .= minAperture
    , "maxAperture" .= maxAperture
    ]


instance NFData LensAperture where
  rnf (FixedAperture x)      = rnf x
  rnf (VariableAperture x y) = rnf x `seq` rnf y

data LensInfo = LensInfo
  { liName   :: !SymbolizedItem
  , liSpec   :: !SymbolizedItem
  , liFL     :: !(Maybe LensFocalLength)
  , liAp     :: !(Maybe LensAperture)
  , liSerial :: !(Maybe SymbolizedItem)
  } deriving (Show, Eq, Ord, Generic, Data)

-- FIXME: should we error out instead?
instance Semigroup LensInfo where
  x <> _ = x

instance Store LensInfo

instance ToJSON LensInfo where
  toJSON LensInfo{..} = object
    [ "name" .= liName
    , "spec" .= liSpec
    , "focalLength" .= liFL
    , "aperture" .= liAp
    , "serial" .= liSerial
    ]

instance NFData LensInfo where
  rnf LensInfo{..} = rnf liName `seq`
                     rnf liSpec `seq`
                     rnf liFL   `seq`
                     rnf liAp   `seq`
                     rnf liSerial

instance Default LensInfo where
  def = unknownLens

unknownLens :: LensInfo
unknownLens = LensInfo unknownItem unknownItem Nothing Nothing Nothing

data LensType = LensPrime
              | LensConstantApertureZoom
              | LensVariableApertureZoom
              | LensUnknown

lensType :: LensInfo -> LensType
lensType LensInfo{..} =
  case (liFL, liAp) of
    (Nothing, _)                             -> LensUnknown
    (_, Nothing)                             -> LensUnknown
    (Just Prime {}, _)                       -> LensPrime
    (Just Zoom {}, Just FixedAperture {})    -> LensConstantApertureZoom
    (Just Zoom {}, Just VariableAperture {}) -> LensVariableApertureZoom

lensInfoFromObject :: Object -> Parser LensInfo
lensInfoFromObject o = do
  liSpec' <- o .~: "LensSpec"  <|>
             o .~: "LensInfo"  <|>
             o .~: "LensModel" <|>
             o .~: "Lens"      <|>
             pure unknown
  liName' <- o .~: "LensID"    <|>
             o .~: "LensModel" <|>
             pure liSpec'
  let liSpec = mkSymbolizedItem liSpec'
      liName = mkSymbolizedItem liName'
  minFL <- o .!:? "MinFocalLength"
  maxFL <- o .!:? "MaxFocalLength"
  let liFL =
        case (minFL, maxFL) of
          (Just m1, Just m2) -> if m1 == m2
                                  then Just $ Prime m1
                                  else Just $ Zoom m1 m2
          _ -> Nothing
  apMinFL <- o .!:? "MaxApertureAtMinFocal"
  apMaxFL <- o .!:? "MaxApertureAtMaxFocal"
  let liAp =
        case (apMinFL, apMaxFL) of
          (Just a1, Just a2) -> if a1 == a2
                                  then Just $ FixedAperture a1
                                  else Just $ VariableAperture a1 a2
          _ -> Nothing
  serial <- o .~:? "LensSerialNumber"
  -- TODO: merge this with camera serial parsing
  liSerial <- case serial of
                Nothing -> pure Nothing
                -- Theory: if the camera supports this fiels, but the
                -- lens doesn't report it (to the body), it gets
                -- recorded as empty string.
                Just "" -> pure Nothing
                Just v  -> Just . mkSymbolizedItem <$> parseStrOrNum v
  return LensInfo{..}

lensNameOrSpec :: SymbolizedItem -> SymbolizedItem -> SymbolizedItem
lensNameOrSpec name spec =
  if "Unknown (" `Text.isPrefixOf` deSymbolizeItem name && spec /= unknownItem
    then spec
    else name

lensDisplayName :: LensInfo -> SymbolizedItem
lensDisplayName LensInfo{..} = lensNameOrSpec liName liSpec

-- | Writes an aperture as an f-number, e.g. /f/\/2.8: the f is the
-- symbol of the focal length (the f-number is the focal length divided
-- by the aperture's diameter), so it is in italics, as in a formula.
fNumber :: Text -> Html
fNumber value = H.i "f" <> "/" <> toHtml value

lensShortName :: LensInfo -> ShortText
lensShortName LensInfo{..} =
  -- TODO: keep things more in symbolized form?
  let nameT = deSymbolizeItem' liName
      specT = deSymbolizeItem' liSpec
      name = if TS.length specT < TS.length nameT
        then specT
        else nameT
  -- TODO: merge with camera name in 'exifFromRaw'
  in maybe name ((\s -> TS.concat [name, " (#", s, ")"]) . deSymbolizeItem') liSerial

parseStrOrNum :: Value -> Parser Text
parseStrOrNum (String f) = pure f
parseStrOrNum (Number n) =
  -- try to parse the number as int as much as possible
  maybe (showfn n) showfn (toBoundedInteger n::Maybe Int)
  where
    showfn :: (Show a) => a -> Parser Text
    showfn = pure . sformat shown
parseStrOrNum v          = typeMismatch "string or number" v

-- | When a picture was taken, as its file gives it: the time on the
-- camera's clock, and the time zone (its offset from UTC) if the file
-- gives one. Many cameras write none, and then the time is usually
-- the camera's clock time, in a zone that isn't known (a movie's
-- QuickTime date is meant to be UTC, but exiftool gives it without a
-- zone too).
data ExifTime = ExifTime
  { etLocal :: !LocalTime
  , etZone  :: !(Maybe TimeZone)
  } deriving (Show, Generic, Data)

-- | The instant of the time, reading a time without a zone as UTC: an
-- approximation, which orders the times of a camera that writes no
-- zone by its clock.
exifInstant :: ExifTime -> UTCTime
exifInstant (ExifTime local zone) = localTimeToUTC (fromMaybe utc zone) local

formatExifTime :: ExifTime -> String
formatExifTime (ExifTime local zone) =
  formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q" local ++
  maybe "" (formatTime defaultTimeLocale "%z") zone

instance Store ExifTime

instance ToJSON ExifTime where
  toJSON = toJSON . formatExifTime

instance ToMarkup ExifTime where
  toMarkup = toMarkup . Text.pack . formatExifTime

instance NFData ExifTime where
  rnf (ExifTime local zone) = rnf local `seq` rnf zone

-- | Equality of the instants (see 'exifInstant'), as 'Ord' compares
-- them: the same instant in two zones is equal, and so are a time
-- without a zone and the same clock time in UTC. Compare the fields to
-- tell them apart.
instance Eq ExifTime where
  a == b = exifInstant a == exifInstant b

-- | Custom Ord instance that orders on the instants (see
-- 'exifInstant').
instance Ord ExifTime where
  compare = comparing exifInstant

data FlashSource
  = FlashSourceNone
  | FlashSourceInternal
  | FlashSourceExternal
  deriving (Eq, Ord, Show, Generic, Enum, Bounded, Data)

instance Store FlashSource

instance ToJSON FlashSource where
  toJSON FlashSourceNone     = Number 0
  toJSON FlashSourceExternal = Number 1
  toJSON FlashSourceInternal = Number 2

instance NFData FlashSource where
  rnf = rwhnf

parseFlashSource :: (Integral a) => a -> Maybe FlashSource
parseFlashSource 0 = Just FlashSourceNone
parseFlashSource 1 = Just FlashSourceExternal
parseFlashSource 2 = Just FlashSourceInternal
parseFlashSource _ = Nothing

data FlashInfo = FlashInfo
  { fiSource :: !(Maybe FlashSource)
  , fiMode   :: !(Maybe SymbolizedItem)
  } deriving (Eq, Show, Generic, Data)

instance Default FlashInfo where
  def = FlashInfo Nothing Nothing

instance Store FlashInfo

instance ToJSON FlashInfo where
  toJSON FlashInfo{..} = object
    [ "source" .= fiSource
    , "mode" .= fiMode
    ]

instance NFData FlashInfo where
  rnf FlashInfo{..} = rnf fiSource `seq`
                      rnf fiMode

data RawExif = RawExif
  { rExifSrcFile      :: !Text
  , rExifModel        :: !(Maybe Text)
  , rExifSerial       :: !(Maybe Text)
  , rExifLens         :: !(Maybe LensInfo)
  , rExifOrientation  :: !(Maybe Orientation)
  , rExifHSubjects    :: ![[Text]]
  , rExifPeople       :: ![Text]
  , rExifCountry      :: !(Maybe Text)
  , rExifProvince     :: !(Maybe Text)
  , rExifCity         :: !(Maybe Text)
  , rExifLocation     :: !(Maybe Text)
  , rExifCreateDate   :: !(Maybe ExifTime)
  , rExifTitle        :: !(Maybe Text)
  , rExifCaption      :: !(Maybe Text)
  , rExifAperture     :: !(Maybe Double)
  , rExifFocalLength  :: !(Maybe Double)
  , rExifFL35mm       :: !(Maybe Double)
  , rExifISO          :: !(Maybe Integer)
  , rExifSSpeedDesc   :: !(Maybe Text)
  , rExifSSpeedVal    :: !(Maybe Double)
  , rExifShutterCount :: !(Maybe Integer)
  , rExifMimeType     :: !(Maybe Text)
  , rExifRating       :: !(Maybe Int)
  , rExifFlashSource  :: !(Maybe Int)
  , rExifFlashMode    :: !(Maybe Text)
  , rExifWidth        :: !(Maybe Int)
  , rExifHeight       :: !(Maybe Int)
  , rExifRotation     :: !(Maybe Int)
    -- ^ By how many degrees a movie is turned when it plays.
  , rExifMegapixels   :: !(Maybe Double)
  , rExifMake         :: !(Maybe Text)
  , rExifLensMake     :: !(Maybe Text)
  -- meta fields below
  , rExifRaw          :: !Object
  , rExifWarning      :: !(Maybe ShortText)
  } deriving (Show)

instance FromJSON RawExif where
  parseJSON = withObject "RawExif" $ \o -> do
    let giveUp        = pure Nothing
    rExifSrcFile     <- o .: "SourceFile"
    rExifModel       <- o .!:? "Model"
    cameraSerial     <- o .~:? "SerialNumber"
    rExifSerial      <- case cameraSerial of
                          Nothing -> pure Nothing
                          Just v  -> Just <$> parseStrOrNum v
    rExifLens        <- (Just <$> lensInfoFromObject o) <|>
                        giveUp
    rExifOrientation <- o .!:? "Orientation"
    hsubjs           <- o .!:? "HierarchicalSubject" .!= []
    let rExifHSubjects = map parseHierSubject hsubjs
    rExifPeople      <- o .!:? "PersonInImage" .!= []
    rExifCountry     <- o .~: "Country" <|>
                        o .~: "Country-PrimaryLocationName" <|>
                        giveUp
    rExifProvince    <- o .~: "Province-State" <|>
                        o .~: "State" <|>
                        giveUp
    rExifCity        <- o .~:? "City"
    rExifLocation    <- o .~: "Sub-location" <|>
                        o .~: "Location" <|>
                        giveUp
    rExifCreateDate  <- (Just <$> parseCreateDate o) <|> giveUp
    rExifTitle       <- o .!:? "Title"
    rExifCaption     <- o .!:? "Caption-Abstract"
    rExifAperture    <- o .!:? "Aperture"
    rExifFocalLength <- o .!:? "FocalLength"
    -- A file gives 0 when it doesn't know its 35 mm equivalent; then
    -- exiftool computes one from the physical focal length, with a
    -- crop factor of 1 when it doesn't know the camera's: only take it
    -- when it knows one.
    rExifFL35mm      <- mfilter (maybe False (> 0))
                          (o .!: "FocalLengthIn35mmFormat") <|>
                        ((o .!: "ScaleFactor35efl" :: Parser Double) *>
                         o .!: "FocalLength35efl") <|>
                        giveUp
    isoval           <- o .~:? "ISO"
    rExifISO         <- case isoval of
                          Nothing -> pure Nothing
                          Just v  -> Just <$> parseValOrList v
    rssd             <- o .~:? "ShutterSpeed"
    rExifSSpeedDesc  <- case rssd of
                          Nothing -> pure Nothing
                          Just v  -> Just <$> parseStrOrNum v
    rExifSSpeedVal   <- o .!:? "ShutterSpeed"
    rExifShutterCount <- o .~:? "ShutterCount"
    rExifMimeType    <- o .~:? "MIMEType"
    rExifRating      <- o .~:? "Rating"
    rExifFlashSource <- o .!:? "FlashSource"
    rExifFlashMode   <- o .~:? "FlashMode"
    rExifWidth       <- o .!:? "ImageWidth"
    rExifHeight      <- o .!:? "ImageHeight"
    -- A movie gives a number of degrees. A picture can have a tag of
    -- the same name from its camera, with a text as its value: that
    -- one is left out.
    rExifRotation    <- o .~:? "Rotation" <|> giveUp
    rExifMegapixels  <- o .!:? "Megapixels"
    rExifMake        <- o .!:? "Make"
    rExifLensMake    <- o .!:? "LensMake"
    -- meta fields below
    rExifWarning     <- o .~:? "Warning"
    let rExifRaw      = o
    return RawExif{..}

-- TODO: Replace exifRating Int with a proper rating type? [question]

data Exif = Exif
  { exifPeople       :: !(Set SymbolizedItem)
  , exifKeywords     :: !(Set SymbolizedItem)
  , exifCountry      :: !(Maybe SymbolizedItem)
  , exifProvince     :: !(Maybe SymbolizedItem)
  , exifCity         :: !(Maybe SymbolizedItem)
  , exifLocation     :: !(Maybe SymbolizedItem)
  , exifCamera       :: !(Maybe SymbolizedItem)
  , exifModel        :: !(Maybe SymbolizedItem)
  , exifSerial       :: !(Maybe SymbolizedItem)
  , exifLens         :: !LensInfo
  , exifOrientation  :: !Orientation
  , exifCreateDate   :: !(Maybe ExifTime)
  , exifTitle        :: !(Maybe SymbolizedItem)
  , exifCaption      :: !(Maybe SymbolizedItem)
  , exifAperture     :: !(Maybe Double)
  , exifFocalLength  :: !(Maybe Double)
  , exifFL35mm       :: !(Maybe Double)
  , exifISO          :: !(Maybe Integer)
  , exifSSpeedDesc   :: !(Maybe SymbolizedItem)
  , exifSSpeedVal    :: !(Maybe Double)
  , exifShutterCount :: !(Maybe Integer)
  , exifMimeType     :: !(Maybe SymbolizedItem)
  , exifRating       :: !(Maybe Int)
  , exifFlashInfo    :: !FlashInfo
  , exifWidth        :: !(Maybe Int)
    -- ^ The width in pixels, as the file stores it. A movie has the
    -- width that it plays in (see 'exifFromRaw').
  , exifHeight       :: !(Maybe Int)
    -- ^ The height in pixels, as for the width.
  , exifMegapixels   :: !(Maybe Double)
  , exifMake         :: !(Maybe SymbolizedItem)
  , exifLensMake     :: !(Maybe SymbolizedItem)
  -- meta field
  , exifWarning      :: !(Set ShortText)
  } deriving (Show, Eq, Generic, Data)

instance Store Exif

instance ToJSON Exif where
  toJSON Exif{..} = object
    [ "people"       .= exifPeople
    , "keywords"     .= exifKeywords
    , "country"      .= exifCountry
    , "province"     .= exifProvince
    , "city"         .= exifCity
    , "location"     .= exifLocation
    , "camera"       .= exifCamera
    , "model"        .= exifModel
    , "serial"       .= exifSerial
    , "lens"         .= exifLens
    , "orientation"  .= exifOrientation
    , "createDate"   .= exifCreateDate
    , "title"        .= exifTitle
    , "caption"      .= exifCaption
    , "aperture"     .= exifAperture
    , "focalLength"  .= exifFocalLength
    , "fl35mm"       .= exifFL35mm
    , "iso"          .= exifISO
    , "sSpeedDesc"   .= exifSSpeedDesc
    , "sSpeedVal"    .= exifSSpeedVal
    , "shutterCount" .= exifShutterCount
    , "mimeType"     .= exifMimeType
    , "rating"       .= exifRating
    , "flashInfo"    .= exifFlashInfo
    , "width"        .= exifWidth
    , "height"       .= exifHeight
    , "megapixels"   .= exifMegapixels
    , "make"         .= exifMake
    , "lensMake"     .= exifLensMake
    , "warning"      .= exifWarning
    ]

instance NFData Exif where
  rnf Exif{..} = rnf exifPeople       `seq`
                 rnf exifKeywords     `seq`
                 rnf exifCountry      `seq`
                 rnf exifProvince     `seq`
                 rnf exifCity         `seq`
                 rnf exifLocation     `seq`
                 rnf exifCamera       `seq`
                 rnf exifModel        `seq`
                 rnf exifSerial       `seq`
                 rnf exifLens         `seq`
                 rnf exifOrientation  `seq`
                 rnf exifCreateDate   `seq`
                 rnf exifTitle        `seq`
                 rnf exifCaption      `seq`
                 rnf exifAperture     `seq`
                 rnf exifFocalLength  `seq`
                 rnf exifFL35mm       `seq`
                 rnf exifISO          `seq`
                 rnf exifSSpeedDesc   `seq`
                 rnf exifSSpeedVal    `seq`
                 rnf exifShutterCount `seq`
                 rnf exifMimeType     `seq`
                 rnf exifRating       `seq`
                 rnf exifFlashInfo    `seq`
                 rnf exifWidth        `seq`
                 rnf exifHeight       `seq`
                 rnf exifMegapixels   `seq`
                 rnf exifMake         `seq`
                 rnf exifLensMake     `seq`
                 rnf exifWarning

instance Default Exif where
  def = Exif { exifPeople       = Set.empty
             , exifKeywords     = Set.empty
             , exifCountry      = Nothing
             , exifProvince     = Nothing
             , exifCity         = Nothing
             , exifLocation     = Nothing
             , exifCamera       = Nothing
             , exifModel        = Nothing
             , exifSerial       = Nothing
             , exifLens         = def
             , exifOrientation  = def
             , exifCreateDate   = Nothing
             , exifTitle        = Nothing
             , exifCaption      = Nothing
             , exifAperture     = Nothing
             , exifFocalLength  = Nothing
             , exifFL35mm       = Nothing
             , exifISO          = Nothing
             , exifSSpeedDesc   = Nothing
             , exifSSpeedVal    = Nothing
             , exifShutterCount = Nothing
             , exifMimeType     = Nothing
             , exifRating       = Nothing
             , exifFlashInfo    = def
             , exifWidth        = Nothing
             , exifHeight       = Nothing
             , exifMegapixels   = Nothing
             , exifMake         = Nothing
             , exifLensMake     = Nothing
             , exifWarning      = Set.empty
             }

-- | Type alias for either an error or the exif data (which, of
-- course, might be fully "empty" itself).
type EExif = Either Text Exif

-- | A revision marker for the binary exif cache. 'Store' writes nothing
-- for it, but the name of its constructor is part of the shape that
-- 'bExifCacheVersion' hashes. Rename the constructor (to the next
-- number) when an encoding changes in a way the shape doesn't show,
-- so that older binary caches are ignored: a change to a hand-written
-- 'Store' instance (that of 'ShortText' in "Compat.Orphans", or that of
-- 'SymbolizedItem'), or to a library's encoding of a type whose name
-- stays the same. Such a change needs a new 'Repository.CacheRevision'
-- too, as the repository cache holds the same types.
data BExifRevision = BExifRevision4
  deriving (Show, Eq, Generic, Data)

instance Store BExifRevision

-- | What a binary exif cache file holds: the revision marker, and the
-- file's exif data or why it couldn't be read.
type CachedExif = (BExifRevision, EExif)

-- | The expected format version of the binary exif cache, which
-- "Exif.Load" uses. The version written to each cache file is a hash
-- of the shape of 'CachedExif' (the names of its types, constructors
-- and fields, and the types of the fields), computed when compiling; a
-- file with another version, or none, isn't used. The hash here is only checked
-- against the computed one, and the build fails when they differ: then
-- check that the change is the intended one, and copy the computed
-- hash here (in the build error, it is the one called \"expected\",
-- the one called \"specified\" being this one). As the repository
-- cache holds 'Exif' too, a change to its shape (or to that of a type
-- it uses) changes 'Repository.repoCacheVersion' as well. It is
-- defined here, not in "Exif.Load", because a value used at compile
-- time can't come from the module that uses it.
bExifCacheVersion :: VersionConfig CachedExif
bExifCacheVersion = hashedVersionConfig "DtuDYdET8UeJavN8W8RtypEeAk0="

-- | Data type for raw exif parse failures.
data FailRExif = FailRExif
  { freFilePath :: !FilePath
  , freMessage  :: !Text
  , freValue    :: !(Maybe Value)
  }

-- | Type alias for either an error in parsing the raw exif data, or
-- the actual data.
type ERawExif = Either FailRExif RawExif

type NameStats a = Map (Maybe a) Integer

data GroupExif = GroupExif
  { gExifPeople     :: !(NameStats SymbolizedItem)
  , gExifKeywords   :: !(NameStats SymbolizedItem)
  , gExifCountries  :: !(NameStats SymbolizedItem)
  , gExifProvinces  :: !(NameStats SymbolizedItem)
  , gExifCities     :: !(NameStats SymbolizedItem)
  , gExifLocations  :: !(NameStats SymbolizedItem)
  , gExifCameras    :: !(NameStats SymbolizedItem)
  , gExifLenses     :: !(NameStats SymbolizedItem)
  , gExifTitles     :: !(NameStats SymbolizedItem)
  , gExifCaptions   :: !(NameStats SymbolizedItem)
  , gExifPeopleCnt  :: !(NameStats Int)
  , gExifKwdCnt     :: !(NameStats Int)
  , gExifFlashSrc   :: !(NameStats FlashSource)
  , gExifFlashMode  :: !(NameStats SymbolizedItem)
  , gExifDimensions :: !(NameStats (Int, Int))
  , gExifMegapixels :: !(NameStats MegapixelCount)
  , gExifDays       :: !(NameStats Day)
    -- ^ The days on which the pictures were taken, in their local
    -- time (see 'exifLocalCreateDate'), through which folders are
    -- searched (by year only for some tests: see
    -- 'Indexer.folderYearMatches') and pictures counted by year,
    -- season, month, day and date.
  , gExifApertures  :: !(NameStats ApertureStop)
  , gExifShutterSpeeds :: !(NameStats ShutterStop)
  , gExifIsos       :: !(NameStats IsoStop)
    -- ^ The exposure settings, as their steps (see "Exif.Exposure"),
    -- which searches and lists use.
  , gExifFocalLengths :: !(NameStats EquivalentFocalLength)
    -- ^ The focal lengths in the 35 mm equivalent; the physical ones
    -- have no statistics.
  , gExifRatings    :: !(NameStats Int)
  , gExifLensSpecs  :: !(NameStats SymbolizedItem)
    -- ^ The specifications of the lenses, which the searches by lens
    -- match as well as their names (see 'gExifLenses').
  , gExifWarnings   :: !(NameStats ShortText)
    -- ^ The warnings, the pictures without any under 'Nothing', from
    -- which the problems of the folders and of the library are named
    -- (see 'Repository.problemStats').
  } deriving (Show, Generic, Data)

instance Store GroupExif

instance NFData GroupExif where
  rnf GroupExif{..} = rnf gExifPeople    `seq`
                      rnf gExifKeywords  `seq`
                      rnf gExifCountries `seq`
                      rnf gExifProvinces `seq`
                      rnf gExifCities    `seq`
                      rnf gExifLocations `seq`
                      rnf gExifCameras   `seq`
                      rnf gExifLenses    `seq`
                      rnf gExifTitles    `seq`
                      rnf gExifCaptions  `seq`
                      rnf gExifPeopleCnt `seq`
                      rnf gExifKwdCnt    `seq`
                      rnf gExifFlashSrc  `seq`
                      rnf gExifFlashMode `seq`
                      rnf gExifDimensions `seq`
                      rnf gExifMegapixels `seq`
                      rnf gExifDays      `seq`
                      rnf gExifApertures `seq`
                      rnf gExifShutterSpeeds `seq`
                      rnf gExifIsos      `seq`
                      rnf gExifFocalLengths `seq`
                      rnf gExifRatings   `seq`
                      rnf gExifLensSpecs `seq`
                      rnf gExifWarnings

instance Default GroupExif where
  def = GroupExif Map.empty Map.empty Map.empty Map.empty
        Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty
        Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty
        Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty
        Map.empty Map.empty

exifLocalCreateDate :: Exif -> Maybe LocalTime
exifLocalCreateDate = fmap etLocal . exifCreateDate

-- | Expands a group exif with a single exif
addExifToGroup :: GroupExif -> Exif -> GroupExif
addExifToGroup g exif@Exif{..} =
  g { gExifPeople    = foldSet (gExifPeople    g) exifPeople
    , gExifKeywords  = foldSet (gExifKeywords  g) exifKeywords
    , gExifCountries = count1  (gExifCountries g) exifCountry
    , gExifProvinces = count1  (gExifProvinces g) exifProvince
    , gExifCities    = count1  (gExifCities    g) exifCity
    , gExifLocations = count1  (gExifLocations g) exifLocation
    , gExifCameras   = count1  (gExifCameras   g) exifCamera
    , gExifLenses    = count1  (gExifLenses    g) (Just $ liName exifLens)
    , gExifTitles    = count1  (gExifTitles    g) exifTitle
    , gExifCaptions  = count1  (gExifCaptions  g) exifCaption
    , gExifPeopleCnt = count1  (gExifPeopleCnt g) (setSz exifPeople)
    , gExifKwdCnt    = count1  (gExifKwdCnt    g) (setSz exifKeywords)
    , gExifFlashSrc  = count1  (gExifFlashSrc  g) (fiSource exifFlashInfo)
    , gExifFlashMode = count1  (gExifFlashMode g) (fiMode exifFlashInfo)
    , gExifDimensions = count1 (gExifDimensions g) ((,) <$> exifWidth <*> exifHeight)
    , gExifMegapixels = count1 (gExifMegapixels g) (exifMegapixels >>= megapixelCount)
    , gExifDays       = count1 (gExifDays g) (localDay <$> exifLocalCreateDate exif)
    , gExifApertures  = count1 (gExifApertures g) (exifAperture >>= apertureStop)
    , gExifShutterSpeeds = count1 (gExifShutterSpeeds g) (exifSSpeedVal >>= shutterStop)
    , gExifIsos       = count1 (gExifIsos g) (exifISO >>= isoStop)
    , gExifFocalLengths = count1 (gExifFocalLengths g) (exifFL35mm >>= equivalentFocalLength)
    , gExifRatings    = count1 (gExifRatings g) exifRating
    , gExifLensSpecs  = count1 (gExifLensSpecs g) (Just $ liSpec exifLens)
    , gExifWarnings   = foldSet (gExifWarnings g) exifWarning
    }
    where count1 :: (Ord k, Num v) => Map.Map k v -> k -> Map.Map k v
          count1 m k = Map.insertWith (+) k 1 m
          foldSet m s = if Set.null s
                          then m `count1` Nothing
                          else foldl' count1 m (Set.map Just s)
          setSz = Just . Set.size

instance Semigroup GroupExif where
  g1 <> g2 =
    GroupExif
    { gExifPeople    = gExifPeople    g1 `merge` gExifPeople    g2
    , gExifKeywords  = gExifKeywords  g1 `merge` gExifKeywords  g2
    , gExifCountries = gExifCountries g1 `merge` gExifCountries g2
    , gExifProvinces = gExifProvinces g1 `merge` gExifProvinces g2
    , gExifCities    = gExifCities    g1 `merge` gExifCities    g2
    , gExifLocations = gExifLocations g1 `merge` gExifLocations g2
    , gExifCameras   = gExifCameras   g1 `merge` gExifCameras   g2
    , gExifLenses    = gExifLenses    g1 `merge` gExifLenses    g2
    , gExifTitles    = gExifTitles    g1 `merge` gExifTitles    g2
    , gExifCaptions  = gExifCaptions  g1 `merge` gExifCaptions  g2
    , gExifPeopleCnt = gExifPeopleCnt g1 `merge` gExifPeopleCnt g2
    , gExifKwdCnt    = gExifKwdCnt    g1 `merge` gExifKwdCnt    g2
    , gExifFlashSrc  = gExifFlashSrc  g1 `merge` gExifFlashSrc  g2
    , gExifFlashMode = gExifFlashMode g1 `merge` gExifFlashMode g2
    , gExifDimensions = gExifDimensions g1 `merge` gExifDimensions g2
    , gExifMegapixels = gExifMegapixels g1 `merge` gExifMegapixels g2
    , gExifDays       = gExifDays       g1 `merge` gExifDays       g2
    , gExifApertures  = gExifApertures  g1 `merge` gExifApertures  g2
    , gExifShutterSpeeds = gExifShutterSpeeds g1 `merge` gExifShutterSpeeds g2
    , gExifIsos       = gExifIsos       g1 `merge` gExifIsos       g2
    , gExifFocalLengths = gExifFocalLengths g1 `merge` gExifFocalLengths g2
    , gExifRatings    = gExifRatings    g1 `merge` gExifRatings    g2
    , gExifLensSpecs  = gExifLensSpecs  g1 `merge` gExifLensSpecs  g2
    , gExifWarnings   = gExifWarnings   g1 `merge` gExifWarnings   g2
    }
    where
      merge :: (Ord k, Num v) => Map.Map k v -> Map.Map k v -> Map.Map k v
      merge = Map.unionWith (+)

unknown :: ShortText
unknown = "unknown"

unknownItem :: SymbolizedItem
unknownItem = mkSymbolizedItem unknown

-- | Parses the (Lightroom-specific?) hierarchical keywords.
parseHierSubject :: Text -> [Text]
parseHierSubject = Text.splitOn "|"

extractFirstLastName :: Text -> Maybe (Text, Text)
extractFirstLastName name
  | [l, f] <- Text.splitOn "/" name,
    not (Text.null l),
    not (Text.null f) = Just (f, l)
  | [f, l] <- Text.splitOn " " name,
    not (Text.null l),
    not (Text.null f) = Just (f, l)
  | otherwise = Nothing

-- | Formats a \"Doe\/John\" name as \"John Doe\" or \"John D.\".
formatPerson :: Bool -> ShortText -> Text
formatPerson abbrev name =
  case extractFirstLastName (TS.toText name) of
    Just (firstn, lastn) ->
      sformat (stext % " " % stext) firstn
        (if abbrev then Text.head lastn `Text.cons` "." else lastn)
    _ -> TS.toText name

-- | Whether an orientation turns the picture on its side (a quarter
-- turn, possibly mirrored), so that it is shown with its width and
-- height swapped.
orientationTurnsSideways :: Orientation -> Bool
orientationTurnsSideways OrientationTopLeft  = False
orientationTurnsSideways OrientationTopRight = False
orientationTurnsSideways OrientationBotRight = False
orientationTurnsSideways OrientationBotLeft  = False
orientationTurnsSideways OrientationLeftTop  = True
orientationTurnsSideways OrientationRightTop = True
orientationTurnsSideways OrientationRightBot = True
orientationTurnsSideways OrientationLeftBot  = True

-- | Tries to parse a value as is, or as a list with single element.
parseValOrList :: Value -> Parser Integer
parseValOrList val =
  parseJSON val <|>
  parseSingletonList val <|>
  parseIsoString val

-- | Parse various formats for the ISO string.
--
-- The "i, 0, 0" format was generated by some old Android versions.
parseIsoString :: Value -> Parser Integer
parseIsoString =
  withText "ISO String" $ \t -> do
  let w = Text.words t
      fmsg = fail $ "Unknown format for ISO string: '" ++
                    Text.unpack t ++ "'"
  case w of
    [i]    -> readInt i
    [_, i] -> readInt i
    _      -> maybe fmsg readInt $ ", 0, 0" `Text.stripSuffix` t

readInt :: Text -> Parser Integer
readInt t =
  case Text.decimal t of
    Right (i, "") -> return i
    Right (_, _)  -> fail $ "Leftover chars while parsing '" ++
                     Text.unpack t ++ "' as integer"
    Left s        -> fail s

parseSingletonList :: (FromJSON a) => Value -> Parser a
parseSingletonList val = do
  lst <- parseJSON val
  case lst of
    [e] -> return e
    _   -> fail "Not a single-element list"


-- | Tries to compute the date the image was taken.
--
-- @CreationDate@ is the date that Apple's devices write in movies, with
-- its zone. It comes before @CreateDate@, which in their movies is in
-- UTC without saying so, and can be the time of a later export.
--
-- A date that can't be read (e.g. all zeros, or without a time) is
-- passed over for the next one.
parseCreateDate :: Object -> Parser ExifTime
parseCreateDate o = original <|> created
  where
    original = do
      time <- firstOf ["SubSecDateTimeOriginal", "DateTimeOriginal"]
      zone <- clockZone o
      return time { etZone = etZone time <|> zone }
    created = firstOf ["CreationDate", "SubSecCreateDate", "CreateDate"]
    -- Note: Aeson does have parsing of time itself, but only support
    -- %Y-%m-%d, whereas exiftool (or exif spec itself?) outputs in
    -- %Y:%m:%d format, so we have to parse the time manually. A time
    -- without a zone keeps none (see 'ExifTime').
    firstOf = msum . map timeOf
    timeOf key = do
      time <- o .!: key
      maybe (fail "not a time") return (parseExifTime time)

-- | The zone that a Nikon camera's clock was set to, from its own
-- fields: a time zone and whether summer time, one more hour, was on.
-- They are in its movies, whose dates have no other zone, and in its
-- pictures.
--
-- Only Nikon's fields read @Yes@ or @No@: Canon's have the same names
-- but other values, and whether their zone already includes the summer
-- time isn't known, so they give no zone.
clockZone :: Object -> Parser (Maybe TimeZone)
clockZone o = (zoneOf <$> o .~: "TimeZone" <*> o .~: "DaylightSavings") <|> pure Nothing
  where
    zoneOf :: String -> Text -> Maybe TimeZone
    zoneOf zone summer = do
      hour <- case summer of
                "Yes" -> Just 60
                "No"  -> Just 0
                _     -> Nothing
      standard <- parseTimeM True defaultTimeLocale "%z" zone
      return $ minutesToTimeZone (timeZoneMinutes standard + hour)

-- | Parses a time as exiftool gives it, with or without its zone.
parseExifTime :: String -> Maybe ExifTime
parseExifTime dateinfo =
  (zoned <$> parse "%Y:%m:%d %T%Q%Z") <|>
  (flip ExifTime Nothing <$> parse "%Y:%m:%d %T%Q")
  where parse :: ParseTime t => String -> Maybe t
        parse fmt = parseTimeM True defaultTimeLocale fmt dateinfo
        zoned (ZonedTime local zone) = ExifTime local (Just zone)

-- | The name of a camera (see 'exifCamera'), from its model, if known,
-- and its serial number.
cameraName :: Maybe Text -> Text -> Text
cameraName model serial =
  case model of
    Nothing  -> "#" <> serial
    Just txt -> txt <> " (#" <> serial <> ")"

-- | Whether a rotation by that many degrees is a quarter of a turn,
-- to either side: it puts a movie on its side.
quarterTurn :: Int -> Bool
quarterTurn degrees = degrees `mod` 180 == 90

exifFromRaw :: Config -> RawExif -> Exif
exifFromRaw config RawExif{..} = flip evalState Set.empty $ do
  let logger s = modify' (s `Set.insert`)
      loggerN s = logger s >> return Nothing
      evalTV t p e = maybe (return Nothing)
                        (\v' -> if p v'
                                then loggerN (e v')
                                else return $ Just (t v'))
      evalV = evalTV id
      checkTNull t f = evalTV t Text.null (const $ "Empty " <> f <> " information")
      checkSymNull = checkTNull mkSymbolizedItem
      pPeople = cfgPeoplePrefix config
      pIgnore = cfgIgnorePrefix config
      dropIgnored = filter (not . (pIgnore `Text.isPrefixOf`))
      subjPeople      = foldl' (\e ks ->
                                 case ks of
                                   x:p | x == pPeople -> p ++ e
                                   _                  -> e) [] rExifHSubjects
      peopleTextSet = Set.fromList $ rExifPeople ++ subjPeople
      exifPeople = Set.map mkSymbolizedItem peopleTextSet
      dropPeople = filter (not . (`Set.member` peopleTextSet))
      exifKeywords    = Set.fromList . map mkSymbolizedItem $
                        foldl' (\e ks ->
                                  case ks of
                                    x:_ | x /= pPeople ->
                                          (dropPeople . dropIgnored) ks ++ e
                                    _ -> e) [] rExifHSubjects
      exifCamera       = mkSymbolizedItem <$> maybe rExifModel (Just . cameraName rExifModel) rExifSerial
      exifLens         = fromMaybe unknownLens rExifLens
      exifOrientation  = fromMaybe OrientationTopLeft rExifOrientation
      exifCreateDate   = rExifCreateDate
      exifAperture     = rExifAperture
      exifFocalLength  = rExifFocalLength
      exifFL35mm       = rExifFL35mm
      exifISO          = rExifISO
      exifSSpeedDesc   = mkSymbolizedItem <$> rExifSSpeedDesc
      exifSSpeedVal    = rExifSSpeedVal
      exifMimeType     = mkSymbolizedItem <$> rExifMimeType
      exifRating       = rExifRating
      flashSource      = rExifFlashSource >>= parseFlashSource
      flashMode        = mkSymbolizedItem <$>rExifFlashMode
      exifFlashInfo    = FlashInfo flashSource flashMode
      -- A picture and a movie are both stored as the sensor saw
      -- them, with a note on how to turn them. The two notes differ,
      -- and so does what is done with them.
      --
      -- The note of a picture is its orientation, and it is kept
      -- ('exifOrientation'). The width and the height stay as they
      -- are stored, and the code that shows the picture swaps them
      -- by the orientation.
      --
      -- The note of a movie is its rotation, in degrees. A player
      -- turns the movie by it, and so does the tool that extracts a
      -- frame, so the movie is always seen turned, and its
      -- orientation here stays the normal one. Only the width and
      -- the height are still as they are stored: they are swapped
      -- here for a movie that plays turned by a quarter of a turn.
      isMovie          = maybe False ("video/" `Text.isPrefixOf`) rExifMimeType
      playsOnItsSide   = isMovie && maybe False quarterTurn rExifRotation
      (shownWidth, shownHeight)
        | playsOnItsSide = (rExifHeight, rExifWidth)
        | otherwise      = (rExifWidth, rExifHeight)
  exifModel        <- checkSymNull "model" rExifModel
  exifSerial       <- checkSymNull "serial" rExifSerial
  exifTitle        <- checkSymNull "title" rExifTitle
  exifCaption      <- checkSymNull "caption" rExifCaption
  exifCountry      <- checkSymNull "country" rExifCountry
  exifProvince     <- checkSymNull "province" rExifProvince
  exifCity         <- checkSymNull "city" rExifCity
  exifLocation     <- checkSymNull "location" rExifLocation
  exifShutterCount <- evalV (> tooHighShutterCount)
                      (TS.fromText . sformat ("Unlikely shutter count: " % int))
                      rExifShutterCount
  exifWidth        <- evalV (< 1) (TS.fromText . sformat ("Invalid (Exif) image width " % int)) shownWidth
  exifHeight       <- evalV (< 1) (TS.fromText . sformat ("Invalid (Exif) image height" % int)) shownHeight
  exifMegapixels   <- evalV (<=0) (TS.fromText . sformat ("Invalid (Exif) megapixels: " % float)) rExifMegapixels
  exifMake         <- checkSymNull "make" rExifMake
  exifLensMake     <- checkSymNull "lensmake" rExifLensMake
  errs <- get
  let exifWarning      = maybe errs (`Set.insert` errs) rExifWarning
  return Exif{..}

-- | The fields of an exif, as the merge of an image's files' exif
-- ('mergeFileExifs') names them when it tells which file it took each
-- from. Each field of the lens and of the flash is one on its own, as
-- the merge takes each from its own file. The merge never names a file
-- for 'FieldMimeType', which it doesn't merge.
data ExifField
  = FieldPeople
  | FieldKeywords
  | FieldCountry
  | FieldProvince
  | FieldCity
  | FieldLocation
  | FieldCamera
  | FieldModel
  | FieldSerial
  | FieldMake
  | FieldLensName
  | FieldLensSpec
  | FieldLensFL
  | FieldLensAperture
  | FieldLensSerial
  | FieldLensMake
  | FieldCreateDate
  | FieldTitle
  | FieldCaption
  | FieldAperture
  | FieldFocalLength
  | FieldFL35mm
  | FieldISO
  | FieldSSpeedDesc
  | FieldSSpeedVal
  | FieldShutterCount
  | FieldOrientation
  | FieldRating
  | FieldFlashSource
  | FieldFlashMode
  | FieldWidth
  | FieldHeight
  | FieldMegapixels
  | FieldMimeType
  | FieldWarnings
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The files of an image, in the order in which the merge of their
-- exif prefers them: the raw file, the sidecar, the processed files,
-- the master movie, then the other movies.
filePreferenceOrder :: Maybe a  -- ^ The raw file.
                    -> Maybe a  -- ^ The sidecar.
                    -> [a]      -- ^ The processed files.
                    -> Maybe a  -- ^ The master movie.
                    -> [a]      -- ^ The other movies.
                    -> [a]
filePreferenceOrder raw sidecar processed masterMovie movies =
  maybeToList raw ++ maybeToList sidecar ++ processed ++
  maybeToList masterMovie ++ movies

-- | Merges the exif of an image's files into the image's, preferring
-- the files in the order of 'filePreferenceOrder':
--
-- * each field comes from the first file that has it; the lens name
--   and specification from the first file that knows them (and the
--   name is the specification when it is only a placeholder, see
--   'lensNameOrSpec'), and the orientation from the first file;
-- * the people, keywords and warnings are those of all files (a
--   keyword that is a person in any file is left out);
-- * the MIME type is never merged, as it is each file's own.
--
-- It tells @note@ which file it took each field from: one file for
-- most fields (for a lens name that is the specification, the
-- specification's file), each file that has any for the people,
-- keywords (other than people) and warnings, and none for a field that
-- no file has (which keeps its default value). The repository keeps
-- none of that: it merges with a @note@ that does nothing
-- ('promoteFileExif'); a page that shows where an image's exif comes
-- from can merge that one image again, collecting the notes.
mergeFileExifs :: forall m a. Monad m
               => (ExifField -> a -> m ())  -- ^ Notes a field's file.
               -> (a -> Exif)               -- ^ A file's exif.
               -> Maybe a                   -- ^ The raw file.
               -> Maybe a                   -- ^ The sidecar.
               -> [a]                       -- ^ The processed files.
               -> Maybe a                   -- ^ The master movie.
               -> [a]                       -- ^ The other movies.
               -> m Exif
mergeFileExifs note exifOf raw sidecar processed masterMovie movies = do
  let exifs = [ (file, exifOf file)
              | file <- filePreferenceOrder raw sidecar processed masterMovie movies ]
      -- The first file, with its value, whose value passes the test.
      firstWhere :: (v -> Bool) -> (Exif -> v) -> Maybe (a, v)
      firstWhere ok fn = listToMaybe [ (file, v) | (file, e) <- exifs, let v = fn e, ok v ]
      firstJust :: (Exif -> Maybe v) -> Maybe (a, v)
      firstJust fn = listToMaybe [ (file, v) | (file, e) <- exifs, Just v <- [fn e] ]
      -- Notes where a value comes from.
      from :: ExifField -> Maybe (a, v) -> m (Maybe v)
      from field = traverse (\(file, v) -> v <$ note field file)
      just :: ExifField -> (Exif -> Maybe v) -> m (Maybe v)
      just field = from field . firstJust
      -- The sets of all files, combined, noting the files that add
      -- something.
      combined :: Ord v => ExifField -> [(a, Set v)] -> m (Set v)
      combined field sets = do
        let nonEmpty = filter (not . Set.null . snd) sets
        mapM_ (note field . fst) nonEmpty
        return $ Set.unions (map snd nonEmpty)
      setsOf :: (Exif -> Set v) -> [(a, Set v)]
      setsOf fn = [ (file, fn e) | (file, e) <- exifs ]
      knownName = firstWhere (/= unknownItem) (liName . exifLens)
      knownSpec = firstWhere (/= unknownItem) (liSpec . exifLens)
      -- The lens's name, or its specification if the name is a
      -- placeholder ('lensNameOrSpec'), with the file it comes from.
      lensName =
        let name = maybe unknownItem snd knownName
            spec = maybe unknownItem snd knownSpec
        in if lensNameOrSpec name spec == name then knownName else knownSpec
  people       <- combined FieldPeople (setsOf exifPeople)
  keywords     <- combined FieldKeywords
                    [ (file, ks `Set.difference` people) | (file, ks) <- setsOf exifKeywords ]
  country      <- just FieldCountry exifCountry
  province     <- just FieldProvince exifProvince
  city         <- just FieldCity exifCity
  location     <- just FieldLocation exifLocation
  camera       <- just FieldCamera exifCamera
  model        <- just FieldModel exifModel
  serial       <- just FieldSerial exifSerial
  name         <- fromMaybe unknownItem <$> from FieldLensName lensName
  spec         <- fromMaybe unknownItem <$> from FieldLensSpec knownSpec
  lensFL       <- just FieldLensFL (liFL . exifLens)
  lensAperture <- just FieldLensAperture (liAp . exifLens)
  lensSerial   <- just FieldLensSerial (liSerial . exifLens)
  orientation  <- fromMaybe OrientationTopLeft <$>
                    from FieldOrientation (firstWhere (const True) exifOrientation)
  createDate   <- just FieldCreateDate exifCreateDate
  title        <- just FieldTitle exifTitle
  caption      <- just FieldCaption exifCaption
  aperture     <- just FieldAperture exifAperture
  focalLength  <- just FieldFocalLength exifFocalLength
  fl35mm       <- just FieldFL35mm exifFL35mm
  iso          <- just FieldISO exifISO
  sspeedDesc   <- just FieldSSpeedDesc exifSSpeedDesc
  sspeedVal    <- just FieldSSpeedVal exifSSpeedVal
  shutterCount <- just FieldShutterCount exifShutterCount
  rating       <- just FieldRating exifRating
  warnings     <- combined FieldWarnings (setsOf exifWarning)
  flashSource  <- just FieldFlashSource (fiSource . exifFlashInfo)
  flashMode    <- just FieldFlashMode (fiMode . exifFlashInfo)
  width        <- just FieldWidth exifWidth
  height       <- just FieldHeight exifHeight
  megapixels   <- just FieldMegapixels exifMegapixels
  make         <- just FieldMake exifMake
  lensMake     <- just FieldLensMake exifLensMake
  return Exif { exifPeople       = people
              , exifKeywords     = keywords
              , exifCountry      = country
              , exifProvince     = province
              , exifCity         = city
              , exifLocation     = location
              , exifCamera       = camera
              , exifModel        = model
              , exifSerial       = serial
              , exifLens         = LensInfo name spec lensFL lensAperture lensSerial
              , exifOrientation  = orientation
              , exifCreateDate   = createDate
              , exifTitle        = title
              , exifCaption      = caption
              , exifAperture     = aperture
              , exifFocalLength  = focalLength
              , exifFL35mm       = fl35mm
              , exifISO          = iso
              , exifSSpeedDesc   = sspeedDesc
              , exifSSpeedVal    = sspeedVal
              , exifShutterCount = shutterCount
              -- Each file has its own MIME type.
              , exifMimeType     = Nothing
              , exifRating       = rating
              , exifFlashInfo    = FlashInfo flashSource flashMode
              , exifWidth        = width
              , exifHeight       = height
              , exifMegapixels   = megapixels
              , exifMake         = make
              , exifLensMake     = lensMake
              , exifWarning      = warnings
              }

-- | Merges the exif of an image's files ('mergeFileExifs'), keeping
-- nothing of where each field comes from.
promoteFileExif :: Maybe Exif  -- ^ The raw file's exif.
                -> Maybe Exif  -- ^ The sidecar's exif.
                -> [Exif]      -- ^ The processed files' exif.
                -> Maybe Exif  -- ^ The master movie's exif.
                -> [Exif]      -- ^ The other movies' exif.
                -> Exif
promoteFileExif raw sidecar processed masterMovie movies =
  runIdentity $
    mergeFileExifs (\_ _ -> return ()) id raw sidecar processed masterMovie movies

-- | What the components of a composite image have to give it, as one
-- exif: the people and the keywords of all of them, the exposure
-- values that they share, and the date, the camera, the lens and the
-- place of the first one. Every other field has its default value,
-- the orientation too, which then says nothing of the components.
-- 'fillCompositeExif' fills a composite image from it.
--
-- A person is not also a keyword, as in the exif of any image (see
-- 'mergeFileExifs'): a keyword of one component that names a person
-- of another is left out.
--
-- An exposure value is shared when every component has it, and has
-- the same: the ISO, the aperture, the focal length and its 35 mm
-- equivalent, each on its own, and the shutter speed. When one
-- component lacks a value, that value is not shared. So a stack of
-- exposures with different shutter speeds gives its ISO and its
-- aperture, and no shutter speed.
-- The shutter speed is kept in two forms, as a text and as a number
-- ('exifSSpeedDesc' and 'exifSSpeedVal'), which are shared together
-- or not at all.
componentsExif :: NonEmpty Exif  -- ^ The components' exif, in their order.
               -> Exif
componentsExif components@(firstExif :| _) =
  def { exifPeople      = people
      , exifKeywords    = keywords `Set.difference` people
      , exifAperture    = shared exifAperture
      , exifFocalLength = shared exifFocalLength
      , exifFL35mm      = shared exifFL35mm
      , exifISO         = shared exifISO
      , exifSSpeedDesc  = sharedSpeed >>= fst
      , exifSSpeedVal   = sharedSpeed >>= snd
      , exifCreateDate  = exifCreateDate firstExif
      , exifCamera      = exifCamera firstExif
      , exifModel       = exifModel firstExif
      , exifSerial      = exifSerial firstExif
      , exifMake        = exifMake firstExif
      , exifLens        = exifLens firstExif
      , exifLensMake    = exifLensMake firstExif
      , exifCountry     = exifCountry firstExif
      , exifProvince    = exifProvince firstExif
      , exifCity        = exifCity firstExif
      , exifLocation    = exifLocation firstExif
      }
  where
    people = foldMap exifPeople components
    keywords = foldMap exifKeywords components
    -- The value of a field that every component has, and has the same.
    shared :: Eq v => (Exif -> Maybe v) -> Maybe v
    shared field =
      case field firstExif of
        Just value | all ((== Just value) . field) components -> Just value
        _                                                     -> Nothing
    -- Both forms of the shutter speed, if either is there.
    speedOf e =
      case (exifSSpeedDesc e, exifSSpeedVal e) of
        (Nothing, Nothing) -> Nothing
        forms              -> Just forms
    sharedSpeed = shared speedOf

-- | Fills in a composite image's exif from what its components give
-- ('componentsExif').
--
-- Their people and keywords are added to its own: whoever is on a
-- component is on the composite image. A person is not also a keyword
-- (see 'mergeFileExifs'), so a keyword that names one of the people
-- is left out, whichever side each comes from.
--
-- The date, the camera, the lens and the place are taken where the
-- composite lacks them. The last three are groups of fields, each
-- taken whole and only when the composite has none of the group's
-- fields, so that a composite never mixes, say, its own camera model
-- with a component's serial number.
--
-- The exposure values that the components share are taken where the
-- composite has none: the ISO, the aperture, the focal length and its
-- 35 mm equivalent, each on its own, and the two forms of the shutter
-- speed together, only when the composite has neither.
--
-- Everything else (the size, the orientation, the flash, the title,
-- the caption, the rating) stays the composite's own.
fillCompositeExif :: NonEmpty Exif  -- ^ The components' exif, in their order.
                  -> Exif           -- ^ The composite image's exif.
                  -> Exif
fillCompositeExif components composite =
  runIdentity $
    fillCompositeExifWith (\_ _ -> return ()) () (componentsExif components)
      composite

-- | Fills in a composite image's exif as 'fillCompositeExif' does, and
-- tells @note@ each field it takes from the components, as
-- 'mergeFileExifs' does for an image's files (a field of a group taken
-- whole is noted only if the components give it; the people are
-- noted when the components give any, and the keywords when they give
-- one that is not a person of the composite image).
fillCompositeExifWith :: Monad m
                      => (ExifField -> a -> m ())  -- ^ Notes a field's source.
                      -> a     -- ^ The components, for the notes.
                      -> Exif  -- ^ What the components give ('componentsExif').
                      -> Exif  -- ^ The composite image's exif.
                      -> m Exif
fillCompositeExifWith note source fromComponents composite = do
  let lacks f = isNothing (f composite)
      has f = isJust (f fromComponents)
      takeDate = lacks exifCreateDate
      noCamera = all lacks [exifCamera, exifModel, exifSerial, exifMake]
      noLens = exifLens composite == unknownLens && lacks exifLensMake
      noPlace = all lacks [exifCountry, exifProvince, exifCity, exifLocation]
      lensFromComponents = exifLens fromComponents
      people = exifPeople composite `Set.union` exifPeople fromComponents
      notPeople = (`Set.difference` people)
      keywordsFromComponents = notPeople (exifKeywords fromComponents)
      withTags e =
        e { exifPeople   = people
          , exifKeywords = notPeople (exifKeywords composite) `Set.union`
                           keywordsFromComponents
          }
      -- Notes the fields of a group, if it is taken, that the
      -- components give.
      taken isTaken fields =
        when isTaken $ forM_ fields $ \(field, present) -> when present (note field source)
      -- The composite's own value of a field, or else the one from
      -- the components.
      orFromComponents :: (Exif -> Maybe v) -> Maybe v
      orFromComponents f = f composite <|> f fromComponents
      noSpeed = lacks exifSSpeedDesc && lacks exifSSpeedVal
      withExposure e =
        withSpeed e { exifAperture    = orFromComponents exifAperture
                    , exifFocalLength = orFromComponents exifFocalLength
                    , exifFL35mm      = orFromComponents exifFL35mm
                    , exifISO         = orFromComponents exifISO
                    }
      withSpeed e
        | noSpeed = e { exifSSpeedDesc = exifSSpeedDesc fromComponents
                      , exifSSpeedVal  = exifSSpeedVal fromComponents
                      }
        | otherwise = e
      withDate e
        | takeDate = e { exifCreateDate = exifCreateDate fromComponents }
        | otherwise = e
      withCamera e
        | noCamera = e { exifCamera = exifCamera fromComponents
                       , exifModel  = exifModel fromComponents
                       , exifSerial = exifSerial fromComponents
                       , exifMake   = exifMake fromComponents
                       }
        | otherwise = e
      withLens e
        | noLens = e { exifLens     = lensFromComponents
                     , exifLensMake = exifLensMake fromComponents
                     }
        | otherwise = e
      withPlace e
        | noPlace = e { exifCountry  = exifCountry fromComponents
                      , exifProvince = exifProvince fromComponents
                      , exifCity     = exifCity fromComponents
                      , exifLocation = exifLocation fromComponents
                      }
        | otherwise = e
  taken True [ (FieldPeople, not (Set.null (exifPeople fromComponents)))
             , (FieldKeywords, not (Set.null keywordsFromComponents)) ]
  taken (lacks exifAperture) [(FieldAperture, has exifAperture)]
  taken (lacks exifFocalLength) [(FieldFocalLength, has exifFocalLength)]
  taken (lacks exifFL35mm) [(FieldFL35mm, has exifFL35mm)]
  taken (lacks exifISO) [(FieldISO, has exifISO)]
  taken noSpeed [ (FieldSSpeedDesc, has exifSSpeedDesc)
                , (FieldSSpeedVal, has exifSSpeedVal) ]
  taken takeDate [(FieldCreateDate, has exifCreateDate)]
  taken noCamera [ (FieldCamera, has exifCamera), (FieldModel, has exifModel)
                 , (FieldSerial, has exifSerial), (FieldMake, has exifMake) ]
  taken noLens
    [ (FieldLensName, liName lensFromComponents /= liName unknownLens)
    , (FieldLensSpec, liSpec lensFromComponents /= liSpec unknownLens)
    , (FieldLensFL, isJust (liFL lensFromComponents))
    , (FieldLensAperture, isJust (liAp lensFromComponents))
    , (FieldLensSerial, isJust (liSerial lensFromComponents))
    , (FieldLensMake, has exifLensMake) ]
  taken noPlace [ (FieldCountry, has exifCountry), (FieldProvince, has exifProvince)
                , (FieldCity, has exifCity), (FieldLocation, has exifLocation) ]
  return . withTags . withExposure . withDate . withCamera . withLens $
    withPlace composite

parseExifs :: BS.ByteString -> Either Text [ERawExif]
parseExifs bs =
  case eitherDecodeStrict' bs of
    Left msg   -> Left $ Text.pack msg
    Right vals -> Right $ mapMaybe parseExif vals

parseError :: Value -> Parser (FilePath, Text)
parseError = withObject "exiftool result" $ \o -> do
  fpath <- o .: "SourceFile"
  err <- o .~: "Error"
  return (fpath, err)

parseSrcFile :: Value -> Parser FilePath
parseSrcFile = withObject "exiftool result" (.: "SourceFile")

parseExif :: Value -> Maybe ERawExif
parseExif val =
  case parseEither parseError val of
    Right (fp, msg) -> Just . Left $ FailRExif fp msg (Just val)
    Left _ -> case parseEither parseJSON val of
                Left msg -> parseMaybe parseSrcFile val >>=
                            \fp -> return . Left $
                                   FailRExif fp (Text.pack msg) (Just val)
                Right r  -> Just $ Right r
