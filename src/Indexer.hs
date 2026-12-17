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
{-# LANGUAGE GADTs              #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE ViewPatterns       #-}

module Indexer ( Symbol(..)
               , Atom(..)
               , StrOp(..)
               , NumOp(..)
               , AtomBuilder(..)
               , MonthOp(..)
               , DayOp(..)
               , symbolNames
               , symbolName
               , parseSymbol
               , symbolAtoms
               , negSymbolName
               , symbolFindsFiles
               , symbolAsFolders
               , symbolOrdered
               , symbolNamedOnly
               , atomTypeDescriptions
               , symbolPlCap
               , atomDescription
               , parseAtom
               , atomToParams
               , AtomParts(..)
               , atomParts
               , AtomValue(..)
               , ValueSearch(..)
               , buildMissingAtom
               , folderSearchFunction
               , imageSearchFunction
               , getAtoms
               , parseAtomParams
               , parseAtomListParams
               , allAtom
               , anyAtom
               , notAtom
               , makeFuzzy
               , numRange
               , buildImageMap
               , atomIsAboutFiles
               , imagesShownForAtom
               , buildFolderMap
               , foldersFoundByDay
               , searchImages
               , searchImagesAndSteps
               , folderSearchSteps
               , imageSearchSteps
               , genQuickSearchParams
               , maxQuickSearchLength
               , maxQuickSearchWords
               , atomFindsFiles
               , atomShowsPictures
               , atomSymbols
               , intToMonth
               , intToWeekDay
               , seasonStats
#ifdef TEST
               , SeasonOp(..)
               , FlashOp(..)
               , pictureDay
               , dayYear
               , dayMonth
               , daySeason
               , dayWeekday
               , dayOfMonth
               , yearStats
               , monthStats
               , dayStats
               , computePicStats
               , flashStats
               , folderMayMatch
               , searchFindsImages
               , searchFindsFolders
               , evalNum
               , showMedia
               , numParser
               , parseString
#endif
               ) where

import           Control.Monad               (foldM, guard, when, (>=>))
import           Data.Bifunctor
import           Data.List                   (inits, nub, partition, tails,
                                              unsnoc)
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (catMaybes, fromMaybe, isNothing,
                                              listToMaybe, mapMaybe)
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Data.Text.Short             (ShortText)
import qualified Data.Text.Short             as TS
import           Data.Time.Calendar          (Day, toGregorian)
import           Data.Time.Calendar.WeekDate (toWeekDate)
import           Data.Time.LocalTime
import           Formatting
import           Yesod                       (PathPiece (..))


import           AtomTypes
import           Exif
import           Exif.EquivalentFocalLength
import           Exif.Exposure
import           Exif.MegapixelCount
import           Exif.StepGroup
import           Repository
import           Repository.State

import           Types                       hiding (Event (..))
import           Types                       (eventName)
import           Utils.Parsing               (parseDecimal, parseReal)

data Symbol = TCountry
            | TProvince
            | TCity
            | TLocation
            | TPerson
            | TKeyword
            | TTitle
            | TCaption
            | TYear
            | TSeason
            | TMonth
            | TDay
            | TCamera
            | TLens
            | TFStop
            | TShutterSpeed
            | TIso
            | TFocalLength
            | TPhysicalFocalLength
            | TProblem
            | TType
            | TFolder
            | TFileName
            | TStatus
            | TFClass
            | TRating
            | TPplCnt
            | TKwdCnt
            | TFlashSrc
            | TFlashMode
            | TMegapixels
            | TEvent
            | TEventKind
            deriving (Enum, Bounded, Show, Read, Eq)

-- TODO: Replace this with Data.CaseInsensitive from case-insensitive
-- package, once the actual image metadata uses it too.
newtype FuzzyText = FuzzyText { unFuzzy :: ShortText }
  deriving (Show, Eq)

makeFuzzy :: Text -> FuzzyText
makeFuzzy = FuzzyText . TS.fromText . Text.toCaseFold

unFuzzyToText :: FuzzyText -> Text
unFuzzyToText = TS.toText . unFuzzy

data StrOp = OpEqual ShortText
           | OpFuzzy FuzzyText
           | OpMissing
           deriving (Show, Eq)

data NumOp a where
  OpEq :: (Eq a) => a -> NumOp a
  OpNe :: (Eq a) => a -> NumOp a
  OpNa :: NumOp a
  OpLt :: (Ord a) => a -> NumOp a
  OpLe :: (Ord a) => a -> NumOp a
  OpGe :: (Ord a) => a -> NumOp a
  OpGt :: (Ord a) => a -> NumOp a
  -- | A value from the first to the second, both included; the first
  -- is below the second (see 'numRange', which builds it).
  OpRange :: (Ord a) => a -> a -> NumOp a

deriving instance Show a => Show (NumOp a)
deriving instance Eq   a => Eq   (NumOp a)

fuzzyMatch :: FuzzyText -> ShortText -> Bool
fuzzyMatch fz =
  (TS.toText (unFuzzy fz) `Text.isInfixOf`) . Text.toCaseFold . TS.toText

evalStr :: StrOp -> Maybe ShortText -> Bool
evalStr (OpEqual a) = (Just a ==)
evalStr (OpFuzzy a) = maybe False (fuzzyMatch a)
evalStr  OpMissing  = isNothing

evalStr' :: StrOp -> ShortText -> Bool
evalStr' (OpEqual a) = (a ==)
evalStr' (OpFuzzy a) = fuzzyMatch a
evalStr'  OpMissing  = const False

evalNum :: NumOp a -> Maybe a -> Bool
evalNum (OpEq a) = (== Just a)
evalNum (OpNe a) = maybe False (/= a)
evalNum (OpLt a) = maybe False (< a)
evalNum (OpLe a) = maybe False (<= a)
evalNum (OpGe a) = maybe False (>= a)
evalNum (OpGt a) = maybe False (> a)
evalNum (OpRange lo hi) = maybe False (between lo hi)
evalNum OpNa     = isNothing

-- | Whether a value is from the first to the second, both included.
between :: (Ord a) => a -> a -> a -> Bool
between lo hi v = lo <= v && v <= hi

-- | The search for the values from one to the other, both included, in
-- either order: an equality for one value.
numRange :: (Ord a) => a -> a -> NumOp a
numRange a b
  | a == b    = OpEq a
  | otherwise = OpRange (min a b) (max a b)

data Atom = Country  StrOp
          | Province StrOp
          | City     StrOp
          | Location StrOp
          | Person   StrOp
          | Keyword  StrOp
          | Title    StrOp
          | Caption  StrOp
          | Year     (NumOp Integer)
          | Season   SeasonOp
          | Month    MonthOp
          | Day      DayOp
          | Camera   StrOp
          | Lens     StrOp
          | FStop    (NumOp ApertureStop)
          | ShutterSpeed (NumOp ShutterStop)
          | Iso      (NumOp IsoStop)
          | FocalLength (NumOp EquivalentFocalLength)
          | PhysicalFocalLength (NumOp Double)
          | Problem  StrOp
          | Type     MediaType
          | Folder   StrOp
          | FileName StrOp
          | Status   ImageStatus
          | FClass   FolderClass
          | Rating   (NumOp Int)
          | PplCnt   (NumOp Int)
          | KwdCnt   (NumOp Int)
          | FlashSrc FlashOp
          | FlashMode StrOp
          | Megapixels (NumOp MegapixelQuery)
          | Event StrOp       -- ^ Matches the name of the declared event
          | EventKind KindOp  -- ^ Matches the declared event's kind, or its category
          -- Meta atoms below
          | Not Atom
          | All [Atom]
          | Any [Atom]
          | ConstTrue
          deriving (Show, Eq)

-- | How the atoms of a symbol are built from the text of a value.
data AtomBuilder where
  -- | From a text operation: the value itself, or text containing it.
  TextAtoms :: (StrOp -> Atom) -> AtomBuilder
  -- | From a comparison with a number, given the parser of the
  -- number. The comparison is the caller's to give: 'numParser' reads
  -- it from the text of the stack notation.
  NumberAtoms :: (Ord a) => (Text -> Either Text a) -> (NumOp a -> Atom)
              -> AtomBuilder
  -- | From one of a fixed set of values, given their parser.
  ChoiceAtoms :: (Text -> Maybe v) -> (v -> Atom) -> AtomBuilder

-- | What defines a symbol, apart from the code that evaluates,
-- describes and lists its atoms. Each symbol has one definition
-- ('symbolDef'), and the functions answering questions about a symbol
-- read it from there, so that a new symbol states all of these in one
-- place.
data SymbolDef = SymbolDef
  { sdName       :: !Text
    -- ^ The symbol's name in search parameters and in quick searches.
  , sdPathPiece  :: !Text
    -- ^ The symbol's name in the path of the page listing its values.
  , sdPlural     :: !Text
    -- ^ What the symbol's values are called, within a sentence.
  , sdHeading    :: !Text
    -- ^ The heading of the card showing the symbol's values.
  , sdFindsFiles :: !Bool
    -- ^ Whether a search by the symbol can find pictures, and not only
    -- folders.
  , sdAsFolders  :: !Bool
    -- ^ Whether a search by the symbol alone is shown as folders: the
    -- symbol is about the folder as a whole, about what its pictures
    -- mostly share (where and in which year it was, the event, the
    -- folder itself and its class), and not about the single shot
    -- (who is in it, its keywords and rating, the season, the month
    -- and the day, the camera and its settings, the file). A search
    -- with a term about the shot is shown as pictures, see
    -- 'atomShowsPictures'.
  , sdOrdered    :: !Bool
    -- ^ Whether the symbol's values have an order of their own (as
    -- numbers do), in which the list of its values stays; the list of
    -- any other symbol sorts its values by their names.
  , sdNamedOnly  :: !Bool
    -- ^ Whether the symbol is searched only when a search names it: a
    -- quick search word without a symbol doesn't try it. For symbols
    -- whose search reads every picture, rather than the folders'
    -- statistics, and for those that a word would match by chance: the
    -- numbers other than the dates (@2018@ would also be ISO 2000, its
    -- nearest third of a stop), and the technical fields (problems,
    -- types, file names, status, folder classes, flash), whose values a
    -- word meant for a place or a keyword would match.
  , sdAtoms      :: !AtomBuilder
    -- ^ How the symbol's atoms are built from the text of a value.
  , sdMissing    :: !(Maybe Atom)
    -- ^ The atom for a missing value of the symbol; none if the
    -- symbol always has a value (e.g. the folder of a picture).
  }

-- | The definition of each symbol. A function with one equation per
-- symbol, not a list or a map, so that the compiler reports a symbol
-- without a definition.
symbolDef :: Symbol -> SymbolDef
symbolDef TCountry = SymbolDef
  { sdName       = "country"
  , sdPathPiece  = "countries"
  , sdPlural     = "countries"
  , sdHeading    = "Countries"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Country
  , sdMissing    = Just (Country OpMissing)
  }
symbolDef TProvince = SymbolDef
  { sdName       = "province"
  , sdPathPiece  = "provinces"
  , sdPlural     = "provinces"
  , sdHeading    = "Provinces"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Province
  , sdMissing    = Just (Province OpMissing)
  }
symbolDef TCity = SymbolDef
  { sdName       = "city"
  , sdPathPiece  = "cities"
  , sdPlural     = "cities"
  , sdHeading    = "Cities"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms City
  , sdMissing    = Just (City OpMissing)
  }
symbolDef TLocation = SymbolDef
  { sdName       = "location"
  , sdPathPiece  = "locations"
  , sdPlural     = "locations"
  , sdHeading    = "Locations"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Location
  , sdMissing    = Just (Location OpMissing)
  }
symbolDef TPerson = SymbolDef
  { sdName       = "person"
  , sdPathPiece  = "people"
  , sdPlural     = "people"
  , sdHeading    = "People"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Person
  , sdMissing    = Just (Person OpMissing)
  }
symbolDef TKeyword = SymbolDef
  { sdName       = "keyword"
  , sdPathPiece  = "keywords"
  , sdPlural     = "keywords"
  , sdHeading    = "Keywords"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Keyword
  , sdMissing    = Just (Keyword OpMissing)
  }
symbolDef TTitle = SymbolDef
  { sdName       = "title"
  , sdPathPiece  = "title"
  , sdPlural     = "image titles"
  , sdHeading    = "Image titles"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Title
  , sdMissing    = Just (Title OpMissing)
  }
symbolDef TCaption = SymbolDef
  { sdName       = "caption"
  , sdPathPiece  = "caption"
  , sdPlural     = "image captions"
  , sdHeading    = "Image captions"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Caption
  , sdMissing    = Just (Caption OpMissing)
  }
symbolDef TYear = SymbolDef
  { sdName       = "year"
  , sdPathPiece  = "years"
  , sdPlural     = "years"
  , sdHeading    = "Years"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdAtoms      = NumberAtoms parseDecimal Year
  , sdMissing    = Just (Year OpNa)
  }
symbolDef TSeason = SymbolDef
  { sdName       = "season"
  , sdPathPiece  = "seasons"
  , sdPlural     = "seasons"
  , sdHeading    = "Seasons"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdAtoms      = ChoiceAtoms parseSeason Season
  , sdMissing    = Just (Season SeasonUnknown)
  }
symbolDef TMonth = SymbolDef
  { sdName       = "month"
  , sdPathPiece  = "months"
  , sdPlural     = "months"
  , sdHeading    = "Months"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdAtoms      = ChoiceAtoms parseMonth Month
  , sdMissing    = Just (Month MonthUnknown)
  }
symbolDef TDay = SymbolDef
  { sdName       = "day"
  , sdPathPiece  = "days"
  , sdPlural     = "days"
  , sdHeading    = "Days"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdAtoms      = ChoiceAtoms parseDay Day
  , sdMissing    = Just (Day DayUnknown)
  }
symbolDef TCamera = SymbolDef
  { sdName       = "camera"
  , sdPathPiece  = "cameras"
  , sdPlural     = "cameras"
  , sdHeading    = "Cameras"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Camera
  , sdMissing    = Just (Camera OpMissing)
  }
symbolDef TLens = SymbolDef
  { sdName       = "lens"
  , sdPathPiece  = "lenses"
  , sdPlural     = "lenses"
  , sdHeading    = "Lenses"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Lens
  , sdMissing    = Just (Lens OpMissing)
  }
symbolDef TFStop = SymbolDef
  { sdName       = "f-stop"
  , sdPathPiece  = "f-stops"
  , sdPlural     = "f-stops"
  , sdHeading    = "F-stops"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseApertureStop FStop
  , sdMissing    = Just (FStop OpNa)
  }
symbolDef TShutterSpeed = SymbolDef
  { sdName       = "shutter-speed"
  , sdPathPiece  = "shutter-speed"
  , sdPlural     = "shutter speeds"
  , sdHeading    = "Shutter speeds"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseShutterStop ShutterSpeed
  , sdMissing    = Just (ShutterSpeed OpNa)
  }
symbolDef TIso = SymbolDef
  { sdName       = "iso"
  , sdPathPiece  = "iso"
  , sdPlural     = "ISO values"
  , sdHeading    = "ISO values"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseIsoStop Iso
  , sdMissing    = Just (Iso OpNa)
  }
symbolDef TFocalLength = SymbolDef
  { sdName       = "focal-length"
  , sdPathPiece  = "focal-length"
  , sdPlural     = "focal lengths (35 mm equivalent)"
  , sdHeading    = "Focal lengths (35 mm equivalent)"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseEquivalentFocalLength FocalLength
  , sdMissing    = Just (FocalLength OpNa)
  }
symbolDef TPhysicalFocalLength = SymbolDef
  { sdName       = "physical-focal-length"
  , sdPathPiece  = "physical-focal-length"
  , sdPlural     = "physical focal lengths"
  , sdHeading    = "Physical focal lengths"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
    -- The folders keep no statistics of it, so its search reads every
    -- picture.
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseMillimetres PhysicalFocalLength
  , sdMissing    = Just (PhysicalFocalLength OpNa)
  }
symbolDef TProblem = SymbolDef
  { sdName       = "problem"
  , sdPathPiece  = "problems"
  , sdPlural     = "problems"
  , sdHeading    = "Problems"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = TextAtoms Problem
  , sdMissing    = Just (Problem OpMissing)
  }
symbolDef TType = SymbolDef
  { sdName       = "type"
  , sdPathPiece  = "types"
  , sdPlural     = "types"
  , sdHeading    = "Types"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = ChoiceAtoms parseType Type
  , sdMissing    = Just (Type MediaUnknown)
  }
symbolDef TFolder = SymbolDef
  { sdName       = "folder"
  , sdPathPiece  = "folders"
  , sdPlural     = "folders"
  , sdHeading    = "Folders"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Folder
  , sdMissing    = Nothing
  }
symbolDef TFileName = SymbolDef
  { sdName       = "filename"
  , sdPathPiece  = "filenames"
  , sdPlural     = "filenames"
  , sdHeading    = "File names"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = TextAtoms FileName
  , sdMissing    = Nothing
  }
symbolDef TStatus = SymbolDef
  { sdName       = "status"
  , sdPathPiece  = "image-status"
  , sdPlural     = "image statuses"
  , sdHeading    = "Image status"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = ChoiceAtoms parseImageStatus Status
  , sdMissing    = Nothing
  }
symbolDef TFClass = SymbolDef
  { sdName       = "folder-class"
  , sdPathPiece  = "folder-class"
  , sdPlural     = "folder classes"
  , sdHeading    = "Folder class"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = ChoiceAtoms parseFolderClass FClass
  , sdMissing    = Nothing
  }
symbolDef TRating = SymbolDef
  { sdName       = "rating"
  , sdPathPiece  = "rating"
  , sdPlural     = "ratings"
  , sdHeading    = "Image ratings"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseDecimal Rating
  , sdMissing    = Just (Rating OpNa)
  }
symbolDef TPplCnt = SymbolDef
  { sdName       = "people-count"
  , sdPathPiece  = "people-count"
  , sdPlural     = "people count"
  , sdHeading    = "People count"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseDecimal PplCnt
  , sdMissing    = Nothing
  }
symbolDef TKwdCnt = SymbolDef
  { sdName       = "keyword-count"
  , sdPathPiece  = "keyword-count"
  , sdPlural     = "keyword count"
  , sdHeading    = "Keyword count"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseDecimal KwdCnt
  , sdMissing    = Nothing
  }
symbolDef TFlashSrc = SymbolDef
  { sdName       = "flash-source"
  , sdPathPiece  = "flash-source"
  , sdPlural     = "flash source"
  , sdHeading    = "Flash source"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = ChoiceAtoms parseFlash FlashSrc
  , sdMissing    = Just (FlashSrc FlashUnknown)
  }
symbolDef TFlashMode = SymbolDef
  { sdName       = "flash-mode"
  , sdPathPiece  = "flash-mode"
  , sdPlural     = "flash mode"
  , sdHeading    = "Flash information"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdAtoms      = TextAtoms FlashMode
  , sdMissing    = Just (FlashMode OpMissing)
  }
symbolDef TMegapixels = SymbolDef
  { sdName       = "megapixels"
  , sdPathPiece  = "megapixels"
  , sdPlural     = "image megapixels"
  , sdHeading    = "Megapixels"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdAtoms      = NumberAtoms parseMegapixelQuery Megapixels
  , sdMissing    = Just (Megapixels OpNa)
  }
symbolDef TEvent = SymbolDef
  { sdName       = "event"
  , sdPathPiece  = "events"
  , sdPlural     = "events"
  , sdHeading    = "Events"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdAtoms      = TextAtoms Event
  , sdMissing    = Just (Event OpMissing)
  }
symbolDef TEventKind = SymbolDef
  { sdName       = "kind"
  -- An address stands alone, so it says of what the kinds are.
  , sdPathPiece  = "event-kinds"
  , sdPlural     = "event kinds"
  , sdHeading    = "Event kinds"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdAtoms      = ChoiceAtoms readKindOp EventKind
  -- A folder declares no kind exactly when it declares no event,
  -- which the missing form of the event symbol already says.
  , sdMissing    = Nothing
  }

-- | The symbols by one of the texts of their definitions. The text
-- must be different for each symbol, or the map finds only the last
-- of them; the tests check that each symbol is found by its texts.
symbolsBy :: (SymbolDef -> Text) -> Map.Map Text Symbol
symbolsBy key =
  Map.fromList [(key (symbolDef s), s) | s <- [minBound..maxBound]]

nameToSymbol :: Map.Map Text Symbol
nameToSymbol = symbolsBy sdName

pathPieceToSymbol :: Map.Map Text Symbol
pathPieceToSymbol = symbolsBy sdPathPiece

instance PathPiece Symbol where
  toPathPiece = sdPathPiece . symbolDef
  fromPathPiece = (`Map.lookup` pathPieceToSymbol)

symbolNames :: [(Symbol, Text)]
symbolNames = map (\t -> (t, symbolName t)) [minBound..maxBound]

symbolName :: Symbol -> Text
symbolName = sdName . symbolDef

negSymbolName :: Symbol -> Text
negSymbolName atom = "no-" <> symbolName atom

parseSymbol :: Text -> Maybe Symbol
parseSymbol = (`Map.lookup` nameToSymbol)

-- | Whether a search by a symbol can find pictures, and not only
-- folders (see 'atomFindsFiles' for a whole search).
symbolFindsFiles :: Symbol -> Bool
symbolFindsFiles = sdFindsFiles . symbolDef

-- | Whether a symbol is about the folder as a whole, and not about
-- the single shot, see 'sdAsFolders'.
symbolAsFolders :: Symbol -> Bool
symbolAsFolders = sdAsFolders . symbolDef

-- | Whether the list of a symbol's values keeps them in their own
-- order, see 'sdOrdered'.
symbolOrdered :: Symbol -> Bool
symbolOrdered = sdOrdered . symbolDef

-- | Whether a symbol is searched only when a search names it, see
-- 'sdNamedOnly'.
symbolNamedOnly :: Symbol -> Bool
symbolNamedOnly = sdNamedOnly . symbolDef

-- | Builds the atom for a missing value of the given symbol, if any.
--
-- Some symbols (e.g. a folder) always have a value, so they have no
-- such atom, and a search for them (e.g. with @no-folder@) is invalid.
buildMissingAtom :: Symbol -> Maybe Atom
buildMissingAtom = sdMissing . symbolDef

-- | How the atoms of a symbol are built, see 'sdAtoms'.
symbolAtoms :: Symbol -> AtomBuilder
symbolAtoms = sdAtoms . symbolDef

-- | Builds the atom of a symbol for the text of a value; the given
-- function reads the values of text symbols.
buildAtom :: (Text -> Maybe StrOp) -> Symbol -> Text -> Maybe Atom
buildAtom str s v =
  case symbolAtoms s of
    TextAtoms atom          -> atom <$> str v
    NumberAtoms number atom -> atom <$> numParser number v
    ChoiceAtoms choice atom -> atom <$> choice v

-- | Parses a search parameter into an atom: the name of a symbol (or
-- its @no-@ form, for a missing value) and a value. A text value is
-- matched as it is, or as a part if it starts with @~@ (see
-- 'parseString').
parseAtom :: Text -> Text -> Maybe Atom
parseAtom (Text.splitAt 3 -> ("no-", v)) _ =
  parseSymbol v >>= buildMissingAtom
parseAtom a v = parseSymbol a >>= \s -> buildAtom parseString s v

-- | Builds the atom a quick search uses for a value of a symbol: as
-- 'parseAtom', but a text value is always matched as a part.
quickSearch :: Symbol -> Text -> Maybe Atom
quickSearch = buildAtom (Just . OpFuzzy . makeFuzzy)

-- | What the values of a symbol are called, within a sentence (e.g.
-- "countries").
atomTypeDescriptions :: Symbol -> Text
atomTypeDescriptions = sdPlural . symbolDef

-- | The heading of the values of a symbol (e.g. "Countries").
symbolPlCap :: Symbol -> Text
symbolPlCap = sdHeading . symbolDef

class (Show a) => ToText a where
  toText :: a -> Text
  toText = sformat shown

instance ToText Text where
  toText = id

instance ToText ShortText where
  toText = TS.toText

instance ToText Integer

instance ToText Int

instance ToText Double

instance ToText ShutterStop where
  toText = showShutterStop

instance ToText ApertureStop where
  toText = showApertureStop

instance ToText IsoStop where
  toText = showIsoStop

instance ToText EquivalentFocalLength where
  toText = showEquivalentFocalLength

instance ToText MegapixelCount where
  toText = showMegapixelCount

instance ToText MegapixelQuery where
  toText = showMegapixelQuery

instance ToText SeasonOp where
  toText = showSeason

instance ToText MonthOp where
  toText = showMonth

instance ToText DayOp where
  toText = showDay

instance ToText MediaType where
  toText = showMedia

describeEq :: (ToText a) => Text -> a -> Text
describeEq a v = a <> " is " <> toText v <> ""

-- | Describe a value.
--
-- 'describe' will show either lack of information about subject, or
-- tagged with empty value, or the actual value.
describeStr :: Text -> StrOp -> Text
describeStr a (OpEqual "") = a <> " is empty"
describeStr a (OpEqual v)  = describeEq a v
describeStr a (OpFuzzy (FuzzyText t)) | t == TS.empty   = a <> " has any value"
describeStr a (OpFuzzy v)  = a <> " contains " <> unFuzzyToText v
describeStr a  OpMissing   = "has no " <> a <> " information"

-- | Describe a numeric value
describeNumHaving :: Integral a => Text -> NumOp a -> Text
describeNumHaving t (OpEq v) = sformat ("with " % int % " " % stext) v t
describeNumHaving t (OpNe v) = sformat ("not with " % int % " " % stext) v t
describeNumHaving t (OpLt v) = sformat ("with less than " % int % " " % stext) v t
describeNumHaving t (OpLe v) = sformat ("with " % int % " " % stext % " or less") v t
describeNumHaving t (OpGe v) = sformat ("with " % int % " " % stext % " or more") v t
describeNumHaving t (OpGt v) = sformat ("with more than " % int % " " % stext) v t
describeNumHaving t (OpRange lo hi) =
  sformat ("with " % int % " to " % int % " " % stext) lo hi t
describeNumHaving t OpNa     = sformat ("with unknown number of " % stext) t

-- | Formats a day of the month, e.g. "March 15th".
formatDayOfTheMonth :: Int -> MonthOp -> Text
formatDayOfTheMonth d m =   "taken on " <> toText m <> " " <> showOrdinal d

atomDescription :: Atom -> Text
atomDescription (Country  place) = describeStr "country"  place

atomDescription (Province place) = describeStr "province" place

atomDescription (City     place) = describeStr "city"     place

atomDescription (Location place) = describeStr "location" place

atomDescription (Person   (OpEqual who)) =
  case who of
    "" -> "has an empty person tag"
    p  -> formatPerson False p <> " is in the picture"
atomDescription (Person (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "tagged with any person"
atomDescription (Person (OpFuzzy v)) =
  "tagged with a person named like " <> unFuzzyToText v
atomDescription (Person OpMissing)   = "has no person information"

atomDescription (Keyword (OpEqual keyword)) =
  case keyword of
    "" -> "tagged with an empty keyword"
    k  -> "tagged with keyword " <> TS.toText k <> ""
atomDescription (Keyword (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "tagged with any keyword"
atomDescription (Keyword (OpFuzzy v)) =
  "tagged with a keyword containing " <> unFuzzyToText v
atomDescription (Keyword OpMissing)   = "not tagged with any keywords"

atomDescription (Title t)              = describeStr "title" t

atomDescription (Caption t)            = describeStr "caption" t

atomDescription (Year (OpEq year))    = "taken in the year " <> toText year
atomDescription (Year (OpNe year))    = "taken not in the year " <> toText year
atomDescription (Year (OpLt year))    = "taken before the year " <> toText year
atomDescription (Year (OpLe year))    = "taken in, or before the year " <> toText year
atomDescription (Year (OpGe year))    = "taken in, or after the year " <> toText year
atomDescription (Year (OpGt year))    = "taken after the year " <> toText year
atomDescription (Year (OpRange lo hi)) = "taken in the years " <> toText lo <> " to " <> toText hi
atomDescription (Year OpNa)           = "does not have date information"

atomDescription (Season SeasonUnknown) = "taken in an unknown season"
atomDescription (Season s)            = "taken in " <> toText s

atomDescription (Month MonthUnknown)  = "taken in an unknown month"
atomDescription (Month m)             = "taken in " <> toText m

atomDescription (Day Weekday)         = "taken on an weekday"
atomDescription (Day Weekend)         = "taken on an weekend"
atomDescription (Day (MonthDay d))    = "taken on a " <> showOrdinal d <> " day of the month"
atomDescription (Day DayUnknown)      = "taken on an unknown day"
atomDescription (Day d)               = "taken on a " <> toText d

atomDescription (Camera OpMissing)    = "has no camera information"
atomDescription (Camera (OpEqual "")) = "has defined but empty camera information"
atomDescription (Camera (OpEqual v))  = "shot with a " <> TS.toText v <> " camera"
atomDescription (Camera (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "has (any) camera information"
atomDescription (Camera (OpFuzzy v))  =
  "shot with a camera named like " <> unFuzzyToText v

atomDescription (Lens OpMissing)      = "has no lens information"
atomDescription (Lens (OpEqual ""))   = "has defined but empty lens information"
atomDescription (Lens (OpEqual v))    = "shot with a " <> TS.toText v <> " lens"
atomDescription (Lens (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "has (any) lens information"
atomDescription (Lens (OpFuzzy v))    =
  "shot with a lens named like " <> unFuzzyToText v

atomDescription (FStop (OpEq fstop))   = "shot at an aperture of f/" <> toText fstop
atomDescription (FStop (OpNe fstop))   = "shot at an aperture different from f/" <> toText fstop
atomDescription (FStop (OpLt fstop))   = "shot at an aperture larger than f/" <> toText fstop
atomDescription (FStop (OpLe fstop))   = "shot at the aperture of f/" <> toText fstop <> " or faster"
atomDescription (FStop (OpGe fstop))   = "shot at the aperture of f/" <> toText fstop <> " or slower"
atomDescription (FStop (OpGt fstop))   = "shot at an aperture smaller than f/" <> toText fstop
atomDescription (FStop (OpRange lo hi)) = "shot at an aperture from f/" <> toText lo <> " to f/" <> toText hi
atomDescription (FStop OpNa)           = "without aperture information"

atomDescription (ShutterSpeed (OpEq speed))   = "shot with a shutter speed of " <> toText speed
atomDescription (ShutterSpeed (OpNe speed))   = "shot with a shutter speed different from " <> toText speed
atomDescription (ShutterSpeed (OpLt speed))   = "shot with a shutter speed faster than " <> toText speed
atomDescription (ShutterSpeed (OpLe speed))   = "shot with a shutter speed of " <> toText speed <> " or faster"
atomDescription (ShutterSpeed (OpGe speed))   = "shot with a shutter speed of " <> toText speed <> " or slower"
atomDescription (ShutterSpeed (OpGt speed))   = "shot with a shutter speed slower than " <> toText speed
atomDescription (ShutterSpeed (OpRange lo hi)) = "shot with a shutter speed from " <> toText lo <> " to " <> toText hi
atomDescription (ShutterSpeed OpNa)           = "without shutter speed information"

atomDescription (Iso (OpEq iso))   = "shot with an ISO of " <> toText iso
atomDescription (Iso (OpNe iso))   = "shot with an ISO different than " <> toText iso
atomDescription (Iso (OpLt iso))   = "shot with an ISO lower than " <> toText iso
atomDescription (Iso (OpLe iso))   = "shot with an ISO of " <> toText iso <> " or lower"
atomDescription (Iso (OpGe iso))   = "shot with an ISO of " <> toText iso <> " or higher"
atomDescription (Iso (OpGt iso))   = "shot with an ISO greater than " <> toText iso
atomDescription (Iso (OpRange lo hi)) = "shot with an ISO from " <> toText lo <> " to " <> toText hi
atomDescription (Iso OpNa)           = "without ISO information"

atomDescription (FocalLength (OpEq fl))   = "shot at a 35 mm equivalent focal length of " <> toText fl
atomDescription (FocalLength (OpNe fl))   = "shot at a 35 mm equivalent focal length different from " <> toText fl
atomDescription (FocalLength (OpLt fl))   = "shot at a 35 mm equivalent focal length shorter than " <> toText fl
atomDescription (FocalLength (OpLe fl))   = "shot at a 35 mm equivalent focal length of " <> toText fl <> " or shorter"
atomDescription (FocalLength (OpGe fl))   = "shot at a 35 mm equivalent focal length of " <> toText fl <> " or longer"
atomDescription (FocalLength (OpGt fl))   = "shot at a 35 mm equivalent focal length longer than " <> toText fl
atomDescription (FocalLength (OpRange lo hi)) =
  "shot at a 35 mm equivalent focal length from " <> toText lo <> " to " <> toText hi
atomDescription (FocalLength OpNa)        = "without a 35 mm equivalent focal length"
atomDescription (PhysicalFocalLength (OpEq fl)) = "shot at a physical focal length of " <> toText fl <> "mm"
atomDescription (PhysicalFocalLength (OpNe fl)) = "shot at a physical focal length different from " <> toText fl <> "mm"
atomDescription (PhysicalFocalLength (OpLt fl)) = "shot at a physical focal length shorter than " <> toText fl <> "mm"
atomDescription (PhysicalFocalLength (OpLe fl)) = "shot at a physical focal length of " <> toText fl <> "mm or shorter"
atomDescription (PhysicalFocalLength (OpGe fl)) = "shot at a physical focal length of " <> toText fl <> "mm or longer"
atomDescription (PhysicalFocalLength (OpGt fl)) = "shot at a physical focal length longer than " <> toText fl <> "mm"
atomDescription (PhysicalFocalLength (OpRange lo hi)) =
  "shot at a physical focal length from " <> toText lo <> "mm to " <> toText hi <> "mm"
atomDescription (PhysicalFocalLength OpNa)   = "without physical focal length information"

atomDescription (Problem OpMissing)    = "has no problems"
atomDescription (Problem (OpEqual "")) = "has an empty problem description"
atomDescription (Problem (OpEqual v))  = "has a problem description of " <> TS.toText v
atomDescription (Problem (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "has any problem"
atomDescription (Problem (OpFuzzy v))  =
  "has a problem that matches " <> unFuzzyToText v

atomDescription (Type MediaImage)      = "is an image"
atomDescription (Type MediaMovie)      = "is a movie"
atomDescription (Type MediaUnknown)    = "is of unknown type"

atomDescription (Folder s)             = describeStr "folder" s

atomDescription (FileName s)           = describeStr "filename" s

atomDescription (Status v)             = "image status is " <> showImageStatus v

atomDescription (FClass v)             = "folder class is " <> showFolderClass v

atomDescription (Rating OpNa)          = "unrated"
atomDescription (Rating (OpEq v))      = sformat ("rated with " % int % " stars") v
atomDescription (Rating (OpNe v))      = sformat ("not rated " % int % " stars") v
atomDescription (Rating (OpLt v))      = sformat ("rated with less than " % int % " stars") v
atomDescription (Rating (OpLe v))      = sformat ("rated with " % int % " stars or lower") v
atomDescription (Rating (OpGe v))      = sformat ("rated with " % int % " stars or more") v
atomDescription (Rating (OpGt v))      = sformat ("rated with more than " % int % " stars") v
atomDescription (Rating (OpRange lo hi)) = sformat ("rated with " % int % " to " % int % " stars") lo hi

atomDescription (PplCnt v)             = describeNumHaving "people" v
atomDescription (KwdCnt v)             = describeNumHaving "keywords" v

atomDescription (FlashSrc v)           = formatFlashSource v

atomDescription (FlashMode mode)       = describeStr "flash mode" mode

atomDescription (Megapixels (OpEq megapixels))   = "with a megapixel count of " <> toText megapixels
atomDescription (Megapixels (OpNe megapixels))   = "with a megapixel count different from " <> toText megapixels
atomDescription (Megapixels (OpLt megapixels))   = "with a megapixel count less than " <> toText megapixels
atomDescription (Megapixels (OpLe megapixels))   = "with a megapixel count of at most " <> toText megapixels
atomDescription (Megapixels (OpGe megapixels))   = "with a megapixel count of at least " <> toText megapixels
atomDescription (Megapixels (OpGt megapixels))   = "with a megapixel count of more than " <> toText megapixels
atomDescription (Megapixels (OpRange lo hi))   = "with a megapixel count from " <> toText lo <> " to " <> toText hi
atomDescription (Megapixels OpNa)                = "with an unknown megapixel count"

atomDescription (Event (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "declares an event"
atomDescription (Event OpMissing) = "declares no event"
atomDescription (Event name) = describeStr "event name" name
atomDescription (EventKind (KindIs kind)) = "is " <> kindPhrase kind
atomDescription (EventKind (KindIn category)) =
  "is " <> categoryPhrase category <> " (" <> phraseOf "or" kinds <> ")"
  where
    kinds = map kindPhrase (categoryKinds category)

atomDescription (Not a)  = "(not " <> atomDescription a <> ")"
atomDescription (All [Month m, Day (MonthDay d)]) = formatDayOfTheMonth d m
atomDescription (All [Day (MonthDay d), Month m]) = formatDayOfTheMonth d m
atomDescription (All as) = describeTerms "all" "and" as
atomDescription (Any as) = describeTerms "any" "or" as
atomDescription ConstTrue = "any and all pictures"

-- | Joins texts into one phrase: "a, b or c" for the word "or".
phraseOf :: Text -> [Text] -> Text
phraseOf word texts = case unsnoc texts of
  Just (firsts@(_ : _), lastOne) ->
    Text.intercalate ", " firsts <> " " <> word <> " " <> lastOne
  _ -> Text.concat texts

-- | Describes the terms that a search combines, given the heading of
-- their list and the word that joins them: two to four terms as a
-- phrase ("(a, b and c)"); five or more as a list under the heading
-- ("(all of: a, b, c, d, e)"), which is easier to follow once the
-- terms are many; none or one also under the heading, as they make no
-- phrase.
describeTerms :: Text -> Text -> [Atom] -> Text
describeTerms heading word terms = "(" <> described <> ")"
  where
    descriptions = map atomDescription terms
    described
      | length terms `elem` [2 .. 4] = phraseOf word descriptions
      | otherwise = heading <> " of: " <> Text.intercalate ", " descriptions

-- | Set search function for either membership or null set checking.
setSearch :: StrOp -> Set ShortText -> Bool
setSearch OpMissing = Set.null
setSearch (OpEqual v) = (v `Set.member`)
setSearch (OpFuzzy f) =
  Set.foldr' (\a v -> v || fuzzyMatch f a) False

-- | Set search function for a set of symbolized items, comparing their
-- text in place rather than building a set of texts for each search.
symbolSetSearch :: StrOp -> Set SymbolizedItem -> Bool
symbolSetSearch OpMissing   = Set.null
symbolSetSearch (OpEqual v) = any ((== v) . deSymbolizeItem')
symbolSetSearch (OpFuzzy f) = any (fuzzyMatch f . deSymbolizeItem')

-- | NameStats search function for either membership or null set
-- checking. The keys are compared as they are, rather than through a
-- copy of the map keyed by their text, which a search would otherwise
-- build for every folder.
nameStatsSearch :: StrOp -> NameStats SymbolizedItem -> Bool
nameStatsSearch OpMissing =
  maybe False (> 0) . (Nothing `Map.lookup`)
nameStatsSearch (OpEqual v) =
  statsHasKey (\k -> deSymbolizeItem' k == v)
nameStatsSearch (OpFuzzy f) =
  statsHasKey (fuzzyMatch f . deSymbolizeItem')

-- | Whether a value present in the statistics (with a count above
-- zero) passes a test, the missing value counting as 'Nothing'. The
-- fold stops at the first value that does.
statsAnyKey :: (Maybe a -> Bool) -> NameStats a -> Bool
statsAnyKey ok = Map.foldrWithKey (\k v a -> (v > 0 && ok k) || a) False

-- | Whether a value present in the statistics (with a count above
-- zero) passes a test; the missing value never does.
statsHasKey :: (a -> Bool) -> NameStats a -> Bool
statsHasKey ok = statsAnyKey (maybe False ok)

-- | NameStats search function for numeric values.
numStatsSearch :: (Ord a) => NumOp a -> NameStats a -> Bool
numStatsSearch OpNa m =
  maybe False (> 0) (Nothing `Map.lookup` m)
numStatsSearch (OpEq v) m =
  maybe False (> 0) (Just v `Map.lookup` m)
numStatsSearch (OpNe v) m = statsHasKey (/= v) m
numStatsSearch (OpLt v) m = statsHasKey (< v) m
numStatsSearch (OpLe v) m = statsHasKey (<= v) m
numStatsSearch (OpGe v) m = statsHasKey (>= v) m
numStatsSearch (OpGt v) m = statsHasKey (> v) m
numStatsSearch (OpRange lo hi) m = statsHasKey (between lo hi) m

-- | Whether a megapixel count matches a comparison with a typed count,
-- which stands for all the counts that it rounds from (see
-- 'MegapixelQuery'): @=12@ matches the counts from 11.5 to 12.4, @<12@
-- those under 11.5, @<=12@ those up to 12.4, and a range all the
-- counts from the lowest that its ends stand for to the highest
-- (@12..12.0@ those from 11.5 to 12.4).
megapixelsMatch :: NumOp MegapixelQuery -> MegapixelCount -> Bool
megapixelsMatch (OpEq q) c          = between (queryLowest q) (queryHighest q) c
megapixelsMatch (OpNe q) c          = not $ between (queryLowest q) (queryHighest q) c
megapixelsMatch (OpLt q) c          = c < queryLowest q
megapixelsMatch (OpLe q) c          = c <= queryHighest q
megapixelsMatch (OpGe q) c          = c >= queryLowest q
megapixelsMatch (OpGt q) c          = c > queryHighest q
megapixelsMatch (OpRange a b) c     =
  between (min (queryLowest a) (queryLowest b))
          (max (queryHighest a) (queryHighest b)) c
megapixelsMatch OpNa _              = False

-- | The search of a picture's megapixel count ('megapixelsMatch').
evalMegapixels :: NumOp MegapixelQuery -> Maybe MegapixelCount -> Bool
evalMegapixels OpNa = isNothing
evalMegapixels op   = maybe False (megapixelsMatch op)

-- | The search of a folder's megapixel counts ('megapixelsMatch').
megapixelStatsSearch :: NumOp MegapixelQuery -> NameStats MegapixelCount -> Bool
megapixelStatsSearch OpNa m = maybe False (> 0) (Nothing `Map.lookup` m)
megapixelStatsSearch op m   = statsHasKey (megapixelsMatch op) m

flashSearch :: FlashOp -> Maybe FlashSource -> Bool
flashSearch FlashUnknown  Nothing                     = True
flashSearch FlashUnknown  _                           = False
flashSearch FlashInternal (Just FlashSourceInternal)  = True
flashSearch FlashInternal _                           = False
flashSearch FlashExternal (Just FlashSourceExternal)  = True
flashSearch FlashExternal _                           = False
flashSearch FlashAny      (Just a)                    = a == FlashSourceInternal || a == FlashSourceExternal
flashSearch FlashAny      Nothing                     = False
flashSearch FlashNone     (Just FlashSourceNone)      = True
flashSearch FlashNone     _                           = False

-- | Whether the event that a folder declares matches by its name. A
-- missing value asks whether the folder declares no event at all,
-- before any text is compared: compared with a name, a missing value
-- matches nothing ('evalStr'').
matchDeclaredEvent :: StrOp -> EventCuration -> Bool
matchDeclaredEvent OpMissing = isNothing . taggedEvent
matchDeclaredEvent e         =
  maybe False (evalStr' e . eventName) . taggedEvent

-- TODO: implement better symbolized searches.
folderSearchFunction :: Atom -> PicDir -> Bool
folderSearchFunction (Country loc) =
  nameStatsSearch loc . gExifCountries . pdExif

folderSearchFunction (Province loc) =
  nameStatsSearch loc . gExifProvinces . pdExif

folderSearchFunction (City loc) =
  nameStatsSearch loc . gExifCities . pdExif

folderSearchFunction (Location loc) =
  nameStatsSearch loc . gExifLocations . pdExif

folderSearchFunction (Person who) =
  nameStatsSearch who . gExifPeople . pdExif

folderSearchFunction (Keyword k) =
  nameStatsSearch k . gExifKeywords . pdExif

folderSearchFunction (Title t) =
  nameStatsSearch t . gExifTitles . pdExif

folderSearchFunction (Caption c) =
  nameStatsSearch c . gExifCaptions . pdExif

-- Note: year is special because year is both property of an image and
-- (potentially different) property of a folder. So either the folder
-- year matches, or it contains images that match (see
-- 'folderYearMatches').
folderSearchFunction (Year y) =
  folderYearMatches y

folderSearchFunction (Season s) =
  folderDaysMatch (seasonMatches s)

folderSearchFunction (Month m) =
  folderDaysMatch (monthMatches m)

folderSearchFunction (Day d) =
  folderDaysMatch (dayMatches d)

folderSearchFunction (Camera c) =
  nameStatsSearch c . gExifCameras . pdExif

folderSearchFunction (Lens l) = \p ->
  nameStatsSearch l (gExifLenses (pdExif p)) ||
  nameStatsSearch l (gExifLensSpecs (pdExif p))

folderSearchFunction (FStop n) =
  numStatsSearch n . gExifApertures . pdExif

folderSearchFunction (ShutterSpeed n) =
  numStatsSearch n . gExifShutterSpeeds . pdExif

folderSearchFunction (Iso n) =
  numStatsSearch n . gExifIsos . pdExif

folderSearchFunction (FocalLength n) =
  numStatsSearch n . gExifFocalLengths . pdExif

-- TODO: cache folder problems?
folderSearchFunction a@(Problem _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (Type MediaUnknown) =
  \p -> not (null (pdUntracked p)) || imagesMatchAtom (Type MediaUnknown) (pdImages p)

folderSearchFunction a@(Type _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (Folder f) =
  evalStr f . Just . pdName

-- Note: unlikely, but do search on paths as recorded in keys of
-- pdImages?
folderSearchFunction a@(FileName _) =
  imagesMatchAtom a . pdImages

-- The folders keep no statistics of the physical focal lengths.
folderSearchFunction a@(PhysicalFocalLength _) =
  imagesMatchAtom a . pdImages

-- TODO: make status smarter based on folder class?
folderSearchFunction a@(Status _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (FClass c) =
  (== c) . folderClass

folderSearchFunction (Rating n) =
  numStatsSearch n . gExifRatings . pdExif

folderSearchFunction (PplCnt n) =
  numStatsSearch n . gExifPeopleCnt . pdExif

folderSearchFunction (KwdCnt n) =
  numStatsSearch n . gExifKwdCnt . pdExif

folderSearchFunction (FlashSrc f) =
  statsAnyKey (flashSearch f) . gExifFlashSrc . pdExif

folderSearchFunction (FlashMode m) =
  nameStatsSearch m . gExifFlashMode . pdExif

folderSearchFunction (Megapixels m) =
  megapixelStatsSearch m . gExifMegapixels . pdExif

folderSearchFunction (Event e) = matchDeclaredEvent e . pdEvent
folderSearchFunction (EventKind op) = declaresKind op . pdEvent

-- Generic ops below

folderSearchFunction (Not a) =
  not . folderSearchFunction a

folderSearchFunction (All as) = \p ->
  all (`folderSearchFunction` p) as

folderSearchFunction (Any as) = \p ->
  any (`folderSearchFunction` p) as

folderSearchFunction ConstTrue = const True

imagesMatchAtom :: Atom -> Map.Map ImageName Image -> Bool
imagesMatchAtom a = any (imageSearchFunction a)

-- TODO: Optimise all desymbolize calls.
imageSearchFunction :: Atom -> (Image -> Bool)
imageSearchFunction (Country loc) =
  evalStr loc . maybeDesymbolizeItem' . exifCountry . imgExif

imageSearchFunction (Province loc) =
  evalStr loc . maybeDesymbolizeItem' . exifProvince . imgExif

imageSearchFunction (City loc) =
  evalStr loc . maybeDesymbolizeItem' . exifCity . imgExif

imageSearchFunction (Location loc) =
  evalStr loc . maybeDesymbolizeItem' . exifLocation . imgExif

imageSearchFunction (Person who) =
  symbolSetSearch who . exifPeople . imgExif

imageSearchFunction (Keyword keyword) =
  symbolSetSearch keyword . exifKeywords . imgExif

imageSearchFunction (Title t) =
  evalStr t . maybeDesymbolizeItem' . exifTitle . imgExif

imageSearchFunction (Caption c) =
  evalStr c . maybeDesymbolizeItem' . exifCaption . imgExif

imageSearchFunction (Year year) =
  yearMatches year . pictureDay

imageSearchFunction (Season s) =
  seasonMatches s . pictureDay

imageSearchFunction (Month m) =
  monthMatches m . pictureDay

imageSearchFunction (Day d) =
  dayMatches d . pictureDay

imageSearchFunction (Camera camera) =
  evalStr camera . (maybeDesymbolizeItem' . exifCamera . imgExif)

imageSearchFunction (Lens lens) =
  \img ->
    (evalStr lens . Just . deSymbolizeItem' . liName . exifLens . imgExif) img ||
    (evalStr lens . Just . deSymbolizeItem' . liSpec . exifLens . imgExif) img

imageSearchFunction (FStop f) =
  evalNum f . (exifAperture >=> apertureStop) . imgExif

imageSearchFunction (ShutterSpeed f) =
  evalNum f . (exifSSpeedVal >=> shutterStop) . imgExif

imageSearchFunction (Iso f) =
  evalNum f . (exifISO >=> isoStop) . imgExif

imageSearchFunction (FocalLength f) =
  evalNum f . (exifFL35mm >=> equivalentFocalLength) . imgExif

imageSearchFunction (Problem who) =
  setSearch who . imgProblems

imageSearchFunction (Type t) =
  (== t) . imgType

imageSearchFunction (Folder p) =
  evalStr p . Just . imgParent

imageSearchFunction (PhysicalFocalLength f) =
  evalNum f . exifFocalLength . imgExif

imageSearchFunction (FileName f) =
  evalStr f . Just . unImageName . imgName

imageSearchFunction (Status v) =
  (== v) . imgStatus

-- Not implemented yet, see docs/todo.md.
imageSearchFunction (FClass _) = const False

imageSearchFunction (Rating r) =
  evalNum r . exifRating . imgExif

imageSearchFunction (PplCnt n) =
  evalNum n . Just . Set.size . exifPeople . imgExif

imageSearchFunction (KwdCnt n) =
  evalNum n . Just . Set.size . exifKeywords . imgExif

imageSearchFunction (FlashSrc s) =
  flashSearch s . fiSource . exifFlashInfo . imgExif

imageSearchFunction (FlashMode m) =
  evalStr m . maybeDesymbolizeItem' . fiMode . exifFlashInfo . imgExif

imageSearchFunction (Megapixels m) =
  evalMegapixels m . (exifMegapixels >=> megapixelCount) . imgExif

-- Not implemented yet, see docs/todo.md.
imageSearchFunction (Event _) = const False
imageSearchFunction (EventKind _) = const False

-- Generic ops below

imageSearchFunction (Not a) =
  not . imageSearchFunction a

imageSearchFunction (All as) = \img ->
  all (`imageSearchFunction` img) as

imageSearchFunction (Any as) = \img ->
  any (`imageSearchFunction` img) as

imageSearchFunction ConstTrue = const True

-- | What an atom is made of.
data AtomParts where
  -- | A symbol, with the value searched for.
  SymbolValue :: (AtomValue v) => Symbol -> v -> AtomParts
  -- | Another atom, negated.
  Negated :: Atom -> AtomParts
  -- | Other atoms, all of which must match.
  AllOf :: [Atom] -> AtomParts
  -- | Other atoms, any of which may match.
  AnyOf :: [Atom] -> AtomParts

-- | What each atom is made of, with an equation for every atom and no
-- catch-all, so that the compiler asks for a new atom's. 'atomSymbols'
-- (read by the check of a user's access) and 'atomToParams' are
-- written in its terms, so that neither can skip an atom.
atomParts :: Atom -> AtomParts
atomParts (Country v)              = SymbolValue TCountry v
atomParts (Province v)             = SymbolValue TProvince v
atomParts (City v)                 = SymbolValue TCity v
atomParts (Location v)             = SymbolValue TLocation v
atomParts (Person v)               = SymbolValue TPerson v
atomParts (Keyword v)              = SymbolValue TKeyword v
atomParts (Title v)                = SymbolValue TTitle v
atomParts (Caption v)              = SymbolValue TCaption v
atomParts (Year v)                 = SymbolValue TYear v
atomParts (Season v)               = SymbolValue TSeason v
atomParts (Month v)                = SymbolValue TMonth v
atomParts (Day v)                  = SymbolValue TDay v
atomParts (Camera v)               = SymbolValue TCamera v
atomParts (Lens v)                 = SymbolValue TLens v
atomParts (FStop v)                = SymbolValue TFStop v
atomParts (ShutterSpeed v)         = SymbolValue TShutterSpeed v
atomParts (Iso v)                  = SymbolValue TIso v
atomParts (FocalLength v)          = SymbolValue TFocalLength v
atomParts (PhysicalFocalLength v)  = SymbolValue TPhysicalFocalLength v
atomParts (Problem v)              = SymbolValue TProblem v
atomParts (Type v)                 = SymbolValue TType v
atomParts (Folder v)               = SymbolValue TFolder v
atomParts (FileName v)             = SymbolValue TFileName v
atomParts (Status v)               = SymbolValue TStatus v
atomParts (FClass v)               = SymbolValue TFClass v
atomParts (Rating v)               = SymbolValue TRating v
atomParts (PplCnt v)               = SymbolValue TPplCnt v
atomParts (KwdCnt v)               = SymbolValue TKwdCnt v
atomParts (FlashSrc v)             = SymbolValue TFlashSrc v
atomParts (FlashMode v)            = SymbolValue TFlashMode v
atomParts (Megapixels v)           = SymbolValue TMegapixels v
atomParts (Event v)                = SymbolValue TEvent v
atomParts (EventKind v)            = SymbolValue TEventKind v
atomParts (Not a)   = Negated a
atomParts (All as)  = AllOf as
atomParts (Any as)  = AnyOf as
atomParts ConstTrue = AllOf []

-- | The symbols that an atom searches by, including those of its
-- sub-atoms, in order and possibly repeated.
atomSymbols :: Atom -> [Symbol]
atomSymbols a =
  case atomParts a of
    SymbolValue s _ -> [s]
    Negated sub     -> atomSymbols sub
    AllOf as        -> concatMap atomSymbols as
    AnyOf as        -> concatMap atomSymbols as

-- | Whether a search by an atom can find pictures, and not only
-- folders. For an atom of a symbol, the symbol says ('symbolFindsFiles');
-- alternatives can if one of them can, terms that must all match if
-- all of them can, and the negation of an atom if the atom can.
atomFindsFiles :: Atom -> Bool
-- No picture has an unknown type.
atomFindsFiles (Type MediaUnknown) = False
atomFindsFiles a                   =
  case atomParts a of
    SymbolValue s _ -> symbolFindsFiles s
    Negated sub     -> atomFindsFiles sub
    AllOf as        -> all atomFindsFiles as
    AnyOf as        -> any atomFindsFiles as

-- | Whether a search is shown as pictures, and not as folders, where
-- a page has to choose (the page that a typed search or a link to a
-- search leads to). It is shown as pictures if it can find some (see
-- 'atomFindsFiles') and one of its terms is about the single shot
-- (see 'sdAsFolders'), wherever in the search the term is: a search
-- for a person in a country is about pictures of that person. The
-- search for everything, which has no terms, is shown as pictures
-- too.
--
-- A search by terms about the folder as a whole alone (a year, a
-- country, a kind of event) is shown as folders: it asks for trips
-- and events, and its pictures are mostly those of the folders it
-- finds.
atomShowsPictures :: Atom -> Bool
atomShowsPictures atom = atomFindsFiles atom && not ofFoldersAlone
  where symbols = atomSymbols atom
        ofFoldersAlone = not (null symbols) && all symbolAsFolders symbols

-- Actual key value, representation for display, a note on what the
-- value means (empty for none), and count.
type AtomStats = [(Maybe Text, Maybe Text, Text, Integer)]

-- | Builds 'AtomStats' from a 'NameStats' map using separate formatters
--   for: the raw key (used in URLs/params) and the display representation
--   (used in UI). Missing values are preserved as 'Nothing'.
gaBuilder :: (a -> Text) -> (a -> Text) -> NameStats a -> AtomStats
gaBuilder keyfn reprfn =
  map (\(k, v) -> (keyfn <$> k, reprfn <$> k, "", v)) . Map.toList

-- | Convenience wrapper over 'gaBuilder' for the common case where key
--   and display text use the same formatter.
simpleBuilder :: (a -> Text) -> NameStats a -> AtomStats
simpleBuilder b = gaBuilder b b

symBuilder :: NameStats SymbolizedItem -> AtomStats
symBuilder = simpleBuilder deSymbolizeItem

-- | Convenience wrapper over 'simpleBuilder' for values that implement
-- 'ToText'.
toTextBuilder :: (ToText a) => NameStats a -> AtomStats
toTextBuilder = simpleBuilder toText

-- | Convenience wrapper over 'gaBuilder' where the key is always rendered via
--   'toText', while display text uses a custom formatter.
fancyTextBuilder :: (ToText a) => (a -> Text) -> NameStats a -> AtomStats
fancyTextBuilder = gaBuilder toText

-- | Builds the list of a number field's values (an exposure setting,
-- the megapixels) by the groups of their steps (see 'StepGroup'), each
-- with the search for its steps as its key, which is a range of steps
-- for most groups.
stepGroupBuilder :: (Ord a, ToText a) => (a -> StepGroup a) -> NameStats a -> AtomStats
stepGroupBuilder groupOf =
  map (\(g, n) -> (rangeParam . sgRange <$> g, sgName <$> g, maybe "" sgNote g, n)) .
  Map.toList . Map.mapKeysWith (+) (fmap groupOf)
  where rangeParam = snd . searchParam "" . valueSearch . stepRangeOp

-- | The search for the steps of a group.
stepRangeOp :: (Ord a) => StepRange a -> NumOp a
stepRangeOp (StepsUpTo a) = OpLe a
stepRangeOp (StepsFromTo a b) = numRange a b
stepRangeOp (StepsFrom a) = OpGe a

-- | Specialized builder for textual stats where both key and display
-- value are identity.
idBuilder :: NameStats Text -> AtomStats
idBuilder = simpleBuilder id

-- | Just converts ShortText keys to Text, while keeping display text the same.
stBuilder :: NameStats ShortText -> AtomStats
stBuilder = simpleBuilder TS.toText

formatZeroOneMore :: Text -> Text -> Int -> Text
formatZeroOneMore _ p 0 = sformat ("no " % stext) p
formatZeroOneMore s _ 1 = sformat ("1 " % stext) s
formatZeroOneMore _ p n = sformat (int % " " % stext) n p

getAtoms :: Symbol -> Repository -> AtomStats
getAtoms TCountry      = symBuilder . gExifCountries . repoExif
getAtoms TProvince     = symBuilder . gExifProvinces . repoExif
getAtoms TCity         = symBuilder . gExifCities    . repoExif
getAtoms TLocation     = symBuilder . gExifLocations . repoExif
getAtoms TPerson       = symBuilder . gExifPeople    . repoExif
getAtoms TKeyword      = symBuilder . gExifKeywords  . repoExif
getAtoms TTitle        = symBuilder . gExifTitles    . repoExif
getAtoms TCaption      = symBuilder . gExifCaptions  . repoExif
getAtoms TCamera       = symBuilder . gExifCameras   . repoExif
getAtoms TLens         = symBuilder . gExifLenses    . repoExif
getAtoms TFStop        = stepGroupBuilder apertureGroup . gExifApertures . repoExif
getAtoms TShutterSpeed = stepGroupBuilder shutterGroup . gExifShutterSpeeds . repoExif
getAtoms TIso          = stepGroupBuilder isoGroup . gExifIsos . repoExif
getAtoms TFocalLength  = stepGroupBuilder focalLengthGroup . gExifFocalLengths . repoExif
-- Read from every picture: the folders keep no statistics of it.
getAtoms TPhysicalFocalLength =
  fancyTextBuilder (sformat (shortest % "mm")) . computePicStats (\i -> [exifFocalLength (imgExif i)])
getAtoms TYear         = toTextBuilder . yearStats
getAtoms TSeason       = toTextBuilder . seasonStats
getAtoms TDay          = toTextBuilder . dayStats
getAtoms TMonth        = toTextBuilder . monthStats
getAtoms TProblem      = stBuilder . repoProblems
getAtoms TType         = toTextBuilder . typeStats
getAtoms TFolder       = stBuilder .
  foldl' (\a p -> Map.insertWith (+) (Just . pdName $ p) 1 a) Map.empty . repoDirs
-- TODO: this is expensive. Disable (const Map.empty)?
getAtoms TFileName     = idBuilder .
  foldl' (\a i -> Map.insertWith (+) (Just . TS.toText . unImageName $ imgName i) 1 a) Map.empty . filterImagesBy (const True)
getAtoms TStatus       = idBuilder . statusStats
getAtoms TFClass       = idBuilder . fClassStats
getAtoms TRating       = toTextBuilder . gExifRatings . repoExif
getAtoms TPplCnt       = gaBuilder (sformat int) (formatZeroOneMore "person" "people") . gExifPeopleCnt . repoExif
getAtoms TKwdCnt       = gaBuilder (sformat int) (formatZeroOneMore "keyword" "keywords") . gExifKwdCnt . repoExif
getAtoms TFlashSrc     = gaBuilder showFlash formatFlashSource . flashStats
getAtoms TFlashMode    = symBuilder . gExifFlashMode . repoExif
getAtoms TMegapixels   = stepGroupBuilder megapixelGroup . gExifMegapixels . repoExif
getAtoms TEvent        = stBuilder . eventStats
getAtoms TEventKind = simpleBuilder eventKindKeyword . eventKindStats

-- | Computes type statistics.
typeStats :: Repository -> NameStats MediaType
typeStats repo =
  Map.foldl' addUntracked (computePicStats (\i -> [Just $ imgType i]) repo)
             (repoDirs repo)
  where
    addUntracked stats dir =
      let n = fromIntegral (length (pdUntracked dir))
      in if n == 0 then stats
         else Map.insertWith (+) (Just MediaUnknown) n stats

-- | Gets status stastics from repository statistics.
statusStats :: Repository -> NameStats Text
statusStats (rsPicStats . repoStats -> stats) =
  Map.fromList . map (\(s, f) -> (Just $ showImageStatus s,
                                  fromIntegral $ f stats)) $
  [ (ImageOrphaned,    sOrphaned)
  , (ImageStandalone,  sStandalone)
  , (ImageUnprocessed, sRaw)
  , (ImageProcessed,   sProcessed)
  ]

fClassStats :: Repository -> NameStats Text
fClassStats =
  Map.fromList . map (\(a, b) -> (Just $ showFolderClass a,
                                  fromIntegral b)) .
  Map.toList . rsFCStats . repoStats

-- | How many folders declare an event of each name, and how many
-- declare none (under 'Nothing'): the folders that @no-event@ finds,
-- the undeclared and the day-to-day ones. A folder is counted by the
-- name of its event, which is what the event symbol matches: the
-- count of a name is the number of folders that its search finds.
eventStats :: Repository -> NameStats ShortText
eventStats =
  foldl' (\stats -> flip bumpCount stats . fmap eventName . taggedEvent . pdEvent)
         Map.empty . repoDirs

eventKindStats :: Repository -> NameStats EventKind
eventKindStats =
  Map.fromList . map (bimap Just fromIntegral) .
  Map.toList . rsEventStats . repoStats

-- | Helper to increase a count in a NameStats Text.
bumpCount :: (Ord a) => Maybe a -> NameStats a -> NameStats a
bumpCount a = Map.insertWith (+) a 1

-- | Computes namestats of a repository.
computePicStats :: (Ord a)
                => (Image -> [Maybe a]) -- ^ Computes what entries need to be bumped up.
                -> Repository           -- ^ Input repository
                -> NameStats a
computePicStats helper =
  foldl' (\stats ->
            Map.foldl' (\stats' -> foldr bumpCount stats' . helper)
            stats . pdImages
         ) Map.empty . Map.elems . repoDirs

-- | Statistics by values derived from those of other statistics, each
-- value counting as many pictures as the values it is derived from.
statsBy :: (Ord a) => (Maybe k -> [Maybe a]) -> NameStats k -> NameStats a
statsBy values =
  Map.foldlWithKey' (\stats k n ->
                       foldl' (\stats' v -> Map.insertWith (+) v n stats')
                              stats (values k))
                    Map.empty

-- | Statistics of the pictures by values of the days on which they were
-- taken, from the library's days (see 'gExifDays'), rather than from
-- each picture.
dayStatsBy :: (Ord a) => (Maybe Day -> [Maybe a]) -> Repository -> NameStats a
dayStatsBy values = statsBy values . gExifDays . repoExif

-- | Computes year statistics.
yearStats :: Repository -> NameStats Integer
yearStats = dayStatsBy $ \d -> [dayYear <$> d]

-- | Season statistics.
seasonStats :: Repository -> NameStats SeasonOp
seasonStats = dayStatsBy $ \d -> [d >>= daySeason]

-- | Month statistics.
monthStats :: Repository -> NameStats MonthOp
monthStats = dayStatsBy $ \d -> [d >>= dayMonth]

-- | Day statistics: a dated picture counts for its weekday, for the
-- weekend or the week, and for its day of the month, and a picture
-- without a date once.
dayStats :: Repository -> NameStats DayOp
dayStats = dayStatsBy $ maybe [Nothing] $ \day ->
  map Just $ dayOfMonth day :
    maybe [] (\wd -> [wd, weekdayToEnd wd]) (dayWeekday day)

-- | Flash statistics, from the library's flash sources.
flashStats :: Repository -> NameStats FlashOp
flashStats = statsBy values . gExifFlashSrc . repoExif
  where
    values src = map Just $ case src of
      Just FlashSourceNone     -> [FlashNone]
      Just FlashSourceInternal -> [FlashInternal, FlashAny]
      Just FlashSourceExternal -> [FlashExternal, FlashAny]
      Nothing                  -> [FlashUnknown]

-- | The day on which a picture was taken, in its local time: what the
-- searches and statistics by year, season, month and day read, from
-- the picture or from the exif statistics (see 'gExifDays').
pictureDay :: Image -> Maybe Day
pictureDay = fmap localDay . exifLocalCreateDate . imgExif

-- | The month of a day.
dayMonth :: Day -> Maybe MonthOp
dayMonth d = let (_, m, _) = toGregorian d in intToMonth m

-- | The season of a day.
daySeason :: Day -> Maybe SeasonOp
daySeason d = dayMonth d >>= monthToSeason

-- | The weekday of a day.
dayWeekday :: Day -> Maybe DayOp
dayWeekday d = let (_, _, wd) = toWeekDate d in intToWeekDay wd

-- | The day of the month of a day.
dayOfMonth :: Day -> DayOp
dayOfMonth d = let (_, _, md) = toGregorian d in MonthDay md

-- | Whether a picture's day (if it has one) is of a year.
yearMatches :: NumOp Integer -> Maybe Day -> Bool
yearMatches y = evalNum y . fmap dayYear

-- | Whether a picture's day (if it has one) is of a season.
seasonMatches :: SeasonOp -> Maybe Day -> Bool
seasonMatches SeasonUnknown = isNothing . (>>= daySeason)
seasonMatches s             = (== Just s) . (>>= daySeason)

-- | Whether a picture's day (if it has one) is of a month.
monthMatches :: MonthOp -> Maybe Day -> Bool
monthMatches MonthUnknown = isNothing . (>>= dayMonth)
monthMatches m            = (== Just m) . (>>= dayMonth)

-- | Whether a picture's day (if it has one) is a day of the week, of
-- the weekend or not, or of the month.
dayMatches :: DayOp -> Maybe Day -> Bool
dayMatches DayUnknown       = isNothing
dayMatches md@(MonthDay _)  = (== Just md) . fmap dayOfMonth
dayMatches Weekday          = (== Just Weekday) . fmap weekdayToEnd . (>>= dayWeekday)
dayMatches Weekend          = (== Just Weekend) . fmap weekdayToEnd . (>>= dayWeekday)
dayMatches d                = (== Just d) . (>>= dayWeekday)

-- | Whether a folder's year ('pdYear') passes a test by year, or the
-- year of one of its pictures does. The years of its dated pictures
-- lie between its year and its end year ('pdEndYear'), and some
-- picture has each of the two (without dated pictures, both are the
-- folder's own year), so these two years answer every test but two,
-- which look at the folder's days (see 'folderDaysMatch'): @year=N@
-- for an N strictly between them, or a range of years strictly
-- between them, in a folder that spans three years or more, and the
-- test for pictures without a date.
folderYearMatches :: NumOp Integer -> PicDir -> Bool
folderYearMatches op@(OpEq n) = \dir ->
  let start = pdYear dir
      end = pdEndYear dir
  in start == n || end == n || (start < n && n < end && inDays dir)
  where inDays = folderDaysMatch (yearMatches op)
folderYearMatches (OpNe n) = \dir -> pdYear dir /= n || pdEndYear dir /= n
folderYearMatches (OpLt n) = (< n) . pdYear
folderYearMatches (OpLe n) = (<= n) . pdYear
folderYearMatches (OpGt n) = (> n) . pdEndYear
folderYearMatches (OpGe n) = (>= n) . pdEndYear
folderYearMatches op@(OpRange lo hi) = \dir ->
  let start = pdYear dir
      end = pdEndYear dir
  in between lo hi start || between lo hi end ||
     (start < lo && hi < end && inDays dir)
  where inDays = folderDaysMatch (yearMatches op)
folderYearMatches OpNa     = folderDaysMatch (yearMatches OpNa)

-- | Whether one of the days of a folder's pictures (see 'gExifDays')
-- passes a test, a picture without a date counting as 'Nothing'.
folderDaysMatch :: (Maybe Day -> Bool) -> PicDir -> Bool
folderDaysMatch ok =
  statsAnyKey ok . gExifDays . pdExif

-- | The search for all of some terms: the terms of an 'All' list
-- among them count as terms themselves and 'ConstTrue' as none (see
-- 'conjuncts'), a repeated term counts once, a single term is that
-- term, and no term is 'ConstTrue'. The result is in the canonical
-- form if the terms are.
--
-- The searches read from an address are built with this, with
-- 'anyAtom' and with 'notAtom', from the inside out, so they are
-- canonical, and so are the links written from them.
allAtom :: [Atom] -> Atom
allAtom terms = case nub (concatMap conjuncts terms) of
  []  -> ConstTrue
  [x] -> x
  xs  -> All xs

-- | The terms that all the results of a search meet: the search
-- itself, or the terms of its 'All' list (and of theirs); none for
-- the search for everything, which is the list of no terms.
conjuncts :: Atom -> [Atom]
conjuncts (All as)  = concatMap conjuncts as
conjuncts ConstTrue = []
conjuncts a         = [a]

-- | The search for any of some terms, as 'allAtom' builds its own:
-- the terms of an 'Any' list among them count as terms themselves
-- (see 'disjuncts'), a repeated term counts once, and a single term
-- is that term. No term is the 'Any' of none, which finds nothing.
anyAtom :: [Atom] -> Atom
anyAtom terms = case nub (concatMap disjuncts terms) of
  [x] -> x
  xs  -> Any xs

-- | The alternatives of a search, which finds what any one of them
-- finds: the search itself, or the terms of its 'Any' list (and of
-- theirs).
disjuncts :: Atom -> [Atom]
disjuncts (Any as) = concatMap disjuncts as
disjuncts a        = [a]

-- | The negation of a search: that of a negation is the search that
-- was negated. The result is in the canonical form if the search is.
notAtom :: Atom -> Atom
notAtom (Not a) = a
notAtom a       = Not a

-- | Helper that applies a "pop N from stack and build atom" function
-- to the stack.
--
-- Useful for any/all to correctly pop the required amount of items
-- from the stack, and not all. The function gets the items in the
-- order of their parameters (the stack has the last one first).
anyAllParser :: ([Atom] -> Atom) -> [Atom] -> Int -> Either Text [Atom]
anyAllParser _ _ count | count < 0 =
  Left $ sformat ("Invalid number of items to combine (must not be negative): " % int) count
anyAllParser fn stack count =
  let (selected, remaining) = splitAt count stack
  in if length selected < count
     then Left $ sformat ("Failed to pop " % int % " items from the stack " % shown) count stack
     else Right $ fn (reverse selected):remaining

rpnParser :: [Atom] -> (Text, Text) -> Either Text [Atom]
-- Short forms of @all=2@ and @any=2@.
rpnParser xs ("and", _) = anyAllParser allAtom xs 2
rpnParser xs ("or", _) = anyAllParser anyAtom xs 2
rpnParser (x:xs) ("not", _) = Right $ notAtom x:xs
rpnParser xs ("all", c) = parseDecimal c >>= anyAllParser allAtom xs
rpnParser xs ("any", c) = parseDecimal c >>= anyAllParser anyAtom xs
rpnParser xs (an, av) =
  let v = parseAtom an av
  in case v of
    Just v' -> Right $ v':xs
    Nothing -> Left $ "Failed to parse the atom " <>
               an <> "=" <> av <>
               " with stack " <> sformat shown (map atomDescription xs)

parseString :: Text -> Maybe StrOp
parseString (Text.uncons -> Just ('~', v)) = Just $ OpFuzzy (makeFuzzy v)
parseString v                              = Just $ OpEqual (TS.fromText v)

numPrefixes :: Set.Set Char
numPrefixes = Set.fromList ['=', '/', '!', '≠', '<', '>', '≤', '≥']

-- | Reads a number comparison: an operator and a value, or a value
-- alone (an equality), or a range of values written @a..b@, which
-- holds both ends, in any order (see 'numRange').
numParser :: (Ord a) => (Text -> Either Text a) -> Text -> Maybe (NumOp a)
numParser parser (Text.span (`Set.member` numPrefixes) -> (prefix, v)) =
  case prefix of
    "="  -> OpEq <$> v'
    "/=" -> OpNe <$> v'
    "!=" -> OpNe <$> v'
    "≠"  -> OpNe <$> v'
    ""   | (lo, Just hi) <- second (Text.stripPrefix "..") (Text.breakOn ".." v) ->
           numRange <$> value lo <*> value hi
         | otherwise -> OpEq <$> v'
    "<"  -> OpLt <$> v'
    "<=" -> OpLe <$> v'
    "≤"  -> OpLe <$> v'
    ">=" -> OpGe <$> v'
    "≥"  -> OpGe <$> v'
    ">"  -> OpGt <$> v'
    _    -> Nothing
  where value = either (const Nothing) Just . parser
        v' = value v

-- | Reads a length in millimetres, with or without the unit: @4.3@,
-- @4.3mm@.
parseMillimetres :: Text -> Either Text Double
parseMillimetres t = parseReal (fromMaybe t (Text.stripSuffix "mm" t))

parseType :: Text -> Maybe MediaType
parseType v
  | v == "movie"    = Just MediaMovie
  | v == "image"    = Just MediaImage
  | v == "unknown"  = Just MediaUnknown
  | otherwise       = Nothing

showMedia :: MediaType -> Text
showMedia MediaMovie   = "movie"
showMedia MediaImage   = "image"
showMedia MediaUnknown = "unknown"

-- | Parses search parameters into one atom, combining the atoms that
-- they give (see 'parseAtomListParams') with 'allAtom', in the
-- parameters' order. The atom is in the canonical form.
parseAtomParams :: [(Text, Text)] -> Either Text Atom
parseAtomParams = fmap allAtom . parseAtomListParams

-- | Parses the parameters of a list of atoms, as given by concatenating
-- their 'atomToParams'; 'parseAtomParams' combines them into one.
parseAtomListParams :: [(Text, Text)] -> Either Text [Atom]
parseAtomListParams = fmap reverse . parseAtomStack

-- | Parses search parameters into the stack of their atoms (the last
-- one first).
parseAtomStack :: [(Text, Text)] -> Either Text [Atom]
parseAtomStack params =
  if length params > 50
  then Left "Too many search parameters. Maximum allowed is 50."
  else foldM rpnParser [] params

-- | How an atom of a symbol searches for a value, with the value as
-- text: what the atom says, apart from any notation that writes it.
data ValueSearch
  = ValueIs Text
    -- ^ The value itself: a whole text, a number, or one of a fixed
    -- set of values.
  | ValueHolds Text
    -- ^ A text that holds this one.
  | ValueOther Text
    -- ^ A number other than this one.
  | ValueBelow Text
  | ValueAtMost Text
  | ValueAtLeast Text
  | ValueAbove Text
  | ValueWithin Text Text
    -- ^ A number from the first to the second, both included.
  | ValueMissing
    -- ^ No value at all.
  deriving (Show, Eq)

-- | What an atom of a symbol holds next to the symbol: a comparison
-- with a value, or a value.
class AtomValue a where
  valueSearch :: a -> ValueSearch

instance AtomValue StrOp where
  valueSearch (OpEqual v) = ValueIs (TS.toText v)
  valueSearch (OpFuzzy v) = ValueHolds (unFuzzyToText v)
  valueSearch OpMissing   = ValueMissing

instance (ToText a) => AtomValue (NumOp a) where
  valueSearch (OpEq v)        = ValueIs (toText v)
  valueSearch (OpNe v)        = ValueOther (toText v)
  valueSearch (OpLt v)        = ValueBelow (toText v)
  valueSearch (OpLe v)        = ValueAtMost (toText v)
  valueSearch (OpGe v)        = ValueAtLeast (toText v)
  valueSearch (OpGt v)        = ValueAbove (toText v)
  valueSearch (OpRange lo hi) = ValueWithin (toText lo) (toText hi)
  valueSearch OpNa            = ValueMissing

instance AtomValue MediaType where
  valueSearch = ValueIs . showMedia

instance AtomValue ImageStatus where
  valueSearch = ValueIs . showImageStatus

instance AtomValue FolderClass where
  valueSearch = ValueIs . showFolderClass

instance AtomValue SeasonOp where
  valueSearch SeasonUnknown = ValueMissing
  valueSearch v             = ValueIs (showSeason v)

instance AtomValue MonthOp where
  valueSearch MonthUnknown = ValueMissing
  valueSearch v            = ValueIs (showMonth v)

instance AtomValue DayOp where
  valueSearch DayUnknown = ValueMissing
  valueSearch v          = ValueIs (showDay v)

instance AtomValue FlashOp where
  -- TODO: is a missing value here correct?
  valueSearch FlashUnknown = ValueMissing
  valueSearch v            = ValueIs (showFlash v)

instance AtomValue KindOp where
  valueSearch = ValueIs . kindOpKeyword

-- | The search for a value as a search parameter of the stack
-- notation, given the name of the symbol.
searchParam :: Text -> ValueSearch -> (Text, Text)
searchParam s (ValueIs v)         = (s, v)
searchParam s (ValueHolds v)      = (s, '~' `Text.cons` v)
searchParam s (ValueOther v)      = (s, "/=" <> v)
searchParam s (ValueBelow v)      = (s, '<' `Text.cons` v)
searchParam s (ValueAtMost v)     = (s, "<=" <> v)
searchParam s (ValueAtLeast v)    = (s, ">=" <> v)
searchParam s (ValueAbove v)      = (s, '>' `Text.cons` v)
searchParam s (ValueWithin lo hi) = (s, lo <> ".." <> hi)
searchParam s ValueMissing        = ("no-" <> s, "")

formatParam :: (AtomValue a) => Symbol -> a -> (Text, Text)
formatParam s = searchParam (symbolName s) . valueSearch

-- | The search parameters of an atom: those of its sub-atoms first,
-- then the one that combines them, as 'parseAtomParams' reads them.
atomToParams :: Atom -> [(Text, Text)]
atomToParams a =
  case atomParts a of
    SymbolValue s v -> [formatParam s v]
    Negated sub     -> atomToParams sub ++ [("not", "")]
    AllOf as        -> listParams as "all"
    AnyOf as        -> listParams as "any"
  where listParams as name =
          concatMap atomToParams as ++ [(name, sformat int (length as))]

earliestImage :: Image -> Image -> Image
earliestImage a b =
  if imageTimeKey a < imageTimeKey b
  then a
  else b

-- | Whether a search is about the files themselves, not about the
-- pictures they show: it names a file (by its name, or by a problem
-- with it). Such a search finds the files as they are, so it shows a
-- hidden component, instead of its composite images.
atomIsAboutFiles :: Atom -> Bool
atomIsAboutFiles = any (`elem` [TFileName, TProblem]) . atomSymbols

-- | The images a search shows for a matching image of a folder: the
-- image itself, or for a hidden component, the composite images
-- covering it (see 'imagesShownFor'), unless the search is about the
-- files (see 'atomIsAboutFiles'). Meant to be applied to the atom
-- once, and the result used for all images.
imagesShownForAtom :: Atom -> PicDir -> Image -> [Image]
imagesShownForAtom atom
  | atomIsAboutFiles atom = \_ img -> [img]
  | otherwise             = imagesShownFor

-- | Build image map (in the order of 'ResultKey'): the images matching
-- the search, as browsing shows them. A matching hidden component is
-- replaced by the composite images covering it, unless the search is
-- about the files (see 'imagesShownForAtom').
--
-- A composite image appears once, however many of its components
-- match: the results are keyed by folder, date and name, and the date
-- is computed from the image itself, so within a folder (where names
-- are unique) one image always has the same key. Adding a composite
-- image again, from another of its components, replaces it with the
-- same image (both come from the same folder's images), so the order
-- doesn't matter. The folder map, of each folder's earliest image,
-- only sees the images shown.
buildImageMap :: Atom -> Repository -> SearchResults
buildImageMap atom =
  -- Both maps are evaluated at each step, the last one included (a
  -- strict pair evaluates its parts when it is built): a lazy pair
  -- would only build them at the end, from a chain of insertions as
  -- long as the results.
  (\(StrictPair mimg mfld) -> (mimg, mfld)) .
  foldl' addFolder (StrictPair Map.empty Map.empty) . Map.elems . repoDirs
  where
    matches = imageSearchFunction atom
    shownFor = imagesShownForAtom atom
    mayMatch = folderMayMatch atom
    addFolder acc dir
      | mayMatch dir =
          -- The folder's place, shared by the keys of all its images
          -- (see 'resultKey'): the images shown for an image are of
          -- its own folder.
          let place = folderDayKey dir
          in Map.foldl' (\a img -> if matches img
                                     then foldl' (addImage place) a (shownFor dir img)
                                     else a) acc (pdImages dir)
      | otherwise = acc
    addImage place (StrictPair mimg mfld) img =
      StrictPair (Map.insert (place, imageTimeKey img) img mimg)
                 (Map.insertWith earliestImage place img mfld)

-- | Whether a search for pictures finds any in the given folders
-- (that 'buildImageMap' would have among its results), stopping at
-- the first.
searchFindsImages :: Atom -> [PicDir] -> Bool
searchFindsImages atom = any finds
  where
    matches = imageSearchFunction atom
    shownFor = imagesShownForAtom atom
    mayMatch = folderMayMatch atom
    finds dir = mayMatch dir &&
      any (\img -> matches img && not (null (shownFor dir img))) (pdImages dir)

-- | Whether some pictures of a folder may match a search: when not,
-- none does, and the search for pictures skips the folder without
-- testing them. Terms that a folder tests through its statistics (or
-- its name or event) give the folder search, which finds a folder
-- when one of its pictures matches (and sometimes more, such as a
-- folder for its own year, which none of its pictures may have);
-- terms that a folder would test
-- through each picture, and negations, give no answer ('True').
folderMayMatch :: Atom -> PicDir -> Bool
-- The tests of the sub-terms are built once, not for each folder.
folderMayMatch (All as) =
  let fs = map folderMayMatch as
  in \dir -> all ($ dir) fs
folderMayMatch (Any as) =
  let fs = map folderMayMatch as
  in \dir -> any ($ dir) fs
-- A folder found by a term may still have pictures that don't match
-- it, which its negation finds.
folderMayMatch (Not _)        = const True
folderMayMatch ConstTrue      = const True
folderMayMatch (Problem _)    = const True
folderMayMatch (Type _)       = const True
folderMayMatch (FileName _)   = const True
folderMayMatch (PhysicalFocalLength _) = const True
folderMayMatch (Status _)     = const True
folderMayMatch a@(Country _)  = folderSearchFunction a
folderMayMatch a@(Province _) = folderSearchFunction a
folderMayMatch a@(City _)     = folderSearchFunction a
folderMayMatch a@(Location _) = folderSearchFunction a
folderMayMatch a@(Person _)   = folderSearchFunction a
folderMayMatch a@(Keyword _)  = folderSearchFunction a
folderMayMatch a@(Title _)    = folderSearchFunction a
folderMayMatch a@(Caption _)  = folderSearchFunction a
folderMayMatch a@(Year _)     = folderSearchFunction a
folderMayMatch a@(Season _)   = folderSearchFunction a
folderMayMatch a@(Month _)    = folderSearchFunction a
folderMayMatch a@(Day _)      = folderSearchFunction a
folderMayMatch a@(Camera _)   = folderSearchFunction a
folderMayMatch a@(Lens _)     = folderSearchFunction a
folderMayMatch a@(FStop _)    = folderSearchFunction a
folderMayMatch a@(ShutterSpeed _) = folderSearchFunction a
folderMayMatch a@(Iso _)      = folderSearchFunction a
folderMayMatch a@(FocalLength _) = folderSearchFunction a
folderMayMatch a@(Folder _)   = folderSearchFunction a
folderMayMatch a@(Rating _)   = folderSearchFunction a
folderMayMatch a@(PplCnt _)   = folderSearchFunction a
folderMayMatch a@(KwdCnt _)   = folderSearchFunction a
folderMayMatch a@(FlashSrc _) = folderSearchFunction a
folderMayMatch a@(FlashMode _) = folderSearchFunction a
folderMayMatch a@(Megapixels _) = folderSearchFunction a
-- A folder's class and event belong to the folder, not to its
-- pictures: the picture search finds no picture by them today
-- ('False' would do), but the folder search stays right if pictures
-- are ever found through their folder's class or event.
folderMayMatch a@(FClass _)   = folderSearchFunction a
folderMayMatch a@(Event _)    = folderSearchFunction a
folderMayMatch a@(EventKind _) = folderSearchFunction a

-- | Build image map (with static sorting).
buildFolderMap :: Atom -> Repository -> RepoDirs
buildFolderMap atom =
  filterFoldersBy (folderSearchFunction atom)

-- | The folders that a search finds (those of 'buildFolderMap'), by
-- day, then by name (see 'folderDayKey').
foldersFoundByDay :: Atom -> Repository -> [PicDir]
foldersFoundByDay atom =
  filter (folderSearchFunction atom) . Map.elems . repoDirsByDay

-- | Whether a search for folders finds any of the given ones (that
-- 'buildFolderMap' would have among its results), stopping at the
-- first.
searchFindsFolders :: Atom -> [PicDir] -> Bool
searchFindsFolders atom = any (folderSearchFunction atom)

-- | A value that a search can step to: its label, the atom that
-- searches for it, and its folders, which are all those in which a
-- search with that atom may find something (and maybe more).
type Neighbour = (Text, Atom, [PicDir])

-- | The values a search can step to, before and after its own: each
-- list from the nearest.
type Neighbours = ([Neighbour], [Neighbour])

-- | For a term that searches for one value of a symbol whose values
-- are in an order (@year=2015@, but not @year>2015@): the symbol, and
-- the values of the library around the term's, which are all those
-- whose search may find something (and maybe more). None for any
-- other term, or for a value that has no place in the order (an
-- event that no folder declares).
neighbours :: Repository -> Atom -> Maybe (Symbol, Neighbours)
-- The years: those of the days of the folders' pictures (see
-- 'gExifDays'), and the folders' own years, which a search by year
-- also finds them by (see 'folderSearchFunction').
neighbours repo (Year (OpEq year)) =
  Just (TYear, around (\y dirs -> (sformat int y, Year (OpEq y), dirs))
                      year years)
  where
    -- The folders of each year.
    years = Map.fromListWith (++)
      [ (y, [dir]) | dir <- Map.elems (repoDirs repo), y <- folderYears dir ]
    -- Each of a folder's years once: its days can share a year.
    folderYears dir = Set.toList . Set.fromList $
      pdYear dir :
      map dayYear (catMaybes (Map.keys (gExifDays (pdExif dir))))
-- The events that the folders declare (one per name), in the order in
-- which they start, then by name. A name that no folder declares has
-- no place in that order, so a search for it doesn't step.
neighbours repo (Event (OpEqual name)) = do
  (start, _) <- Map.lookup name events
  Just (TEvent, around (\(_, n) dirs -> (TS.toText n, Event (OpEqual n), dirs))
                       (start, name) inOrder)
  where
    -- Each event's start and folders. It starts when the earliest of
    -- its folders does (see 'pdDate').
    events = Map.fromListWith (\(s1, d1) (s2, d2) -> (min s1 s2, d1 ++ d2))
      [ (eventName ev, (pdDate dir, [dir]))
      | dir <- Map.elems (repoDirs repo)
      , Just ev <- [taggedEvent (pdEvent dir)] ]
    inOrder = Map.fromList
      [ ((s, n), dirs) | (n, (s, dirs)) <- Map.toList events ]
neighbours _ _ = Nothing

-- | The values around the given one, as 'Neighbours', of a map from
-- each value to its folders.
around :: (Ord k) => (k -> [PicDir] -> Neighbour) -> k -> Map.Map k [PicDir]
       -> Neighbours
around to here values =
  let (before, after) = Map.split here values
  in ( map (uncurry to) (Map.toDescList before)
     , map (uncurry to) (Map.toAscList after) )

-- | Where a search steps to, if exactly one of its terms steps (see
-- 'conjuncts' and 'neighbours'). With none, there is nothing to step
-- by; with more (two years), it is not clear which to step by.
--
-- A step goes to the nearest value with which the whole search finds
-- something, as the given test says: the values of the library are
-- tried in order, from the one next to the search's own, each in the
-- place of the term among the search's terms, until one does. A value
-- is tried in its own folders only: the search has the value's atom
-- among the terms that all its results meet, so it finds nothing in
-- any other folder. The steps are lazy: nothing is tried until one of
-- them is needed.
searchSteps :: (Atom -> [PicDir] -> Bool)
               -- ^ Whether a search finds something in the given
               -- folders.
            -> Repository -> Atom -> Maybe SearchSteps
searchSteps finds repo atom =
  case [ (found, \value -> allAtom (pre ++ value : post))
       | (pre, term : post) <- zip (inits terms) (tails terms)
       , Just found <- [neighbours repo term] ] of
    [((symbol, (before, after)), search)] ->
      let nearest values = listToMaybe
            [ SearchStep label (atomToParams (search value))
            | (label, value, dirs) <- values
            , finds (search value) dirs ]
      in Just SearchSteps
           { stepsWhat = atomTypeDescriptions symbol
           , stepsPrev = nearest before
           , stepsNext = nearest after
           }
    _ -> Nothing
  where
    terms = conjuncts atom

-- | Where a search of folders steps to (see 'searchSteps'), if
-- anywhere.
folderSearchSteps :: Repository -> Atom -> Maybe SearchSteps
folderSearchSteps = searchSteps searchFindsFolders

-- | Where a search of pictures steps to (see 'searchSteps'), if
-- anywhere: not for a search that can't find pictures.
imageSearchSteps :: Repository -> Atom -> Maybe SearchSteps
imageSearchSteps repo atom = do
  guard (atomFindsFiles atom)
  searchSteps searchFindsImages repo atom

-- | Searches the current repository (see 'getSearchResults'), with
-- where the search steps to (see 'imageSearchSteps'), which is only
-- worked out when needed, and then kept with the results.
searchImagesAndSteps :: Ctx -> Atom -> IO (SearchResults, Maybe SearchSteps)
searchImagesAndSteps ctx atom =
  (\e -> (seResults e, seSteps e)) <$>
    getSearchResults ctx (buildImageMap atom) (`imageSearchSteps` atom)
                     (atomToParams atom)

-- | Searches the current repository (see 'searchImagesAndSteps').
searchImages :: Ctx -> Atom -> IO SearchResults
searchImages ctx atom = fst <$> searchImagesAndSteps ctx atom

-- | Computs the right atoms for an input quick search element.
--
-- Algorithm:
--
-- * tries to parse the input as symbol:keyword, and build an atom
--   based on these two (which might fail to)
-- * if the above is successful, return this single atom
-- * otherwise, return all atoms that are able to parse the input
--   string, unmodified, of the symbols that a search doesn't have to
--   name (see 'sdNamedOnly').
--
-- Only the symbols for which @allowed@ is true are used: for the
-- others, a @symbol:keyword@ input is treated as if the symbol were
-- unknown.
getAtomsForQuickSearch :: (Symbol -> Bool) -> Text -> [Atom]
getAtomsForQuickSearch allowed word =
  let r = do
        let (h, t) = Text.break (== ':') word
        (p, t') <- Text.uncons t
        when (p /= ':') Nothing
        s <- parseSymbol h
        guard (allowed s)
        quickSearch s t'
  in case r of
    Just a -> [a]
    Nothing -> mapMaybe (`quickSearch` word) $
               filter (\s -> allowed s && not (symbolNamedOnly s)) [minBound..maxBound]

-- | The maximum length of a quick search, in characters.
maxQuickSearchLength :: Int
maxQuickSearchLength = 200

-- | The maximum number of (distinct) words in a quick search.
--
-- Each word is checked against the whole repository, possibly as
-- several atoms, so the work grows with the number of words.
maxQuickSearchWords :: Int
maxQuickSearchWords = 10

-- | Generates a quick search atom, using only the symbols for which
-- the given function is true (see 'getAtomsForQuickSearch').
genQuickSearchParams :: (Symbol -> Bool) -> Repository -> Text ->
                        Either Text ([Atom], Maybe Atom)
genQuickSearchParams _ _ "" = Left "Empty search parameter"
genQuickSearchParams _ _ search
  | Text.length search > maxQuickSearchLength =
      Left $ sformat ("Search too long, at most " % int % " characters are allowed")
               maxQuickSearchLength
  | length (nub $ Text.words search) > maxQuickSearchWords =
      Left $ sformat ("Search with too many words, at most " % int % " are allowed")
               maxQuickSearchWords
genQuickSearchParams allowed pics search =
  let swords = nub $ Text.words search
      -- TODO: this way of checking search is too slow, especially for
      -- negative searches, as it really needs to scan the entire
      -- repository. Improve by checking membership in sum of
      -- atom-values (e.g. a set with all defined cities, so on) where
      -- possible. [performance]
      findsAny a = (not . null . filterImagesBy (imageSearchFunction a) $ pics) ||
                   (not . null . filterFoldersBy (folderSearchFunction a) $ pics)
      -- Algorithm: for each word, get the right list of atoms (per
      -- getAtomsForQuickSearch). Combine the above list of atoms
      -- using the Any atom, and at the end, combine all word findings
      -- with the 'All' atom. This means that a search of type "2018
      -- Spain" finds correctly all pictures taken in Spain in the
      -- year 2018, but a search of type "Italy England" won't find
      -- anything, since no picture will have a location of both. It
      -- would be possible to understand that in this case the likely
      -- meaning is Italy *or* England, but with any complex filters
      -- it would become a headache.
      params = foldl' (\(pf, pm) w ->
                         let allA = getAtomsForQuickSearch allowed w
                             -- allA is all atoms that were able to
                             -- parse from the input word.
                             (f, m) = partition findsAny allA
                             -- and if any are found, combine them
                             -- using any; in case none are found, we
                             -- can't simply ignore this word, so
                             -- explicitly add all atoms via Any, even
                             -- though we know this will fail.
                         in if null f
                            then (anyAtom allA:pf, pm)
                            else (anyAtom f:pf, m ++ pm)
                      ) ([], []) swords
      (found, notfound) = params
      p' = if null found
             then Nothing
             else Just . allAtom $ found
  in Right (notfound, p')
