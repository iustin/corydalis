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
               , symbolSearchBy
               , symbolAtoms
               , builderWords
               , symbolFindsFiles
               , symbolAsFolders
               , symbolOrdered
               , symbolNamedOnly
               , symbolIsTechnical
               , atomTypeDescriptions
               , symbolPlCap
               , buildAtom
               , AtomParts(..)
               , atomParts
               , AtomValue(..)
               , ValueSearch(..)
               , buildMissingAtom
               , symbolMissingText
               , folderSearchFunction
               , imageSearchFunction
               , getAtoms
               , allAtom
               , anyAtom
               , notAtom
               , makeFuzzy
               , numRange
               , daysOfDate
               , buildImageMap
               , atomIsAboutFiles
               , searchLooksAt
               , buildFolderMap
               , foldersFoundByDay
               , searchImages
               , searchImagesAndSteps
               , SearchStep(..)
               , SearchSteps(..)
               , folderSearchSteps
               , imageSearchSteps
               , atomFindsFiles
               , atomShowsPictures
               , foundAlternatives
               , withoutUnfound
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
               , dateStats
               , calendarStats
               , computePicStats
               , flashStats
               , folderMayMatch
               , searchFindsImages
               , searchFindsFolders
               , evalNum
               , showMedia
               , numParser
#endif
               ) where

import           Control.Monad               (guard, (>=>))
import           Data.Bifunctor
import           Data.List                   (inits, nub, tails)
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (catMaybes, fromMaybe, isNothing,
                                              listToMaybe)
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Data.Text.Short             (ShortText)
import qualified Data.Text.Short             as TS
import           Data.Time.Calendar          (Day, dayPeriod, toGregorian)
import           Data.Time.Calendar.Month    (Month)
import           Data.Time.Calendar.WeekDate (toWeekDate)
import           Data.Time.Format            (defaultTimeLocale, formatTime)
import           Data.Time.LocalTime
import           Formatting
import           Yesod                       (PathPiece (..))


import           AtomTypes
import           Exif
import           Exif.EquivalentFocalLength
import           Exif.Exposure
import           Exif.MegapixelCount
import           Exif.StepGroup
import           Indexer.Atom
import           Indexer.CalendarDay
import           Indexer.DateValue
import           Repository
import           Repository.State
import           Repository.ValueIndex

import           Types                       hiding (Event (..))
import           Types                       (eventName)
import           Utils.Parsing               (parseDecimal, parseReal)
import           Utils.TextFolding           (foldText)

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
            | TDate
            | TEveryYear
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
            | TShape
            | TAspect
            | TRole
            | TEvent
            | TEventKind
            deriving (Enum, Bounded, Show, Read, Eq)

-- | Whether a value holds a text, whatever the case and the accents
-- on the letters of either ('foldText').
fuzzyMatch :: FuzzyText -> ShortText -> Bool
fuzzyMatch fz =
  (TS.toText (unFuzzy fz) `Text.isInfixOf`) . foldText . TS.toText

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

-- | How the atoms of a symbol are built from the text of a value.
data AtomBuilder where
  -- | From a text operation: the value itself, or text containing it.
  TextAtoms :: (StrOp -> Atom) -> AtomBuilder
  -- | From a comparison with a number, given the parser of the
  -- number. The comparison is the caller's to give: 'numParser' reads
  -- it from the front of a value's text, as the lists of values write
  -- their groups of numbers.
  NumberAtoms :: (Ord a) => (Text -> Either Text a) -> (NumOp a -> Atom)
              -> AtomBuilder
  -- | From one of a fixed set of values, given the words for them
  -- and their parser. The words are how a search writes the values,
  -- in lower case and in the order in which to offer them; the parser
  -- reads each of them, and may read other spellings too.
  ChoiceAtoms :: [Text] -> (Text -> Maybe v) -> (v -> Atom) -> AtomBuilder
  -- | From a comparison of days. The text of a value is a date: a
  -- year, a month or a day ('DateValue'), which stands for all its
  -- days. The caller picks what to compare with: the date's first
  -- day, its last day, or the range of both ('daysOfDate').
  DateAtoms :: (NumOp Day -> Atom) -> AtomBuilder
  -- | From a search by the day of the year, whatever the year. The
  -- text of a value is a month or a day of a month
  -- ('CalendarValue'), which stands for its days.
  CalendarAtoms :: (CalendarOp -> Atom) -> AtomBuilder

-- | What defines a symbol, apart from the code that evaluates,
-- describes and lists its atoms. Each symbol has one definition
-- ('symbolDef'), and the functions answering questions about a symbol
-- read it from there, so that a new symbol states all of these in one
-- place.
data SymbolDef = SymbolDef
  { sdName       :: !Text
    -- ^ The symbol's name: its field in the search language, and how
    -- the messages name it.
  , sdPathPiece  :: !Text
    -- ^ The symbol's name in the path of the page listing its values.
  , sdPlural     :: !Text
    -- ^ What the symbol's values are called, within a sentence.
  , sdHeading    :: !Text
    -- ^ The heading of the card showing the symbol's values.
  , sdSearchBy   :: !Text
    -- ^ What a search by the symbol is by, for the one who writes a
    -- search and doesn't know the symbol's name: the words after
    -- "search by" (see 'symbolSearchBy').
  , sdFindsFiles :: !Bool
    -- ^ Whether a search by the symbol can find pictures, and not only
    -- folders.
  , sdAsFolders  :: !Bool
    -- ^ Whether a search by the symbol alone is shown as folders: the
    -- symbol is about the folder as a whole, about what its pictures
    -- mostly share (where, in which year and on which dates it was,
    -- the event, the folder itself and its class), and not about the
    -- single shot (who is in it, its keywords and rating, the season,
    -- the month and the day of any year, the camera and its settings,
    -- the file). A search with a term about the shot is shown as
    -- pictures, see 'atomShowsPictures'.
  , sdOrdered    :: !Bool
    -- ^ Whether the symbol's values have an order of their own (as
    -- numbers do), in which the list of its values stays; the list of
    -- any other symbol sorts its values by their names.
  , sdNamedOnly  :: !Bool
    -- ^ Whether the symbol is searched only when a search names it: a
    -- plain word of the search language is not searched in it. For
    -- symbols whose search reads every picture, rather than the
    -- folders' statistics, and for those that a word would match by
    -- chance: the numbers other than the dates (@2018@ would also be
    -- ISO 2000, its nearest third of a stop), the days of the year
    -- (the long name of a month is searched by the month already,
    -- and a short one, such as @mar@, is seldom meant as a month),
    -- and the fields with words of their own or with file names
    -- (problems, types, file names, status, folder classes, flash,
    -- shapes, aspect ratios, roles), whose values a word meant for a
    -- place or a keyword would match.
  , sdTechnical  :: !Bool
    -- ^ Whether the symbol is about a technical detail of a picture
    -- (how the flash fired, the shape and the aspect ratio of the
    -- picture, its role with composite images), and not about what
    -- the picture shows, where it was taken or when. A technical
    -- symbol comes after the others. The search box offers its name
    -- last, after the other fields and the values
    -- ('SearchLanguage.Completion.technicalFieldOffers'). The help of
    -- the search language lists it in a table of its own. Its
    -- searches work as any other.
  , sdAtoms      :: !AtomBuilder
    -- ^ How the symbol's atoms are built from the text of a value.
  , sdMissing    :: !(Maybe (Atom, Text))
    -- ^ The atom for a missing value of the symbol, and the words of
    -- the list of the symbol's values for what has none; nothing if
    -- the symbol always has a value (e.g. the folder of a picture),
    -- or if its missing value is not searched for (e.g. the shape).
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
  , sdSearchBy   = "country name"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Country
  , sdMissing    = Just (Country OpMissing, "has no country information")
  }
symbolDef TProvince = SymbolDef
  { sdName       = "province"
  , sdPathPiece  = "provinces"
  , sdPlural     = "provinces"
  , sdHeading    = "Provinces"
  , sdSearchBy   = "province or state"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Province
  , sdMissing    = Just (Province OpMissing, "has no province information")
  }
symbolDef TCity = SymbolDef
  { sdName       = "city"
  , sdPathPiece  = "cities"
  , sdPlural     = "cities"
  , sdHeading    = "Cities"
  , sdSearchBy   = "city name"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms City
  , sdMissing    = Just (City OpMissing, "has no city information")
  }
symbolDef TLocation = SymbolDef
  { sdName       = "location"
  , sdPathPiece  = "locations"
  , sdPlural     = "locations"
  , sdHeading    = "Locations"
  , sdSearchBy   = "the place within a city"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Location
  , sdMissing    = Just (Location OpMissing, "has no location information")
  }
symbolDef TPerson = SymbolDef
  { sdName       = "person"
  , sdPathPiece  = "people"
  , sdPlural     = "people"
  , sdHeading    = "People"
  , sdSearchBy   = "who is in the picture"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Person
  , sdMissing    = Just (Person OpMissing, "has no person information")
  }
symbolDef TKeyword = SymbolDef
  { sdName       = "keyword"
  , sdPathPiece  = "keywords"
  , sdPlural     = "keywords"
  , sdHeading    = "Keywords"
  , sdSearchBy   = "keyword"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Keyword
  , sdMissing    = Just (Keyword OpMissing, "not tagged with any keywords")
  }
symbolDef TTitle = SymbolDef
  { sdName       = "title"
  , sdPathPiece  = "title"
  , sdPlural     = "image titles"
  , sdHeading    = "Image titles"
  , sdSearchBy   = "the picture's title"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Title
  , sdMissing    = Just (Title OpMissing, "has no title information")
  }
symbolDef TCaption = SymbolDef
  { sdName       = "caption"
  , sdPathPiece  = "caption"
  , sdPlural     = "image captions"
  , sdHeading    = "Image captions"
  , sdSearchBy   = "the picture's caption"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Caption
  , sdMissing    = Just (Caption OpMissing, "has no caption information")
  }
symbolDef TYear = SymbolDef
  { sdName       = "year"
  , sdPathPiece  = "years"
  , sdPlural     = "years"
  , sdHeading    = "Years"
  , sdSearchBy   = "year"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseDecimal Year
  , sdMissing    = Just (Year OpNa, "does not have date information")
  }
symbolDef TSeason = SymbolDef
  { sdName       = "season"
  , sdPathPiece  = "seasons"
  , sdPlural     = "seasons"
  , sdHeading    = "Seasons"
  , sdSearchBy   = "season"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms ["spring", "summer", "autumn", "winter"]
                     parseSeason Season
  , sdMissing    = Just (Season SeasonUnknown, "taken in an unknown season")
  }
symbolDef TMonth = SymbolDef
  { sdName       = "month"
  , sdPathPiece  = "months"
  , sdPlural     = "months"
  , sdHeading    = "Months"
  , sdSearchBy   = "month"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms
                     [ "january", "february", "march", "april", "may"
                     , "june", "july", "august", "september", "october"
                     , "november", "december" ]
                     parseMonth Month
  , sdMissing    = Just (Month MonthUnknown, "taken in an unknown month")
  }
symbolDef TDay = SymbolDef
  { sdName       = "day"
  , sdPathPiece  = "days"
  , sdPlural     = "days"
  , sdHeading    = "Days"
  , sdSearchBy   = "day of the week or of the month"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms
                     -- The days of a month (1st to 31st) are read as
                     -- well, and are no words to offer.
                     [ "monday", "tuesday", "wednesday", "thursday"
                     , "friday", "saturday", "sunday", "weekday"
                     , "weekend" ]
                     parseDay Day
  , sdMissing    = Just (Day DayUnknown, "taken on an unknown day")
  }
symbolDef TDate = SymbolDef
  { sdName       = "date"
  , sdPathPiece  = "dates"
  , sdPlural     = "dates"
  , sdHeading    = "Dates"
  , sdSearchBy   = "date, as a day, a month or a year"
  , sdFindsFiles = True
  -- As the year: a span of days is about the occasion, and a folder
  -- is found by its own date as well.
  , sdAsFolders  = True
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = DateAtoms Date
  , sdMissing    = Just (Date OpNa, "does not have date information")
  }
symbolDef TEveryYear = SymbolDef
  { sdName       = "on"
  , sdPathPiece  = "days-of-the-year"
  , sdPlural     = "days of the year"
  , sdHeading    = "Days of the year"
  , sdSearchBy   = "day or month of every year"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  -- The long name of a month that is typed alone is searched by
  -- the month already ('TMonth'), which finds the same pictures. A
  -- short name, such as @mar@, is seldom meant as a month.
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = CalendarAtoms EveryYear
  , sdMissing    = Just ( EveryYear OnUnknownDay
                        , "does not have date information" )
  }
symbolDef TCamera = SymbolDef
  { sdName       = "camera"
  , sdPathPiece  = "cameras"
  , sdPlural     = "cameras"
  , sdHeading    = "Cameras"
  , sdSearchBy   = "camera"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Camera
  , sdMissing    = Just (Camera OpMissing, "has no camera information")
  }
symbolDef TLens = SymbolDef
  { sdName       = "lens"
  , sdPathPiece  = "lenses"
  , sdPlural     = "lenses"
  , sdHeading    = "Lenses"
  , sdSearchBy   = "lens"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Lens
  , sdMissing    = Just (Lens OpMissing, "has no lens information")
  }
symbolDef TFStop = SymbolDef
  { sdName       = "f-stop"
  , sdPathPiece  = "f-stops"
  , sdPlural     = "f-stops"
  , sdHeading    = "F-stops"
  , sdSearchBy   = "aperture"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseApertureStop FStop
  , sdMissing    = Just (FStop OpNa, "without aperture information")
  }
symbolDef TShutterSpeed = SymbolDef
  { sdName       = "shutter-speed"
  , sdPathPiece  = "shutter-speed"
  , sdPlural     = "shutter speeds"
  , sdHeading    = "Shutter speeds"
  , sdSearchBy   = "shutter speed"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseShutterStop ShutterSpeed
  , sdMissing    = Just (ShutterSpeed OpNa, "without shutter speed information")
  }
symbolDef TIso = SymbolDef
  { sdName       = "iso"
  , sdPathPiece  = "iso"
  , sdPlural     = "ISO values"
  , sdHeading    = "ISO values"
  , sdSearchBy   = "ISO value"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseIsoStop Iso
  , sdMissing    = Just (Iso OpNa, "without ISO information")
  }
symbolDef TFocalLength = SymbolDef
  { sdName       = "focal-length"
  , sdPathPiece  = "focal-length"
  , sdPlural     = "focal lengths (35 mm equivalent)"
  , sdHeading    = "Focal lengths (35 mm equivalent)"
  , sdSearchBy   = "focal length (35 mm equivalent)"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseEquivalentFocalLength FocalLength
  , sdMissing    = Just ( FocalLength OpNa
                        , "without a 35 mm equivalent focal length" )
  }
symbolDef TPhysicalFocalLength = SymbolDef
  { sdName       = "physical-focal-length"
  , sdPathPiece  = "physical-focal-length"
  , sdPlural     = "physical focal lengths"
  , sdHeading    = "Physical focal lengths"
  , sdSearchBy   = "the lens's own focal length"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
    -- The folders keep no statistics of it, so its search reads every
    -- picture.
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseMillimetres PhysicalFocalLength
  , sdMissing    = Just ( PhysicalFocalLength OpNa
                        , "without physical focal length information" )
  }
symbolDef TProblem = SymbolDef
  { sdName       = "problem"
  , sdPathPiece  = "problems"
  , sdPlural     = "problems"
  , sdHeading    = "Problems"
  , sdSearchBy   = "what is wrong with a file"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Problem
  , sdMissing    = Just (Problem OpMissing, "has no problems")
  }
symbolDef TType = SymbolDef
  { sdName       = "type"
  , sdPathPiece  = "types"
  , sdPlural     = "types"
  , sdHeading    = "Types"
  , sdSearchBy   = "picture or movie"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms ["image", "movie"] parseType Type
  , sdMissing    = Just (Type MediaUnknown, "is of unknown type")
  }
symbolDef TFolder = SymbolDef
  { sdName       = "folder"
  , sdPathPiece  = "folders"
  , sdPlural     = "folders"
  , sdHeading    = "Folders"
  , sdSearchBy   = "folder name"
  , sdFindsFiles = True
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Folder
  , sdMissing    = Nothing
  }
symbolDef TFileName = SymbolDef
  { sdName       = "filename"
  , sdPathPiece  = "filenames"
  , sdPlural     = "filenames"
  , sdHeading    = "File names"
  , sdSearchBy   = "file name"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = TextAtoms FileName
  , sdMissing    = Nothing
  }
symbolDef TStatus = SymbolDef
  { sdName       = "status"
  , sdPathPiece  = "image-status"
  , sdPlural     = "image statuses"
  , sdHeading    = "Image status"
  , sdSearchBy   = "how far a picture is processed"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms
                     ["orphaned", "standalone", "unprocessed", "processed"]
                     parseImageStatus Status
  , sdMissing    = Nothing
  }
symbolDef TFClass = SymbolDef
  { sdName       = "folder-class"
  , sdPathPiece  = "folder-class"
  , sdPlural     = "folder classes"
  , sdHeading    = "Folder class"
  , sdSearchBy   = "how far a folder is processed"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms
                     [ "empty", "raw", "standalone", "unprocessed"
                     , "processed", "mixed" ]
                     parseFolderClass FClass
  , sdMissing    = Nothing
  }
symbolDef TRating = SymbolDef
  { sdName       = "rating"
  , sdPathPiece  = "rating"
  , sdPlural     = "ratings"
  , sdHeading    = "Image ratings"
  , sdSearchBy   = "rating"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseDecimal Rating
  , sdMissing    = Just (Rating OpNa, "unrated")
  }
symbolDef TPplCnt = SymbolDef
  { sdName       = "people-count"
  , sdPathPiece  = "people-count"
  , sdPlural     = "people count"
  , sdHeading    = "People count"
  , sdSearchBy   = "the number of people in the picture"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseDecimal PplCnt
  , sdMissing    = Nothing
  }
symbolDef TKwdCnt = SymbolDef
  { sdName       = "keyword-count"
  , sdPathPiece  = "keyword-count"
  , sdPlural     = "keyword count"
  , sdHeading    = "Keyword count"
  , sdSearchBy   = "the number of keywords"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseDecimal KwdCnt
  , sdMissing    = Nothing
  }
symbolDef TFlashSrc = SymbolDef
  { sdName       = "flash-source"
  , sdPathPiece  = "flash-source"
  , sdPlural     = "flash source"
  , sdHeading    = "Flash source"
  , sdSearchBy   = "which flash fired"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = True
  , sdAtoms      = ChoiceAtoms ["none", "internal", "external", "any"]
                     parseFlash FlashSrc
  , sdMissing    = Just ( FlashSrc FlashUnknown
                        , "does not have flash information" )
  }
symbolDef TFlashMode = SymbolDef
  { sdName       = "flash-mode"
  , sdPathPiece  = "flash-mode"
  , sdPlural     = "flash mode"
  , sdHeading    = "Flash information"
  , sdSearchBy   = "flash mode"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = True
  , sdAtoms      = TextAtoms FlashMode
  , sdMissing    = Just (FlashMode OpMissing, "has no flash mode information")
  }
symbolDef TMegapixels = SymbolDef
  { sdName       = "megapixels"
  , sdPathPiece  = "megapixels"
  , sdPlural     = "image megapixels"
  , sdHeading    = "Megapixels"
  , sdSearchBy   = "megapixels"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = False
  , sdAtoms      = NumberAtoms parseMegapixelQuery Megapixels
  , sdMissing    = Just (Megapixels OpNa, "with an unknown megapixel count")
  }
symbolDef TShape = SymbolDef
  { sdName       = "shape"
  , sdPathPiece  = "shapes"
  , sdPlural     = "shapes"
  , sdHeading    = "Shapes"
  , sdSearchBy   = "portrait, landscape or square"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = False
  , sdNamedOnly  = True
  , sdTechnical  = True
  , sdAtoms      = ChoiceAtoms (map showImageShape [minBound .. maxBound])
                     parseImageShape (Shape . Just)
  , sdMissing    = Just (Shape Nothing, "of an unknown shape")
  }
symbolDef TAspect = SymbolDef
  { sdName       = "aspect"
  , sdPathPiece  = "aspect-ratios"
  , sdPlural     = "aspect ratios"
  , sdHeading    = "Aspect ratios"
  , sdSearchBy   = "aspect ratio, such as 3:2 or 16:9"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = True
  , sdAtoms      = ChoiceAtoms (map showImageAspect [minBound .. maxBound])
                     parseImageAspect (Aspect . Just)
  , sdMissing    = Just (Aspect Nothing, "with an unknown aspect ratio")
  }
symbolDef TRole = SymbolDef
  { sdName       = "role"
  , sdPathPiece  = "roles"
  , sdPlural     = "roles"
  , sdHeading    = "Roles"
  , sdSearchBy   = "standard image, composite image or component"
  , sdFindsFiles = True
  , sdAsFolders  = False
  , sdOrdered    = True
  , sdNamedOnly  = True
  , sdTechnical  = True
  , sdAtoms      = ChoiceAtoms (map showRoleName [minBound .. maxBound])
                     parseRoleName Role
  -- Every image has a role.
  , sdMissing    = Nothing
  }
symbolDef TEvent = SymbolDef
  { sdName       = "event"
  , sdPathPiece  = "events"
  , sdPlural     = "events"
  , sdHeading    = "Events"
  , sdSearchBy   = "event name"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = False
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = TextAtoms Event
  , sdMissing    = Just (Event OpMissing, "declares no event")
  }
symbolDef TEventKind = SymbolDef
  { sdName       = "kind"
  -- An address stands alone, so it says of what the kinds are.
  , sdPathPiece  = "event-kinds"
  , sdPlural     = "event kinds"
  , sdHeading    = "Event kinds"
  , sdSearchBy   = "kind of event"
  , sdFindsFiles = False
  , sdAsFolders  = True
  , sdOrdered    = True
  , sdNamedOnly  = False
  , sdTechnical  = False
  , sdAtoms      = ChoiceAtoms (map kindOpKeyword kindOps) readKindOp
                     EventKind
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

-- | Whether a symbol is about a technical detail of a picture, see
-- 'sdTechnical'.
symbolIsTechnical :: Symbol -> Bool
symbolIsTechnical = sdTechnical . symbolDef

-- | Builds the atom for a missing value of the given symbol, if any.
--
-- Some symbols (e.g. a folder) always have a value, so they have no
-- such atom, and a search for them (e.g. with @no:folder@) is invalid.
buildMissingAtom :: Symbol -> Maybe Atom
buildMissingAtom = fmap fst . sdMissing . symbolDef

-- | The words of the list of a symbol's values for what has no value
-- (e.g. "has no country information"), if the symbol can lack one.
symbolMissingText :: Symbol -> Maybe Text
symbolMissingText = fmap snd . sdMissing . symbolDef

-- | What a search by a symbol is by, as the words that follow "search
-- by": e.g. "province or state", "who is in the picture".
symbolSearchBy :: Symbol -> Text
symbolSearchBy = sdSearchBy . symbolDef

-- | How the atoms of a symbol are built, see 'sdAtoms'.
symbolAtoms :: Symbol -> AtomBuilder
symbolAtoms = sdAtoms . symbolDef

-- | The words for the values of a builder with a fixed set of them,
-- as a search writes them; none for any other builder.
builderWords :: AtomBuilder -> [Text]
builderWords (TextAtoms _)             = []
builderWords (NumberAtoms _ _)         = []
builderWords (ChoiceAtoms offered _ _) = offered
builderWords (DateAtoms _)             = []
builderWords (CalendarAtoms _)         = []

-- | Builds the atom of a symbol for a value as the lists of the
-- symbol's values have it (see 'getAtoms'): the whole text of a text
-- symbol, whatever its characters; a number, or a comparison with one
-- or a range of them (see 'numParser'); one of a fixed set of values;
-- a date, for all its days; a month or a day of every year.
buildAtom :: Symbol -> Text -> Maybe Atom
buildAtom s v =
  case symbolAtoms s of
    TextAtoms atom            -> Just (atom (OpEqual (TS.fromText v)))
    NumberAtoms number atom   -> atom <$> numParser number v
    ChoiceAtoms _ choice atom -> atom <$> choice v
    DateAtoms atom            -> atom . daysOfDate <$> readDateValue v
    CalendarAtoms atom        ->
      atom . OnDays . valueSpan <$> readCalendarValue v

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

-- | NameStats search function for texts, as 'nameStatsSearch' for
-- symbolized ones.
textStatsSearch :: StrOp -> NameStats ShortText -> Bool
textStatsSearch OpMissing   = statsAnyKey isNothing
textStatsSearch (OpEqual v) = statsHasKey (== v)
textStatsSearch (OpFuzzy f) = statsHasKey (fuzzyMatch f)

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

folderSearchFunction (Date d) =
  folderDateMatches d

folderSearchFunction (EveryYear days) =
  folderDaysMatch (onDays days)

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

folderSearchFunction (Problem p) =
  textStatsSearch p . pdProblems

-- A folder is of unknown type also if it has untracked files, which
-- 'typeCount' counts with the entries of unknown type.
folderSearchFunction (Type t) =
  (> 0) . typeCount t . pdStats

folderSearchFunction (Folder f) =
  evalStr f . Just . pdName

-- Note: unlikely, but do search on paths as recorded in keys of
-- pdImages?
folderSearchFunction a@(FileName _) =
  imagesMatchAtom a . pdImages

-- The folders keep no statistics of the physical focal lengths.
folderSearchFunction a@(PhysicalFocalLength _) =
  imagesMatchAtom a . pdImages

-- A folder has pictures of a status when its count of that status is
-- above zero. The counts leave out movies and entries of unknown type,
-- and so does the search of the pictures by status (see
-- 'imageSearchFunction').
folderSearchFunction (Status s) =
  (> 0) . statusCount s . pdStats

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

-- A folder has images of a shape, or images without one, when its
-- count of them is above zero. The counts use
-- 'Repository.imageShape', as the search of the pictures does. They
-- include the hidden components, as all statistics do, although a
-- search for pictures doesn't look at those ('searchLooksAt').
folderSearchFunction (Shape s) =
  (> 0) . shapeCount s . pdStats

-- By the folder's count of the ratio, as for the shape.
folderSearchFunction (Aspect a) =
  (> 0) . aspectCount a . pdStats

-- By the folder's count of the role, which is of every image too:
-- also of the hidden components.
folderSearchFunction (Role r) =
  (> 0) . roleCount r . pdStats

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

imageSearchFunction (Date d) =
  evalNum d . pictureDay

imageSearchFunction (EveryYear days) =
  onDays days . pictureDay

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

-- Only pictures are searched by status, as only they are counted by
-- it (see 'updateStatsWithPic'): the status that a movie or an entry
-- of unknown type has says nothing of its processing (a movie alone
-- is processed, one with a JPEG file standalone).
imageSearchFunction (Status v) = \img ->
  imgType img == MediaImage && imgStatus img == v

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

imageSearchFunction (Shape s) =
  (== s) . imageShape

imageSearchFunction (Aspect a) =
  (== a) . imageAspect

-- The role of the image itself. Which images a search looks at is
-- not decided here (see 'searchLooksAt'): a search by role is not
-- about the files, so it leaves the hidden components out.
imageSearchFunction (Role r) =
  (== r) . roleName . imgRole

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
-- (read by the check of a user's access) and the text of a search
-- (see "SearchLanguage.Fields") are written in its terms, so that
-- neither can skip an atom.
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
atomParts (Date v)                 = SymbolValue TDate (DateSearch v)
atomParts (EveryYear v)            = SymbolValue TEveryYear v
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
atomParts (Shape v)                = SymbolValue TShape v
atomParts (Aspect v)               = SymbolValue TAspect v
atomParts (Role v)                 = SymbolValue TRole v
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
--   for: the raw key (the text of the value, from which the links of
--   its row build their search, and by which the pages sort and filter
--   the rows) and the display representation (used in UI). Missing
--   values are preserved as 'Nothing'.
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
  map row . Map.toList . Map.mapKeysWith (+) (fmap groupOf)
  where row (group, count) =
          ( stepRangeKey . sgRange <$> group, sgName <$> group
          , maybe "" sgNote group, count )

-- | The key of a group of steps in the list of a field's values: the
-- search for its steps as the text of a value, which 'buildAtom'
-- reads back (see 'numParser'): up to a step, from one to another
-- (which for a group of one step is that step alone), or from a step
-- on.
stepRangeKey :: (Eq a, ToText a) => StepRange a -> Text
stepRangeKey (StepsUpTo a) = "<=" <> toText a
stepRangeKey (StepsFromTo a b)
  | a == b    = toText a
  | otherwise = toText a <> ".." <> toText b
stepRangeKey (StepsFrom a) = ">=" <> toText a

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
getAtoms TDate         =
  gaBuilder (showDateValue . MonthValue)
            (Text.pack . formatTime defaultTimeLocale "%B %Y") . dateStats
getAtoms TEveryYear    =
  gaBuilder (showCalendarValue . OneDay) calendarDayName . calendarStats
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
getAtoms TShape        = simpleBuilder showImageShape . shapeStats
getAtoms TAspect       = aspectRows . aspectStats
getAtoms TRole         = roleRows . roleStats
getAtoms TEvent        = stBuilder . eventStats
getAtoms TEventKind = simpleBuilder eventKindKeyword . eventKindStats

-- | Statistics from the count of each value, without the values that
-- nothing has, which a list shows no row for.
countedStats :: (Ord a) => [(a, Int)] -> NameStats a
countedStats counts =
  Map.fromList [ (Just v, fromIntegral n) | (v, n) <- counts, n > 0 ]

-- | Gets type statistics from repository statistics (see 'typeCount').
typeStats :: Repository -> NameStats MediaType
typeStats (rsPicStats . repoStats -> stats) =
  countedStats [ (t, typeCount t stats) | t <- [MediaUnknown, MediaImage, MediaMovie] ]

-- | Gets status statistics from repository statistics (see 'statusCount').
statusStats :: Repository -> NameStats Text
statusStats (rsPicStats . repoStats -> stats) =
  countedStats [ (showImageStatus s, statusCount s stats) | s <- [minBound .. maxBound] ]

-- | Gets shape statistics from repository statistics (see
-- 'sShapes'), which count the images without a shape too.
shapeStats :: Repository -> NameStats ImageShape
shapeStats = Map.map fromIntegral . sShapes . rsPicStats . repoStats

-- | Gets aspect ratio statistics from repository statistics (see
-- 'sAspects'), which count the images without an aspect ratio too.
aspectStats :: Repository -> NameStats ImageAspect
aspectStats = Map.map fromIntegral . sAspects . rsPicStats . repoStats

-- | The rows of the list of the aspect ratios, in the order of the
-- ratios, each with a note on the pictures that the value holds.
aspectRows :: NameStats ImageAspect -> AtomStats
aspectRows stats =
  [ (name, name, maybe "" describeAspect aspect, images)
  | (aspect, images) <- Map.toList stats
  , let name = showImageAspect <$> aspect ]

-- | The pictures that a value of the aspect ratio holds: the band of
-- ratios around its name (see 'Repository.imageAspect', which has the
-- exact borders).
describeAspect :: ImageAspect -> Text
describeAspect Aspect1x1       =
  "square or nearly: one side is at most a tenth longer"
describeAspect Aspect5x4       =
  "the longer side is 1.1 to 1.29 times the shorter"
describeAspect Aspect4x3       =
  "the longer side is 1.29 to 1.41 times the shorter"
describeAspect Aspect3x2       =
  "the longer side is 1.41 to 1.63 times the shorter"
describeAspect Aspect16x9      =
  "the longer side is 1.63 to 1.89 times the shorter"
describeAspect AspectWide      =
  "the longer side is 1.89 to 3 times the shorter"
describeAspect AspectUltraWide =
  "the longer side is at least 3 times the shorter, as in a panorama"

-- | Gets role statistics from repository statistics (see
-- 'roleCount').
roleStats :: Repository -> NameStats RoleName
roleStats (rsPicStats . repoStats -> stats) =
  countedStats [ (r, roleCount r stats) | r <- [minBound .. maxBound] ]

-- | The rows of the list of the roles, in the order of the roles,
-- each with a note on what the role is.
roleRows :: NameStats RoleName -> AtomStats
roleRows stats =
  [ (name, name, maybe "" describeRole role, images)
  | (role, images) <- Map.toList stats
  , let name = showRoleName <$> role ]

-- | What a role is, for the list of the roles. The note of the
-- components says why their search shows fewer pictures than the
-- list counts: the count is of every component, and a search for
-- pictures doesn't look at the hidden ones ('searchLooksAt').
describeRole :: RoleName -> Text
describeRole PlainRole     =
  "a standard image (neither a composite image nor a component)"
describeRole CompositeRole =
  "made of several images, such as a panorama or a stack"
describeRole ComponentRole =
  "one of the images of a composite image; counted with the hidden "
  <> "ones, which a search for pictures leaves out"

fClassStats :: Repository -> NameStats Text
fClassStats =
  Map.fromList . map (\(a, b) -> (Just $ showFolderClass a,
                                  fromIntegral b)) .
  Map.toList . rsFCStats . repoStats

-- | How many folders declare an event of each name, and how many
-- declare none (under 'Nothing'): the folders that @no:event@ finds,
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

-- | The statistics of the dates, by month: the list of every day of
-- a library would be long. A month is a date too, so the search for
-- a row's month finds the pictures that the row counts.
dateStats :: Repository -> NameStats Month
dateStats = dayStatsBy $ \d -> [dayPeriod <$> d]

-- | The statistics of the days of the year, whatever the year: one
-- entry for each day of the year (such as December 23) on which a
-- picture was taken in any year, and one for the pictures without a
-- date.
calendarStats :: Repository -> NameStats CalendarDay
calendarStats = dayStatsBy $ \d -> [calendarDayOf <$> d]

-- | Day statistics: a dated picture counts for its weekday, for the
-- weekend or the week, and for its day of the month, and a picture
-- without a date once.
dayStats :: Repository -> NameStats DayOp
dayStats = dayStatsBy $ maybe [Nothing] $ \day ->
  map Just $ dayOfMonth day :
    maybe [] (\wd -> [wd, weekdayToEnd wd]) (dayWeekday day)

-- | Flash statistics, from the library's flash sources. A picture
-- without flash information counts as one without a value, as in the
-- statistics of the other fields, so that its row in the list of the
-- flash sources leads to the search for what has none.
flashStats :: Repository -> NameStats FlashOp
flashStats = statsBy values . gExifFlashSrc . repoExif
  where
    values (Just FlashSourceNone)     = [Just FlashNone]
    values (Just FlashSourceInternal) = [Just FlashInternal, Just FlashAny]
    values (Just FlashSourceExternal) = [Just FlashExternal, Just FlashAny]
    values Nothing                    = [Nothing]

-- | The day on which a picture was taken, in its local time: what the
-- searches and statistics by year, season, month, day and date
-- read, from the picture or from the exif statistics (see
-- 'gExifDays').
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

-- | Whether a folder's own day ('pdDate') passes a test by date, or
-- the day of one of its pictures does. A folder without a dated
-- picture is found by its own day. 'folderYearMatches' does the same
-- for the year, so a search by the days of a year finds the folders
-- that the search by that year finds. Every folder has a day of its
-- own, so the test for what has no date ('OpNa') is met by the
-- pictures alone.
folderDateMatches :: NumOp Day -> PicDir -> Bool
folderDateMatches op dir =
  matches (Just (pdDate dir)) || folderDaysMatch matches dir
  where matches = evalNum op

-- | The search for the days of a date: one day, or the range from
-- its first day to its last.
daysOfDate :: DateValue -> NumOp Day
daysOfDate date = numRange (firstDay date) (lastDay date)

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

-- | How an atom of a symbol searches for a value, with the value as
-- text: what the atom says, apart from any notation that writes it.
data ValueSearch
  = ValueIs Text
    -- ^ The value itself: a whole text, a number, a date, a month or
    -- a day of every year, or one of a fixed set of values.
  | ValueHolds Text
    -- ^ A text that holds this one.
  | ValueOther Text
    -- ^ A number or a day other than this one.
  | ValueBelow Text
  | ValueAtMost Text
  | ValueAtLeast Text
  | ValueAbove Text
  | ValueWithin Text Text
    -- ^ A number or a date from the first to the second, both
    -- included. Also the days of the year from the first to the
    -- second, of which the first may come later in the year.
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

-- | A search by date, as the value of its atom: a comparison with
-- days, which is written with dates (see 'writtenDays').
newtype DateSearch = DateSearch (NumOp Day)

-- | Each comparison is written with the widest date that means it,
-- whose text is the shortest. @>=@ and @<@ name the date that starts
-- on their day: its year, its month or the day itself
-- ('valueStartingOn'). @<=@ and @>@ name the date that ends on their
-- day ('valueEndingOn'). A range is one date when its days are
-- exactly a year, a month or a day, and two dates otherwise.
instance AtomValue DateSearch where
  valueSearch (DateSearch search) = case search of
    OpEq day        -> ValueIs (written (DayValue day))
    OpNe day        -> ValueOther (written (DayValue day))
    OpLt day        -> ValueBelow (written (valueStartingOn day))
    OpLe day        -> ValueAtMost (written (valueEndingOn day))
    OpGe day        -> ValueAtLeast (written (valueStartingOn day))
    OpGt day        -> ValueAbove (written (valueEndingOn day))
    OpRange from to -> case writtenDays from to of
      OneValue date      -> ValueIs (written date)
      TwoValues low high -> ValueWithin (written low) (written high)
    OpNa            -> ValueMissing
    where written = showDateValue

-- | A span of days of the year is written with one value or with
-- a range of two (see 'writtenSpan').
instance AtomValue CalendarOp where
  valueSearch (OnDays days) = case writtenSpan days of
    SpanOf value         -> ValueIs (showCalendarValue value)
    SpanBetween low high ->
      ValueWithin (showCalendarValue low) (showCalendarValue high)
  valueSearch OnUnknownDay  = ValueMissing

instance AtomValue MediaType where
  valueSearch = ValueIs . showMedia

instance AtomValue ImageStatus where
  valueSearch = ValueIs . showImageStatus

-- | A value that an image may be without: 'Nothing' asks for the
-- images that have none.
instance (AtomValue a) => AtomValue (Maybe a) where
  valueSearch = maybe ValueMissing valueSearch

instance AtomValue ImageShape where
  valueSearch = ValueIs . showImageShape

instance AtomValue ImageAspect where
  valueSearch = ValueIs . showImageAspect

instance AtomValue RoleName where
  valueSearch = ValueIs . showRoleName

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

earliestImage :: Image -> Image -> Image
earliestImage a b =
  if imageTimeKey a < imageTimeKey b
  then a
  else b

-- | Whether a search is about the files themselves, not about the
-- pictures they show: it names a file (by its name, or by a problem
-- with it). Such a search finds the files as they are, so it also
-- looks at the hidden components (see 'searchLooksAt').
atomIsAboutFiles :: Atom -> Bool
atomIsAboutFiles = any (`elem` [TFileName, TProblem]) . atomSymbols

-- | Whether a search for pictures looks at an image at all. It looks
-- at the images that browsing shows, so not at a hidden component
-- (see 'isHiddenComponent'), unless the search is about the files
-- (see 'atomIsAboutFiles'): then it looks at every image.
--
-- An image that a search doesn't look at is neither tested nor shown,
-- and no image is shown in the place of another. So every picture
-- that a search shows matches it, and a search and its negation show
-- no picture in common. A composite image is still found by what is
-- on its components, as far as it takes that from them (see
-- 'Exif.fillCompositeExif').
--
-- Meant to be applied to the atom once, and the result used for all
-- images.
searchLooksAt :: Atom -> Image -> Bool
searchLooksAt atom
  | atomIsAboutFiles atom = const True
  | otherwise             = not . isHiddenComponent

-- | Build image map (in the order of 'ResultKey'): the images that
-- the search looks at (see 'searchLooksAt') and that match it, each
-- as itself. The folder map holds each folder's earliest image among
-- them.
buildImageMap :: Atom -> Repository -> SearchResults
buildImageMap atom repo =
  -- Both maps are evaluated at each step, the last one included (a
  -- strict pair evaluates its parts when it is built): a lazy pair
  -- would only build them at the end, from a chain of insertions as
  -- long as the results.
  (\(StrictPair mimg mfld) -> (mimg, mfld)) .
  foldl' addFolder (StrictPair Map.empty Map.empty) . Map.elems $ repoDirs repo
  where
    -- The pictures are matched without the alternatives that find
    -- nothing. Which images the search looks at is decided by the
    -- search as asked ('searchLooksAt').
    run = withoutUnfound repo atom
    matches = imageSearchFunction run
    looksAt = searchLooksAt atom
    mayMatch = folderMayMatch run
    addFolder acc dir
      | mayMatch dir =
          -- The folder's place, shared by the keys of all its images
          -- (see 'resultKey').
          let place = folderDayKey dir
          in Map.foldl' (\a img -> if looksAt img && matches img
                                     then addImage place a img
                                     else a) acc (pdImages dir)
      | otherwise = acc
    addImage place (StrictPair mimg mfld) img =
      StrictPair (Map.insert (place, imageTimeKey img) img mimg)
                 (Map.insertWith earliestImage place img mfld)

-- | Whether a search for pictures finds any in the given folders
-- (that 'buildImageMap' would have among its results), stopping at
-- the first. The search is tested as it is given, with all its
-- alternatives.
searchFindsImages :: Atom -> [PicDir] -> Bool
searchFindsImages atom = any finds
  where
    matches = imageSearchFunction atom
    looksAt = searchLooksAt atom
    mayMatch = folderMayMatch atom
    finds dir = mayMatch dir &&
      any (\img -> looksAt img && matches img) (pdImages dir)

-- | Whether some pictures of a folder may match a search: when not,
-- none does, and the search for pictures skips the folder without
-- testing them. Terms that a folder tests through its statistics (or
-- its name or event) give the folder search, which finds a folder
-- when one of its pictures matches (and sometimes more, such as a
-- folder for its own year, which none of its pictures may have);
-- terms that a folder would test
-- through each picture, and negations, give no answer ('True').
--
-- So a folder that the folder search finds always passes this test,
-- which 'findsInLibrary' relies on.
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
folderMayMatch (FileName _)   = const True
folderMayMatch (PhysicalFocalLength _) = const True
folderMayMatch a@(Problem _)  = folderSearchFunction a
folderMayMatch a@(Type _)     = folderSearchFunction a
folderMayMatch a@(Status _)   = folderSearchFunction a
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
folderMayMatch a@(Date _)     = folderSearchFunction a
folderMayMatch a@(EveryYear _) = folderSearchFunction a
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
folderMayMatch a@(Shape _)    = folderSearchFunction a
folderMayMatch a@(Aspect _)   = folderSearchFunction a
folderMayMatch a@(Role _)     = folderSearchFunction a
-- A folder's class and event belong to the folder, not to its
-- pictures: the picture search finds no picture by them today
-- ('False' would do), but the folder search stays right if pictures
-- are ever found through their folder's class or event.
folderMayMatch a@(FClass _)   = folderSearchFunction a
folderMayMatch a@(Event _)    = folderSearchFunction a
folderMayMatch a@(EventKind _) = folderSearchFunction a

-- | The folders that a search finds, by name: those that match it as
-- 'withoutUnfound' gives it.
buildFolderMap :: Atom -> Repository -> RepoDirs
buildFolderMap atom repo =
  filterFoldersBy (folderSearchFunction (withoutUnfound repo atom)) repo

-- | The folders that a search finds (those of 'buildFolderMap'), by
-- day, then by name (see 'folderDayKey'): those that match it as
-- 'withoutUnfound' gives it.
foldersFoundByDay :: Atom -> Repository -> [PicDir]
foldersFoundByDay atom repo =
  filter (folderSearchFunction (withoutUnfound repo atom)) . Map.elems $
    repoDirsByDay repo

-- | Whether a search for folders finds any of the given ones (that
-- 'buildFolderMap' would have among its results), stopping at the
-- first. The search is tested as it is given, with all its
-- alternatives.
searchFindsFolders :: Atom -> [PicDir] -> Bool
searchFindsFolders atom = any (folderSearchFunction atom)

-- | Whether a term on a text field finds anything, where the
-- library's index of values or its statistics can tell without going
-- over its folders: whether the library has the value asked for, or,
-- for a missing value, a picture without one. No answer ('Nothing')
-- for any other term, which the folders are to be asked.
--
-- A term that asks a field to contain a text is answered by the
-- library's index of values ('repoValueIndex'), which has the values
-- of the field as a search folds them, as one text. The index has
-- the fields whose values the statistics keep, except the flash
-- mode, and the names of the folders and of their declared events.
-- It has no answer for a text with a line break ('valuesContain'),
-- which is then asked as any other term of its field.
--
-- Any other term on a field whose values the statistics keep is
-- answered by the library's statistics ('repoExif'), value by value.
--
-- A folder answers each of these terms from its statistics, its name
-- or its event alone ('folderSearchFunction'). The library's
-- statistics are the sum of its folders' ('Repository.repoGlobalExif',
-- set by the scan), and its index is that of its statistics and
-- folders. So the answer is that of asking every folder and every
-- picture. A value that many folders share is tested once, and a
-- value that the library doesn't have is known to be missing without
-- a pass over the folders.
libraryHasValue :: Repository -> Atom -> Maybe Bool
libraryHasValue repo = has
  where
    exif = repoExif repo
    indexed = repoValueIndex repo
    -- The answer of a field of the index, for a term that asks to
    -- contain a text.
    contained field (OpFuzzy typed) =
      valuesContain (unFuzzyToText typed) (field indexed)
    contained _ (OpEqual _)         = Nothing
    contained _ OpMissing           = Nothing
    among stats field op =
      Just (fromMaybe (nameStatsSearch op (stats exif)) (contained field op))
    counted field = valuesAsFolded . field
    has (Country loc)    = among gExifCountries (counted viCountries) loc
    has (Province loc)   = among gExifProvinces (counted viProvinces) loc
    has (City loc)       = among gExifCities (counted viCities) loc
    has (Location loc)   = among gExifLocations (counted viLocations) loc
    has (Person who)     = among gExifPeople (counted viPeople) who
    has (Keyword k)      = among gExifKeywords (counted viKeywords) k
    has (Title t)        = among gExifTitles viTitles t
    has (Caption c)      = among gExifCaptions viCaptions c
    has (Camera c)       = among gExifCameras (counted viCameras) c
    has (Lens l)         =
      Just (fromMaybe (nameStatsSearch l (gExifLenses exif) ||
                       nameStatsSearch l (gExifLensSpecs exif))
                      (contained (counted viLenses) l))
    -- A field of a few fixed words, which a plain word is not
    -- searched in: the index doesn't have it.
    has (FlashMode m)    = Just (nameStatsSearch m (gExifFlashMode exif))
    -- The names of the folders and of their events, which no
    -- statistics keep: the index has them, and any other term on
    -- them is asked of the folders.
    has (Folder name)    = contained (counted viFolders) name
    has (Event name)     = contained (counted viEvents) name
    -- The other text fields, which the index doesn't have: a folder
    -- answers for the problems of its pictures from its own
    -- statistics, and each picture is asked by its file name.
    has (Problem _)      = Nothing
    has (FileName _)     = Nothing
    -- The fields whose values are not text are asked of the folders:
    -- of them, a plain word is searched in the dates and in the kinds
    -- of events alone, which a folder answers cheaply.
    has (Year _)         = Nothing
    has (Season _)       = Nothing
    has (Month _)        = Nothing
    has (Day _)          = Nothing
    has (Date _)         = Nothing
    has (EveryYear _)    = Nothing
    has (FStop _)        = Nothing
    has (ShutterSpeed _) = Nothing
    has (Iso _)          = Nothing
    has (FocalLength _)  = Nothing
    has (PhysicalFocalLength _) = Nothing
    has (Type _)         = Nothing
    has (Status _)       = Nothing
    has (FClass _)       = Nothing
    has (Rating _)       = Nothing
    has (PplCnt _)       = Nothing
    has (KwdCnt _)       = Nothing
    has (FlashSrc _)     = Nothing
    has (Megapixels _)   = Nothing
    has (Shape _)        = Nothing
    has (Aspect _)       = Nothing
    has (Role _)         = Nothing
    has (EventKind _)    = Nothing
    -- Not a term on a field: a negation or a list is asked as it is.
    has (Not _)          = Nothing
    has (All _)          = Nothing
    has (Any _)          = Nothing
    has ConstTrue        = Nothing

-- | Whether a search finds anything in the library: a picture or a
-- folder that it matches. It is asked of the alternatives of a
-- search, each on its own, whatever the other terms of the search
-- are (see 'foundAlternatives' and 'withoutUnfound').
--
-- A term on a text field that the library's index of values or its
-- statistics keep is asked of them (see 'libraryHasValue'); the
-- statistics ('repoExif') must be those of the library's folders.
-- Any other search is asked of the folders, and of their pictures
-- where a folder can't answer for them.
--
-- All the images count here, the hidden components too, as in the
-- statistics. Which images a search looks at ('searchLooksAt')
-- depends on the whole search, and an alternative is asked here
-- without the rest of it. So an alternative that only a hidden
-- component matches is kept. It then matches no picture, and the
-- pictures found are the same. The page that the search leads to can
-- differ, though (see 'foundAlternatives'): a word that only the
-- title of a hidden component has leads to a page of pictures, which
-- is then empty.
findsInLibrary :: Repository -> Atom -> Bool
findsInLibrary repo = finds
  where
    dirs = Map.elems (repoDirs repo)
    hasValue = libraryHasValue repo
    finds atom = fromMaybe (foldersFind atom) (hasValue atom)
    -- A folder that the search finds is one whose pictures may match
    -- (see 'folderMayMatch'), so a folder that fails that test is
    -- asked nothing more: for most terms, one test of each folder
    -- says that an alternative finds nothing.
    foldersFind atom =
      let folder = folderSearchFunction atom
          picture = imageSearchFunction atom
          mayMatch = folderMayMatch atom
      in any (\dir -> mayMatch dir &&
                      (folder dir || any picture (pdImages dir))) dirs

-- | A search without the alternatives that find nothing in the
-- library. Of each list of alternatives in it, those stay that find
-- something ('findsInLibrary'); where none of them does, they all
-- stay. The result is in the canonical form if the search is.
--
-- The lists are those among the terms that must all match, and those
-- under a negation. An alternative is asked as it is, and a list
-- inside it is left as it is: each part of the search is then tried
-- on the library once at most, however the search is nested. A search
-- with no such list is returned without looking at the library.
--
-- The result matches the same pictures and folders as the search, as
-- an alternative that matches nothing adds nothing to its list. It
-- is for what depends on the terms of a search and not on its
-- results (see 'atomShowsPictures'), where a plain word is a list of
-- all the fields that it is searched in, of which the library has it
-- in a few. A search runs as 'withoutUnfound' gives it.
foundAlternatives :: Repository -> Atom -> Atom
foundAlternatives repo = found
  where
    finds = findsInLibrary repo
    found atom =
      case atomParts atom of
        SymbolValue _ _ -> atom
        Negated sub     -> notAtom (found sub)
        AllOf subs      -> allAtom (map found subs)
        AnyOf subs      -> case filter finds subs of
                             []      -> atom
                             finding -> anyAtom finding

-- | The search that runs in the place of a search: without the
-- alternatives that find nothing in the library, in the same lists
-- as 'foundAlternatives' looks into. Unlike there, a list of which no
-- alternative finds anything is left empty, which matches nothing: a
-- word that the library doesn't have is then answered without a look
-- at its pictures.
--
-- Of the terms that must all match, each is only worked out when a
-- picture or a folder is first asked about it, which is when it
-- matches all the terms before: the alternatives of a word are not
-- asked of the library when nothing gets as far as that word. So
-- these terms are left as they come, not brought to the canonical
-- form: that compares the terms with each other, which works a term
-- out before anything is asked about it (the second one always, to
-- tell one term from several, and every word that nothing has, as
-- they all come to the same empty list).
--
-- The result matches the same pictures and folders as the search,
-- provided that the library's statistics are those of its folders
-- (see 'findsInLibrary'): otherwise an alternative that the folders
-- have is left out, and the search finds less. It is not the search
-- that was asked, though, and what depends on the terms of a search
-- is not asked of it: the page that the search leads to is chosen by
-- 'foundAlternatives', and the images that the search looks at
-- ('searchLooksAt'), the text of the search and its key in the cache
-- are those of the search as it was asked.
--
-- An alternative on a field that only the pictures answer (a file
-- name, a physical focal length) is asked of all the pictures of the
-- library when it finds nothing, also where the other terms of the
-- search would have left few pictures to test.
withoutUnfound :: Repository -> Atom -> Atom
withoutUnfound repo = run
  where
    finds = findsInLibrary repo
    run atom =
      case atomParts atom of
        SymbolValue _ _ -> atom
        Negated sub     -> notAtom (run sub)
        AllOf subs      -> All (map run subs)
        AnyOf subs      -> anyAtom (filter finds subs)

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
            [ SearchStep label (search value)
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
    getSearchResults ctx (buildImageMap atom) (`imageSearchSteps` atom) atom

-- | Searches the current repository (see 'searchImagesAndSteps').
searchImages :: Ctx -> Atom -> IO SearchResults
searchImages ctx atom = fst <$> searchImagesAndSteps ctx atom
