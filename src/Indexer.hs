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
{-# LANGUAGE TupleSections      #-}
{-# LANGUAGE ViewPatterns       #-}

module Indexer ( Symbol(..)
               , Atom(..)
               , NumOp(..)
               , MonthOp(..)
               , DayOp(..)
               , symbolNames
               , symbolName
               , negSymbolName
               , symbolFindsFiles
               , atomTypeDescriptions
               , symbolPlCap
               , atomDescription
               , parseAtom
               , atomToParams
               , buildMissingAtom
               , folderSearchFunction
               , imageSearchFunction
               , getAtoms
               , parseAtomParams
               , parseAtomListParams
               , buildImageMap
               , atomIsAboutFiles
               , imagesShownForAtom
               , searchShowsImage
               , buildFolderMap
               , searchImages
               , genQuickSearchParams
               , maxQuickSearchLength
               , maxQuickSearchWords
               , atomFindsFiles
               , atomSymbols
               , intToMonth
               , intToWeekDay
               , seasonStats
#ifdef TEST
               , StrOp(..)
               , SeasonOp(..)
               , FlashOp(..)
               , makeFuzzy
               , picSeason
               , picDay
               , picMonthDay
               , picMonth
               , showMedia
               , showShutterSpeed
               , parseShutterSpeed
               , parseNumReal
               , parseNumDecimal
               , parseString
               , parseSymbol
#endif
               ) where

import           Control.Monad               (foldM, guard, when)
import           Data.Bifunctor
import           Data.List                   (nub, partition)
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (fromMaybe, isJust, isNothing,
                                              mapMaybe)
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Data.Text.Short             (ShortText)
import qualified Data.Text.Short             as TS
import           Data.Time.Calendar          (toGregorian)
import           Data.Time.Calendar.WeekDate (toWeekDate)
import           Data.Time.LocalTime
import           Formatting
import           Yesod                       (PathPiece (..))


import           AtomTypes
import           Exif
import           Repository
import           Repository.State

import           Types                       hiding (Event (..))
import           Types                       (eventKind, eventName,
                                              eventPeople)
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
            | TGenericEvent
            | TBirthday
            | TGetaway
            | TGrandVacation
            | TVacation
            | TWorkTrip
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
  OpLt :: (Num a, Ord a) => a -> NumOp a
  OpLe :: (Num a, Ord a) => a -> NumOp a
  OpGe :: (Num a, Ord a) => a -> NumOp a
  OpGt :: (Num a, Ord a) => a -> NumOp a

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
evalNum OpNa     = isNothing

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
          | FStop    (NumOp Double)
          | ShutterSpeed (NumOp Double)
          | Iso      (NumOp Integer)
          | FocalLength (NumOp Double)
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
          | Megapixels (NumOp Double)
          | Event StrOp       -- ^ Matches the name of the declared event
          -- | The next ones match the name or the people of a declared
          -- event of their kind (both getaways and grand vacations, for
          -- 'Vacation').
          | GenericEvent StrOp
          | Birthday StrOp
          | Getaway StrOp
          | GrandVacation StrOp
          | Vacation StrOp
          | WorkTrip StrOp
          | EventKind EventKindOp  -- ^ Matches the kind of the declared event
          -- Meta atoms below
          | And Atom Atom
          | Or  Atom Atom
          | Not Atom
          | All [Atom]
          | Any [Atom]
          | ConstTrue
          deriving (Show, Eq)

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
  }
symbolDef TProvince = SymbolDef
  { sdName       = "province"
  , sdPathPiece  = "provinces"
  , sdPlural     = "provinces"
  , sdHeading    = "Provinces"
  , sdFindsFiles = True
  }
symbolDef TCity = SymbolDef
  { sdName       = "city"
  , sdPathPiece  = "cities"
  , sdPlural     = "cities"
  , sdHeading    = "Cities"
  , sdFindsFiles = True
  }
symbolDef TLocation = SymbolDef
  { sdName       = "location"
  , sdPathPiece  = "locations"
  , sdPlural     = "locations"
  , sdHeading    = "Locations"
  , sdFindsFiles = True
  }
symbolDef TPerson = SymbolDef
  { sdName       = "person"
  , sdPathPiece  = "people"
  , sdPlural     = "people"
  , sdHeading    = "People"
  , sdFindsFiles = True
  }
symbolDef TKeyword = SymbolDef
  { sdName       = "keyword"
  , sdPathPiece  = "keywords"
  , sdPlural     = "keywords"
  , sdHeading    = "Keywords"
  , sdFindsFiles = True
  }
symbolDef TTitle = SymbolDef
  { sdName       = "title"
  , sdPathPiece  = "title"
  , sdPlural     = "image titles"
  , sdHeading    = "Image titles"
  , sdFindsFiles = True
  }
symbolDef TCaption = SymbolDef
  { sdName       = "caption"
  , sdPathPiece  = "caption"
  , sdPlural     = "image captions"
  , sdHeading    = "Image captions"
  , sdFindsFiles = True
  }
symbolDef TYear = SymbolDef
  { sdName       = "year"
  , sdPathPiece  = "years"
  , sdPlural     = "years"
  , sdHeading    = "Years"
  , sdFindsFiles = True
  }
symbolDef TSeason = SymbolDef
  { sdName       = "season"
  , sdPathPiece  = "seasons"
  , sdPlural     = "seasons"
  , sdHeading    = "Seasons"
  , sdFindsFiles = True
  }
symbolDef TMonth = SymbolDef
  { sdName       = "month"
  , sdPathPiece  = "months"
  , sdPlural     = "months"
  , sdHeading    = "Months"
  , sdFindsFiles = True
  }
symbolDef TDay = SymbolDef
  { sdName       = "day"
  , sdPathPiece  = "days"
  , sdPlural     = "days"
  , sdHeading    = "Days"
  , sdFindsFiles = True
  }
symbolDef TCamera = SymbolDef
  { sdName       = "camera"
  , sdPathPiece  = "cameras"
  , sdPlural     = "cameras"
  , sdHeading    = "Cameras"
  , sdFindsFiles = True
  }
symbolDef TLens = SymbolDef
  { sdName       = "lens"
  , sdPathPiece  = "lenses"
  , sdPlural     = "lenses"
  , sdHeading    = "Lenses"
  , sdFindsFiles = True
  }
symbolDef TFStop = SymbolDef
  { sdName       = "f-stop"
  , sdPathPiece  = "f-stops"
  , sdPlural     = "f-stops"
  , sdHeading    = "F-stops"
  , sdFindsFiles = True
  }
symbolDef TShutterSpeed = SymbolDef
  { sdName       = "shutter-speed"
  , sdPathPiece  = "shutter-speed"
  , sdPlural     = "shutter speeds"
  , sdHeading    = "Shutter speeds"
  , sdFindsFiles = True
  }
symbolDef TIso = SymbolDef
  { sdName       = "iso"
  , sdPathPiece  = "iso"
  , sdPlural     = "ISO values"
  , sdHeading    = "ISO values"
  , sdFindsFiles = True
  }
symbolDef TFocalLength = SymbolDef
  { sdName       = "focal-length"
  , sdPathPiece  = "focal-length"
  , sdPlural     = "focal lengths"
  , sdHeading    = "Focal lengths"
  , sdFindsFiles = True
  }
symbolDef TProblem = SymbolDef
  { sdName       = "problem"
  , sdPathPiece  = "problems"
  , sdPlural     = "problems"
  , sdHeading    = "Problems"
  , sdFindsFiles = True
  }
symbolDef TType = SymbolDef
  { sdName       = "type"
  , sdPathPiece  = "types"
  , sdPlural     = "types"
  , sdHeading    = "Types"
  , sdFindsFiles = True
  }
symbolDef TFolder = SymbolDef
  { sdName       = "folder"
  , sdPathPiece  = "folders"
  , sdPlural     = "folders"
  , sdHeading    = "Folders"
  , sdFindsFiles = True
  }
symbolDef TFileName = SymbolDef
  { sdName       = "filename"
  , sdPathPiece  = "filenames"
  , sdPlural     = "filenames"
  , sdHeading    = "File names"
  , sdFindsFiles = True
  }
symbolDef TStatus = SymbolDef
  { sdName       = "status"
  , sdPathPiece  = "image-status"
  , sdPlural     = "image statuses"
  , sdHeading    = "Image status"
  , sdFindsFiles = True
  }
symbolDef TFClass = SymbolDef
  { sdName       = "folder-class"
  , sdPathPiece  = "folder-class"
  , sdPlural     = "folder classes"
  , sdHeading    = "Folder class"
  , sdFindsFiles = False
  }
symbolDef TRating = SymbolDef
  { sdName       = "rating"
  , sdPathPiece  = "rating"
  , sdPlural     = "ratings"
  , sdHeading    = "Image ratings"
  , sdFindsFiles = True
  }
symbolDef TPplCnt = SymbolDef
  { sdName       = "people-count"
  , sdPathPiece  = "people-count"
  , sdPlural     = "people count"
  , sdHeading    = "People count"
  , sdFindsFiles = True
  }
symbolDef TKwdCnt = SymbolDef
  { sdName       = "keyword-count"
  , sdPathPiece  = "keyword-count"
  , sdPlural     = "keyword count"
  , sdHeading    = "Keyword count"
  , sdFindsFiles = True
  }
symbolDef TFlashSrc = SymbolDef
  { sdName       = "flash-source"
  , sdPathPiece  = "flash-source"
  , sdPlural     = "flash source"
  , sdHeading    = "Flash source"
  , sdFindsFiles = True
  }
symbolDef TFlashMode = SymbolDef
  { sdName       = "flash-mode"
  , sdPathPiece  = "flash-mode"
  , sdPlural     = "flash mode"
  , sdHeading    = "Flash information"
  , sdFindsFiles = True
  }
symbolDef TMegapixels = SymbolDef
  { sdName       = "megapixels"
  , sdPathPiece  = "megapixels"
  , sdPlural     = "image megapixels"
  , sdHeading    = "Megapixels"
  , sdFindsFiles = True
  }
symbolDef TEvent = SymbolDef
  { sdName       = "event"
  , sdPathPiece  = "event"
  , sdPlural     = "events"
  , sdHeading    = "Events"
  , sdFindsFiles = False
  }
symbolDef TGenericEvent = SymbolDef
  { sdName       = "generic-event"
  , sdPathPiece  = "generic-event"
  , sdPlural     = "generic events"
  , sdHeading    = "Events"
  , sdFindsFiles = False
  }
symbolDef TBirthday = SymbolDef
  { sdName       = "birthday"
  , sdPathPiece  = "birthday"
  , sdPlural     = "birthdays"
  , sdHeading    = "Birthdays"
  , sdFindsFiles = False
  }
symbolDef TGetaway = SymbolDef
  { sdName       = "getaway"
  , sdPathPiece  = "getaway"
  , sdPlural     = "getaways"
  , sdHeading    = "Getaways"
  , sdFindsFiles = False
  }
symbolDef TGrandVacation = SymbolDef
  { sdName       = "grand-vacation"
  , sdPathPiece  = "grandvacation"
  , sdPlural     = "grand vacations"
  , sdHeading    = "Grand vacations"
  , sdFindsFiles = False
  }
symbolDef TVacation = SymbolDef
  { sdName       = "vacation"
  , sdPathPiece  = "vacation"
  , sdPlural     = "vacations"
  , sdHeading    = "All vacations"
  , sdFindsFiles = False
  }
symbolDef TWorkTrip = SymbolDef
  { sdName       = "work-trip"
  , sdPathPiece  = "worktrip"
  , sdPlural     = "work trips"
  , sdHeading    = "Work trips"
  , sdFindsFiles = False
  }
symbolDef TEventKind = SymbolDef
  { sdName       = "event-kind"
  , sdPathPiece  = "event-kind"
  , sdPlural     = "event types"
  , sdHeading    = "Event types"
  , sdFindsFiles = False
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
-- folders. 'atomFindsFiles', which answers this for a whole search,
-- doesn't read it from here: it has its own list of atoms.
symbolFindsFiles :: Symbol -> Bool
symbolFindsFiles = sdFindsFiles . symbolDef

-- | Builds the atom for a missing value of the given symbol, if any.
--
-- Some symbols (e.g. a folder) always have a value, so they have no
-- such atom, and a search for them (e.g. with @no-folder@) is invalid.
buildMissingAtom :: Symbol -> Maybe Atom
buildMissingAtom s =
  case s of
    TCountry       -> Just $ Country   OpMissing
    TProvince      -> Just $ Province  OpMissing
    TCity          -> Just $ City      OpMissing
    TLocation      -> Just $ Location  OpMissing
    TPerson        -> Just $ Person    OpMissing
    TKeyword       -> Just $ Keyword   OpMissing
    TTitle         -> Just $ Title     OpMissing
    TCaption       -> Just $ Caption   OpMissing
    TYear          -> Just $ Year      OpNa
    TSeason        -> Just $ Season    SeasonUnknown
    TMonth         -> Just $ Month     MonthUnknown
    TDay           -> Just $ Day       DayUnknown
    TCamera        -> Just $ Camera    OpMissing
    TLens          -> Just $ Lens      OpMissing
    TFStop         -> Just $ FStop     OpNa
    TShutterSpeed  -> Just $ ShutterSpeed OpNa
    TIso           -> Just $ Iso       OpNa
    TFocalLength   -> Just $ FocalLength OpNa
    TProblem       -> Just $ Problem   OpMissing
    TType          -> Just $ Type      MediaUnknown
    TRating        -> Just $ Rating    OpNa
    TFlashSrc      -> Just $ FlashSrc  FlashUnknown
    TFlashMode     -> Just $ FlashMode OpMissing
    TMegapixels    -> Just $ Megapixels OpNa
    TEvent         -> Just $ Event OpMissing
    TGenericEvent  -> Just $ Indexer.GenericEvent OpMissing
    TBirthday      -> Just $ Birthday OpMissing
    TGetaway       -> Just $ Getaway OpMissing
    TGrandVacation -> Just $ GrandVacation OpMissing
    TVacation      -> Just $ Vacation OpMissing
    TWorkTrip      -> Just $ WorkTrip OpMissing
    TEventKind     -> Just $ EventKind EKNoEvent
    -- These always have a value.
    TFolder        -> Nothing
    TFileName      -> Nothing
    TStatus        -> Nothing
    TFClass        -> Nothing
    TPplCnt        -> Nothing
    TKwdCnt        -> Nothing

parseAtom :: Text -> Text -> Maybe Atom
parseAtom (Text.splitAt 3 -> ("no-", v)) _ =
  parseSymbol v >>= buildMissingAtom

parseAtom a v = do
  s <- parseSymbol a
  let dec = parseNumDecimal v
      intDec = parseNumDecimal v
      double = parseNumReal v
      str = parseString v
      typ = parseType v
      sta = parseImageStatus v
      ekind = parseEventKind v
  case s of
    TCountry       -> Country      <$> str
    TProvince      -> Province     <$> str
    TCity          -> City         <$> str
    TLocation      -> Location     <$> str
    TPerson        -> Person       <$> str
    TKeyword       -> Keyword      <$> str
    TTitle         -> Title        <$> str
    TCaption       -> Caption      <$> str
    TYear          -> Year         <$> dec
    TSeason        -> Season       <$> parseSeason v
    TMonth         -> Month        <$> parseMonth v
    TDay           -> Day          <$> parseDay v
    TCamera        -> Camera       <$> str
    TLens          -> Lens         <$> str
    TFStop         -> FStop        <$> double
    TShutterSpeed  -> ShutterSpeed <$> parseShutterSpeed v
    TIso           -> Iso          <$> parseNumDecimal v
    TFocalLength   -> FocalLength  <$> double
    TProblem       -> Problem      <$> str
    TType          -> Type         <$> typ
    TFolder        -> Folder       <$> str
    TFileName      -> FileName     <$> str
    TStatus        -> Status       <$> sta
    TFClass        -> FClass       <$> parseFolderClass v
    TRating        -> Rating       <$> intDec
    TPplCnt        -> PplCnt       <$> intDec
    TKwdCnt        -> KwdCnt       <$> intDec
    TFlashSrc      -> FlashSrc     <$> parseFlash v
    TFlashMode     -> FlashMode    <$> str
    TMegapixels    -> Megapixels   <$> double
    TEvent         -> Event        <$> str
    TGenericEvent  -> Indexer.GenericEvent <$> str
    TBirthday      -> Birthday     <$> str
    TGetaway       -> Getaway      <$> str
    TGrandVacation -> GrandVacation <$> str
    TVacation      -> Vacation     <$> str
    TWorkTrip      -> WorkTrip     <$> str
    TEventKind     -> EventKind    <$> ekind

quickSearch :: Symbol -> Text -> Maybe Atom
quickSearch s v =
  case s of
    TCountry       -> fuzzer Country
    TProvince      -> fuzzer Province
    TCity          -> fuzzer City
    TLocation      -> fuzzer Location
    TPerson        -> fuzzer Person
    TKeyword       -> fuzzer Keyword
    TTitle         -> fuzzer Title
    TCaption       -> fuzzer Caption
    TCamera        -> fuzzer Camera
    TLens          -> fuzzer Lens
    TFStop         -> FStop  <$> real
    TShutterSpeed  -> ShutterSpeed  <$> parseShutterSpeed v
    TIso           -> Iso    <$> parseNumDecimal v
    TFocalLength   -> FocalLength <$> real
    TProblem       -> fuzzer Problem
    TYear          -> Year   <$> parseNumDecimal v
    TSeason        -> Season <$> parseSeason v
    TMonth         -> Month  <$> parseMonth v
    TDay           -> Day    <$> parseDay v
    TType          -> Type   <$> parseType v
    TFolder        -> fuzzer Folder
    TFileName      -> fuzzer FileName
    TStatus        -> Status <$> parseImageStatus v
    TFClass        -> FClass <$> parseFolderClass v
    TRating        -> Rating <$> dec
    TPplCnt        -> PplCnt <$> dec
    TKwdCnt        -> KwdCnt <$> dec
    TFlashSrc      -> FlashSrc <$> parseFlash v
    TFlashMode     -> fuzzer FlashMode
    TMegapixels    -> Megapixels <$> real
    TEvent         -> fuzzer Event
    TGenericEvent  -> fuzzer Indexer.GenericEvent
    TBirthday      -> fuzzer Birthday
    TGetaway       -> fuzzer Getaway
    TGrandVacation -> fuzzer GrandVacation
    TVacation      -> fuzzer Vacation
    TWorkTrip      -> fuzzer WorkTrip
    TEventKind     -> EventKind <$> parseEventKind v
  where f = makeFuzzy v
        fuzzer c = Just . c . OpFuzzy $ f
        dec = parseNumDecimal v
        real = parseNumReal v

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
atomDescription (FStop OpNa)           = "without aperture information"

atomDescription (ShutterSpeed (OpEq speed))   = "shot with a shutter speed of " <> showShutterSpeed speed
atomDescription (ShutterSpeed (OpNe speed))   = "shot with shutter speed different fro " <> showShutterSpeed speed
atomDescription (ShutterSpeed (OpLt speed))   = "shot with a shutter speed faster than " <> showShutterSpeed speed
atomDescription (ShutterSpeed (OpLe speed))   = "shot with a shutter speed of " <> showShutterSpeed speed <> " or faster"
atomDescription (ShutterSpeed (OpGe speed))   = "shot with a shutter speed of " <> showShutterSpeed speed <> " or slower"
atomDescription (ShutterSpeed (OpGt speed))   = "shot with a shutter speed slower than " <> showShutterSpeed speed
atomDescription (ShutterSpeed OpNa)           = "without shutter speed information"

atomDescription (Iso (OpEq iso))   = "shot with an ISO of " <> toText iso
atomDescription (Iso (OpNe iso))   = "shot with an ISO different than " <> toText iso
atomDescription (Iso (OpLt iso))   = "shot with an ISO lower than " <> toText iso
atomDescription (Iso (OpLe iso))   = "shot with an ISO of " <> toText iso <> " or lower"
atomDescription (Iso (OpGe iso))   = "shot with an ISO of " <> toText iso <> " or higher"
atomDescription (Iso (OpGt iso))   = "shot with an ISO greater than " <> toText iso
atomDescription (Iso OpNa)           = "without ISO information"

atomDescription (FocalLength (OpEq fstop))   = "shot at a focal length of " <> toText fstop <> "mm"
atomDescription (FocalLength (OpNe fstop))   = "shot at a focal length different from " <> toText fstop <> "mm"
atomDescription (FocalLength (OpLt fstop))   = "shot at a focal length shorter than " <> toText fstop <> "mm"
atomDescription (FocalLength (OpLe fstop))   = "shot at a focal length of " <> toText fstop <> "mm or shorter"
atomDescription (FocalLength (OpGe fstop))   = "shot at a focal length of " <> toText fstop <> "mm or longer"
atomDescription (FocalLength (OpGt fstop))   = "shot at a focal length greater than " <> toText fstop <> "mm"
atomDescription (FocalLength OpNa)           = "without focal length information"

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

atomDescription (PplCnt v)             = describeNumHaving "people" v
atomDescription (KwdCnt v)             = describeNumHaving "keywords" v

atomDescription (FlashSrc v)           = formatFlashSource v

atomDescription (FlashMode mode)       = describeStr "flash mode" mode

atomDescription (Megapixels (OpEq megapixels))   = "with a megapixel count of " <> toText megapixels
atomDescription (Megapixels (OpNe megapixels))   = "with a megapixel count different from " <> toText megapixels
atomDescription (Megapixels (OpLt megapixels))   = "with a megapixel count less than " <> toText megapixels
atomDescription (Megapixels (OpLe megapixels))   = "with a megapixel count of at most " <> toText megapixels
atomDescription (Megapixels (OpGe megapixels))   = "with a megapixel count of at least " <> toText megapixels
atomDescription (Megapixels (OpGt megapixels))   = "with a megapixel count of more than" <> toText megapixels
atomDescription (Megapixels OpNa)                = "with an unknown megapixel count"

atomDescription (Event name) = describeStr "event" name
atomDescription (Indexer.GenericEvent name) = describeStr "generic event" name
atomDescription (Birthday   (OpEqual who)) =
  case who of
    "" -> "matches all birthdays"
    p  -> "matches birthdays celebrating " <> formatPerson False p
atomDescription (Birthday (OpFuzzy (FuzzyText t))) | t == TS.empty =
  "matches all birthdays"
atomDescription (Birthday (OpFuzzy v)) =
  "celebrating a person named like " <> unFuzzyToText v
atomDescription (Birthday OpMissing)   = "not a birthday event"
atomDescription (Getaway name) = describeStr "getaway" name
atomDescription (GrandVacation name) = describeStr "grand vacation" name
atomDescription (Vacation name) = describeStr "vacation" name
atomDescription (WorkTrip name) = describeStr "work trip" name

atomDescription (EventKind EKGeneric)         = "is a generic event"
atomDescription (EventKind EKBirthday)        = "is a birthday event"
atomDescription (EventKind EKGetaway)         = "is a getaway event"
atomDescription (EventKind EKGrandVacation)   = "is a grand vacation event"
atomDescription (EventKind EKWorkTrip)        = "is a work trip event"
atomDescription (EventKind EKNoEvent)         = "has no declared event"

atomDescription (And (Month m) (Day (MonthDay d))) = formatDayOfTheMonth d m
atomDescription (And (Day (MonthDay d)) (Month m)) = formatDayOfTheMonth d m

atomDescription (And a b) =
  mconcat [ "("
          , atomDescription a
          , " and "
          , atomDescription b
          , ")"
          ]

atomDescription (Or a b) =
  mconcat [ "("
          , atomDescription a
          , " or "
          , atomDescription b
          , ")"
          ]
atomDescription (Not a)  = "(not " <> atomDescription a <> ")"
atomDescription (All as) = "(all of: " <> Text.intercalate ", " (map atomDescription as) <> ")"
atomDescription (Any as) = "(any of: " <> Text.intercalate ", " (map atomDescription as) <> ")"
atomDescription ConstTrue = "any and all pictures"

-- | Set search function for either membership or null set checking.
setSearch :: StrOp -> Set ShortText -> Bool
setSearch OpMissing = Set.null
setSearch (OpEqual v) = (v `Set.member`)
setSearch (OpFuzzy f) =
  Set.foldr' (\a v -> v || fuzzyMatch f a) False

-- | NameStats search function for either membership or null set checking.
nameStatsSearch :: StrOp -> NameStats ShortText -> Bool
nameStatsSearch OpMissing =
  maybe False (> 0) . (Nothing `Map.lookup`)
nameStatsSearch (OpEqual v) =
  maybe False (> 0) . (Just v `Map.lookup`)
nameStatsSearch (OpFuzzy f) =
  Map.foldrWithKey' (\k v a ->
                       let found = maybe False (fuzzyMatch f) k && v > 0
                       in found || a) False

-- | NameStats search function for numeric values.
numStatsSearch :: (Ord a) => NumOp a -> NameStats a -> Bool
numStatsSearch OpNa m =
  maybe False (> 0) (Nothing `Map.lookup` m)
numStatsSearch (OpEq v) m =
  maybe False (> 0) (Just v `Map.lookup` m)
numStatsSearch (OpNe v) m =
  Map.foldrWithKey' (\k count acc ->
                      acc || (isJust k && k /= Just v && count > 0))
                    False m
numStatsSearch (OpLt v) m =
  Map.foldrWithKey' (\k count acc ->
                      acc || (maybe False (< v) k && count > 0))
                    False m
numStatsSearch (OpLe v) m =
  Map.foldrWithKey' (\k count acc ->
                      acc || (maybe False (<= v) k && count > 0))
                    False m
numStatsSearch (OpGe v) m =
  Map.foldrWithKey' (\k count acc ->
                      acc || (maybe False (>= v) k && count > 0))
                    False m
numStatsSearch (OpGt v) m =
  Map.foldrWithKey' (\k count acc ->
                      acc || (maybe False (> v) k && count > 0))
                    False m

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

desymbolizeStats :: NameStats SymbolizedItem -> NameStats ShortText
desymbolizeStats = Map.mapKeys (fmap deSymbolizeItem')

-- | Whether a folder's event is of the given kind, and its name or one
-- of its people matches.
matchEvent :: EventKind -> StrOp -> EventCuration -> Bool
matchEvent kind e = maybe False (\ev ->
  eventKind ev == kind &&
  (evalStr' e (eventName ev) || any (evalStr' e) (eventPeople ev))) . taggedEvent

-- TODO: implement better symbolized searches.
folderSearchFunction :: Atom -> PicDir -> Bool
folderSearchFunction (Country loc) =
  nameStatsSearch loc . desymbolizeStats . gExifCountries . pdExif

folderSearchFunction (Province loc) =
  nameStatsSearch loc . desymbolizeStats . gExifProvinces . pdExif

folderSearchFunction (City loc) =
  nameStatsSearch loc . desymbolizeStats . gExifCities . pdExif

folderSearchFunction (Location loc) =
  nameStatsSearch loc . desymbolizeStats . gExifLocations . pdExif

folderSearchFunction (Person who) =
  nameStatsSearch who . desymbolizeStats . gExifPeople . pdExif

folderSearchFunction (Keyword k) =
  nameStatsSearch k . desymbolizeStats . gExifKeywords . pdExif

folderSearchFunction (Title t) =
  nameStatsSearch t . desymbolizeStats . gExifTitles . pdExif

folderSearchFunction (Caption c) =
  nameStatsSearch c . desymbolizeStats . gExifCaptions . pdExif

-- Note: year is special because year is both property of an image and
-- (potentially different) property of a folder. So eithe the folder
-- year matches, or it contains images that match.
folderSearchFunction a@(Year y) =
  \p -> evalNum y (pdYear p) ||
        imagesMatchAtom a (pdImages p)

folderSearchFunction a@(Season _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(Month _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(Day _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (Camera c) =
  nameStatsSearch c . desymbolizeStats . gExifCameras . pdExif

folderSearchFunction (Lens l) =
  nameStatsSearch l . desymbolizeStats . gExifLenses . pdExif

folderSearchFunction a@(FStop _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(ShutterSpeed _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(Iso _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(FocalLength _) =
  imagesMatchAtom a . pdImages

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

-- TODO: make status smarter based on folder class?
folderSearchFunction a@(Status _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (FClass c) =
  (== c) . folderClass

folderSearchFunction a@(Rating _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(PplCnt _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(KwdCnt _) =
  imagesMatchAtom a . pdImages

folderSearchFunction a@(FlashSrc _) =
  imagesMatchAtom a . pdImages

folderSearchFunction (FlashMode m) =
  nameStatsSearch m . desymbolizeStats . gExifFlashMode . pdExif

folderSearchFunction (Megapixels m) =
  numStatsSearch m . gExifMegapixels . pdExif

folderSearchFunction (Event e) =  evalStr e . fmap eventName . taggedEvent . pdEvent
folderSearchFunction (Indexer.GenericEvent e) = matchEvent Types.GenericEvent e . pdEvent
folderSearchFunction (Birthday e) = matchEvent BirthdayEvent e . pdEvent
folderSearchFunction (Getaway e) = matchEvent GetawayEvent e . pdEvent
folderSearchFunction (GrandVacation e) = matchEvent GrandVacationEvent e . pdEvent
folderSearchFunction (Vacation e) = \dir ->
  matchEvent GetawayEvent e (pdEvent dir) || matchEvent GrandVacationEvent e (pdEvent dir)
folderSearchFunction (WorkTrip e) = matchEvent WorkTripEvent e . pdEvent
folderSearchFunction (EventKind e) = (== e) . extractEventType . pdEvent

-- Generic ops below

folderSearchFunction (And a b) = \p ->
  folderSearchFunction a p &&
  folderSearchFunction b p

folderSearchFunction (Or a b) = \p ->
  folderSearchFunction a p ||
  folderSearchFunction b p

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
  setSearch who . Set.map deSymbolizeItem' . exifPeople . imgExif

imageSearchFunction (Keyword keyword) =
  setSearch keyword . Set.map deSymbolizeItem' . exifKeywords . imgExif

imageSearchFunction (Title t) =
  evalStr t . maybeDesymbolizeItem' . exifTitle . imgExif

imageSearchFunction (Caption c) =
  evalStr c . maybeDesymbolizeItem' . exifCaption . imgExif

imageSearchFunction (Year year) =
  evalNum year . imageYear

imageSearchFunction (Season SeasonUnknown) =
  isNothing . picSeason

imageSearchFunction (Season s) =
  (== Just s) . picSeason

imageSearchFunction (Month MonthUnknown) =
  isNothing . picMonth

imageSearchFunction (Month m) =
  (== Just m) . picMonth

imageSearchFunction (Day DayUnknown) =
  isNothing . picMonthDay

imageSearchFunction (Day md@(MonthDay _)) =
  (== Just md) . picMonthDay

imageSearchFunction (Day Weekday) = \img ->
  (== Just Weekday) $ weekdayToEnd <$> picDay img
imageSearchFunction (Day Weekend) = \img ->
  (== Just Weekend) $ weekdayToEnd <$> picDay img

imageSearchFunction (Day d) =
  (== Just d) . picDay

imageSearchFunction (Camera camera) =
  evalStr camera . (maybeDesymbolizeItem' . exifCamera . imgExif)

imageSearchFunction (Lens lens) =
  \img ->
    (evalStr lens . Just . deSymbolizeItem' . liName . exifLens . imgExif) img ||
    (evalStr lens . Just . deSymbolizeItem' . liSpec . exifLens . imgExif) img

imageSearchFunction (FStop f) =
  evalNum f . exifAperture . imgExif

imageSearchFunction (ShutterSpeed f) =
  evalNum f . exifSSpeedVal . imgExif

imageSearchFunction (Iso f) =
  evalNum f . exifISO . imgExif

imageSearchFunction (FocalLength f) =
  evalNum f . exifFocalLength . imgExif

imageSearchFunction (Problem who) =
  setSearch who . imgProblems

imageSearchFunction (Type t) =
  (== t) . imgType

imageSearchFunction (Folder p) =
  evalStr p . Just . imgParent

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
  evalNum m . exifMegapixels . imgExif

-- Not implemented yet, see docs/todo.md.
imageSearchFunction (Event _) = const False
imageSearchFunction (Indexer.GenericEvent _) = const False
imageSearchFunction (Birthday _) = const False
imageSearchFunction (Getaway _) = const False
imageSearchFunction (GrandVacation _) = const False
imageSearchFunction (Vacation _) = const False
imageSearchFunction (WorkTrip _) = const False
imageSearchFunction (EventKind _) = const False

-- Generic ops below

imageSearchFunction (And a b) = \img ->
  imageSearchFunction a img &&
  imageSearchFunction b img

imageSearchFunction (Or a b) = \img ->
  imageSearchFunction a img ||
  imageSearchFunction b img

imageSearchFunction (Not a) =
  not . imageSearchFunction a

imageSearchFunction (All as) = \img ->
  all (`imageSearchFunction` img) as

imageSearchFunction (Any as) = \img ->
  any (`imageSearchFunction` img) as

imageSearchFunction ConstTrue = const True

-- | The symbols that an atom searches by, including those of its
-- sub-atoms, in order and possibly repeated.
atomSymbols :: Atom -> [Symbol]
atomSymbols (Country _)      = [TCountry]
atomSymbols (Province _)     = [TProvince]
atomSymbols (City _)         = [TCity]
atomSymbols (Location _)     = [TLocation]
atomSymbols (Person _)       = [TPerson]
atomSymbols (Keyword _)      = [TKeyword]
atomSymbols (Title _)        = [TTitle]
atomSymbols (Caption _)      = [TCaption]
atomSymbols (Year _)         = [TYear]
atomSymbols (Season _)       = [TSeason]
atomSymbols (Month _)        = [TMonth]
atomSymbols (Day _)          = [TDay]
atomSymbols (Camera _)       = [TCamera]
atomSymbols (Lens _)         = [TLens]
atomSymbols (FStop _)        = [TFStop]
atomSymbols (ShutterSpeed _) = [TShutterSpeed]
atomSymbols (Iso _)          = [TIso]
atomSymbols (FocalLength _)  = [TFocalLength]
atomSymbols (Problem _)      = [TProblem]
atomSymbols (Type _)         = [TType]
atomSymbols (Folder _)       = [TFolder]
atomSymbols (FileName _)     = [TFileName]
atomSymbols (Status _)       = [TStatus]
atomSymbols (FClass _)       = [TFClass]
atomSymbols (Rating _)       = [TRating]
atomSymbols (PplCnt _)       = [TPplCnt]
atomSymbols (KwdCnt _)       = [TKwdCnt]
atomSymbols (FlashSrc _)     = [TFlashSrc]
atomSymbols (FlashMode _)    = [TFlashMode]
atomSymbols (Megapixels _)   = [TMegapixels]
atomSymbols (Event _)        = [TEvent]
atomSymbols (Indexer.GenericEvent _) = [TGenericEvent]
atomSymbols (Birthday _)     = [TBirthday]
atomSymbols (Getaway _)      = [TGetaway]
atomSymbols (GrandVacation _) = [TGrandVacation]
atomSymbols (Vacation _)     = [TVacation]
atomSymbols (WorkTrip _)     = [TWorkTrip]
atomSymbols (EventKind _)    = [TEventKind]
atomSymbols (And a b)        = atomSymbols a ++ atomSymbols b
atomSymbols (Or a b)         = atomSymbols a ++ atomSymbols b
atomSymbols (Not a)          = atomSymbols a
atomSymbols (All as)         = concatMap atomSymbols as
atomSymbols (Any as)         = concatMap atomSymbols as
atomSymbols ConstTrue        = []

-- | Computes whether a given atom can ever find files.
atomFindsFiles :: Atom -> Bool
atomFindsFiles (Event _)           = False
atomFindsFiles (Birthday _)        = False
atomFindsFiles (Getaway _)         = False
atomFindsFiles (GrandVacation _)   = False
atomFindsFiles (Vacation _)        = False
atomFindsFiles (WorkTrip _)        = False
atomFindsFiles (EventKind _)       = False
atomFindsFiles (FClass _)          = False
atomFindsFiles (Type MediaUnknown) = False
atomFindsFiles (And a b)           = atomFindsFiles a && atomFindsFiles b
atomFindsFiles (Or a b)            = atomFindsFiles a || atomFindsFiles b
atomFindsFiles (Not a)             = atomFindsFiles a
atomFindsFiles (All as)            = all atomFindsFiles as
atomFindsFiles (Any as)            = any atomFindsFiles as
atomFindsFiles ConstTrue           = True
atomFindsFiles _                   = True

-- Actual key value, representation for display, and count.
type AtomStats = [(Maybe Text, Maybe Text, Integer)]

-- | Builds 'AtomStats' from a 'NameStats' map using separate formatters
--   for: the raw key (used in URLs/params) and the display representation
--   (used in UI). Missing values are preserved as 'Nothing'.
gaBuilder :: (a -> Text) -> (a -> Text) -> NameStats a -> AtomStats
gaBuilder keyfn reprfn =
  map (\(k, v) -> (keyfn <$> k, reprfn <$> k, v)) . Map.toList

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
getAtoms TFStop        = gaBuilder (sformat shortest) (sformat ("f/" % shortest)) . apertureStats
getAtoms TShutterSpeed = gaBuilder toText showShutterSpeed . shutterSpeedStats
getAtoms TIso          = gaBuilder (sformat int) (sformat ("ISO " % int)) . isoStats
getAtoms TFocalLength  = fancyTextBuilder (sformat (shortest % "mm")) . focalLengthStats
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
getAtoms TRating       = toTextBuilder . ratingStats
getAtoms TPplCnt       = gaBuilder (sformat int) (formatZeroOneMore "person" "people") . gExifPeopleCnt . repoExif
getAtoms TKwdCnt       = gaBuilder (sformat int) (formatZeroOneMore "keyword" "keywords") . gExifKwdCnt . repoExif
getAtoms TFlashSrc     = gaBuilder showFlash formatFlashSource . flashStats
getAtoms TFlashMode    = symBuilder . gExifFlashMode . repoExif
getAtoms TMegapixels   = fancyTextBuilder (sformat (shortest % " MP")) . gExifMegapixels . repoExif
-- Not implemented yet, see docs/todo.md.
getAtoms TEvent = const []
getAtoms TGenericEvent = const []
getAtoms TBirthday = const []
getAtoms TGetaway = const []
getAtoms TGrandVacation = const []
getAtoms TVacation = const []
getAtoms TWorkTrip = const []
getAtoms TEventKind = gaBuilder showEventKind showEventKind . eventKindStats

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

eventKindStats :: Repository -> NameStats EventKindOp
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

-- | Computes year statistics.
yearStats :: Repository -> NameStats Integer
yearStats = computePicStats $ \i -> [imageYear i]

-- | Season statistics.
seasonStats :: Repository -> NameStats SeasonOp
seasonStats = computePicStats $ \i -> [picSeason i]

-- | Month statistics.
monthStats :: Repository -> NameStats MonthOp
monthStats = computePicStats $ \i -> [picMonth i]

apertureStats :: Repository -> NameStats Double
apertureStats = computePicStats $ \i ->
  [exifAperture (imgExif i)]

shutterSpeedStats :: Repository -> NameStats Double
shutterSpeedStats = computePicStats $ \i ->
  [exifSSpeedVal (imgExif i)]

isoStats :: Repository -> NameStats Integer
isoStats = computePicStats $ \i ->
  [exifISO (imgExif i)]

focalLengthStats :: Repository -> NameStats Double
focalLengthStats = computePicStats $ \i ->
  [exifFocalLength (imgExif i)]

-- | Day statistics.
dayStats :: Repository -> NameStats DayOp
dayStats =
  computePicStats (\pic -> let d = picDay pic
                               wd = weekdayToEnd <$> d
                               md = picMonthDay pic
                           in [ d , wd , md ]
                  )
-- | Rating statistics.
ratingStats :: Repository -> NameStats Int
ratingStats = computePicStats $ (:[]) . exifRating . imgExif

-- | Flash statistics.
flashStats :: Repository -> NameStats FlashOp
flashStats = computePicStats $ \i ->
  map Just $
  case fiSource . exifFlashInfo . imgExif $ i of
    Just FlashSourceNone     -> [FlashNone]
    Just FlashSourceInternal -> [FlashInternal, FlashAny]
    Just FlashSourceExternal -> [FlashExternal, FlashAny]
    Nothing                  -> [FlashUnknown]

-- | Computes the weekday of a picture.
picDay :: Image -> Maybe DayOp
picDay img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, _, wd) = toWeekDate $ localDay d
  intToWeekDay wd

-- | Computes the month-day of a picture.
picMonthDay :: Image -> Maybe DayOp
picMonthDay img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, _, md) = toGregorian $ localDay d
  return $ MonthDay md

-- | Returns the month of a picture.
picMonth :: Image -> Maybe MonthOp
picMonth img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, m, _) = toGregorian $ localDay d
  intToMonth m

-- | Returns the season of a picture.
picSeason :: Image -> Maybe SeasonOp
picSeason img = picMonth img >>= monthToSeason

-- | Builder for all atom.
--
-- Builds an 'All' atom, with special casing for small values:
-- * no sense in over-wrapping a single value.
-- * x and y is better (cleaner) than All [x, y].
-- * no child atoms means a ConstTrue atom.
allAtom :: [Atom] -> Atom
allAtom = go . nub
  where go []     = ConstTrue
        go [x]    = x
        go [x, y] = And x y -- 'x and y' is better than 'all of [x, y]'.
        go xs     = All xs  -- and normal wrapping.

-- | Builder for any atom.
--
-- Builds an 'Any' atom, with special casing for small values. See
-- 'allAtom' for explanations.
anyAtom :: [Atom] -> Atom
anyAtom = go . nub
  where go [x]    = x
        go [x, y] = Or x y
        go xs     = Any xs

-- | Helper that applies a "pop N from stack and build atom" function
-- to the stack.
--
-- Useful for any/all to correctly pop the required amount of items
-- from the stack, and not all.
anyAllParser :: ([Atom] -> Atom) -> [Atom] -> Int -> Either Text [Atom]
anyAllParser _ _ count | count < 0 =
  Left $ sformat ("Invalid number of items to combine (must not be negative): " % int) count
anyAllParser fn stack count =
  let (selected, remaining) = splitAt count stack
  in if length selected < count
     then Left $ sformat ("Failed to pop " % int % " items from the stack " % shown) count stack
     else Right $ fn selected:remaining

rpnParser :: [Atom] -> (Text, Text) -> Either Text [Atom]
rpnParser (x:y:ys) ("and",_) = Right $ And x y:ys
rpnParser (x:y:ys) ("or",_) = Right $ Or x y:ys
rpnParser (x:xs) ("not", _) =
  let a = case x of
            Not y -> y
            _     -> Not x
  in Right $ a:xs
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

numParser :: (Num a, Ord a) => (Text -> Either Text a) -> Text -> Maybe (NumOp a)
numParser parser (Text.span (`Set.member` numPrefixes) -> (prefix, v)) =
  case prefix of
    "="  -> OpEq <$> v'
    "/=" -> OpNe <$> v'
    "!=" -> OpNe <$> v'
    "≠"  -> OpNe <$> v'
    ""   -> OpEq <$> v'
    "<"  -> OpLt <$> v'
    "<=" -> OpLe <$> v'
    "≤"  -> OpLe <$> v'
    ">=" -> OpGe <$> v'
    "≥"  -> OpGe <$> v'
    ">"  -> OpGt <$> v'
    _    -> Nothing
  where v' = either (const Nothing) Just . parser $ v

parseNumDecimal :: (Integral a) => Text -> Maybe (NumOp a)
parseNumDecimal = numParser parseDecimal

parseNumReal :: Text -> Maybe (NumOp Double)
parseNumReal = numParser parseReal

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

stripSuf :: Text -> Text -> Text
stripSuf v suf = fromMaybe v (Text.stripSuffix suf v)

parseShutterSpeedPlain :: Text -> Either Text Double
parseShutterSpeedPlain (Text.stripPrefix "1/" -> Just v) = (1/) <$> parseReal (stripSuf v "s")
parseShutterSpeedPlain v                                 = parseReal (stripSuf v "s")

parseShutterSpeed :: Text -> Maybe (NumOp Double)
parseShutterSpeed = numParser parseShutterSpeedPlain

showShutterSpeed :: Double -> Text
showShutterSpeed v
  | v >= 1 = sformat (shortest % "s") v
  | otherwise = sformat ("1/" % fixed 0 % "s") (1/v)

-- | Parses search parameters into one atom, combining the atoms in
-- their stack's order (see 'parseAtomStack').
parseAtomParams :: [(Text, Text)] -> Either Text Atom
parseAtomParams = fmap allAtom . parseAtomStack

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

formatNo :: Text -> (Text, Text)
formatNo s = ("no-" <> s, "")

class OpParam a where
  opToParam :: Text -> a -> (Text, Text)

instance OpParam StrOp where
  opToParam s (OpEqual v) = (s, TS.toText v)
  opToParam s (OpFuzzy v) = (s, '~' `Text.cons` TS.toText (unFuzzy v))
  opToParam s OpMissing   = formatNo s

instance (ToText a) => OpParam (NumOp a) where
  opToParam s (OpEq v) = (s, toText v)
  opToParam s (OpNe v) = (s, "/=" <> toText v)
  opToParam s (OpLt v) = (s, '<' `Text.cons` toText v)
  opToParam s (OpLe v) = (s, "<=" <> toText v)
  opToParam s (OpGe v) = (s, ">=" <> toText v)
  opToParam s (OpGt v) = (s, '>' `Text.cons` toText v)
  opToParam s  OpNa    = formatNo s

instance OpParam MediaType where
  opToParam s = (s, ) . showMedia

instance OpParam ImageStatus where
  opToParam s = (s, ) . showImageStatus

instance OpParam FolderClass where
  opToParam s = (s, ) . showFolderClass

instance OpParam SeasonOp where
  opToParam s SeasonUnknown = formatNo s
  opToParam s v             = (s, showSeason v)

instance OpParam MonthOp where
  opToParam s MonthUnknown = formatNo s
  opToParam s v            = (s, showMonth v)

instance OpParam DayOp where
  opToParam s DayUnknown = formatNo s
  opToParam s v          = (s, showDay v)

instance OpParam FlashOp where
  -- TODO: is formatNo here correct?
  opToParam s FlashUnknown = formatNo s
  opToParam s v            = (s, showFlash v)

instance OpParam EventKindOp where
  opToParam s EKNoEvent = formatNo s
  opToParam s v         = (s, showEventKind v)

formatParam :: (OpParam a) => Symbol -> a -> (Text, Text)
formatParam s = opToParam (symbolName s)

atomToParams :: Atom -> [(Text, Text)]
atomToParams (Country  v)     = [formatParam TCountry      v]
atomToParams (Province v)     = [formatParam TProvince     v]
atomToParams (City     v)     = [formatParam TCity         v]
atomToParams (Location v)     = [formatParam TLocation     v]
atomToParams (Person   v)     = [formatParam TPerson       v]
atomToParams (Keyword  v)     = [formatParam TKeyword      v]
atomToParams (Title    v)     = [formatParam TTitle        v]
atomToParams (Caption  v)     = [formatParam TCaption      v]
atomToParams (Year     n)     = [formatParam TYear         n]
atomToParams (Season   s)     = [formatParam TSeason       s]
atomToParams (Month    m)     = [formatParam TMonth        m]
atomToParams (Day      d)     = [formatParam TDay          d]
atomToParams (Camera   v)     = [formatParam TCamera       v]
atomToParams (Lens     v)     = [formatParam TLens         v]
atomToParams (FStop    v)     = [formatParam TFStop        v]
atomToParams (ShutterSpeed v) = [formatParam TShutterSpeed v]
atomToParams (Iso      v)     = [formatParam TIso          v]
atomToParams (FocalLength v)  = [formatParam TFocalLength  v]
atomToParams (Problem  v)     = [formatParam TProblem      v]
atomToParams (Type     v)     = [formatParam TType         v]
atomToParams (Folder   v)     = [formatParam TFolder       v]
atomToParams (FileName v)     = [formatParam TFileName     v]
atomToParams (Status   v)     = [formatParam TStatus       v]
atomToParams (FClass   v)     = [formatParam TFClass       v]
atomToParams (Rating   v)     = [formatParam TRating       v]
atomToParams (PplCnt   v)     = [formatParam TPplCnt       v]
atomToParams (KwdCnt   v)     = [formatParam TKwdCnt       v]
atomToParams (FlashSrc v)     = [formatParam TFlashSrc     v]
atomToParams (FlashMode v)    = [formatParam TFlashMode    v]
atomToParams (Megapixels v)   = [formatParam TMegapixels   v]
atomToParams (Event v)        = [formatParam TEvent        v]
atomToParams (Indexer.GenericEvent v) = [formatParam TGenericEvent v]
atomToParams (Birthday v)     = [formatParam TBirthday     v]
atomToParams (Getaway  v)     = [formatParam TGetaway      v]
atomToParams (GrandVacation v) = [formatParam TGrandVacation v]
atomToParams (Vacation v)     = [formatParam TVacation     v]
atomToParams (WorkTrip v)     = [formatParam TWorkTrip     v]
atomToParams (EventKind v)    = [formatParam TEventKind    v]
atomToParams (And a b)        =
  concat [atomToParams a, atomToParams b, [("and", "")]]
atomToParams (Or a b)         =
  concat [atomToParams a, atomToParams b, [("or", "")]]
atomToParams (Not a)          =
  atomToParams a ++ [("not", "")]
atomToParams (All xs)         =
  concatMap atomToParams xs ++ [("all", sformat int $ length xs)]
atomToParams (Any xs)         =
  concatMap atomToParams xs ++ [("any", sformat int $ length xs)]
atomToParams ConstTrue        = atomToParams (All [])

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

-- | Whether the viewer shows an image of a folder as part of a
-- search: the image is among the search's results (see
-- 'buildImageMap') or, being a hidden component, is covered by a
-- composite image that is. Meant to be applied to the atom and the
-- folder once, and the result used for all the folder's images.
searchShowsImage :: Atom -> PicDir -> Image -> Bool
searchShowsImage atom dir =
  let results = Set.fromList . map imgName .
                concatMap (imagesShownForAtom atom dir) .
                filter (imageSearchFunction atom) . Map.elems $ pdImages dir
      inResults = (`Set.member` results) . imgName
  in \img -> inResults img ||
             (isHiddenComponent img && any inResults (imagesShownFor dir img))

-- | Build image map (sorted by folder and time): the images matching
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
    addFolder acc dir =
      Map.foldl' (\a img -> if matches img
                              then foldl' addImage a (shownFor dir img)
                              else a) acc (pdImages dir)
    addImage (StrictPair mimg mfld) img =
      StrictPair (Map.insert (imgParent img, imageTimeKey img) img mimg)
                 (Map.insertWith earliestImage (imgParent img) img mfld)

-- | Build image map (with static sorting).
buildFolderMap :: Atom -> Repository -> RepoDirs
buildFolderMap atom =
  filterFoldersBy (folderSearchFunction atom)

-- | Searches the current repository (see 'getSearchResults').
searchImages :: Ctx -> Atom -> IO SearchResults
searchImages ctx atom =
  getSearchResults ctx (buildImageMap atom) (atomToParams atom)

-- | Computs the right atoms for an input quick search element.
--
-- Algorithm:
--
-- * tries to parse the input as symbol:keyword, and build an atom
--   based on these two (which might fail to)
-- * if the above is successful, return this single atom
-- * otherwise, return all atoms that are able to parse the input
--   string, unmodified.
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
               filter allowed [minBound..maxBound]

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
