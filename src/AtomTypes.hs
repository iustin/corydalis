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

{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE NoImplicitPrelude  #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE ViewPatterns       #-}

-- | Base atom value types shared between search indexing and repository
-- statistics.
--
-- These types are deliberately independent of "Repository" so that
-- picture metadata can be classified (season, month, day, flash)
-- while the repository is built. The kind of event that a search asks
-- for is here as well.

module AtomTypes ( SeasonOp(..)
                 , MonthOp(..)
                 , DayOp(..)
                 , FlashOp(..)
                 , showSeason
                 , showMonth
                 , showDay
                 , showFlash
                 , intToMonth
                 , intToWeekDay
                 , weekdayToEnd
                 , monthToSeason
                 , showOrdinal
                 , parseFlash
                 , parseSeason
                 , parseMonth
                 , parseDay
                 , formatFlashSource
                 , KindOp(..)
                 , kindOps
                 , kindOpKeyword
                 , readKindOp
                 , kindOpCovers
                 , declaresKind
                 ) where

import           Control.DeepSeq
import           Data.Store              (Store)
import qualified Data.Text               as Text
import qualified Data.Text.Read          as Text

import           Import.NoFoundation     hiding (leftover)
import           Utils.Parsing           (heldNumber, parseDecimal)

data SeasonOp
  = Spring
  | Summer
  | Autumn
  | Winter
  | SeasonUnknown
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance Store SeasonOp

instance NFData SeasonOp where
  rnf = rwhnf

data MonthOp
  = January
  | February
  | March
  | April
  | May
  | June
  | July
  | August
  | September
  | October
  | November
  | December
  | MonthUnknown
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance Store MonthOp

instance NFData MonthOp where
  rnf = rwhnf

data DayOp
  = Monday
  | Tuesday
  | Wednesday
  | Thursday
  | Friday
  | Saturday
  | Sunday
  | Weekday
  | Weekend
  | MonthDay !Int
  | DayUnknown
  deriving (Show, Eq, Ord, Generic)

instance Store DayOp

instance NFData DayOp where
  rnf (MonthDay n) = rnf n
  rnf x            = rwhnf x

data FlashOp
 = FlashNone
 | FlashInternal
 | FlashExternal
 | FlashAny
 | FlashUnknown
 deriving (Show, Eq, Enum, Bounded, Ord, Generic)

instance Store FlashOp

instance NFData FlashOp where
  rnf = rwhnf

parseFlash :: Text -> Maybe FlashOp
parseFlash v
  | v == "none"                    = Just FlashNone
  | v == "internal" || v == "int"  = Just FlashInternal
  | v == "external" || v == "ext"  = Just FlashExternal
  | v == "yes" || v == "any"       = Just FlashAny
  | otherwise                      = Nothing

showFlash :: FlashOp -> Text
showFlash FlashNone     = "none"
showFlash FlashInternal = "internal"
showFlash FlashExternal = "external"
showFlash FlashAny      = "any"
showFlash FlashUnknown  = "unknown"

parseSeason :: Text -> Maybe SeasonOp
parseSeason (Text.toLower -> s)
  | s == "winter" = Just Winter
  | s == "spring" = Just Spring
  | s == "summer" = Just Summer
  | s == "autumn" = Just Autumn
  | otherwise     = Nothing

showSeason :: SeasonOp -> Text
showSeason Winter        = "winter"
showSeason Spring        = "spring"
showSeason Summer        = "summer"
showSeason Autumn        = "autumn"
showSeason SeasonUnknown = "unknown"

intToMonth :: Int -> Maybe MonthOp
intToMonth 1  = Just January
intToMonth 2  = Just February
intToMonth 3  = Just March
intToMonth 4  = Just April
intToMonth 5  = Just May
intToMonth 6  = Just June
intToMonth 7  = Just July
intToMonth 8  = Just August
intToMonth 9  = Just September
intToMonth 10 = Just October
intToMonth 11 = Just November
intToMonth 12 = Just December
intToMonth _  = Nothing

parseMonth :: Text -> Maybe MonthOp
parseMonth (Text.toLower -> m)
  | m == "january"   = Just January
  | m == "february"  = Just February
  | m == "march"     = Just March
  | m == "april"     = Just April
  | m == "may"       = Just May
  | m == "june"      = Just June
  | m == "july"      = Just July
  | m == "august"    = Just August
  | m == "september" = Just September
  | m == "october"   = Just October
  | m == "november"  = Just November
  | m == "december"  = Just December
  | otherwise =
      either (const Nothing) intToMonth $ parseDecimal m

showMonth :: MonthOp -> Text
showMonth MonthUnknown = "unknown"
showMonth s            = sformat shown s

-- | Shows a number as an English ordinal (1st, 2nd, …); negative
-- numbers, which have no ordinal, are shown as they are.
showOrdinal :: (Integral a) => a -> Text
showOrdinal n
  | n < 0 = sformat int n
  | otherwise = sformat ords n

-- | Simpler Text to ordinal parsing with error handling.
--
-- It accepts usual prefixes such as 'th', 'st', 'nd', 'rd', as long as they're valid.
-- A number that its type can't hold is refused (see 'heldNumber').
parseOrdinal :: (Integral a) => Text -> Either Text a
parseOrdinal w =
  case Text.decimal w :: Either String (Integer, Text) of
    Right (w', "") -> heldNumber w'
    Right (w', suff) | w == showOrdinal w' &&
                       (suff == "th" ||
                        suff == "st" ||
                        suff == "nd" ||
                        suff == "rd") -> heldNumber w'
    Right (w', leftover) ->
      Left $ sformat ("Parsed " % int % " decimal but with leftover text '" %
                      stext % "'") w' leftover
    Left msg ->
      Left $ sformat ("Failed to parse integer from '" % stext % "': " %
                      string) w msg

parseDay :: Text -> Maybe DayOp
parseDay (Text.toLower -> d)
  | d == "monday"    = Just Monday
  | d == "tuesday"   = Just Tuesday
  | d == "wednesday" = Just Wednesday
  | d == "thursday"  = Just Thursday
  | d == "friday"    = Just Friday
  | d == "saturday"  = Just Saturday
  | d == "sunday"    = Just Sunday
  | d == "weekday"   = Just Weekday
  | d == "weekend"   = Just Weekend
  | otherwise =
      case parseOrdinal d of
        Right v | v >= 1 && v <= 31 -> Just $ MonthDay v
        _                           -> Nothing

showDay :: DayOp -> Text
showDay Monday       = "Monday"
showDay Tuesday      = "Tuesday"
showDay Wednesday    = "Wednesday"
showDay Thursday     = "Thursday"
showDay Friday       = "Friday"
showDay Saturday     = "Saturday"
showDay Sunday       = "Sunday"
showDay Weekday      = "weekday"
showDay Weekend      = "weekend"
showDay (MonthDay d) = showOrdinal d
showDay DayUnknown   = "unknown"

intToWeekDay :: Int -> Maybe DayOp
intToWeekDay 1 = Just Monday
intToWeekDay 2 = Just Tuesday
intToWeekDay 3 = Just Wednesday
intToWeekDay 4 = Just Thursday
intToWeekDay 5 = Just Friday
intToWeekDay 6 = Just Saturday
intToWeekDay 7 = Just Sunday
intToWeekDay _ = Nothing

-- | Converts a Day into another Day representing weekend or not.
--
-- Ordinal month days will be classified as weekday, sadly. This
-- points to some lack of soundness in the argument.
weekdayToEnd :: DayOp -> DayOp
weekdayToEnd Saturday = Weekend
weekdayToEnd Sunday   = Weekend
weekdayToEnd _        = Weekday

-- | Computes the season based on a month.
--
-- Note that the definition of season is currently hardcoded to
-- month-boundaries, not based on equinox, etc.
monthToSeason :: MonthOp -> Maybe SeasonOp
monthToSeason m
  | m == December || m == January || m == February = Just Winter
  | m == March || m == April || m == May = Just Spring
  | m == June || m == July || m == August = Just Summer
  | m == September || m == October || m == November = Just Autumn
  | otherwise = Nothing -- MonthUnknown has no season.

formatFlashSource :: FlashOp -> Text
formatFlashSource FlashNone     = "shot without flash"
formatFlashSource FlashInternal = "shot with internal flash"
formatFlashSource FlashExternal = "shot with an external flash"
formatFlashSource FlashAny      = "shot with an active flash (any type)"
formatFlashSource FlashUnknown  = "does not have flash information"

-- | What a search by the kind of an event asks for: one kind, or any
-- kind of a category. A category is kept as it was asked, not as the
-- list of its kinds, so that the search is written back as it was
-- read.
data KindOp
  = KindIs !EventKind
  | KindIn !EventCategory
  deriving (Show, Eq)

-- | Every value of a search by kind: the kinds, then the categories.
kindOps :: [KindOp]
kindOps = map KindIs [minBound .. maxBound] ++ map KindIn [minBound .. maxBound]

-- | The one name of a value of a search by kind: the keyword of the
-- kind or of the category.
kindOpKeyword :: KindOp -> Text
kindOpKeyword (KindIs kind)     = eventKindKeyword kind
kindOpKeyword (KindIn category) = categoryKeyword category

-- | The value of a search by kind that a text names, if any: the
-- one of 'kindOps' with that keyword, read as leniently as a
-- @corydalis.yaml@ reads its keywords (see 'isKeyword'). Unlike a
-- file (see 'readFileKind'), a search does not read the keywords
-- that a kind had before.
readKindOp :: Text -> Maybe KindOp
readKindOp value = find ((`isKeyword` value) . kindOpKeyword) kindOps

-- | Whether a kind is what a search by kind asks for.
kindOpCovers :: KindOp -> EventKind -> Bool
kindOpCovers (KindIs wanted)   kind = kind == wanted
kindOpCovers (KindIn category) kind = kdCategory (kindDef kind) == Just category

-- | Whether a folder declares an event that a search by kind asks
-- for. A folder that declares no event is of no kind.
declaresKind :: KindOp -> EventCuration -> Bool
declaresKind op = maybe False (kindOpCovers op . eventKind) . taggedEvent
