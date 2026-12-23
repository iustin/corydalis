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

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}

-- | The dates that a search by date is written with: a year, a month
-- of a year or a day. Each stands for all the days that it covers.
--
-- A value has one spelling: @2019@, @2019-06@ or @2019-06-15@. The
-- year has four digits, and the month and the day of the month have
-- two. So a date is never read in another order than it was written
-- in, as @06/07/2019@ would be.

module Indexer.DateValue
  ( DateValue (..)
  , readDateValue
  , showDateValue
  , firstDay
  , lastDay
  , daysFromTo
  , valueStartingOn
  , valueEndingOn
  , WrittenDays (..)
  , writtenDays
  ) where

import           Data.Char                (digitToInt, isDigit)
import           Data.List                (find)
import           Data.Maybe               (fromMaybe)
import           Data.Text                (Text)
import qualified Data.Text                as Text
import           Data.Time.Calendar       (Day, Year, fromGregorian,
                                           fromGregorianValid, periodFirstDay,
                                           periodLastDay, toGregorian)
import           Data.Time.Calendar.Month (Month, fromYearMonthValid,
                                           pattern YearMonth)

-- | A date as a search writes it.
data DateValue
  = YearValue Year    -- ^ @2019@: the days of a year.
  | MonthValue Month  -- ^ @2019-06@: the days of a month of a year.
  | DayValue Day      -- ^ @2019-06-15@: one day.
  deriving (Show, Eq)

-- | The first of the days that a value covers.
firstDay :: DateValue -> Day
firstDay (YearValue year)   = fromGregorian year 1 1
firstDay (MonthValue month) = periodFirstDay month
firstDay (DayValue day)     = day

-- | The last of the days that a value covers.
lastDay :: DateValue -> Day
lastDay (YearValue year)   = fromGregorian year 12 31
lastDay (MonthValue month) = periodLastDay month
lastDay (DayValue day)     = day

-- | The days of a range between two values, as its first and its last
-- day: from the first day of one value to the last day of the other.
-- The values can come in either order. When the first value starts
-- after the second one ends (@2020..2019@), the range runs from the
-- second value to the first.
daysFromTo :: DateValue -> DateValue -> (Day, Day)
daysFromTo one other
  | firstDay one <= lastDay other = (firstDay one, lastDay other)
  | otherwise                     = (firstDay other, lastDay one)

-- | Reads a date in its one spelling (see the module's description).
-- A month or a day that the calendar doesn't have (@2019-13@,
-- @2019-02-30@) is no date.
readDateValue :: Text -> Maybe DateValue
readDateValue text = case Text.splitOn "-" text of
  [year] ->
    YearValue <$> digits 4 year
  [year, month] -> do
    y <- digits 4 year
    m <- digits 2 month
    MonthValue <$> fromYearMonthValid y (fromInteger m)
  [year, month, day] -> do
    y <- digits 4 year
    m <- digits 2 month
    d <- digits 2 day
    DayValue <$> fromGregorianValid y (fromInteger m) (fromInteger d)
  _ -> Nothing

-- | The number that a text writes, if the text is that many digits
-- and nothing else.
digits :: Int -> Text -> Maybe Integer
digits count text
  | Text.length text == count && Text.all isDigit text =
      Just (Text.foldl' (\number digit ->
                           number * 10 + toInteger (digitToInt digit))
                        0 text)
  | otherwise = Nothing

-- | Writes a date in its one spelling. A date of a year from 0 to
-- 9999 reads back as itself ('readDateValue'). A year outside of
-- these has no four digits, so its text is no date.
showDateValue :: DateValue -> Text
showDateValue (YearValue year) = padded 4 year
showDateValue (MonthValue (YearMonth year month)) =
  padded 4 year <> "-" <> padded 2 (toInteger month)
showDateValue (DayValue day) =
  padded 4 year <> "-" <> padded 2 (toInteger month)
  <> "-" <> padded 2 (toInteger dayOfMonth)
  where (year, month, dayOfMonth) = toGregorian day

-- | A number with zeros before it, up to the given count of digits.
padded :: Int -> Integer -> Text
padded count = Text.justifyRight count '0' . Text.pack . show

-- | The year, the month and the day of a day as values, the widest
-- first.
valuesAround :: Day -> [DateValue]
valuesAround day =
  [YearValue year, MonthValue (YearMonth year month), DayValue day]
  where (year, month, _) = toGregorian day

-- | The widest value that starts on a day: its year for the first
-- day of a year, its month for the first day of a month, or the day
-- itself. Its text is the shortest that says "from this day on".
valueStartingOn :: Day -> DateValue
valueStartingOn day =
  fromMaybe (DayValue day) (find ((== day) . firstDay) (valuesAround day))

-- | The widest value that ends on a day: its year for the last day
-- of a year, its month for the last day of a month, or the day
-- itself. Its text is the shortest that says "up to this day".
valueEndingOn :: Day -> DateValue
valueEndingOn day =
  fromMaybe (DayValue day) (find ((== day) . lastDay) (valuesAround day))

-- | How the days from a first to a last one are written.
data WrittenDays
  = OneValue DateValue
    -- ^ The days are exactly those of a value.
  | TwoValues DateValue DateValue
    -- ^ The days run from the first day of a value to the last day of
    -- another one.
  deriving (Show, Eq)

-- | The values to write the days from a first to a last one with.
-- Both ends are written alike, as years, as months or as days: years
-- when the days start with a year and end with one, months when they
-- start with a month and end with one, and days otherwise. So the
-- days from January 1 to January 15 are written with two days, and
-- not with the shorter text of a year and a day. One value is enough
-- when both ends are the same year, month or day.
--
-- For a first day that is not after the last one, the values read
-- back as these days ('daysFromTo').
writtenDays :: Day -> Day -> WrittenDays
writtenDays from to
  | start == end = OneValue start
  | otherwise    = TwoValues start end
  where
    (start, end) = fromMaybe (DayValue from, DayValue to) $
      find (\(low, high) -> firstDay low == from && lastDay high == to)
           (zip (valuesAround from) (valuesAround to))
