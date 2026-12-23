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

-- | Days of the year without a year, such as December 23. A search
-- for the pictures taken on the same days in every year is written
-- with them.
--
-- A value is a month (@december@) or a day of a month
-- (@december-23@). The month is written with its English name, and
-- never with its number: @12@ could as well be the twelfth day of
-- every month. A month stands for all its days. February 29 is a day
-- as any other, which only some years have.
--
-- A span runs from one day to another, and it may run over the end
-- of the year: the span from December 24 to January 6 holds the
-- last days of a year and the first days of one.

module Indexer.CalendarDay
  ( CalendarDay
  , calendarDayOf
  , CalendarSpan (..)
  , inSpan
  , CalendarOp (..)
  , onDays
  , calendarDayName
  , CalendarValue (..)
  , readCalendarValue
  , showCalendarValue
  , valueSpan
  , spanFromTo
  , WrittenSpan (..)
  , writtenSpan
  , CurrentSpan (..)
  , spanAround
  ) where

import           Data.Char                (isDigit)
import           Data.Maybe               (isNothing)
import           Data.Text                (Text)
import qualified Data.Text                as Text
import           Data.Time.Calendar       (Day, DayOfWeek (Monday),
                                           MonthOfYear, addDays,
                                           fromGregorian,
                                           fromGregorianValid,
                                           periodFirstDay, periodLastDay,
                                           toGregorian, weekFirstDay)
import           Data.Time.Calendar.Month (pattern YearMonth)
import           Data.Time.Format         (defaultTimeLocale, formatTime)
import           Text.Read                (readMaybe)

-- | A day of the year, whatever the year: a month and a day of that
-- month. It is kept as that day of the year 2000, which is a leap
-- year and so has every day that a year can have. Two of them
-- compare as they come in a year.
newtype CalendarDay = CalendarDay Day
  deriving (Show, Eq, Ord)

-- | The year whose days stand for the days of every year.
leapYear :: Integer
leapYear = 2000

-- | The day of the year of a date: its month and its day of the
-- month.
calendarDayOf :: Day -> CalendarDay
calendarDayOf day = CalendarDay (fromGregorian leapYear month dayOfMonth)
  where (_, month, dayOfMonth) = toGregorian day

-- | The days of the year from a first to a last one, both included.
-- A span whose first day comes after its last one in the year runs
-- over the end of the year.
data CalendarSpan = CalendarSpan CalendarDay CalendarDay
  deriving (Show, Eq)

-- | Whether a day of the year is in a span.
inSpan :: CalendarSpan -> CalendarDay -> Bool
inSpan (CalendarSpan from to) day
  | from <= to = from <= day && day <= to
  | otherwise  = from <= day || day <= to

-- | A search by the day of the year that a picture was taken on.
data CalendarOp
  = OnDays CalendarSpan  -- ^ On a day of a span, in any year.
  | OnUnknownDay         -- ^ On no known day: the picture has no date.
  deriving (Show, Eq)

-- | Whether a search by the day of the year finds a picture, given
-- the day on which the picture was taken. 'Nothing' is a picture
-- without a date.
onDays :: CalendarOp -> Maybe Day -> Bool
onDays (OnDays days) = maybe False (inSpan days . calendarDayOf)
onDays OnUnknownDay  = isNothing

-- | The name of a day of the year, as a page shows it: @December
-- 23@.
calendarDayName :: CalendarDay -> Text
calendarDayName (CalendarDay day) =
  Text.pack (formatTime defaultTimeLocale "%B %-d" day)

-- | A value as a search writes it.
data CalendarValue
  = WholeMonth MonthOfYear  -- ^ @december@: the days of a month.
  | OneDay CalendarDay      -- ^ @december-23@: one day.
  deriving (Show, Eq)

-- | The name of a month in a format of 'formatTime' (@%B@ or @%b@),
-- in small letters.
monthNameAs :: String -> MonthOfYear -> Text
monthNameAs format month =
  Text.toLower . Text.pack . formatTime defaultTimeLocale format $
    fromGregorian leapYear month 1

-- | The long name of a month, which it is written with:
-- @december@.
monthName :: MonthOfYear -> Text
monthName = monthNameAs "%B"

-- | The short name of a month, of three letters: @dec@.
shortMonthName :: MonthOfYear -> Text
shortMonthName = monthNameAs "%b"

-- | The names that a month is read by, each with its month: the
-- long name and the short name.
monthsByName :: [(Text, MonthOfYear)]
monthsByName =
  [ (name, month)
  | month <- [1 .. 12]
  , name <- [monthName month, shortMonthName month] ]

-- | Reads the name of a month, long or short, in any case.
readMonthName :: Text -> Maybe MonthOfYear
readMonthName name = lookup (Text.toCaseFold name) monthsByName

-- | Reads the day of a month: one or two digits (@5@, @05@, @23@).
readDayOfMonth :: Text -> Maybe Int
readDayOfMonth digits
  | Text.all isDigit digits && Text.length digits <= 2 =
      readMaybe (Text.unpack digits)
  | otherwise = Nothing

-- | Reads a value: the name of a month, or that name, a dash and
-- the day of the month (see the module's description). The name may
-- be the short one, and in any case: @Dec-23@ is @december-23@. A
-- day that no year has (@february-30@) is no value, and neither is
-- a month by its number (@12@, @12-23@).
readCalendarValue :: Text -> Maybe CalendarValue
readCalendarValue text =
  case Text.splitOn "-" text of
    [name] -> WholeMonth <$> readMonthName name
    [name, digits] -> do
      month <- readMonthName name
      dayOfMonth <- readDayOfMonth digits
      OneDay . CalendarDay <$> fromGregorianValid leapYear month dayOfMonth
    _ -> Nothing

-- | Writes a value in its one spelling, which reads back as the
-- value ('readCalendarValue'): the month by its long name, and the
-- day of the month without a zero before it.
showCalendarValue :: CalendarValue -> Text
showCalendarValue (WholeMonth month) = monthName month
showCalendarValue (OneDay (CalendarDay day)) =
  monthName month <> "-" <> Text.pack (show dayOfMonth)
  where (_, month, dayOfMonth) = toGregorian day

-- | The first of the days that a value covers.
firstOf :: CalendarValue -> CalendarDay
firstOf (WholeMonth month) =
  CalendarDay (periodFirstDay (YearMonth leapYear month))
firstOf (OneDay day) = day

-- | The last of the days that a value covers.
lastOf :: CalendarValue -> CalendarDay
lastOf (WholeMonth month) =
  CalendarDay (periodLastDay (YearMonth leapYear month))
lastOf (OneDay day) = day

-- | The days that a value covers.
valueSpan :: CalendarValue -> CalendarSpan
valueSpan value = CalendarSpan (firstOf value) (lastOf value)

-- | The span of a range between two values: from the first day of
-- the first value to the last day of the second. The values are not
-- put in order, since a span may run over the end of the year:
-- @december..february@ is December to February, and
-- @february..december@ is February to December.
spanFromTo :: CalendarValue -> CalendarValue -> CalendarSpan
spanFromTo low high = CalendarSpan (firstOf low) (lastOf high)

-- | How a span is written.
data WrittenSpan
  = SpanOf CalendarValue
    -- ^ The span is exactly the days of a value.
  | SpanBetween CalendarValue CalendarValue
    -- ^ The span runs from the first day of a value to the last day
    -- of another one.
  deriving (Show, Eq)

-- | The values to write a span with, which read back as the span
-- ('valueSpan', 'spanFromTo'). One value is enough for one day and
-- for the days of one month. Any other span has two values that are
-- written alike: two months when it starts on the first day of a
-- month and ends on the last day of one, and two days otherwise.
writtenSpan :: CalendarSpan -> WrittenSpan
writtenSpan (CalendarSpan from to)
  | from == to           = SpanOf (OneDay from)
  | not wholeMonths      = SpanBetween (OneDay from) (OneDay to)
  | fromMonth == toMonth = SpanOf fromMonth
  | otherwise            = SpanBetween fromMonth toMonth
  where
    fromMonth = monthOf from
    toMonth = monthOf to
    wholeMonths = firstOf fromMonth == from && lastOf toMonth == to
    monthOf (CalendarDay day) = WholeMonth month
      where (_, month, _) = toGregorian day

-- | One of the three spans around a day: the day itself, its week or
-- its month. 'spanAround' gives the days of the span.
data CurrentSpan
  = Today      -- ^ That day.
  | ThisWeek   -- ^ Its week, from Monday to Sunday.
  | ThisMonth  -- ^ Its month.
  deriving (Show, Eq, Enum, Bounded)

-- | The days of the year of one of the spans around a given day.
-- The week is worked out in the year of that day. In most other
-- years, the same days of the year do not run from a Monday to a
-- Sunday.
spanAround :: CurrentSpan -> Day -> CalendarSpan
spanAround Today day = valueSpan (OneDay (calendarDayOf day))
spanAround ThisWeek day =
  CalendarSpan (calendarDayOf monday) (calendarDayOf (addDays 6 monday))
  where monday = weekFirstDay Monday day
spanAround ThisMonth day = valueSpan (WholeMonth month)
  where (_, month, _) = toGregorian day
