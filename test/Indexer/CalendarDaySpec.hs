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

module Indexer.CalendarDaySpec (spec) where

import qualified Data.Char           as Char
import           Data.Time.Calendar  (addDays, diffDays,
                                      gregorianMonthLength)
import           Test.QuickCheck     (Gen, arbitrary, choose, elements,
                                      forAll, listOf, oneof, vectorOf)

import           Indexer.CalendarDay
import           TestImport

-- | Any day, of any year.
genAnyDay :: Gen Day
genAnyDay = ModifiedJulianDay <$> oneof [choose (-5000000, 5000000), arbitrary]

-- | The days of the leap year 2000, which has every day of a year.
leapYearDays :: [Day]
leapYearDays = [fromGregorian 2000 1 1 .. fromGregorian 2000 12 31]

-- | A day of the leap year 2000: any of them, or one at an end of a
-- month, where a span of months starts or ends.
genLeapYearDay :: Gen Day
genLeapYearDay = oneof [elements leapYearDays, atMonthEnd]
  where atMonthEnd = do
          month <- choose (1, 12)
          let lastOfMonth = gregorianMonthLength 2000 month
          elements [ fromGregorian 2000 month 1
                   , fromGregorian 2000 month lastOfMonth ]

-- | Every spelling that a value is read from, in small letters, with
-- its value: a month by either of its names ('monthSpellings'), and
-- a day of it with a zero before a single digit or without.
spellings :: [(Text, CalendarValue)]
spellings = monthTexts ++ dayTexts

-- | The spellings of the months, the long name of each first.
monthTexts :: [(Text, CalendarValue)]
monthTexts =
  [ (name, WholeMonth month) | (month, names) <- monthSpellings, name <- names ]

-- | The spellings of the days. Those of one day come together, and
-- the one with the long name and without a zero is the first.
dayTexts :: [(Text, CalendarValue)]
dayTexts =
  [ (name <> "-" <> digits, OneDay (day month dayOfMonth))
  | (month, names) <- monthSpellings
  , dayOfMonth <- [1 .. gregorianMonthLength 2000 month]
  , name <- names
  , digits <- [tshow dayOfMonth | dayOfMonth >= 10]
              ++ [d <> tshow dayOfMonth | dayOfMonth < 10, d <- ["", "0"]] ]

-- | A text that may be a value: any text, the characters of the
-- values alone, a spelling of a value with some capitals, or such a
-- spelling with one character more or one less.
genNearlyValue :: Gen Text
genNearlyValue = oneof
  [ pack <$> arbitrary
  , pack <$> listOf (elements valueCharacters)
  , pack <$> genSpelling
  , do (start, rest) <- genSplitSpelling
       extra <- elements (' ' : valueCharacters)
       return (pack (start ++ extra : rest))
  , do (start, rest) <- genSplitSpelling
       return (pack (start ++ drop 1 rest)) ]
  where valueCharacters = "0123456789-abcdefghijlmnoprstuvy"
        genSpelling = do
          written <- unpack . fst
                       <$> oneof [elements monthTexts, elements dayTexts]
          capitals <- vectorOf (length written) arbitrary
          return [ if capital then Char.toUpper letter else letter
                 | (capital, letter) <- zip capitals written ]
        genSplitSpelling = do
          written <- genSpelling
          elements (zip (inits written) (tails written))

-- | A month and a day of it that every year has: any but February
-- 29.
genEveryYearDay :: Gen (Int, Int)
genEveryYearDay = do
  month <- choose (1, 12)
  dayOfMonth <- choose (1, gregorianMonthLength 2001 month)
  return (month, dayOfMonth)

genCalendarDay :: Gen CalendarDay
genCalendarDay = calendarDayOf <$> genLeapYearDay

genSpan :: Gen CalendarSpan
genSpan = CalendarSpan <$> genCalendarDay <*> genCalendarDay

genValue :: Gen CalendarValue
genValue = oneof [WholeMonth <$> choose (1, 12), OneDay <$> genCalendarDay]

-- | The span that a 'WrittenSpan' reads back as.
readBack :: WrittenSpan -> CalendarSpan
readBack (SpanOf value)         = valueSpan value
readBack (SpanBetween low high) = spanFromTo low high

-- | Whether a span is written with one value, or with two of one
-- form: both months or both days.
endsAlike :: WrittenSpan -> Bool
endsAlike (SpanOf _)                                = True
endsAlike (SpanBetween (WholeMonth _) (WholeMonth _)) = True
endsAlike (SpanBetween (OneDay _) (OneDay _))         = True
endsAlike (SpanBetween _ _)                           = False

-- | The days of the year of a span, counted one by one in the leap
-- year: from its first day on, and from the start of the year again
-- when the span runs over the end of the year.
daysCounted :: Day -> Day -> [CalendarDay]
daysCounted from to
  | from <= to = map calendarDayOf [from .. to]
  | otherwise  = map calendarDayOf
                   ([from .. fromGregorian 2000 12 31]
                    ++ [fromGregorian 2000 1 1 .. to])

day :: Int -> Int -> CalendarDay
day month dayOfMonth = calendarDayOf (fromGregorian 2000 month dayOfMonth)

spec :: Spec
spec = parallel $ do
  describe "calendarDayOf" $ do
    prop "is the same for a day and for that day of another year" $
      forAll genEveryYearDay $ \(month, dayOfMonth) ->
      forAll (choose (-3000, 9000)) $ \year ->
      forAll (choose (-3000, 9000)) $ \otherYear ->
        calendarDayOf (fromGregorian year month dayOfMonth)
          `shouldBe` calendarDayOf (fromGregorian otherYear month dayOfMonth)
    prop "differs for two days of one year" $
      forAll genLeapYearDay $ \one ->
      forAll genLeapYearDay $ \other ->
        (calendarDayOf one == calendarDayOf other) `shouldBe` (one == other)
    prop "orders the days as they come in a year" $
      forAll genLeapYearDay $ \one ->
      forAll genLeapYearDay $ \other ->
        compare (calendarDayOf one) (calendarDayOf other)
          `shouldBe` compare one other
    it "keeps February 29 distinct from February 28 and March 1" $ do
      let leapDay = calendarDayOf (fromGregorian 2024 2 29)
      leapDay `shouldBe` day 2 29
      leapDay `shouldSatisfy` (> calendarDayOf (fromGregorian 2023 2 28))
      leapDay `shouldSatisfy` (< calendarDayOf (fromGregorian 2023 3 1))

  describe "readCalendarValue" $ do
    it "reads a month by its name, and a day of it after a dash" $ do
      readCalendarValue "december" `shouldBe` Just (WholeMonth 12)
      readCalendarValue "january" `shouldBe` Just (WholeMonth 1)
      readCalendarValue "may" `shouldBe` Just (WholeMonth 5)
      readCalendarValue "december-23" `shouldBe` Just (OneDay (day 12 23))
      readCalendarValue "february-29" `shouldBe` Just (OneDay (day 2 29))
    it "reads the short name of a month, of three letters" $ do
      readCalendarValue "dec" `shouldBe` Just (WholeMonth 12)
      readCalendarValue "sep" `shouldBe` Just (WholeMonth 9)
      readCalendarValue "dec-23" `shouldBe` Just (OneDay (day 12 23))
      readCalendarValue "feb-29" `shouldBe` Just (OneDay (day 2 29))
    it "reads a name in any case" $ do
      readCalendarValue "December" `shouldBe` Just (WholeMonth 12)
      readCalendarValue "DEC-23" `shouldBe` Just (OneDay (day 12 23))
      readCalendarValue "jAn-1" `shouldBe` Just (OneDay (day 1 1))
    it "reads a day with a zero before it or without" $ do
      readCalendarValue "december-5" `shouldBe` Just (OneDay (day 12 5))
      readCalendarValue "december-05" `shouldBe` Just (OneDay (day 12 5))
    forM_ [ "", "12", "01", "1", "13", "12-23", "12-5", "2019", "2019-12"
          , "2019-12-23", "2019-december", "de", "decem", "decemb", "sept"
          , "december-", "-23", "-", "december-0", "december-00"
          , "december-005", "december-123", "december--5", "december-+5"
          , "december-5th", "december-23-01", "february-30", "feb-30"
          , "april-31", "december-32", "23-december", "december23"
          , "december 23", " december", "december ", "december- 5"
          , "december-5 ", "dec.", "décembre", "today", "december-２３"
          , "december-٥" ] $ \text ->
      it ("reads no value from " ++ show text) $
        readCalendarValue text `shouldBe` Nothing
    prop "reads back what showCalendarValue writes" $
      forAll genValue $ \value ->
        readCalendarValue (showCalendarValue value) `shouldBe` Just value
    prop "reads a value from its spellings only, in any case" $
      forAll genNearlyValue $ \text ->
        readCalendarValue text `shouldBe` lookup (toCaseFold text) spellings
    it "reads every spelling of every month and day, in small and in \
       \capital letters" $
      forM_ spellings $ \(text, value) -> do
        (text, readCalendarValue text) `shouldBe` (text, Just value)
        (text, readCalendarValue (toUpper text))
          `shouldBe` (text, Just value)

  describe "showCalendarValue" $ do
    it "writes a month by its long name, in small letters" $
      map (showCalendarValue . WholeMonth) [1 .. 12]
        `shouldBe` [ "january", "february", "march", "april", "may", "june"
                   , "july", "august", "september", "october", "november"
                   , "december" ]
    it "writes a day after the name and a dash, without a zero" $ do
      showCalendarValue (OneDay (day 3 5)) `shouldBe` "march-5"
      showCalendarValue (OneDay (day 12 31)) `shouldBe` "december-31"
      showCalendarValue (OneDay (day 2 29)) `shouldBe` "february-29"
    it "writes every month and day in the first of its spellings" $
      forM_ spellings $ \(_, value) ->
        Just (showCalendarValue value)
          `shouldBe` (fst <$> find ((== value) . snd) spellings)

  describe "inSpan" $ do
    prop "holds the days from the first to the last, over the end of \
         \the year when the first comes later" $
      forAll genLeapYearDay $ \from ->
      forAll genLeapYearDay $ \to ->
        let inside = CalendarSpan (calendarDayOf from) (calendarDayOf to)
        in filter (inSpan inside) (map calendarDayOf leapYearDays)
             `shouldMatchList` daysCounted from to
    it "holds both ends, and one day for a span of one" $ do
      let holidays = CalendarSpan (day 12 24) (day 1 6)
      map (inSpan holidays)
          [day 12 23, day 12 24, day 12 31, day 1 1, day 1 6, day 1 7]
        `shouldBe` [False, True, True, True, True, False]
      map (inSpan (CalendarSpan (day 6 15) (day 6 15)))
          [day 6 14, day 6 15, day 6 16]
        `shouldBe` [False, True, False]

  describe "onDays" $ do
    prop "finds a day of any year by its day of the year" $
      forAll genSpan $ \days ->
      forAll genAnyDay $ \taken ->
        onDays (OnDays days) (Just taken)
          `shouldBe` inSpan days (calendarDayOf taken)
    prop "finds nothing without a day, by a span" $
      forAll genSpan $ \days ->
        onDays (OnDays days) Nothing `shouldBe` False
    prop "finds what has no day, and only that, by the unknown day" $
      forAll genAnyDay $ \taken -> do
        onDays OnUnknownDay Nothing `shouldBe` True
        onDays OnUnknownDay (Just taken) `shouldBe` False

  describe "calendarDayName" $
    it "is the month's name and the day, without a year" $ do
      calendarDayName (day 12 23) `shouldBe` "December 23"
      calendarDayName (day 2 29) `shouldBe` "February 29"
      calendarDayName (day 7 2) `shouldBe` "July 2"

  describe "valueSpan" $
    it "is the days of a month, February 29 included, or the one day" $ do
      valueSpan (WholeMonth 2)
        `shouldBe` CalendarSpan (day 2 1) (day 2 29)
      valueSpan (WholeMonth 12)
        `shouldBe` CalendarSpan (day 12 1) (day 12 31)
      valueSpan (OneDay (day 6 15))
        `shouldBe` CalendarSpan (day 6 15) (day 6 15)

  describe "spanFromTo" $ do
    it "runs from the first day of one value to the last of the other" $ do
      spanFromTo (WholeMonth 6) (WholeMonth 8)
        `shouldBe` CalendarSpan (day 6 1) (day 8 31)
      spanFromTo (OneDay (day 6 15)) (WholeMonth 8)
        `shouldBe` CalendarSpan (day 6 15) (day 8 31)
    it "keeps the order of the values, so that a span can run over \
       \the end of the year" $ do
      spanFromTo (WholeMonth 12) (WholeMonth 2)
        `shouldBe` CalendarSpan (day 12 1) (day 2 29)
      spanFromTo (WholeMonth 2) (WholeMonth 12)
        `shouldBe` CalendarSpan (day 2 1) (day 12 31)

  describe "writtenSpan" $ do
    prop "reads back as the span" $
      forAll genSpan $ \written ->
        readBack (writtenSpan written) `shouldBe` written
    prop "writes both ends alike" $
      forAll genSpan $ \written ->
        writtenSpan written `shouldSatisfy` endsAlike
    it "writes one value for a day and for a month" $ do
      writtenSpan (CalendarSpan (day 6 15) (day 6 15))
        `shouldBe` SpanOf (OneDay (day 6 15))
      writtenSpan (CalendarSpan (day 2 1) (day 2 29))
        `shouldBe` SpanOf (WholeMonth 2)
    it "writes two months for a span of whole months" $ do
      writtenSpan (CalendarSpan (day 6 1) (day 8 31))
        `shouldBe` SpanBetween (WholeMonth 6) (WholeMonth 8)
      writtenSpan (CalendarSpan (day 12 1) (day 2 29))
        `shouldBe` SpanBetween (WholeMonth 12) (WholeMonth 2)
    it "writes two days for any other span" $ do
      writtenSpan (CalendarSpan (day 12 24) (day 1 6))
        `shouldBe` SpanBetween (OneDay (day 12 24)) (OneDay (day 1 6))
      writtenSpan (CalendarSpan (day 6 1) (day 8 30))
        `shouldBe` SpanBetween (OneDay (day 6 1)) (OneDay (day 8 30))
      writtenSpan (CalendarSpan (day 6 2) (day 8 31))
        `shouldBe` SpanBetween (OneDay (day 6 2)) (OneDay (day 8 31))
      -- Nearly a whole year, from a day of a month to the day before.
      writtenSpan (CalendarSpan (day 6 15) (day 6 14))
        `shouldBe` SpanBetween (OneDay (day 6 15)) (OneDay (day 6 14))

  describe "spanAround" $ do
    it "is the day, its week from Monday to Sunday, or its month" $ do
      -- A Wednesday.
      let wednesday = fromGregorian 2026 12 23
      spanAround Today wednesday
        `shouldBe` CalendarSpan (day 12 23) (day 12 23)
      spanAround ThisWeek wednesday
        `shouldBe` CalendarSpan (day 12 21) (day 12 27)
      spanAround ThisMonth wednesday
        `shouldBe` CalendarSpan (day 12 1) (day 12 31)
    it "starts the week on its Monday and ends it on its Sunday" $ do
      spanAround ThisWeek (fromGregorian 2026 12 21)
        `shouldBe` CalendarSpan (day 12 21) (day 12 27)
      spanAround ThisWeek (fromGregorian 2026 12 27)
        `shouldBe` CalendarSpan (day 12 21) (day 12 27)
    it "has a week that runs over the end of the year" $ do
      -- A Thursday, and the Saturday of the same week.
      spanAround ThisWeek (fromGregorian 2026 12 31)
        `shouldBe` CalendarSpan (day 12 28) (day 1 3)
      spanAround ThisWeek (fromGregorian 2027 1 2)
        `shouldBe` CalendarSpan (day 12 28) (day 1 3)
    it "has all of February for a day of it, in any year" $
      spanAround ThisMonth (fromGregorian 2023 2 10)
        `shouldBe` CalendarSpan (day 2 1) (day 2 29)
    prop "has the day in each of its spans" $
      forAll genAnyDay $ \today ->
      forAll (elements [minBound .. maxBound]) $ \which ->
        calendarDayOf today `shouldSatisfy` inSpan (spanAround which today)
    prop "has seven days in a row in its week" $
      forAll genAnyDay $ \today ->
        let week = spanAround ThisWeek today
            nearby = [addDays (-7) today .. addDays 7 today]
            inWeek = filter (inSpan week . calendarDayOf) nearby
        in (length inWeek, zipWith diffDays (drop 1 inWeek) inWeek)
             `shouldBe` (7, replicate 6 1)
