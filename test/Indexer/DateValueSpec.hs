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
{-# LANGUAGE PatternSynonyms   #-}

module Indexer.DateValueSpec (spec) where

import           Data.Time.Calendar       (addDays)
import           Data.Time.Calendar.Month (pattern YearMonth)
import           Test.QuickCheck          (Gen, arbitrary, choose, elements,
                                           forAll, oneof)

import           Indexer.DateValue
import           TestImport

-- | Any day of the years that a date writes with four digits: from
-- the first day of the year 0 to the last day of 9999.
genWrittenDay :: Gen Day
genWrittenDay = ModifiedJulianDay <$> choose (-678941, 2973483)

-- | Any day, of any year: also of those before the year 0 and after
-- 9999.
genAnyDay :: Gen Day
genAnyDay = ModifiedJulianDay <$> oneof [choose (-5000000, 5000000), arbitrary]

-- | A day at an end of a year or of a month of a few years, or any
-- other day of them.
genEdgeDay :: Gen Day
genEdgeDay = do
  year <- choose (2019, 2021)
  month <- choose (1, 12)
  elements [ fromGregorian year 1 1, fromGregorian year 12 31
           , fromGregorian year month 1, fromGregorian year month 31
           , fromGregorian year month 15 ]

-- | The year, the month or the day of a day of the generator.
genValueOf :: Gen Day -> Gen DateValue
genValueOf genDay = do
  day <- genDay
  let (year, month, _) = toGregorian day
  elements [YearValue year, MonthValue (YearMonth year month), DayValue day]

-- | Whether a value is of a year that is written with four digits.
hasFourDigitYear :: DateValue -> Bool
hasFourDigitYear value =
  let (year, _, _) = toGregorian (firstDay value)
  in 0 <= year && year <= 9999

-- | Whether days are written with one value, or with two of one
-- form: both years, both months or both days.
endsAlike :: WrittenDays -> Bool
endsAlike (OneValue _)                              = True
endsAlike (TwoValues (YearValue _) (YearValue _))   = True
endsAlike (TwoValues (MonthValue _) (MonthValue _)) = True
endsAlike (TwoValues (DayValue _) (DayValue _))     = True
endsAlike (TwoValues _ _)                           = False

-- | The first and the last day that a 'WrittenDays' reads back as.
readDays :: WrittenDays -> (Day, Day)
readDays (OneValue value)      = (firstDay value, lastDay value)
readDays (TwoValues low high)  = daysFromTo low high

spec :: Spec
spec = parallel $ do
  describe "readDateValue" $ do
    it "reads a year, a month and a day" $ do
      readDateValue "2019" `shouldBe` Just (YearValue 2019)
      readDateValue "2019-06" `shouldBe` Just (MonthValue (YearMonth 2019 6))
      readDateValue "2019-06-15"
        `shouldBe` Just (DayValue (fromGregorian 2019 6 15))
    it "reads no date in another spelling" $
      forM_ [ "", "19", "201", "20190", "2019-6", "2019-6-15", "2019-06-5"
            , "2019-06-015", "2019/06/15", "15-06-2019", "06/07/2019"
            , "2019-06-15-01", "2019-", "2019--15", "-2019", "+2019"
            , " 2019", "2019 ", "2o19", "２０１９", "2019-06-15T10:00" ] $ \text ->
        (text, readDateValue text) `shouldBe` (text, Nothing)
    it "reads no month or day that the calendar doesn't have" $
      forM_ [ "2019-00", "2019-13", "2019-06-00", "2019-06-31", "2019-02-29"
            , "2019-13-01" ] $ \text ->
        (text, readDateValue text) `shouldBe` (text, Nothing)
    it "reads the last day of February in a leap year" $
      readDateValue "2020-02-29"
        `shouldBe` Just (DayValue (fromGregorian 2020 2 29))
    it "reads the first and the last year of four digits" $ do
      readDateValue "0000" `shouldBe` Just (YearValue 0)
      readDateValue "9999-12-31"
        `shouldBe` Just (DayValue (fromGregorian 9999 12 31))

  describe "showDateValue" $ do
    it "writes a year, a month and a day with all their digits" $ do
      showDateValue (YearValue 2019) `shouldBe` "2019"
      showDateValue (YearValue 33) `shouldBe` "0033"
      showDateValue (MonthValue (YearMonth 2019 6)) `shouldBe` "2019-06"
      showDateValue (DayValue (fromGregorian 2019 6 5)) `shouldBe` "2019-06-05"
    prop "writes a date of a four-digit year so that it reads back" $
      forAll (genValueOf (oneof [genWrittenDay, genEdgeDay])) $ \value ->
        readDateValue (showDateValue value) `shouldBe` Just value
    it "writes a text that is no date for a year without four digits" $ do
      let readBack = readDateValue . showDateValue
      readBack (YearValue 10000) `shouldBe` Nothing
      readBack (YearValue (-5)) `shouldBe` Nothing
      readBack (MonthValue (YearMonth (-1) 6)) `shouldBe` Nothing
      readBack (DayValue (fromGregorian 12345 6 15)) `shouldBe` Nothing
    prop "writes a text that is a date only for a four-digit year" $
      forAll (genValueOf genAnyDay) $ \value ->
        readDateValue (showDateValue value)
          `shouldBe` (if hasFourDigitYear value then Just value else Nothing)

  describe "firstDay and lastDay" $ do
    it "are the ends of a year, of a month and of a day" $ do
      let ends value = (firstDay value, lastDay value)
      ends (YearValue 2019)
        `shouldBe` (fromGregorian 2019 1 1, fromGregorian 2019 12 31)
      ends (MonthValue (YearMonth 2019 6))
        `shouldBe` (fromGregorian 2019 6 1, fromGregorian 2019 6 30)
      ends (MonthValue (YearMonth 2020 2))
        `shouldBe` (fromGregorian 2020 2 1, fromGregorian 2020 2 29)
      ends (DayValue (fromGregorian 2019 6 15))
        `shouldBe` (fromGregorian 2019 6 15, fromGregorian 2019 6 15)
    prop "hold the day that a value is of, in their order" $
      forAll (oneof [genAnyDay, genEdgeDay]) $ \day ->
      forAll (genValueOf (pure day)) $ \value ->
        (firstDay value <= day, day <= lastDay value) `shouldBe` (True, True)

  describe "daysFromTo" $ do
    it "runs from the first day of a value to the last day of the other" $ do
      daysFromTo (MonthValue (YearMonth 2019 6)) (MonthValue (YearMonth 2019 8))
        `shouldBe` (fromGregorian 2019 6 1, fromGregorian 2019 8 31)
      daysFromTo (YearValue 2019) (DayValue (fromGregorian 2019 6 15))
        `shouldBe` (fromGregorian 2019 1 1, fromGregorian 2019 6 15)
      daysFromTo (DayValue (fromGregorian 2019 6 15)) (YearValue 2019)
        `shouldBe` (fromGregorian 2019 6 15, fromGregorian 2019 12 31)
    it "takes values that come in the other order" $ do
      daysFromTo (YearValue 2020) (YearValue 2019)
        `shouldBe` (fromGregorian 2019 1 1, fromGregorian 2020 12 31)
      daysFromTo (DayValue (fromGregorian 2019 6 15))
                 (DayValue (fromGregorian 2019 6 1))
        `shouldBe` (fromGregorian 2019 6 1, fromGregorian 2019 6 15)
    it "keeps the order of two values that share a day" $ do
      -- The first value starts on the day that the second one ends
      -- on, and no later.
      daysFromTo (DayValue (fromGregorian 2019 6 30))
                 (MonthValue (YearMonth 2019 6))
        `shouldBe` (fromGregorian 2019 6 30, fromGregorian 2019 6 30)
      daysFromTo (MonthValue (YearMonth 2019 6))
                 (DayValue (fromGregorian 2019 6 1))
        `shouldBe` (fromGregorian 2019 6 1, fromGregorian 2019 6 1)
    prop "never puts the first day after the last" $
      forAll (genValueOf (oneof [genAnyDay, genEdgeDay])) $ \one ->
      forAll (genValueOf (oneof [genAnyDay, genEdgeDay])) $ \other ->
        daysFromTo one other `shouldSatisfy` uncurry (<=)

  describe "valueStartingOn and valueEndingOn" $ do
    it "are the year at the ends of a year" $ do
      valueStartingOn (fromGregorian 2019 1 1) `shouldBe` YearValue 2019
      valueEndingOn (fromGregorian 2019 12 31) `shouldBe` YearValue 2019
    it "are the month at the other ends of a month" $ do
      valueStartingOn (fromGregorian 2019 6 1)
        `shouldBe` MonthValue (YearMonth 2019 6)
      valueEndingOn (fromGregorian 2019 6 30)
        `shouldBe` MonthValue (YearMonth 2019 6)
      -- The first day of a year ends nothing but itself, and the last
      -- day starts nothing else.
      valueEndingOn (fromGregorian 2019 1 1)
        `shouldBe` DayValue (fromGregorian 2019 1 1)
      valueStartingOn (fromGregorian 2019 12 31)
        `shouldBe` DayValue (fromGregorian 2019 12 31)
    it "are the day on any other day" $ do
      valueStartingOn (fromGregorian 2019 6 15)
        `shouldBe` DayValue (fromGregorian 2019 6 15)
      valueEndingOn (fromGregorian 2019 6 15)
        `shouldBe` DayValue (fromGregorian 2019 6 15)
    prop "start and end on the day" $
      forAll (oneof [genAnyDay, genEdgeDay]) $ \day ->
        (firstDay (valueStartingOn day), lastDay (valueEndingOn day))
          `shouldBe` (day, day)
    prop "are no narrower than another value with that end" $
      forAll (oneof [genAnyDay, genEdgeDay]) $ \day ->
      forAll (genValueOf (pure day)) $ \value -> do
        when (firstDay value == day) $
          lastDay (valueStartingOn day) `shouldSatisfy` (>= lastDay value)
        when (lastDay value == day) $
          firstDay (valueEndingOn day) `shouldSatisfy` (<= firstDay value)

  describe "writtenDays" $ do
    let day = fromGregorian
    it "writes the days of a year, a month or a day as that value" $ do
      writtenDays (day 2019 1 1) (day 2019 12 31)
        `shouldBe` OneValue (YearValue 2019)
      writtenDays (day 2019 6 1) (day 2019 6 30)
        `shouldBe` OneValue (MonthValue (YearMonth 2019 6))
      writtenDays (day 2019 6 15) (day 2019 6 15)
        `shouldBe` OneValue (DayValue (day 2019 6 15))
    it "writes whole years as years and whole months as months" $ do
      writtenDays (day 2018 1 1) (day 2019 12 31)
        `shouldBe` TwoValues (YearValue 2018) (YearValue 2019)
      writtenDays (day 2019 6 1) (day 2019 8 31)
        `shouldBe` TwoValues (MonthValue (YearMonth 2019 6))
                             (MonthValue (YearMonth 2019 8))
      -- Whole months that start with a year, but end within one.
      writtenDays (day 2019 1 1) (day 2019 6 30)
        `shouldBe` TwoValues (MonthValue (YearMonth 2019 1))
                             (MonthValue (YearMonth 2019 6))
    it "writes any other days as two days" $ do
      writtenDays (day 2019 12 20) (day 2020 1 5)
        `shouldBe` TwoValues (DayValue (day 2019 12 20)) (DayValue (day 2020 1 5))
      -- One end alone is that of a year or of a month.
      writtenDays (day 2019 1 1) (day 2019 1 15)
        `shouldBe` TwoValues (DayValue (day 2019 1 1)) (DayValue (day 2019 1 15))
      writtenDays (day 2019 6 15) (day 2019 6 30)
        `shouldBe` TwoValues (DayValue (day 2019 6 15)) (DayValue (day 2019 6 30))
    let readsBack genDay =
          forAll genDay $ \from ->
          forAll (oneof [genDay, (`addDays` from) <$> choose (0, 800)]) $ \other ->
            let to = max from other
            in readDays (writtenDays from to) `shouldBe` (from, to)
    prop "writes days that read back as they were" $ readsBack genAnyDay
    prop "writes days at the ends of years and months that read back" $
      readsBack genEdgeDay
    prop "writes both ends alike" $
      forAll genEdgeDay $ \from ->
      forAll genEdgeDay $ \other ->
        writtenDays from (max from other) `shouldSatisfy` endsAlike
