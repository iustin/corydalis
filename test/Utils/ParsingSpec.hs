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

module Utils.ParsingSpec (spec) where

import           Data.Char       (isDigit)
import           Formatting
import           Test.QuickCheck

import           TestImport
import           Utils.Parsing

-- Generate a single non-digit alphabetic character
arbitraryNonDigitChar :: Gen Char
arbitraryNonDigitChar = arbitraryPrintableChar `suchThat` (not . isDigit)

-- Generate an arbitrary alphabetic string with no digits
arbitraryNonDigitString :: Gen String
arbitraryNonDigitString = listOf arbitraryNonDigitChar

spec :: Spec
spec = parallel $ do
  describe "checks parseDecimal" $ do
    prop "parses numbers correctly" $
      \num -> parseDecimal (sformat int (num::Int)) `shouldBe` Right num
    prop "reads a number of any size as an Integer" $
      -- Also numbers far beyond an Int.
      \small times -> do
        let num = small + times * 2 ^ (64 :: Int) :: Integer
        parseDecimal (sformat int num) `shouldBe` Right num
    prop "rejects a number that its type can't hold, instead of wrapping it" $
      -- A whole number of times the size of the type further on, which
      -- would wrap around to the number itself.
      \num (NonZero times) -> do
        let size = toInteger (maxBound :: Int) - toInteger (minBound :: Int) + 1
            beyond = toInteger (num :: Int) + (times :: Integer) * size
        (parseDecimal (sformat int beyond) :: Either Text Int)
          `shouldBeLeftWithMessage` "out of range"
    it "reads the two ends of a type, and nothing beyond them" $ do
      parseDecimal (sformat int (maxBound :: Int))
        `shouldBe` Right (maxBound :: Int)
      parseDecimal (sformat int (minBound :: Int))
        `shouldBe` Right (minBound :: Int)
      parseDecimal "255" `shouldBe` Right (255 :: Word8)
      (parseDecimal "256" :: Either Text Word8)
        `shouldBeLeftWithMessage` "out of range"
      (parseDecimal "-1" :: Either Text Word8)
        `shouldBeLeftWithMessage` "out of range"
    prop "rejects leftover chars" $
      \num -> (parseDecimal (sformat (int % char) (num::Int) 'a')::Either Text Int) `shouldBeLeftWithMessage` "leftover"
    prop "rejects non-numbers" $
      forAll arbitraryNonDigitString $
        \alphastr -> (parseDecimal (sformat string alphastr)::Either Text Int) `shouldBeLeftWithMessage` "does not start with a digit"

  describe "checks parseReal" $ do
    -- Below, only parsing positive numbers due to
    -- https://github.com/AJChapman/formatting/issues/88
    prop "parses numbers correctly" $
      \num ->
        let positiveNum = abs num
            parsed = parseReal (sformat float (positiveNum::Double))
        in case parsed of
             Right parsedNum -> parsedNum `shouldSatisfy` (\p -> abs (p - positiveNum) < 1e-10)
             Left err -> expectationFailure $ "Failed to parse: " ++ show err
    prop "reads each number back exactly from how it shows" $
      -- Numbers with all their digits, as well as short ones.
      forAll (oneof [arbitrary, (2 **) <$> choose (-20, 20), (/ 7) . fromIntegral <$> (arbitrary :: Gen Int)]) $
        \num -> not (isNaN num || isInfinite num) ==>
          parseReal (tshow (num :: Double)) `shouldBe` Right num
    it "rejects a number that a Double can't hold" $
      -- The zero has an exponent of 1000, as newer versions of the
      -- library read a zero with a smaller one as zero.
      forM_ ["1e999", "-1e999", "0e1000", "1e99999999"] $ \written ->
        parseReal written `shouldBeLeftWithMessage` "out of range"
    it "rejects an exponent that an Int can't hold" $
      -- 2^64 + 1, which would wrap around to 1, then 2^63, with which
      -- the number can't be computed, and the longest exponent that
      -- is read.
      forM_ [ "1e18446744073709551617", "1e9223372036854775808"
            , "1e-9223372036854775808", "1e+9223372036854775808"
            , "1E9223372036854775808", "1e1000000000000000000"
            , "1e999999999999999999" ] $ \written ->
        parseReal written `shouldBeLeftWithMessage` "out of range"
    it "reads an exponent with zeros in front, however many" $ do
      parseReal "1e0000000000000000000000012" `shouldBe` Right 1e12
      parseReal "1e-0000000000000000000000002" `shouldBe` Right 0.01
      parseReal "25e-999999999999999999" `shouldBe` Right 0
    it "reads the numbers near the ends of a Double" $ do
      parseReal "1e308" `shouldSatisfy` either (const False) (> 9e307)
      parseReal "1e-999" `shouldBe` Right 0
    prop "rejects leftover chars" $
      \num ->
        let positiveNum = abs num
        in (parseReal (sformat (float % char) (positiveNum::Double) 'a')::Either Text Double) `shouldBeLeftWithMessage` "leftover"
    prop "rejects non-numbers" $
      forAll arbitraryNonDigitString $
        \alphastr -> (parseReal (sformat string alphastr)::Either Text Double) `shouldBeLeftWithMessage` "does not start with a digit"
