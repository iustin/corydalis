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
{-# LANGUAGE NumericUnderscores #-}

module Utils.TimestampSpec (spec) where

import           Data.Fixed            (Pico)
import qualified Data.Fixed            as F
import qualified Data.Store
import           Data.Time.Clock       (secondsToNominalDiffTime)
import           Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime,
                                        utcTimeToPOSIXSeconds)
import           Data.Time.Format.ISO8601 (iso8601ParseM)
import           Test.QuickCheck

import           TestImport
import           Utils.Timestamp

-- | A 'POSIXTime' from a number of picoseconds.
fromPicos :: Integer -> POSIXTime
fromPicos = secondsToNominalDiffTime . F.MkFixed

-- | The number of picoseconds of a 'POSIXTime'.
toPicos :: POSIXTime -> Integer
toPicos t = let F.MkFixed ps = realToFrac t :: Pico in ps

-- | What 'timestampFromPOSIX' should give, computed on 'Integer's.
expected :: Integer -> Int64
expected ps =
  fromInteger . max (toInteger (minBound :: Int64))
              . min (toInteger (maxBound :: Int64)) $ ps `div` 1000

-- | Picoseconds: QuickCheck's own (small) integers, any time inside the
-- range with sub-nanosecond digits, any value up to far beyond the
-- range, and values near the ends of the range.
genPicos :: Gen Integer
genPicos = oneof
  [ arbitrary
  , (\ns ps -> toInteger (ns :: Int64) * 1000 + ps) <$> arbitrary
                                                    <*> choose (0, 999)
  , choose (-(2 ^ (80 :: Int)), 2 ^ (80 :: Int))
  , do edge <- elements [toInteger (minBound :: Int64), toInteger (maxBound :: Int64)]
       delta <- choose (-3000, 3000)
       return $ edge * 1000 + delta
  ]

-- | A time as @stat@ gives it: whole seconds plus nanoseconds.
genStat :: Gen POSIXTime
genStat = do
  secs <- choose (-9_223_372_036, 9_223_372_035) :: Gen Integer
  nsecs <- choose (0, 999_999_999) :: Gen Integer
  return $ fromIntegral secs + fromIntegral nsecs / 1_000_000_000

timeAt :: String -> POSIXTime
timeAt s = case iso8601ParseM s of
  Just t  -> utcTimeToPOSIXSeconds t
  Nothing -> error $ "bad time " <> s

spec :: Spec
spec = do
  describe "Timestamp" $
    it "round-trips through the store encoding" $
      property $ \ns -> Data.Store.decode (Data.Store.encode (Timestamp ns))
                        `shouldBe` Right (Timestamp ns)
  describe "timestampToPOSIX" $ do
    it "converts exactly" $
      property $ \ns -> toPicos (timestampToPOSIX (Timestamp ns))
                        `shouldBe` toInteger ns * 1000
    it "keeps the order of timestamps" $
      property $ \a b -> compare (timestampToPOSIX (Timestamp a))
                                 (timestampToPOSIX (Timestamp b))
                         `shouldBe` compare a b
    it "covers the years 1677 to 2262" $ do
      let year = take 4 . show . posixSecondsToUTCTime . timestampToPOSIX
      year (Timestamp minBound) `shouldBe` "1677"
      year (Timestamp maxBound) `shouldBe` "2262"
  describe "zonedTimestamp" $
    it "gives a time in the system's zone, with its offset at that time" $ do
      -- The tests run in Central European time (see Main): noon UTC on
      -- 1 July and on 15 January 2024, in summer and in winter time.
      let shown = fmap (formatTime defaultTimeLocale "%F %T %Z") . zonedTimestamp
      shown (Timestamp 1_719_835_200_000_000_000) `shouldReturn` "2024-07-01 14:00:00 CEST"
      shown (Timestamp 1_705_320_000_000_000_000) `shouldReturn` "2024-01-15 13:00:00 CET"
  describe "timestampFromPOSIX" $ do
    it "gives back any timestamp converted to POSIXTime" $
      property $ \ns -> timestampFromPOSIX (timestampToPOSIX (Timestamp ns))
                        `shouldBe` Timestamp ns
    it "converts stat times exactly" $
      forAll genStat $ \t ->
        timestampToPOSIX (timestampFromPOSIX t) `shouldBe` t
    it "drops sub-nanosecond digits towards the past, and saturates" $
      forAll genPicos $ \ps ->
        timestampFromPOSIX (fromPicos ps) `shouldBe` Timestamp (expected ps)
    it "never reverses the order of times" $
      forAll genPicos $ \a -> forAll genPicos $ \b ->
        let convert = timestampFromPOSIX . fromPicos
        in convert (min a b) <= convert (max a b)
    it "saturates times beyond the range at its ends" $ do
      timestampFromPOSIX (timeAt "2300-01-01T00:00:00Z")
        `shouldBe` Timestamp maxBound
      timestampFromPOSIX (timeAt "1600-01-01T00:00:00Z")
        `shouldBe` Timestamp minBound
    it "rounds times before the epoch towards the past" $
      timestampFromPOSIX (fromPicos (-1)) `shouldBe` Timestamp (-1)
    it "converts a recent time exactly" $
      timestampFromPOSIX (timeAt "2026-11-28T21:33:47.123456789Z")
        `shouldBe` Timestamp 1_795_901_627_123_456_789
