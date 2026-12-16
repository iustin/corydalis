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

module Exif.MegapixelCountSpec (spec) where

import           Data.Either          (isLeft)
import           Formatting           (fixed, int, sformat)
import           Test.QuickCheck      (Gen, choose, forAll, oneof)

import           Exif.MegapixelCount
import           Exif.StepGroup       (StepGroup (..))
import           Exif.StepGroupChecks
import           TestImport

-- | Megapixel counts, from the smallest pictures to panoramas, with
-- as many decimals as a computed size has.
counts :: Gen Double
counts = oneof [choose (0, 2), choose (0, 120)]

-- | What a typed count stands for: its lowest and highest counts.
querySpan :: MegapixelQuery -> (Text, Text)
querySpan q = (showMegapixelCount (queryLowest q), showMegapixelCount (queryHighest q))

spec :: Spec
spec = parallel $ do
  describe "megapixel counts" $ do
    it "reads a count as the nearest tenth of a megapixel" $
      map (fmap showMegapixelCount . megapixelCount)
        [24.24, 24.25, 19.96, 15.9, 0.5184, 0.04, 0, 102]
        `shouldBe` map Just
        ["24.2", "24.3", "20.0", "15.9", "0.5", "0.0", "0.0", "102.0"]
    it "has no count for a size that is negative or not a number" $
      map megapixelCount [-1, -0.04, 0 / 0, 1 / 0]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing]
    prop "keeps the order of the sizes" $
      forAll counts $ \v -> forAll counts $ \w ->
        when (v <= w) $ megapixelCount v `shouldSatisfy` (<= megapixelCount w)
  describe "typed megapixel counts" $ do
    it "reads a whole number as every count that rounds to it" $
      map (fmap querySpan . parseMegapixelQuery) ["12", "24", "0", "12MP", "12mp"]
        `shouldBe` map Right
        [ ("11.5", "12.4"), ("23.5", "24.4"), ("0.0", "0.4")
        , ("11.5", "12.4"), ("11.5", "12.4") ]
    it "reads a number with decimals as its tenth" $
      map (fmap querySpan . parseMegapixelQuery) ["12.2", "12.0", "12.25", "0.5mp"]
        `shouldBe` map Right
        [("12.2", "12.2"), ("12.0", "12.0"), ("12.3", "12.3"), ("0.5", "0.5")]
    it "reads a count up to a billion" $
      map (fmap showMegapixelQuery . parseMegapixelQuery) ["999999999", "999999999.9"]
        `shouldBe` map Right ["999999999", "999999999.9"]
    it "refuses what isn't a count" $
      forM_ [ "", "-1", "-0.5", "twelve", "1/2", "12 MP", "MP", "12.2.2"
            , "1000000000", "1000000000.0", "999999999.95"
            , "18446744073709551628" ] $ \t ->
        parseMegapixelQuery t `shouldSatisfy` isLeft
    it "shows a count as it was typed" $
      map (fmap showMegapixelQuery . parseMegapixelQuery) ["12", "12.0", "12.2", "12MP", "12.25"]
        `shouldBe` map Right ["12", "12.0", "12.2", "12", "12.3"]
    prop "reads each count back from how it shows" $
      forAll counts $ \v ->
        forM_ [sformat int (round v :: Int), sformat (fixed 1) v] $ \t ->
          case parseMegapixelQuery t of
            Right q -> parseMegapixelQuery (showMegapixelQuery q) `shouldBe` Right q
            Left e  -> expectationFailure $ unpack e
  describe "groups" $ do
    it "groups the counts between the sensor generations" $
      map (fmap (showGroup showMegapixelCount . megapixelGroup) . megapixelCount)
        [0.5, 0.95, 1, 2.45, 15.9, 16.08, 19.96, 20.16, 22.96, 49.8, 50.3, 79.9, 80, 102]
        `shouldBe` map Just
        [ ("under 1 MP", Nothing, Just "0.9")
        , ("1 to 2.5 MP", Just "1.0", Just "2.4")
        , ("1 to 2.5 MP", Just "1.0", Just "2.4")
        , ("2.5 to 4.5 MP", Just "2.5", Just "4.4")
        , ("14 to 19 MP", Just "14.0", Just "18.9")
        , ("14 to 19 MP", Just "14.0", Just "18.9")
        , ("19 to 23 MP", Just "19.0", Just "22.9")
        , ("19 to 23 MP", Just "19.0", Just "22.9")
        , ("23 to 28 MP", Just "23.0", Just "27.9")
        , ("43 to 55 MP", Just "43.0", Just "54.9")
        , ("43 to 55 MP", Just "43.0", Just "54.9")
        , ("55 to 80 MP", Just "55.0", Just "79.9")
        , ("80 MP and more", Just "80.0", Nothing)
        , ("80 MP and more", Just "80.0", Nothing)
        ]
    it "has fourteen groups, from under 1 MP to 80 MP and more" $
      map sgName (ordNub (mapMaybe (fmap megapixelGroup . megapixelCount) [0, 0.1 .. 120]))
        `shouldBe`
        [ "under 1 MP", "1 to 2.5 MP", "2.5 to 4.5 MP", "4.5 to 7.5 MP", "7.5 to 11 MP"
        , "11 to 14 MP", "14 to 19 MP", "19 to 23 MP", "23 to 28 MP", "28 to 34 MP"
        , "34 to 43 MP", "43 to 55 MP", "55 to 80 MP", "80 MP and more" ]
    it "changes the notes only where a group starts" $
      notesStartGroups megapixelGroupStarts megapixelNotes
    it "orders the typed counts by the lowest count that they stand for, then the highest" $
      map (\(a, b) -> (\qa qb -> (querySpan (min qa qb), querySpan (max qa qb)))
                        <$> parseMegapixelQuery a <*> parseMegapixelQuery b)
        [("12", "12.0"), ("12.0", "12"), ("12.5", "12"), ("12", "11.4"), ("12", "11.5")]
        `shouldBe` map Right
        [ (("11.5", "12.4"), ("12.0", "12.0")), (("11.5", "12.4"), ("12.0", "12.0"))
        , (("11.5", "12.4"), ("12.5", "12.5")), (("11.4", "11.4"), ("11.5", "12.4"))
        , (("11.5", "11.5"), ("11.5", "12.4")) ]
    prop "puts each count in its group, in the order of the counts" $
      forAll counts $ \v -> forAll counts $ \w ->
        case (megapixelCount v, megapixelCount w) of
          (Just s, Just t) -> groupsHold megapixelGroup s t
          _                -> expectationFailure $ "no count for " <> show (v, w)
