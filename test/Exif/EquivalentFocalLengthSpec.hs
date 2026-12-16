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

module Exif.EquivalentFocalLengthSpec (spec) where

import           Data.Either                (isLeft)
import           Test.QuickCheck            (Gen, choose, forAll)

import           Exif.EquivalentFocalLength
import           Exif.StepGroup             (StepGroup (..))
import           Exif.StepGroupChecks
import           TestImport

-- | Focal lengths, spread evenly over the doublings of all the lengths
-- that have one, from half a millimetre to below a kilometre.
lengths :: Gen Double
lengths = (2 **) <$> choose (-1, 19.9)

spec :: Spec
spec = parallel $ do
  describe "focal lengths" $ do
    it "reads a length as the nearest millimetre" $
      map (fmap showEquivalentFocalLength . equivalentFocalLength)
        [24, 27.6, 27.5, 27.49, 0.5, 2000, 999999.4]
        `shouldBe` map Just ["24mm", "28mm", "28mm", "27mm", "1mm", "2000mm", "999999mm"]
    it "has no focal length for a length that isn't one" $
      map equivalentFocalLength [0, 0.4, -24, 0 / 0, 1 / 0, 1e6, 999999.5]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]
    it "reads a length with or without the unit" $
      map (fmap showEquivalentFocalLength . parseEquivalentFocalLength) ["24", "24mm", "27.6", "27.6mm"]
        `shouldBe` map Right ["24mm", "24mm", "28mm", "28mm"]
    it "refuses what isn't a length" $
      forM_ ["", "mm", "0", "-24", "24 mm", "wide", "1/2"] $ \t ->
        parseEquivalentFocalLength t `shouldSatisfy` isLeft
    prop "reads each length back from its name" $
      forAll lengths $ \v ->
        case equivalentFocalLength v of
          Just l  -> parseEquivalentFocalLength (showEquivalentFocalLength l) `shouldBe` Right l
          Nothing -> expectationFailure $ "no length for " <> show v
    prop "keeps the order of the lengths" $
      forAll lengths $ \v -> forAll lengths $ \w ->
        when (v <= w) $ equivalentFocalLength v `shouldSatisfy` (<= equivalentFocalLength w)
  describe "groups" $ do
    it "groups the lengths by the prime at or below them" $
      map (fmap (showGroup showEquivalentFocalLength . focalLengthGroup) . equivalentFocalLength)
        [8, 13.4, 14, 23, 24, 28, 35, 50, 52, 85, 135, 200, 300, 499, 500, 1200]
        `shouldBe` map Just
        [ ("under 14mm", Nothing, Just "13mm")
        , ("under 14mm", Nothing, Just "13mm")
        , ("14 to 24mm", Just "14mm", Just "23mm")
        , ("14 to 24mm", Just "14mm", Just "23mm")
        , ("24 to 35mm", Just "24mm", Just "34mm")
        , ("24 to 35mm", Just "24mm", Just "34mm")
        , ("35 to 50mm", Just "35mm", Just "49mm")
        , ("50 to 85mm", Just "50mm", Just "84mm")
        , ("50 to 85mm", Just "50mm", Just "84mm")
        , ("85 to 135mm", Just "85mm", Just "134mm")
        , ("135 to 200mm", Just "135mm", Just "199mm")
        , ("200 to 300mm", Just "200mm", Just "299mm")
        , ("300 to 500mm", Just "300mm", Just "499mm")
        , ("300 to 500mm", Just "300mm", Just "499mm")
        , ("500mm and longer", Just "500mm", Nothing)
        , ("500mm and longer", Just "500mm", Nothing)
        ]
    it "has ten groups, from under 14mm to 500mm and longer" $
      map sgName (ordNub (mapMaybe (fmap focalLengthGroup . equivalentFocalLength) [1 .. 1000]))
        `shouldBe`
        [ "under 14mm", "14 to 24mm", "24 to 35mm", "35 to 50mm", "50 to 85mm"
        , "85 to 135mm", "135 to 200mm", "200 to 300mm", "300 to 500mm", "500mm and longer" ]
    it "changes the notes only where a group starts" $
      notesStartGroups focalLengthGroupStarts focalLengthNotes
    prop "puts each length in its group, in the order of the lengths" $
      forAll lengths $ \v -> forAll lengths $ \w ->
        case (equivalentFocalLength v, equivalentFocalLength w) of
          (Just s, Just t) -> groupsHold focalLengthGroup s t
          _                -> expectationFailure $ "no length for " <> show (v, w)
