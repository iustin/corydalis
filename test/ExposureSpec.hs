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

module ExposureSpec (spec) where

import           Data.Either     (isLeft)
import           Test.QuickCheck (Gen, choose, forAll)

import           Exposure
import           TestImport

-- | A value given as a power of two, from an exponent in a range: so
-- that the values spread evenly over the stops.
powerOfTwo :: (Double, Double) -> Gen Double
powerOfTwo range = (2 **) <$> choose range

-- | The name of the step of a value, if it has one.
stepOf :: (Double -> Maybe a) -> (a -> Text) -> Double -> Maybe Text
stepOf step name = fmap name . step

-- | Whether a step is in the range of a group.
inRange :: (Ord a) => StepRange a -> a -> Bool
inRange (StepsUpTo hi) v     = v <= hi
inRange (StepsFromTo lo hi) v = lo <= v && v <= hi
inRange (StepsFrom lo) v     = lo <= v

-- | The name of a group and its ends, by the names of its steps.
showGroup :: (a -> Text) -> StepGroup a -> (Text, Maybe Text, Maybe Text)
showGroup name (StepGroup r n) =
  case r of
    StepsUpTo hi     -> (n, Nothing, Just (name hi))
    StepsFromTo lo hi -> (n, Just (name lo), Just (name hi))
    StepsFrom lo     -> (n, Just (name lo), Nothing)

-- | The checks of a scale that hold for all values: every step (given
-- by a value of each) reads back from its name, the steps keep the
-- order of the values, and each step is in its group, whose order is
-- that of the steps.
scaleProperties :: (Ord a, Show a)
                => String -> [Double] -> Gen Double -> (Double -> Maybe a)
                -> (Text -> Either Text a) -> (a -> Text) -> (a -> StepGroup a)
                -> Spec
scaleProperties what everyStep values step parse name groupOf = do
  it ("reads every " <> what <> " back from its name") $
    forM_ everyStep $ \v ->
      case step v of
        Just s  -> (v, parse (name s)) `shouldBe` (v, Right s)
        Nothing -> expectationFailure $ "no step for " <> show v
  prop ("keeps the order of the " <> what <> "s") $
    forAll values $ \v -> forAll values $ \w ->
      when (v <= w) $ step v `shouldSatisfy` (<= step w)
  prop ("puts each " <> what <> " in its group, in the order of the steps") $
    forAll values $ \v -> forAll values $ \w ->
      case (step v, step w) of
        (Just s, Just t) -> do
          inRange (sgRange (groupOf s)) s `shouldBe` True
          when (s <= t) $ groupOf s `shouldSatisfy` (<= groupOf t)
          -- The groups don't overlap: a step in the range of a group
          -- is in that group.
          when (inRange (sgRange (groupOf s)) t) $ groupOf t `shouldBe` groupOf s
        _ -> expectationFailure $ "no step for " <> show (v, w)

-- | The checks of the bounds of a scale: the values at its ends have
-- the step of that name, which reads back; a file's value beyond them
-- (up to the limits of a 'Double') counts as the step at its end, and
-- a search for one is invalid.
boundChecks :: (Eq a, Show a)
            => (Double -> Maybe a) -> (Text -> Either Text a) -> (a -> Text)
            -> [(Double, Text)] -> [(Double, Double)] -> [Text] -> Spec
boundChecks step parse name ends beyond searches = do
  it "names the steps at the ends of the scale, and reads them back" $
    forM_ ends $ \(v, n) ->
      case step v of
        Just s  -> (name s, parse n) `shouldBe` (n, Right s)
        Nothing -> expectationFailure $ "no step for " <> show v
  it "reads a file's value beyond the scale as the step at its end" $
    forM_ beyond $ \(v, end) -> (v, step v) `shouldBe` (v, step end)
  it "refuses to search for a value beyond the scale" $
    forM_ searches $ \t -> (t, parse t) `shouldSatisfy` (isLeft . snd)

spec :: Spec
spec = parallel $ do
  describe "shutter speeds" $ do
    it "reads a time as the nearest third of a stop, named as marked" $ do
      map (stepOf shutterStop showShutterStop)
        [0.004, 1 / 256, 0.0025, 1 / 8000, 1 / 60, 0.5, 0.8, 1, 1.3, 2, 30]
        `shouldBe` map Just
        [ "1/250s", "1/250s", "1/400s", "1/8000s", "1/60s", "1/2s", "0.8s"
        , "1s", "1.3s", "2s", "30s" ]
    it "names the steps slower than the cameras' markings in the same series" $
      [stepOf shutterStop showShutterStop (2 ** (k / 3)) | k <- [16 .. 41]]
        `shouldBe` map Just
        [ "40s", "50s", "60s", "80s", "100s", "130s", "160s", "200s", "250s"
        , "320s", "400s", "500s", "640s", "800s", "1000s", "1300s", "1600s"
        , "2000s", "2500s", "3200s", "4000s", "5000s", "6400s", "8000s"
        , "10000s", "12800s" ]
    it "reads a speed set in half stops as the same third, from its exact value or its marking" $
      -- 1/90 s and 1/350 s are halfway between two thirds, exactly
      -- (by the APEX tags) or nearly (as marked).
      forM_ [(-19.5, 1 / 90), (-25.5, 1 / 350), (1.5, 1.5)] $ \(thirds, marked) ->
        shutterStop (2 ** (thirds / 3)) `shouldBe` shutterStop marked
    it "has no step for a time that isn't positive" $
      map shutterStop [0, -1, 0 / 0, 1 / 0] `shouldBe` [Nothing, Nothing, Nothing, Nothing]
    it "reads a speed in seconds or as a fraction of one, with or without s" $ do
      map (fmap showShutterStop . parseShutterStop) ["1/250", "1/250s", "2", "2s", "0.5"]
        `shouldBe` map Right ["1/250s", "1/250s", "2s", "2s", "1/2s"]
      parseShutterStop "0" `shouldSatisfy` isLeft
      parseShutterStop "fast" `shouldSatisfy` isLeft
    it "groups the speeds by the full stop at or below them" $
      map (fmap (showGroup showShutterStop . shutterGroup) . shutterStop)
        [ 1 / 64000, 1 / 20000, 1 / 16000, 1 / 10000, 1 / 8000, 1 / 400
        , 1 / 250, 1 / 160, 0.6, 1, 1.6, 8, 15, 25, 30, 3600 ]
        `shouldBe` map Just
        [ ("faster than 1/16000s", Nothing, Just "1/20000s")
        , ("faster than 1/16000s", Nothing, Just "1/20000s")
        , ("1/16000s", Just "1/16000s", Just "1/10000s")
        , ("1/16000s", Just "1/16000s", Just "1/10000s")
        , ("1/8000s", Just "1/8000s", Just "1/5000s")
        , ("1/500s", Just "1/500s", Just "1/320s")
        , ("1/250s", Just "1/250s", Just "1/160s")
        , ("1/250s", Just "1/250s", Just "1/160s")
        , ("1/2s", Just "1/2s", Just "0.8s")
        , ("1s", Just "1s", Just "1.6s")
        , ("1s", Just "1s", Just "1.6s")
        , ("8s", Just "8s", Just "13s")
        , ("15s", Just "15s", Just "25s")
        , ("15s", Just "15s", Just "25s")
        , ("30s and slower", Just "30s", Nothing)
        , ("30s and slower", Just "30s", Nothing) ]
    boundChecks shutterStop parseShutterStop showShutterStop
      [(1 / 320000, "1/320000s"), (4 * 3600, "12800s")]
      [ (1 / 1000000, 1 / 320000), (1e-323, 1 / 320000), (86400, 4 * 3600)
      , (1.7e308, 4 * 3600) ]
      ["1/1000000", "1/1e300", "1e-309", "86400", "1.7e308"]
    scaleProperties "shutter speed" [2 ** (k / 3) | k <- [-55 .. 41]]
      (powerOfTwo (-18, 13.8)) shutterStop
      parseShutterStop showShutterStop shutterGroup

  describe "apertures" $ do
    it "reads an f-number as the nearest third of a stop, named as marked" $
      map (stepOf apertureStop showApertureStop)
        [1, 1.1, 1.2, 1.4, 1.7, 1.8, 2.83, 3.5, 4.5, 5.6, 6.3, 7.1, 11, 22, 22.6]
        `shouldBe` map Just
        [ "1", "1.1", "1.2", "1.4", "1.8", "1.8", "2.8", "3.5", "4.5", "5.6"
        , "6.3", "7.1", "11", "22", "22" ]
    it "names the apertures faster than f/1 f/0.95, and not f/1" $
      map (stepOf apertureStop showApertureStop) [0.9, 0.95, 0.97, 0.98, 0.8]
        `shouldBe` map Just ["0.95", "0.95", "0.95", "1", "0.8"]
    it "reads an aperture set in half stops as the same third, from its exact value or its marking" $
      forM_ [(1.5, 1.2), (4.5, 1.7), (10.5, 3.4), (13.5, 4.8)] $ \(thirds, marked) ->
        apertureStop (2 ** (thirds / 6)) `shouldBe` apertureStop marked
    it "has no step for an f-number that isn't positive" $
      map apertureStop [0, -2.8, 0 / 0, 1 / 0] `shouldBe` [Nothing, Nothing, Nothing, Nothing]
    it "reads an aperture with or without f/" $ do
      map (fmap showApertureStop . parseApertureStop) ["2.8", "f/2.8", "f/0.95"]
        `shouldBe` map Right ["2.8", "2.8", "0.95"]
      parseApertureStop "f/" `shouldSatisfy` isLeft
    it "groups the apertures by the classic marking at or below them" $
      map (fmap (sgName . apertureGroup) . apertureStop)
        [ 0.8, 0.95, 1, 1.1, 1.2, 1.4, 1.6, 1.8, 2, 2.2, 2.5, 2.8, 3.2, 3.5
        , 4, 4.5, 5, 5.6, 6.3, 7.1, 8, 9, 10, 11, 13, 14, 16, 18, 20, 22, 32 ]
        `shouldBe` map Just
        [ "under f/1", "under f/1", "f/1", "f/1", "f/1.2", "f/1.4", "f/1.4"
        , "f/1.8", "f/2", "f/2", "f/2", "f/2.8", "f/2.8", "f/3.5", "f/4"
        , "f/4.5", "f/4.5", "f/5.6", "f/6.3", "f/6.3", "f/8", "f/8", "f/8"
        , "f/11", "f/11", "f/11", "f/16", "f/16", "f/16", "f/22 and smaller"
        , "f/22 and smaller" ]
    it "gives a group the range of its apertures" $
      map (fmap (showGroup showApertureStop . apertureGroup) . apertureStop) [0.95, 1.2, 2.2, 22]
        `shouldBe` map Just
        [ ("under f/1", Nothing, Just "0.95")
        , ("f/1.2", Just "1.2", Just "1.2")
        , ("f/2", Just "2", Just "2.5")
        , ("f/22 and smaller", Just "22", Nothing) ]
    boundChecks apertureStop parseApertureStop showApertureStop
      [(0.35, "0.35"), (128, "128")]
      [(0.3, 0.35), (0.2, 0.35), (1e-323, 0.35), (180, 128), (1.7e308, 128)]
      ["0.3", "f/0.2", "f/180", "1.7e308"]
    scaleProperties "aperture" [2 ** (k / 6) | k <- [-9 .. 42]]
      (powerOfTwo (-1.5, 7.5)) apertureStop
      parseApertureStop showApertureStop apertureGroup

  describe "ISO speeds" $ do
    it "reads an ISO speed as the nearest third of a stop, named as marked" $
      map (fmap showIsoStop . isoStop)
        [50, 64, 100, 125, 160, 200, 250, 6400, 12800, 25600, 102400]
        `shouldBe` map Just
        [ "50", "64", "100", "125", "160", "200", "250", "6400", "12800"
        , "25600", "102400" ]
    it "names the extended ISO speeds by the cameras' series" $
      map (fmap showIsoStop . isoStop) [819200, 1638400, 3280000]
        `shouldBe` map Just ["819200", "1638400", "3276800"]
    it "names the steps below the cameras' markings in the same series" $
      map (fmap showIsoStop . isoStop) [1, 2, 3, 4, 5, 6, 8]
        `shouldBe` map Just ["1", "2", "3", "4", "5", "6", "8"]
    it "has no step for an ISO speed that isn't positive" $
      map isoStop [0, -100] `shouldBe` [Nothing, Nothing]
    it "reads an ISO speed as a whole number" $ do
      fmap showIsoStop (parseIsoStop "400") `shouldBe` Right "400"
      parseIsoStop "400.5" `shouldSatisfy` isLeft
      parseIsoStop "0" `shouldSatisfy` isLeft
    it "groups the ISO speeds by the full stop at or below them" $
      map (fmap (showGroup showIsoStop . isoGroup) . isoStop)
        [25, 50, 64, 80, 100, 160, 200, 12800, 20000, 25600, 102400]
        `shouldBe` map Just
        [ ("under ISO 64", Nothing, Just "50")
        , ("under ISO 64", Nothing, Just "50")
        , ("ISO 64", Just "64", Just "80")
        , ("ISO 64", Just "64", Just "80")
        , ("ISO 100", Just "100", Just "160")
        , ("ISO 100", Just "100", Just "160")
        , ("ISO 200", Just "200", Just "320")
        , ("ISO 12800", Just "12800", Just "20000")
        , ("ISO 12800", Just "12800", Just "20000")
        , ("ISO 25600 and higher", Just "25600", Nothing)
        , ("ISO 25600 and higher", Just "25600", Nothing) ]
    boundChecks (isoStop . round) parseIsoStop showIsoStop
      [(1, "1"), (12800000, "13107200")]
      [(100000000, 12800000), (1.7e308, 12800000)]
      ["100000000", pack (replicate 309 '9'), pack (replicate 400 '9')]
    -- The steps a whole ISO speed can fall on.
    scaleProperties "ISO speed" [100 * 2 ** (k / 3) | k <- [-20 .. 51]]
      (powerOfTwo (0, 23.6)) (isoStop . round)
      parseIsoStop showIsoStop isoGroup
