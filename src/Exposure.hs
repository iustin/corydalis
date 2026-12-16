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

{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE NoImplicitPrelude  #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE ViewPatterns       #-}

-- | The exposure settings of a picture (its shutter speed, aperture
-- and ISO) as steps of their scales: each value is read as the
-- nearest third of a stop, which is how cameras set them, and named
-- as cameras mark them. Searches and statistics compare these steps,
-- not the exact values that the files give, which differ by a
-- rounding from the marked ones (a shutter speed of 1/250 s is
-- 0.004 s, or 1/256 s, by camera).
--
-- The list pages show the steps in groups, one for each of the
-- classic markings (full stops for shutter speeds and ISO, the
-- common marked apertures).

module Exposure ( ShutterStop
                , ApertureStop
                , IsoStop
                , shutterStop
                , apertureStop
                , isoStop
                , parseShutterStop
                , parseApertureStop
                , parseIsoStop
                , showShutterStop
                , showApertureStop
                , showIsoStop
                , StepRange(..)
                , StepGroup(..)
                , shutterGroup
                , apertureGroup
                , isoGroup
                ) where

import           Control.DeepSeq     (rwhnf)
import           Data.Data           (Data)
import qualified Data.Map.Strict     as Map
import           Data.Store          (Store)
import qualified Data.Text           as Text

import           Import.NoFoundation
import           Utils.Parsing       (parseDecimal, parseReal)

-- | A shutter speed, as the number of thirds of a stop from one
-- second; a faster speed is a lower step.
newtype ShutterStop = ShutterStop Int
  deriving (Show, Eq, Ord, Generic, Data)

instance Store ShutterStop

instance NFData ShutterStop where
  rnf = rwhnf

-- | An aperture (f-number), as the number of thirds of a stop from
-- f/1; a larger aperture (a lower f-number) is a lower step. The step
-- below f/1 is named f/0.95, the aperture of the lenses faster than
-- f/1, which would otherwise read as f/1.
newtype ApertureStop = ApertureStop Int
  deriving (Show, Eq, Ord, Generic, Data)

instance Store ApertureStop

instance NFData ApertureStop where
  rnf = rwhnf

-- | An ISO speed, as the number of thirds of a stop from ISO 100.
newtype IsoStop = IsoStop Int
  deriving (Show, Eq, Ord, Generic, Data)

instance Store IsoStop

instance NFData IsoStop where
  rnf = rwhnf

-- | The nearest third of a stop of a value, given how many thirds of
-- a stop double it, from a value at step zero; only for a positive and
-- finite value. Step by step:
--
-- 1. @v / zero@ makes the value relative to step zero (1 s, f/1 or ISO
--    100): ISO 400 becomes 4.
--
-- 2. @logBase 2@ counts its doublings from step zero: 2 for ISO 400,
--    about -7.97 for 1/250 s.
--
-- 3. Multiplying by @thirds@ turns doublings into thirds of a stop: 3
--    for times and ISO speeds, where a stop doubles the value, and 6
--    for f-numbers, which grow by the square root of two for each
--    stop, so that doubling one is two stops. 1/250 s is -23.9 thirds.
--
-- 4. @floor (x + 0.5)@ rounds to the nearest third, halfway up, not
--    to the even one as 'round' does. A setting in half stops falls
--    halfway between two thirds: its exact value (from the APEX tags
--    of a file, which give the settings as base-2 logarithms) exactly
--    halfway, and its marked value (1/90 s, f/1.7) a little closer to
--    the higher third, so that both read as the higher third, as the
--    same step. 'round' would put the exact value on the even third,
--    which is the lower one for half of the settings.
--
-- 5. The extra billionth of a step makes a value a rounding error
--    below halfway (25.4999999… for 25.5) read as halfway too; it is
--    far too small to move any other value to the next step.
--
-- A value that isn't positive and finite (zero, a negative number,
-- NaN or infinity) has no step, so the logarithm, and so its 'floor',
-- is always finite.
nearestThird :: Double -> Double -> Double -> Maybe Int
nearestThird thirds zero v
  | v > 0 && not (isInfinite v) =
      Just . floor $ thirds * logBase 2 (v / zero) + 0.5 + 1e-9
  | otherwise = Nothing

-- | The lowest and the highest step of a scale. Each scale is bounded
-- a little beyond the values of real cameras and lenses, so that the
-- value of every step, and so its name, is finite, which those of a
-- value near the limits of a 'Double' wouldn't be.
type Bounds = (Int, Int)

-- | A step of a file's value, kept within the bounds of its scale: a
-- value beyond them (from a camera faster than the scale, or a damaged
-- file) counts as the step at that end.
clampStep :: Bounds -> Int -> Int
clampStep (lowest, highest) = max lowest . min highest

-- | A step of a searched value, only within the bounds of its scale.
boundStep :: Bounds -> Int -> Maybe Int
boundStep (lowest, highest) k = k <$ guard (lowest <= k && k <= highest)

-- | The bounds of the shutter speeds: 1/64000 s to 1 hour (whose
-- nearest third is named 3300 s).
shutterBounds :: Bounds
shutterBounds = (-48, 35)

-- | The bounds of the apertures: f/0.25 to f/128.
apertureBounds :: Bounds
apertureBounds = (-12, 42)

-- | The bounds of the ISO speeds: ISO 1 to ISO 512000.
isoBounds :: Bounds
isoBounds = (-20, 37)

-- | The step of a time in seconds: thirds of a stop from 1 s, three
-- for each doubling of the time (a stop doubles it), so 2 s is 3, 1/2 s
-- is -3 and 1/250 s is -24; the faster speeds have the lower steps.
shutterThird :: Double -> Maybe Int
shutterThird = nearestThird 3 1

-- | The step of an f-number: thirds of a stop from f/1, six for each
-- doubling of the f-number (a stop multiplies it by the square root
-- of two), so f/1.4 is 3, f/2 is 6 and f/2.8 is 9; the larger
-- apertures have the lower steps.
--
-- f/0.95 is an exception. Its nearest third is f/1 (step 0), as it is
-- less than a sixth of a stop (f/0.945) below it, but lenses of f/0.95
-- are faster than those of f/1 and sold as such, so a value from
-- f/0.945 up to f/0.975 (halfway between f/0.95 and f/1) that would
-- read as step 0 reads as the step below, -1, which is named f/0.95.
-- That step then holds f/0.84 to f/0.975, about a third and a
-- quarter wide.
apertureThird :: Double -> Maybe Int
apertureThird n = belowOne <$> nearestThird 6 1 n
  where belowOne 0 | n < 0.975 = -1
        belowOne k             = k

-- | The step of an ISO speed: thirds of a stop from ISO 100, three for
-- each doubling of the speed (a stop doubles it), so ISO 200 is 3, ISO
-- 400 is 6 and ISO 50 is -3. An ISO speed is a whole number.
isoThird :: Integer -> Maybe Int
isoThird = nearestThird 3 100 . fromInteger

-- | The shutter speed of a file's time in seconds.
shutterStop :: Double -> Maybe ShutterStop
shutterStop = fmap (ShutterStop . clampStep shutterBounds) . shutterThird

-- | The aperture of a file's f-number.
apertureStop :: Double -> Maybe ApertureStop
apertureStop = fmap (ApertureStop . clampStep apertureBounds) . apertureThird

-- | The ISO step of a file's ISO speed.
isoStop :: Integer -> Maybe IsoStop
isoStop = fmap (IsoStop . clampStep isoBounds) . isoThird

-- | The names of the steps of a scale, from a first step: the
-- markings of cameras.
markings :: Int -> [Double] -> Map.Map Int Double
markings lowest = Map.fromList . zip [lowest ..]

-- | The fast shutter speeds, from 1/2 s, by their denominators, from
-- the fastest.
fastShutters :: Map.Map Int Double
fastShutters = markings (-48) $ reverse
  [ 2, 2.5, 3, 4, 5, 6, 8, 10, 13, 15, 20, 25, 30, 40, 50, 60, 80, 100
  , 125, 160, 200, 250, 320, 400, 500, 640, 800, 1000, 1250, 1600, 2000
  , 2500, 3200, 4000, 5000, 6400, 8000, 10000, 12800, 16000, 20000
  , 25600, 32000, 40000, 50000, 64000 ]

-- | The slow shutter speeds, slower than 1/2 s, in seconds.
slowShutters :: Map.Map Int Double
slowShutters = markings (-2)
  [ 0.6, 0.8, 1, 1.3, 1.6, 2, 2.5, 3.2, 4, 5, 6, 8, 10, 13, 15, 20, 25
  , 30 ]

-- | The marked apertures, from f/0.8 to f/128.
apertures :: Map.Map Int Double
apertures = markings (-2)
  [ 0.8, 0.95, 1, 1.1, 1.2, 1.4, 1.6, 1.8, 2, 2.2, 2.5, 2.8, 3.2, 3.5, 4
  , 4.5, 5, 5.6, 6.3, 7.1, 8, 9, 10, 11, 13, 14, 16, 18, 20, 22, 25, 29
  , 32, 36, 40, 45, 51, 57, 64, 72, 80, 90, 101, 114, 128 ]

-- | The marked ISO speeds, from ISO 10 to ISO 512000.
isoSpeeds :: Map.Map Int Double
isoSpeeds = markings (-10)
  [ 10, 12, 16, 20, 25, 32, 40, 50, 64, 80, 100, 125, 160, 200, 250, 320
  , 400, 500, 640, 800, 1000, 1250, 1600, 2000, 2500, 3200, 4000, 5000
  , 6400, 8000, 10000, 12800, 16000, 20000, 25600, 32000, 40000, 51200
  , 64000, 80000, 102400, 128000, 160000, 204800, 256000, 320000
  , 409600, 512000 ]

-- | The value of a step without a marking: the exact value, with two
-- significant digits, which is close enough to read back as the same
-- step.
unmarked :: Double -> Int -> Double -> Double
unmarked thirds k zero = twoDigits (zero * 2 ** (fromIntegral k / thirds))

-- | A positive number with two significant digits.
twoDigits :: Double -> Double
twoDigits v =
  let e = floor (logBase 10 v) - 1 :: Int
      digits = round (v / 10 ^^ e) :: Integer
  in if e < 0
       then fromInteger digits / 10 ^ negate e
       else fromInteger (digits * 10 ^ e)

-- | The name of a step, from its marking, or else its exact value.
stepName :: Map.Map Int Double -> Double -> Double -> Int -> Text
stepName names thirds zero k =
  sformat shortest . fromMaybe (unmarked thirds k zero) $ Map.lookup k names

-- | The name of a shutter speed, as cameras show it: @1/250s@, @0.8s@
-- or @30s@. It reads back as the same speed. A fast speed is named by
-- its denominator, which a third of a stop faster multiplies by the
-- cube root of two, as a third of a stop slower does the time.
showShutterStop :: ShutterStop -> Text
showShutterStop (ShutterStop k)
  | k <= -3   = "1/" <> stepName fastShutters (-3) 1 k <> "s"
  | otherwise = stepName slowShutters 3 1 k <> "s"

-- | The name of an aperture, without its @f/@: @2.8@. It reads back
-- as the same aperture.
showApertureStop :: ApertureStop -> Text
showApertureStop (ApertureStop k) = stepName apertures 6 1 k

-- | The name of an ISO speed: @400@. It reads back as the same speed.
-- An ISO speed is a whole number, so is the name of a speed without a
-- marking (which only the speeds below ISO 10 are).
showIsoStop :: IsoStop -> Text
showIsoStop (IsoStop k) =
  maybe (sformat int (round (unmarked 3 k 100) :: Integer)) (sformat shortest)
        (Map.lookup k isoSpeeds)

-- | A step read from a search, if it is one.
validStep :: Text -> Maybe a -> Either Text a
validStep t = maybe (Left $ "Invalid value '" <> t <> "'") Right

-- | Reads a number, which must be the value of a step of its scale.
readStep :: Bounds -> (Double -> Maybe Int) -> Text -> Either Text Int
readStep bounds step t =
  parseReal t >>= validStep t . (boundStep bounds <=< step)

-- | Reads a shutter speed, in seconds (@2@) or as a fraction of a
-- second (@1/250@), with an optional @s@.
parseShutterStop :: Text -> Either Text ShutterStop
parseShutterStop (dropSuffix "s" -> v) =
  case Text.stripPrefix "1/" v of
    Just d  -> ShutterStop <$> readStep shutterBounds (shutterThird . recip) d
    Nothing -> ShutterStop <$> readStep shutterBounds shutterThird v

-- | Reads an aperture, with an optional @f/@: @2.8@ or @f/2.8@.
parseApertureStop :: Text -> Either Text ApertureStop
parseApertureStop v =
  ApertureStop <$>
    readStep apertureBounds apertureThird (fromMaybe v (Text.stripPrefix "f/" v))

-- | Reads an ISO speed, a whole number: @400@.
parseIsoStop :: Text -> Either Text IsoStop
parseIsoStop t =
  parseDecimal t >>= fmap IsoStop . validStep t . (boundStep isoBounds <=< isoThird)

-- | Where a group of steps starts and ends; the groups' order is that
-- of their steps (the derived order relies on the order of the
-- constructors).
data StepRange a
  = StepsUpTo !a        -- ^ This step, and every lower one.
  | StepsFromTo !a !a   -- ^ The steps from the first to the second.
  | StepsFrom !a        -- ^ This step, and every higher one.
  deriving (Show, Eq, Ord)

-- | A group of steps, which the list page of a setting shows as one
-- row, and its name.
data StepGroup a = StepGroup
  { sgRange :: !(StepRange a)
  , sgName  :: !Text
  } deriving (Show, Eq, Ord)

-- | The group of a shutter speed: that of the full stop faster than
-- it or equal to it, as each full stop holds the speeds up to the next
-- one (1/250 s holds 1/200 s and 1/160 s), from faster than 1/16000 s
-- to 30 s and slower.
shutterGroup :: ShutterStop -> StepGroup ShutterStop
shutterGroup (ShutterStop k)
  | k < fastest = StepGroup (StepsUpTo (ShutterStop (fastest - 1)))
                    ("faster than " <> name fastest)
  | k >= slowest = StepGroup (StepsFrom (ShutterStop slowest))
                     (name slowest <> " and slower")
  | otherwise = StepGroup (StepsFromTo (ShutterStop stop) (ShutterStop (stop + 2)))
                  (name stop)
  where fastest = -42
        slowest = 15
        stop = 3 * (k `div` 3)
        name = showShutterStop . ShutterStop

-- | The group of an aperture: that of the classic marking at or below
-- it (f/2 holds f/2.2 and f/2.5), from below f/1 to f/22 and smaller.
apertureGroup :: ApertureStop -> StepGroup ApertureStop
apertureGroup (ApertureStop k)
  | k < 0 = StepGroup (StepsUpTo (ApertureStop (-1))) "under f/1"
  | k >= smallest = StepGroup (StepsFrom (ApertureStop smallest))
                      (name smallest <> " and smaller")
  | otherwise =
      -- Some start is above k, which is below the last one, so the
      -- default is never used.
      let (start, next) = fromMaybe (k, k + 1) $
                            find (\(_, n) -> k < n) (zip starts (drop 1 starts))
      in StepGroup (StepsFromTo (ApertureStop start) (ApertureStop (next - 1)))
                   (name start)
  where
    -- The classic markings: f/1, 1.2, 1.4, 1.8, 2, 2.8, 3.5, 4, 4.5,
    -- 5.6, 6.3, 8, 11 and 16, each a group up to the next, and f/22
    -- for the last one.
    starts = [0, 2, 3, 5, 6, 9, 11, 12, 13, 15, 16, 18, 21, 24, smallest]
    smallest = 27
    name = ("f/" <>) . showApertureStop . ApertureStop

-- | The group of an ISO speed: that of the full stop at or below it,
-- as each full stop holds the two thirds above it (ISO 100 holds ISO
-- 125 and 160), from below ISO 64 (ISO 50 and lower) and ISO 64 (and
-- 80) to ISO 25600 and higher.
isoGroup :: IsoStop -> StepGroup IsoStop
isoGroup (IsoStop k)
  | k < -2 = StepGroup (StepsUpTo (IsoStop (-3))) ("under " <> name (-2))
  | k < 0  = StepGroup (StepsFromTo (IsoStop (-2)) (IsoStop (-1))) (name (-2))
  | k >= highest = StepGroup (StepsFrom (IsoStop highest)) (name highest <> " and higher")
  | otherwise = StepGroup (StepsFromTo (IsoStop stop) (IsoStop (stop + 2))) (name stop)
  where highest = 24
        stop = 3 * (k `div` 3)
        name = ("ISO " <>) . showIsoStop . IsoStop
