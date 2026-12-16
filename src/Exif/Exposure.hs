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

{-# LANGUAGE CPP                #-}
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

module Exif.Exposure ( ShutterStop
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
                     , shutterGroup
                     , apertureGroup
                     , isoGroup
#ifdef TEST
                     , shutterGroupStarts
                     , shutterNotes
                     , apertureGroupStarts
                     , apertureNotes
                     , isoGroupStarts
                     , isoNotes
#endif
                     ) where

import           Control.DeepSeq     (rwhnf)
import           Data.Data           (Data)
import           Data.List.NonEmpty  (NonEmpty (..))
import qualified Data.Map.Strict     as Map
import           Data.Store          (Store)
import qualified Data.Text           as Text

import           Exif.StepGroup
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
-- a stop double it, from a value at step zero; for a positive and
-- finite value (see 'positive'). Step by step:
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
nearestThird :: Double -> Double -> Double -> Int
nearestThird thirds zero v =
  floor $ thirds * logBase 2 (v / zero) + 0.5 + 1e-9

-- | A value that has a step: one that is positive and finite. Zero, a
-- negative number, NaN and infinity have none, so the logarithm of a
-- value, and so its 'floor', is always finite.
positive :: Double -> Maybe Double
positive v = v <$ guard (v > 0 && not (isInfinite v))

-- | The step of a time in seconds: thirds of a stop from 1 s, three
-- for each doubling of the time (a stop doubles it), so 2 s is 3, 1/2 s
-- is -3 and 1/250 s is -24; the faster speeds have the lower steps.
-- Also for the marked speeds that the code names, such as the groups.
shutterAt :: Double -> Int
shutterAt = nearestThird 3 1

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
apertureAt :: Double -> Int
apertureAt n = belowOne (nearestThird 6 1 n)
  where belowOne k | k == 0 && n < 0.975 = k - 1
                   | otherwise           = k

-- | The step of an ISO speed: thirds of a stop from ISO 100, three for
-- each doubling of the speed (a stop doubles it), so ISO 200 is 3, ISO
-- 400 is 6 and ISO 50 is -3.
isoAt :: Double -> Int
isoAt = nearestThird 3 100

-- | A step of a file's value, kept within its scale: from the first to
-- the last step of the scale's names (see 'shutterNames'), a little
-- beyond the values of real cameras and lenses. A value beyond them
-- (from a camera faster than the scale, or a damaged file) counts as
-- the step at that end. Bounded, the value of every step, and so its
-- name, is finite, which those of a value near the limits of a 'Double'
-- wouldn't be.
clampStep :: Map.Map Int Text -> Int -> Int
clampStep names k =
  case (Map.lookupMin names, Map.lookupMax names) of
    (Just (lowest, _), Just (highest, _)) -> max lowest (min highest k)
    _                                     -> k

-- | A step of a searched value, only within its scale.
boundStep :: Map.Map Int Text -> Int -> Maybe Int
boundStep names k = k <$ guard (Map.member k names)

-- | The step of a time in seconds, if it has one.
shutterThird :: Double -> Maybe Int
shutterThird = fmap shutterAt . positive

-- | The step of an f-number, if it has one.
apertureThird :: Double -> Maybe Int
apertureThird = fmap apertureAt . positive

-- | The step of an ISO speed, a whole number, if it has one.
isoThird :: Integer -> Maybe Int
isoThird = fmap isoAt . positive . fromInteger

-- | The shutter speed of a file's time in seconds.
shutterStop :: Double -> Maybe ShutterStop
shutterStop = fmap (ShutterStop . clampStep shutterNames) . shutterThird

-- | The aperture of a file's f-number.
apertureStop :: Double -> Maybe ApertureStop
apertureStop = fmap (ApertureStop . clampStep apertureNames) . apertureThird

-- | The ISO step of a file's ISO speed.
isoStop :: Integer -> Maybe IsoStop
isoStop = fmap (IsoStop . clampStep isoNames) . isoThird

-- | The names of the steps of a scale, the markings of cameras, each
-- by its own step, given how a marking is written.
markings :: (Double -> Int) -> (Double -> Text) -> [Double] -> Map.Map Int Text
markings step name = Map.fromList . map (\v -> (step v, name v))

-- | The names of the shutter speeds, from 1/320000 s to 12800 s (the
-- step of 4 hours), as cameras show them: the fast ones, from 1/2 s, by
-- their denominators (@1/250s@), the slower ones in seconds (@0.8s@,
-- @30s@). Cameras mark them up to 30 s; the slower ones, of bulb
-- exposures, are named in the same series. As for every scale, the
-- first and the last name are the ends of the scale (see
-- 'clampStep').
shutterNames :: Map.Map Int Text
shutterNames =
  markings (shutterAt . recip) (\d -> "1/" <> sformat shortest d <> "s")
    [ 2, 2.5, 3, 4, 5, 6, 8, 10, 13, 15, 20, 25, 30, 40, 50, 60, 80, 100
    , 125, 160, 200, 250, 320, 400, 500, 640, 800, 1000, 1250, 1600, 2000
    , 2500, 3200, 4000, 5000, 6400, 8000, 10000, 12800, 16000, 20000
    , 25600, 32000, 40000, 50000, 64000, 80000, 100000, 128000, 160000
    , 200000, 256000, 320000 ]
  <> markings shutterAt (\t -> sformat shortest t <> "s")
    [ 0.6, 0.8, 1, 1.3, 1.6, 2, 2.5, 3.2, 4, 5, 6, 8, 10, 13, 15, 20, 25
    , 30, 40, 50, 60, 80, 100, 130, 160, 200, 250, 320, 400, 500, 640
    , 800, 1000, 1300, 1600, 2000, 2500, 3200, 4000, 5000, 6400, 8000
    , 10000, 12800 ]

-- | The names of the apertures, without their @f/@ (@2.8@), from f/0.35
-- to f/128; those below f/0.7, which no lens has, are named in the same
-- series.
apertureNames :: Map.Map Int Text
apertureNames = markings apertureAt (sformat shortest)
  [ 0.35, 0.4, 0.45, 0.5, 0.56, 0.63, 0.7, 0.8, 0.95, 1, 1.1, 1.2, 1.4
  , 1.6, 1.8, 2, 2.2, 2.5, 2.8, 3.2, 3.5, 4, 4.5, 5, 5.6, 6.3, 7.1, 8, 9
  , 10, 11, 13, 14, 16, 18, 20, 22, 25, 29, 32, 36, 40, 45, 51, 57, 64, 72
  , 80, 90, 101, 114, 128 ]

-- | The names of the ISO speeds (@400@), from ISO 1 to ISO 13107200.
-- Those below ISO 10 are named in the same series. An ISO speed is a
-- whole number, so the steps no whole number falls on, between ISO 1,
-- 2 and 3, have no name.
isoNames :: Map.Map Int Text
isoNames = markings isoAt (sformat shortest)
  [ 1, 2, 3, 4, 5, 6, 8, 10, 12, 16, 20, 25, 32, 40, 50
  , 64, 80, 100, 125, 160, 200, 250, 320, 400, 500, 640, 800, 1000, 1250
  , 1600, 2000, 2500, 3200, 4000, 5000, 6400, 8000, 10000, 12800, 16000
  , 20000, 25600, 32000, 40000, 51200, 64000, 80000, 102400, 128000
  , 160000, 204800, 256000, 320000, 409600, 512000, 640000, 819200
  , 1024000, 1280000, 1638400, 2048000, 2560000, 3276800, 4096000
  , 5120000, 6553600, 8192000, 10240000, 13107200 ]

-- | The name of a step, from the names of its scale. Every step a
-- value can fall on has one; a step beyond the scale, which only a
-- damaged cache could give, gets the name of the nearest end.
stepName :: Map.Map Int Text -> Int -> Text
stepName names k =
  maybe "" snd (Map.lookupLE k names <|> Map.lookupGE k names)

-- | The name of a shutter speed: @1/250s@, @0.8s@ or @30s@. It reads
-- back as the same speed.
showShutterStop :: ShutterStop -> Text
showShutterStop (ShutterStop k) = stepName shutterNames k

-- | The name of an aperture, without its @f/@: @2.8@. It reads back
-- as the same aperture.
showApertureStop :: ApertureStop -> Text
showApertureStop (ApertureStop k) = stepName apertureNames k

-- | The name of an ISO speed: @400@. It reads back as the same speed.
showIsoStop :: IsoStop -> Text
showIsoStop (IsoStop k) = stepName isoNames k

-- | A step read from a search, if it is one.
validStep :: Text -> Maybe a -> Either Text a
validStep t = maybe (Left $ "Invalid value '" <> t <> "'") Right

-- | Reads a number, which must be the value of a step of its scale.
readStep :: Map.Map Int Text -> (Double -> Maybe Int) -> Text -> Either Text Int
readStep names step t =
  parseReal t >>= validStep t . (boundStep names <=< step)

-- | Reads a shutter speed, in seconds (@2@) or as a fraction of a
-- second (@1/250@), with an optional @s@.
parseShutterStop :: Text -> Either Text ShutterStop
parseShutterStop (dropSuffix "s" -> v) =
  case Text.stripPrefix "1/" v of
    Just d  -> ShutterStop <$> readStep shutterNames (shutterThird . recip) d
    Nothing -> ShutterStop <$> readStep shutterNames shutterThird v

-- | Reads an aperture, with an optional @f/@: @2.8@ or @f/2.8@.
parseApertureStop :: Text -> Either Text ApertureStop
parseApertureStop v =
  ApertureStop <$>
    readStep apertureNames apertureThird (fromMaybe v (Text.stripPrefix "f/" v))

-- | Reads an ISO speed, a whole number: @400@.
parseIsoStop :: Text -> Either Text IsoStop
parseIsoStop t =
  parseDecimal t >>= fmap IsoStop . validStep t . (boundStep isoNames <=< isoThird)

-- | The group of a shutter speed: that of the full stop faster than
-- it or equal to it, as each full stop holds the speeds up to the next
-- one (1/250 s holds 1/200 s and 1/160 s), from faster than 1/16000 s
-- to 30 s and slower.
shutterGroup :: ShutterStop -> StepGroup ShutterStop
shutterGroup (ShutterStop k) =
  StepGroup (ShutterStop <$> range) (label range) note
  where range = groupRange shutterGroupStarts k
        note = groupNote shutterNotes range
        label (StepsUpTo end)    = "faster than " <> name (end + 1)
        label (StepsFromTo lo _) = name lo
        label (StepsFrom lo)     = name lo <> " and slower"
        name = showShutterStop . ShutterStop

-- | The first steps of the groups of shutter speeds, the full stops
-- from 1/16000 s to 30 s.
shutterGroupStarts :: NonEmpty Int
shutterGroupStarts =
  (shutterAt . recip <$>
     16000 :| [8000, 4000, 2000, 1000, 500, 250, 125, 60, 30, 15, 8, 4, 2])
  <> (shutterAt <$> 1 :| [2, 4, 8, 15, 30])

-- | What the shutter speeds do to the picture, from the fastest group
-- of each note.
shutterNotes :: Map.Map Int Text
shutterNotes = Map.fromList
  [ (minBound, "freezes motion")
  , (shutterAt (1 / 250), "handheld at normal focal lengths")
  , (shutterAt (1 / 30), "handheld needs stabilisation")
  , (shutterAt (1 / 4), "motion blur, tripod")
  , (shutterAt 2, "long exposure")
  ]

-- | The group of an aperture: that of the classic marking at or below
-- it (f/2 holds f/2.2 and f/2.5), from under f/1 to f/22 and smaller.
apertureGroup :: ApertureStop -> StepGroup ApertureStop
apertureGroup (ApertureStop k) =
  StepGroup (ApertureStop <$> range) (label range) note
  where range = groupRange apertureGroupStarts k
        note = groupNote apertureNotes range
        label (StepsUpTo end)    = "under " <> name (end + 1)
        label (StepsFromTo lo _) = name lo
        label (StepsFrom lo)     = name lo <> " and smaller"
        name = ("f/" <>) . showApertureStop . ApertureStop

-- | The first steps of the groups of apertures, the classic markings
-- from f/1 to f/22.
apertureGroupStarts :: NonEmpty Int
apertureGroupStarts =
  apertureAt <$>
    1 :| [1.2, 1.4, 1.8, 2, 2.8, 3.5, 4, 4.5, 5.6, 6.3, 8, 11, 16, 22]

-- | What the apertures do to the picture, from the widest group of each
-- note; none for the middle ones. A phone's lens, short as it is, keeps
-- most of a picture in focus even at its wide apertures, which is why
-- the notes on depth of field say they hold on larger sensors.
apertureNotes :: Map.Map Int Text
apertureNotes = Map.fromList
  [ (minBound, "very shallow depth of field (larger sensors)")
  , (apertureAt 2, "shallow depth of field (larger sensors)")
  , (apertureAt 3.5, "")
  , (apertureAt 8, "deep focus")
  , (apertureAt 16, "deep focus, some diffraction")
  , (apertureAt 22, "diffraction softening")
  ]

-- | The group of an ISO speed: that of the full stop at or below it,
-- as each full stop holds the two thirds above it (ISO 100 holds ISO
-- 125 and 160), from under ISO 64 to ISO 25600 and higher.
isoGroup :: IsoStop -> StepGroup IsoStop
isoGroup (IsoStop k) =
  StepGroup (IsoStop <$> range) (label range) note
  where range = groupRange isoGroupStarts k
        note = groupNote isoNotes range
        label (StepsUpTo end)    = "under " <> name (end + 1)
        label (StepsFromTo lo _) = name lo
        label (StepsFrom lo)     = name lo <> " and higher"
        name = ("ISO " <>) . showIsoStop . IsoStop

-- | The first steps of the groups of ISO speeds: ISO 64, the base ISO
-- of some cameras (with ISO 80), then the full stops from ISO 100 to
-- ISO 25600.
isoGroupStarts :: NonEmpty Int
isoGroupStarts =
  isoAt <$> 64 :| [100, 200, 400, 800, 1600, 3200, 6400, 12800, 25600]

-- | What the ISO speeds say of the light and do to the picture, from
-- the lowest group of each note; none for the middle ones.
isoNotes :: Map.Map Int Text
isoNotes = Map.fromList
  [ (minBound, "low ISO")
  , (isoAt 64, "base ISO")
  , (isoAt 400, "")
  , (isoAt 1600, "low light")
  , (isoAt 6400, "very low light, visible noise")
  ]
