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

-- | The focal length of a picture as its 35 mm equivalent, in whole
-- millimetres: searches and statistics compare these, so that the
-- focal lengths of cameras with different sensors compare as the
-- fields of view that they give.
--
-- The list page shows the focal lengths in groups by the classic
-- classes of lenses, each starting at its prime: under 14 mm, 14 to
-- 24, 24 to 35, 35 to 50, and so on to 500 mm and longer.

module Exif.EquivalentFocalLength ( EquivalentFocalLength
                                  , equivalentFocalLength
                                  , parseEquivalentFocalLength
                                  , showEquivalentFocalLength
                                  , focalLengthGroup
#ifdef TEST
                                  , focalLengthGroupStarts
                                  , focalLengthNotes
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
import           Utils.Parsing       (parseReal)

-- | A focal length in the 35 mm equivalent, in whole millimetres.
newtype EquivalentFocalLength = EquivalentFocalLength Int
  deriving (Show, Eq, Ord, Generic, Data)

instance Store EquivalentFocalLength

instance NFData EquivalentFocalLength where
  rnf = rwhnf

-- | The focal length of a number of millimetres, rounded to the
-- nearest one (a length halfway between two reads as the longer one);
-- only from half a millimetre, and when the nearest millimetre is below
-- a kilometre (999999.5 would round up to it).
equivalentFocalLength :: Double -> Maybe EquivalentFocalLength
equivalentFocalLength v
  | v >= 0.5 && v < 1e6 && mm < 1000000 = Just $ EquivalentFocalLength mm
  | otherwise = Nothing
  where mm = floor (v + 0.5)

-- | Reads a focal length, with or without the unit, as the nearest
-- millimetre: @24@, @24mm@, @27.6@.
parseEquivalentFocalLength :: Text -> Either Text EquivalentFocalLength
parseEquivalentFocalLength t =
  parseReal (fromMaybe t (Text.stripSuffix "mm" t)) >>=
    maybe (Left $ "Invalid focal length '" <> t <> "'") Right . equivalentFocalLength

-- | A focal length with its unit: @24mm@.
showEquivalentFocalLength :: EquivalentFocalLength -> Text
showEquivalentFocalLength (EquivalentFocalLength mm) = sformat (int % "mm") mm

-- | The group of a focal length, by the classic classes of lenses: that
-- of the prime at or below it (35 to 50 mm holds 35 mm, and the
-- lengths up to 49 mm), from under 14 mm to 500 mm and longer.
focalLengthGroup :: EquivalentFocalLength -> StepGroup EquivalentFocalLength
focalLengthGroup (EquivalentFocalLength mm) =
  StepGroup (EquivalentFocalLength <$> range) (label range) note
  where range = groupRange focalLengthGroupStarts mm
        note = groupNote focalLengthNotes range
        label (StepsUpTo end)     = "under " <> name (end + 1)
        label (StepsFromTo lo hi) = sformat int lo <> " to " <> name (hi + 1)
        label (StepsFrom lo)      = name lo <> " and longer"
        name = showEquivalentFocalLength . EquivalentFocalLength

-- | The primes that start the classes of lenses: ultra-wide below 24
-- mm, wide from 24 to 35, normal from 35 to 50, and longer ones above
-- (see 'focalLengthNotes').
focalLengthGroupStarts :: NonEmpty Int
focalLengthGroupStarts = 14 :| [24, 35, 50, 85, 135, 200, 300, 500]

-- | The class of the lenses of each group, from the shortest group of
-- each class.
focalLengthNotes :: Map.Map Int Text
focalLengthNotes = Map.fromList
  [ (minBound, "ultra-wide")
  , (24, "wide")
  , (35, "normal")
  , (50, "normal to short telephoto")
  , (85, "portrait")
  , (135, "telephoto")
  , (300, "super-telephoto")
  ]
