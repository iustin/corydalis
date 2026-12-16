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

-- | The megapixel count of a picture, in tenths of a megapixel:
-- searches and statistics compare these tenths, not the exact sizes
-- that the files give.
--
-- A count typed in a search keeps the precision it was typed with: a
-- whole number stands for every count that rounds to it, as cameras
-- are sold by their rounded count (a "24 megapixel" camera may give
-- 23.9 or 24.3 megapixels), and a number with a decimal for its tenth.
--
-- The list page shows the counts in groups whose edges sit in the gaps
-- between the generations of camera sensors, rather than on round
-- numbers, which cameras sold at the same size fall on both sides of.

module Exif.MegapixelCount ( MegapixelCount
                           , megapixelCount
                           , showMegapixelCount
                           , MegapixelQuery
                           , parseMegapixelQuery
                           , showMegapixelQuery
                           , queryLowest
                           , queryHighest
                           , megapixelGroup
#ifdef TEST
                           , megapixelGroupStarts
                           , megapixelNotes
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

-- | A megapixel count, in tenths of a megapixel.
newtype MegapixelCount = MegapixelCount Int
  deriving (Show, Eq, Ord, Generic, Data)

instance Store MegapixelCount

instance NFData MegapixelCount where
  rnf = rwhnf

-- | The count of a number of megapixels, in its nearest tenth (see
-- 'tenths'); only for a number that isn't negative, and whose tenth
-- is below a billion (999999999.95 would round up to it).
megapixelCount :: Double -> Maybe MegapixelCount
megapixelCount v
  | v >= 0 && v < 1e9 && t < 10000000000 = Just $ MegapixelCount t
  | otherwise = Nothing
  where t = tenths v

-- | A number of megapixels in tenths, rounded to the nearest (a number
-- halfway between two reads as the higher one).
tenths :: Double -> Int
tenths v = floor (v * 10 + 0.5)

-- | A count with its tenth: @24.2@, @12.0@.
showMegapixelCount :: MegapixelCount -> Text
showMegapixelCount (MegapixelCount t) =
  sformat (int % "." % int) (t `div` 10) (t `mod` 10)

-- | A megapixel count as typed in a search: a count, and whether it
-- was typed as a whole number, which stands for every count that
-- rounds to it.
data MegapixelQuery = MegapixelQuery
  { mqCount :: !MegapixelCount
  , mqWhole :: !Bool
  } deriving (Show, Eq)

-- | The order of the counts that typed counts stand for: by the lowest,
-- then by the highest (@11.4@, @12@, @12.0@, @12.5@).
instance Ord MegapixelQuery where
  compare = comparing (\q -> (queryLowest q, queryHighest q))

-- | Reads a count typed in a search, with or without the unit:
-- @12@, @12.2@, @12MP@.
parseMegapixelQuery :: Text -> Either Text MegapixelQuery
parseMegapixelQuery t =
  let v = fromMaybe t $ Text.stripSuffix "MP" t <|> Text.stripSuffix "mp" t
      invalid = Left $ "Invalid megapixel count '" <> t <> "'"
  in if "." `Text.isInfixOf` v
       then parseReal v >>=
              maybe invalid (Right . flip MegapixelQuery False) . megapixelCount
       else parseDecimal v >>= \n ->
              -- Read as an 'Integer', which can't overflow, and bounded
              -- as a count with decimals.
              maybe invalid (Right . flip MegapixelQuery True) .
                megapixelCount $ fromInteger n

-- | A count as it was typed, so that it reads back as the same search:
-- @12@ for a whole number, @12.0@ for the tenth.
showMegapixelQuery :: MegapixelQuery -> Text
showMegapixelQuery (MegapixelQuery c@(MegapixelCount t) whole)
  | whole = sformat int (t `div` 10)
  | otherwise = showMegapixelCount c

-- | The lowest count that a typed count stands for: 11.5 for 12.
queryLowest :: MegapixelQuery -> MegapixelCount
queryLowest (MegapixelQuery c@(MegapixelCount t) whole)
  | whole = MegapixelCount (max 0 (t - 5))
  | otherwise = c

-- | The highest count that a typed count stands for: 12.4 for 12.
queryHighest :: MegapixelQuery -> MegapixelCount
queryHighest (MegapixelQuery c@(MegapixelCount t) whole)
  | whole = MegapixelCount (t + 4)
  | otherwise = c

-- | The group of a count, between the edges around it: under 1 MP,
-- then from 1 to 2.5, 2.5 to 4.5 and so on up to 55 to 80, and 80 MP
-- and more. A group holds its lower edge, and the counts below its
-- upper one.
megapixelGroup :: MegapixelCount -> StepGroup MegapixelCount
megapixelGroup (MegapixelCount t) =
  StepGroup (MegapixelCount <$> range) (label range) note
  where range = groupRange megapixelGroupStarts t
        note = groupNote megapixelNotes range
        label (StepsUpTo end)     = "under " <> name (end + 1) <> " MP"
        label (StepsFromTo lo hi) = name lo <> " to " <> name (hi + 1) <> " MP"
        label (StepsFrom lo)      = name lo <> " MP and more"
        -- An edge's name, without the tenth when it is a whole number.
        name e
          | e `mod` 10 == 0 = sformat int (e `div` 10)
          | otherwise = showMegapixelCount (MegapixelCount e)

-- | The edges of the groups of counts: from the small sensors of the
-- early compacts to the large ones of medium format cameras, each in a
-- gap between the sizes cameras are sold at.
megapixelGroupStarts :: NonEmpty Int
megapixelGroupStarts =
  tenths <$> 1 :| [2.5, 4.5, 7.5, 11, 14, 19, 23, 28, 34, 43, 55, 80]

-- | The cameras that take pictures of the counts of each group, and
-- when, roughly, from the lowest count of each group: what a count
-- says of the camera behind a picture.
megapixelNotes :: Map.Map Int Text
megapixelNotes = Map.fromList
  [ (minBound, "web exports, early phones")
  , (tenths 1, "first compacts, about 1998 to 2001")
  , (tenths 2.5, "early digital, about 2000 to 2003")
  , (tenths 4.5, "first DSLRs, about 2002 to 2006")
  , (tenths 7.5, "8 to 10 MP, about 2004 to 2008")
  , (tenths 11, "12 MP, phones' default since about 2015")
  , (tenths 14, "16 MP APS-C and Micro Four Thirds")
  , (tenths 19, "20 MP Micro Four Thirds, 1-inch compacts, some full frame")
  , (tenths 23, "24 MP full frame and APS-C")
  , (tenths 28, "30 to 33 MP full frame and APS-C")
  , (tenths 34, "36 to 42 MP high resolution")
  , (tenths 43, "45 to 50 MP, phones' full size")
  , (tenths 55, "60 MP high-resolution full frame")
  , (tenths 80, "medium format, panoramas, 100 MP+ phones")
  ]
