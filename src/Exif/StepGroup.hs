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

{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The groups in which a list page shows the steps of a number field
-- (thirds of a stop, tenths of a megapixel): one row for each group,
-- which links to the search for its steps.

module Exif.StepGroup ( StepRange(..)
                      , StepGroup(..)
                      , groupRange
                      , groupNote
                      ) where

import           Data.List.NonEmpty  (NonEmpty (..))
import qualified Data.Map.Strict     as Map

import           Import.NoFoundation

-- | Where a group of steps starts and ends; the groups' order is that
-- of their steps (the derived order relies on the order of the
-- constructors).
data StepRange a
  = StepsUpTo !a        -- ^ This step, and every lower one.
  | StepsFromTo !a !a   -- ^ The steps from the first to the second.
  | StepsFrom !a        -- ^ This step, and every higher one.
  deriving (Show, Eq, Ord, Functor)

-- | A group of steps, which the list page of a field shows as one
-- row, its name, and a note on what the group means (empty for none).
data StepGroup a = StepGroup
  { sgRange :: !(StepRange a)
  , sgName  :: !Text
  , sgNote  :: !Text
  } deriving (Show, Eq, Ord)

-- | The range of the group of a step, given the first steps of the
-- groups, in increasing order: below the first, a group of all the
-- lower steps; from each one to the step before the next; from the
-- last one, a group of all the higher steps.
groupRange :: NonEmpty Int -> Int -> StepRange Int
groupRange (lowest :| rest) k
  | k < lowest  = StepsUpTo (lowest - 1)
  | otherwise   = from lowest rest
  where from start (next : more)
          | k >= next = from next more
          | otherwise = StepsFromTo start (next - 1)
        from start [] = StepsFrom start

-- | The note of a group of steps, given the steps from which each note
-- holds, in a table whose lowest entry is at 'minBound': the note of
-- the last entry at or below the group's steps, which for the group
-- below the first start is the one at 'minBound'. An entry is to be at
-- the first step of a group, so that a note holds for whole groups.
groupNote :: Map.Map Int Text -> StepRange Int -> Text
groupNote notes range = maybe "" snd (Map.lookupLE (aStep range) notes)
  where aStep (StepsUpTo end)    = end
        aStep (StepsFromTo lo _) = lo
        aStep (StepsFrom lo)     = lo
