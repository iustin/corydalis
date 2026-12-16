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

-- | Checks of the groups in which the list pages show the steps of a
-- number field.

module Exif.StepGroupChecks ( showGroup
                            , groupsHold
                            , notesStartGroups
                            ) where

import           Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict    as Map

import           Exif.StepGroup
import           TestImport

-- | Whether a step is in the range of a group.
inRange :: (Ord a) => StepRange a -> a -> Bool
inRange (StepsUpTo hi) v     = v <= hi
inRange (StepsFromTo lo hi) v = lo <= v && v <= hi
inRange (StepsFrom lo) v     = lo <= v

-- | The name of a group and its ends, by the names of its steps.
showGroup :: (a -> Text) -> StepGroup a -> (Text, Maybe Text, Maybe Text)
showGroup name (StepGroup r n _) =
  case r of
    StepsUpTo hi     -> (n, Nothing, Just (name hi))
    StepsFromTo lo hi -> (n, Just (name lo), Just (name hi))
    StepsFrom lo     -> (n, Just (name lo), Nothing)

-- | The checks of the groups of two steps: each step is in its group,
-- the groups keep the order of the steps, and they don't overlap.
groupsHold :: (Ord a, Show a) => (a -> StepGroup a) -> a -> a -> Expectation
groupsHold groupOf s t = do
  inRange (sgRange (groupOf s)) s `shouldBe` True
  when (s <= t) $ groupOf s `shouldSatisfy` (<= groupOf t)
  -- The groups don't overlap: a step in the range of a group is in
  -- that group.
  when (inRange (sgRange (groupOf s)) t) $ groupOf t `shouldBe` groupOf s

-- | Checks that a table of notes changes its note only at the first
-- step of a group (past its entry at 'minBound'), so that each note
-- holds for whole groups: an entry inside a group would leave that
-- group with the note before it.
notesStartGroups :: NonEmpty Int -> Map.Map Int Text -> Expectation
notesStartGroups starts notes =
  filter (`notElem` starts) (Map.keys (Map.delete minBound notes)) `shouldBe` []
