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

-- | How far two texts are from each other, to find what a person
-- meant by a name that nothing has.
module Utils.EditDistance
  ( editDistance
  ) where

import           ClassyPrelude
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty

-- | The least number of single characters to add, to drop or to
-- replace that turns one text into the other (the Levenshtein
-- distance). Two neighbours swapped count as two: both are replaced.
--
-- It keeps a row of distances, one for each beginning of the first
-- text, from the empty one to the whole text: the distance from that
-- beginning to the part of the second text read so far. At the start
-- nothing is read, and the distance of a beginning is its length, as
-- all of it is dropped. The second text is then read character by
-- character, each giving a new row ('withNext'), and the last entry
-- of the last row is the distance of the two texts.
editDistance :: Text -> Text -> Int
editDistance from to =
  NonEmpty.last (foldl' withNext (0 :| [1 .. length from]) (unpack to))
  where
    -- The new row, once the second text has the character @next@ as
    -- well, from the old one. The empty beginning has one more
    -- character to add. Every longer beginning takes the least of
    -- three ways, given its own last character (@own@):
    --
    -- * @shorter@, the new row's entry for the beginning without its
    --   last character, plus one to drop that character;
    -- * @same@, the old row's entry for this beginning, plus one to
    --   add @next@;
    -- * @bothShorter@, the old row's entry for the beginning without
    --   its last character, plus one to replace that character by
    --   @next@, unless they are the same.
    withNext :: NonEmpty Int -> Char -> NonEmpty Int
    withNext old@(none :| longer) next =
      NonEmpty.scanl longerBy (none + 1)
        (zip3 (unpack from) (toList old) longer)
      where
        longerBy shorter (own, bothShorter, same) =
          (shorter + 1) `min` (same + 1)
            `min` (bothShorter + fromEnum (own /= next))
