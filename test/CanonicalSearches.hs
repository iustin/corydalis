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

-- | The canonical form of a search, for the tests of the code that
-- builds searches.
module CanonicalSearches
  ( isCanonical
  , canonicalForm
  ) where

import qualified Data.List  as List

import           Indexer
import           TestImport

-- | Whether a search is in its canonical form: no 'All' directly in
-- an 'All' nor 'Any' in an 'Any', no 'ConstTrue' in an 'All' (it is
-- the 'All' of no terms, which is never written @All []@), no list of
-- one term, no term twice in a list, and no 'Not' of a 'Not'.
isCanonical :: Atom -> Bool
isCanonical (All terms) =
  length terms >= 2 && properList terms && not (any allList terms)
  where allList (All _)   = True
        allList ConstTrue = True
        allList _         = False
isCanonical (Any terms) =
  length terms /= 1 && properList terms && not (any anyList terms)
  where anyList (Any _) = True
        anyList _       = False
isCanonical (Not (Not _)) = False
isCanonical (Not term) = isCanonical term
isCanonical _ = True

-- | Whether the terms of a list are canonical and all different.
properList :: [Atom] -> Bool
properList terms = all isCanonical terms && List.nub terms == terms

-- | The canonical form of a search: the search built from its terms
-- again, from the inside out, with the functions that build that
-- form, as a reader of searches builds it.
canonicalForm :: Atom -> Atom
canonicalForm (All terms) = allAtom (map canonicalForm terms)
canonicalForm (Any terms) = anyAtom (map canonicalForm terms)
canonicalForm (Not term)  = notAtom (canonicalForm term)
canonicalForm atom        = atom
