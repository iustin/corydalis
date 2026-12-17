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

-- | The search language, from its text to a search and back: the
-- parser, the fields and the printer in one step each way.
--
-- This is what the rest of the application uses. A text that is no
-- search is refused with a sentence for the person who wrote it,
-- whether it is a mistake in how it is written (see
-- "SearchLanguage.Parser") or a misuse of a field (see
-- "SearchLanguage.Fields").
--
-- A search is also refused for its size: it is run on every picture
-- and folder, so the work grows with what is asked. The limit is
-- generous for a search that a person writes, and there for an
-- address that somebody crafts.
module SearchLanguage
  ( readSearch
  , writeSearch
  , maxSearchSize
  , searchSize
  ) where

import           ClassyPrelude

import           Indexer
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.Printer

-- | The size of a search: the number of atoms in it, which are its
-- terms and the atoms that join or negate them. A term on a field is
-- one for each of its values, and one that joins them when it has
-- several; a plain word is one for each field that it is searched in
-- (see 'termAtom'), and one that joins them.
--
-- Every atom counts, also those that are no term on a field, such as
-- the search for everything among other terms: the work of a search
-- grows with all of them.
searchSize :: Atom -> Int
searchSize atom =
  case atomParts atom of
    SymbolValue _ _ -> 1
    Negated sub     -> 1 + searchSize sub
    AllOf subs      -> 1 + sum (map searchSize subs)
    AnyOf subs      -> 1 + sum (map searchSize subs)

-- | The largest search that is read (see 'searchSize'). A plain word
-- is 13 to 16 atoms, so twelve words fit, and the ten of the quick
-- search with room for terms on fields.
maxSearchSize :: Int
maxSearchSize = 200

-- | The search that a text means, in canonical form, or what is wrong
-- with the text, as a sentence for the person who wrote it.
readSearch :: Text -> Either Text Atom
readSearch text = do
  term <- first mistakeText (parseSearch text)
  atom <- first misuseText (termAtom term)
  when (searchSize atom > maxSearchSize) $
    Left ("the search is too large (it has more than "
          <> tshow maxSearchSize
          <> " parts: each value of a field is one, what joins or \
             \negates them as well, and a plain word is about 15)")
  return atom

-- | The text of a search: the one text, of the many that mean it,
-- that the printer writes for it (see 'atomTerm' and 'printSearch').
-- For a search that 'readSearch' gives, it reads back as that search.
writeSearch :: Atom -> Text
writeSearch = printSearch . atomTerm
