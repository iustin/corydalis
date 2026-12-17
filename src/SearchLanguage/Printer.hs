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

-- | The search language as text: how a search is written.
--
-- 'printSearch' is the other direction of 'parseSearch': the text
-- that it writes for a tree reads back as that tree. A tree has many
-- texts (@not beach@ and @-beach@, @iso:>=3200@ and @iso>=3200@,
-- @\"spain\"@ and @spain@); it writes one of them, always the same
-- and short:
--
-- * one space between terms side by side, and no @and@;
-- * @or@ in lower case, and @-@ for a negation;
-- * parentheses only where the tree has a list of terms inside
--   another term;
-- * the sign of a comparison directly after the field's name, without
--   a colon before it;
-- * quotes only around a word that would be read as something else
--   without them, and around a value that would be in some place
--   among the values of a field.

module SearchLanguage.Printer
  ( printSearch
  , signText
  ) where

import           ClassyPrelude
import qualified Data.Text             as Text

import           SearchLanguage.Parser

-- | Writes a search as text. A tree as 'parseSearch' gives them reads
-- back as itself.
--
-- The other trees have no text of their own: a list of one term
-- reads back as that term, and a list of no terms, other than the
-- empty search, is written as @()@, which reads back as the mistake
-- that it is. The name of a field is written as it is, so one that
-- the parser would not give does not read back as itself.
printSearch :: Term -> Text
printSearch (TermAll terms) = sideBySide terms
printSearch term            = alternatives term

sideBySide :: [Term] -> Text
sideBySide = unwords . map alternatives

-- | The whole search, or a term among others side by side: of the
-- lists, only an @or@ of two terms or more is written without
-- parentheses there, as @or@ binds tighter.
alternatives :: Term -> Text
alternatives (TermAny terms@(_ : _ : _)) = orBetween terms
alternatives term                        = oneTerm term

orBetween :: [Term] -> Text
orBetween = intercalate " or " . map oneTerm

-- | A term that an @or@ or a minus takes as a whole.
oneTerm :: Term -> Text
oneTerm (TermNot term) = "-" <> oneTerm term
oneTerm (TermWord text) = wordText text
oneTerm (TermField name comparison choices) =
  name <> signText comparison <> intercalate "," (map choiceText choices)
oneTerm (TermAll terms) = "(" <> sideBySide terms <> ")"
oneTerm (TermAny terms) = "(" <> orBetween terms <> ")"

-- | The sign of a comparison, as it is written.
signText :: Comparison -> Text
signText Colon        = ":"
signText Equal        = "="
signText NotEqual     = "!="
signText Less         = "<"
signText LessEqual    = "<="
signText Greater      = ">"
signText GreaterEqual = ">="

choiceText :: Choice -> Text
choiceText (Single text)      = valueText text
choiceText (From low)         = valueText low <> ".."
choiceText (UpTo high)        = ".." <> valueText high
choiceText (Between low high) = valueText low <> ".." <> valueText high

-- | A word, in quotes unless it reads back as itself without them. So
-- the parser's own rules say what a plain word is, and not a second
-- list of them here: an operator, a negation, a term on a field or
-- several words are all something else than the word.
wordText :: Text -> Text
wordText text
  | parseSearch text == Right (TermWord text) = text
  | otherwise = quoted text

-- | A value of a field, in quotes unless it reads back as itself
-- without them. It is tried after a colon and as the low end of a
-- range, where the most can go wrong: a sign first would be read as
-- the comparison, and a dot last with the two of the range. One rule
-- for all places, so a few values get quotes that they would not
-- need where they stand (@title=\"=3\"@).
valueText :: Text -> Text
valueText text
  | parseSearch ("f:" <> text <> "..") == Right asLowEnd = text
  | otherwise = quoted text
  where asLowEnd = TermField "f" Colon [From text]

-- | A phrase that holds the text, with a backslash before the two
-- characters that mean something inside one.
quoted :: Text -> Text
quoted text = "\"" <> Text.concatMap held text <> "\""
  where held c
          | c `elem` ['"', '\\'] = Text.pack ['\\', c]
          | otherwise = Text.singleton c
