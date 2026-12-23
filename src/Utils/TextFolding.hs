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

-- | Text as a search compares it: without the differences that
-- someone who types a search does not write.
module Utils.TextFolding
  ( foldText
  , foldsByCharacter
  ) where

import           ClassyPrelude
import           Data.Char           (isAscii)
import qualified Data.Text           as Text
import           Data.Text.Normalize (NormalizationMode (NFC, NFD),
                                      normalize)

-- | A text with its case folded and without the accents on its
-- letters. Two texts that differ in these alone fold to the same
-- text: @Tōkyō@ and @tokyo@, @Zürich@ and @zurich@.
--
-- A letter with an accent is taken apart into the letter and the
-- accent (the normalization form NFD), and the accents are dropped
-- ('isAccent'). A few letters are not taken apart in this way, and
-- fold to plain letters by a table ('plainLetters'): @Tromsø@ folds
-- to @tromso@. What is left is put together again (the form NFC).
-- So a mark that is no accent stays on its letter, such as the marks
-- of the Japanese and of the Indian scripts, and a text folds alike
-- whether it was written with such marks apart or not.
--
-- An accent is dropped, and never spelled out: @ü@ folds to @u@,
-- and not to @ue@.
foldText :: Text -> Text
foldText text
    -- Nothing but the case to fold, in most texts.
  | Text.all isAscii text = Text.toCaseFold text
  | otherwise             =
      normalize NFC . Text.concatMap plainLetters
      . Text.filter (not . isAccent) . normalize NFD $ Text.toCaseFold text

-- | Whether a character is an accent that 'foldText' drops: a mark
-- of the Unicode block Combining Diacritical Marks (U+0300 to
-- U+036F). These are the accents of the Latin, the Greek and the
-- Cyrillic letters. The marks of other scripts are in other blocks,
-- and often tell one word from another.
isAccent :: Char -> Bool
isAccent mark = mark >= '\x0300' && mark <= '\x036F'

-- | The plain letters for a small letter that has no accent to drop:
-- one with a stroke through it, or two letters written as one. Any
-- other character is itself.
plainLetters :: Char -> Text
plainLetters 'ø' = "o"
plainLetters 'ł' = "l"
plainLetters 'đ' = "d"
plainLetters 'ð' = "d"
plainLetters 'ħ' = "h"
plainLetters 'ı' = "i"
plainLetters 'æ' = "ae"
plainLetters 'œ' = "oe"
plainLetters 'þ' = "th"
plainLetters other = Text.singleton other

-- | Whether a text folds character by character: each of its
-- characters folds to one character, and the folded text is these in
-- their order. A place in the folded text is then the same place in
-- the text itself.
--
-- It doesn't for a text with a letter that folds to two (@Straße@),
-- with an accent that is a character of its own, or with another
-- mark that folding joins to its letter.
--
-- Two marks that folding keeps on one letter may change places with
-- each other. The place of their letter stays.
foldsByCharacter :: Text -> Bool
foldsByCharacter text =
  Text.all foldsToOne text && length (foldText text) == length text
  where foldsToOne character = length (foldText (singleton character)) == 1
