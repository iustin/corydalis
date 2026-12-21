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

-- | Generators of searches as they are written, for the tests of the
-- search language.
module SearchLanguage.WrittenSearches
  ( signs
  , genSearchText
  , genSearch
  , genBlank
  , genWord
  , genPhrase
  , genBareValue
  , genField
  ) where

import qualified Data.Char             as Char
import qualified Data.Text             as Text
import           Test.QuickCheck       (Gen, arbitrary, choose, elements,
                                        listOf, listOf1, oneof, sized,
                                        suchThat, vectorOf)

import           SearchLanguage.Parser
import           TestImport

-- | The signs of the comparisons, as written directly after a field.
signs :: [(Text, Comparison)]
signs =
  [ (":", Colon), ("=", Equal), ("!=", NotEqual), ("/=", NotEqual)
  , ("≠", NotEqual), ("<", Less), ("<=", LessEqual), ("≤", LessEqual)
  , (">", Greater), (">=", GreaterEqual), ("≥", GreaterEqual) ]

-- | Any text, and text made of the pieces that mean something to the
-- parser, which random characters rarely put together.
genSearchText :: Gen Text
genSearchText = oneof [pack <$> arbitrary, concat <$> listOf piece]
  where piece = elements
          [ " ", "(", ")", "\"", "\\", "-", "or", "and", "not", "OR", ":"
          , "=", "!=", "<", ">=", ",", "..", ".", "a", "country", "2018"
          , "é", "\t", "...." ]

-- | White space between terms: mostly one blank.
genBlank :: Gen Text
genBlank = elements [" ", " ", " ", "  ", "\t", "\n"]

-- | A plain word: no operator, and nothing that starts like a term on
-- a field (a name and a comparison) or like a negation.
genWord :: Gen Text
genWord = (pack <$> listOf1 (elements "abnortdxyORAND-_.,é2/\\"))
          `suchThat` isWord
  where isWord w = toLower w `notElem` ["or", "and", "not"] &&
                   not ("-" `isPrefixOf` w)

-- | Any text, and how a phrase holds it.
genPhrase :: Gen (Text, Text)
genPhrase = do
  text <- oneof [arbitrary, listOf (elements "ab \"\\(),.:-")]
  let held = concatMap (\c -> if c `elem` ['"', '\\'] then ['\\', c] else [c]) text
  return (pack ("\"" ++ held ++ "\""), pack text)

-- | A value of a field, written bare or as a phrase.
genValue :: Gen (Text, Text)
genValue = oneof [(\v -> (v, v)) <$> genBareValue, genPhrase]

-- | A value of a field that is no phrase.
genBareValue :: Gen Text
genBareValue = do
  -- No sign of a comparison first, which would be read with the
  -- field's own; dots only inside, and one at a time.
  start <- elements "abc123é"
  parts <- listOf1 (pack <$> listOf1 (elements "abc123/-:=<>!_é"))
  return (cons start (intercalate "." parts))

genChoice :: Gen (Text, Choice)
genChoice = do
  (low, lowValue) <- genValue
  (high, highValue) <- genValue
  elements [ (low, Single lowValue), (low <> "..", From lowValue)
           , (".." <> high, UpTo highValue)
           , (low <> ".." <> high, Between lowValue highValue) ]

-- | A term on a field: its name of any letters, in any case, any
-- sign, with or without a colon before it, and up to three choices.
genField :: Gen (Text, Term)
genField = do
  letter <- oneof [elements "abcXYZéİ", arbitrary `suchThat` Char.isAlpha]
  others <- listOf $ oneof
    [elements "abcXYZ019-_İ", arbitrary `suchThat` Char.isAlphaNum]
  let name = pack (letter : others)
  (sign, comparison) <- elements signs
  colon <- elements ["", if comparison == Colon then "" else ":"]
  choices <- choose (0, 3) >>= flip vectorOf genChoice
  return ( name <> colon <> sign <> intercalate "," (map fst choices)
         , TermField (Text.map Char.toLower name) comparison (map snd choices) )

-- | A search, as text and as the tree that it is read as: every form
-- of the grammar, nested up to the given depth. Each level of the
-- grammar has its generator, which also gives the forms of the
-- tighter levels.
genSearch :: Gen (Text, Term)
genSearch = sized (genSideBySide . min 3)

genSideBySide :: Int -> Gen (Text, Term)
genSideBySide depth = oneof
  [ genAlternatives depth
  , do terms <- vectorOf 3 (genAlternatives (depth - 1))
       between <- vectorOf 2 $ (<>) <$> genBlank <*> oneof
         [pure "", (<>) <$> elements ["and", "AND", "And"] <*> genBlank]
       return (joinedBy between terms, TermAll (map snd terms))
  ]

-- | The texts of the terms, with the given texts between them.
joinedBy :: [Text] -> [(Text, Term)] -> Text
joinedBy between terms = concat (zipWith (<>) (map fst terms) (between ++ [""]))

genAlternatives :: Int -> Gen (Text, Term)
genAlternatives depth = oneof
  [ genNegation depth
  , do terms <- vectorOf 3 (genNegation (depth - 1))
       between <- vectorOf 2 $
         (\blank orWord blank2 -> blank <> orWord <> blank2) <$> genBlank
           <*> elements ["or", "OR", "Or"] <*> genBlank
       return (joinedBy between terms, TermAny (map snd terms))
  ]

genNegation :: Int -> Gen (Text, Term)
genNegation depth
  | depth <= 0 = genOneTerm depth
  | otherwise = oneof
      [ genOneTerm depth
      , do (text, term) <- genNegation (depth - 1)
           sign <- oneof [pure "-", (<>) <$> elements ["not", "NOT"] <*> genBlank]
           return (sign <> text, TermNot term)
      ]

genOneTerm :: Int -> Gen (Text, Term)
genOneTerm depth
  | depth <= 0 = oneof leaves
  | otherwise = oneof (inParentheses : leaves)
  where
    leaves = [ (\w -> (w, TermWord w)) <$> genWord
             , second TermWord <$> genPhrase
             , genField ]
    inParentheses = do
      (text, term) <- genSideBySide (depth - 1)
      opened <- elements ["(", "( "]
      closed <- elements [")", " )"]
      return (opened <> text <> closed, term)
