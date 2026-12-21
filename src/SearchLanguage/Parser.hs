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
{-# LANGUAGE TupleSections     #-}

-- | The search language as text: the tree of a search as it was
-- written, and the parser that reads it.
--
-- The tree only says what was written: which terms, how they are
-- joined, and for a term on a field, the field's name, the comparison
-- and the values, all still text. Looking the fields up and reading
-- their values is a later step, so the parser knows nothing of the
-- library, nor of the fields that exist.
--
-- The grammar, loosest first, without its white space (terms and
-- the words @and@, @or@ and @not@ may have any around them; none is
-- allowed inside a term on a field, nor after a minus):
--
-- > search       = [ alternatives { [ "and" ] alternatives } ]
-- > alternatives = negation { "or" negation }
-- > negation     = ( "not" | "-" ) negation | term
-- > term         = "(" alternatives { [ "and" ] alternatives } ")"
-- >              | field | phrase | word
-- > field        = name comparison [ choice { "," choice } ]
-- > name         = letter { letter | digit | "-" | "_" }
-- > comparison   = ":" | [ ":" ] sign
-- > sign         = "=" | "!=" | "/=" | "≠" | "<" | "<=" | "≤"
-- >              | ">" | ">=" | "≥"
-- > choice       = value | value ".." | ".." value | value ".." value
-- > value        = phrase | value-character { value-character }
-- > phrase       = '"' { character } [ '"' ]
-- > word         = word-character { word-character }
--
-- A word's characters are all but white space, parentheses and the
-- double quote; a value's are those without the comma and without two
-- dots in a row. A term on a field ends at white space, at a closing
-- parenthesis or at the end. The words @and@, @or@ and @not@, in any
-- case, and a minus on its own are operators and no words.
--
-- So terms side by side must all hold, and @or@ binds tighter than
-- that: @italy or france 2018@ is @(italy or france) 2018@.

module SearchLanguage.Parser
  ( Term (..)
  , Comparison (..)
  , Choice (..)
  , Mistake (..)
  , parseSearch
  , mistakeText
  , Unfinished (..)
  , unfinishedTerm
  ) where

import           ClassyPrelude        hiding (many, some, try)
import           Data.Char            (isAlpha, isAlphaNum, isSpace)
import qualified Data.Char            as Char
import           Data.List.NonEmpty   (NonEmpty (..))
import qualified Data.Set             as Set
import qualified Data.Text            as Text
import           Text.Megaparsec      (ErrorFancy (..), ParseError (..),
                                       ParseErrorBundle (..), Parsec, anySingle,
                                       atEnd, choice, customFailure, eof,
                                       getOffset, lookAhead, many,
                                       notFollowedBy, option, parse, parseMaybe,
                                       satisfy, skipMany, some, takeWhile1P,
                                       takeWhileP, try)
import           Text.Megaparsec.Char (char, space, space1, string, string')

-- | A search as it was written.
data Term
  = TermAll [Term]
    -- ^ Terms side by side, or joined by @and@: all of them hold. The
    -- empty search has no terms.
  | TermAny [Term]
    -- ^ Terms joined by @or@: one of them holds.
  | TermNot Term
    -- ^ A term after @-@ or @not@: it doesn't hold.
  | TermWord Text
    -- ^ A plain word, or a phrase without its quotes.
  | TermField Text Comparison [Choice]
    -- ^ A term on a field: the field's name in lower case, how its
    -- values are compared, and the values, which commas separate.
    -- There are none when nothing follows the comparison
    -- (@country:@).
  deriving (Show, Eq)

-- | How a term on a field compares its values, named by what is
-- written. A colon alone (@country:spain@) leaves the comparison to
-- the field, which is for the step that knows the fields to say. A
-- colon before another sign (@iso:>=3200@) changes nothing.
data Comparison
  = Colon
  | Equal
  | NotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  deriving (Show, Eq)

-- | One of the values of a term on a field: a single value, or a
-- range, of which one end may be left out.
data Choice
  = Single Text         -- ^ @2018@
  | From Text           -- ^ @2018..@
  | UpTo Text           -- ^ @..2018@
  | Between Text Text   -- ^ @2015..2018@
  deriving (Show, Eq)

-- | What can be wrong with the text of a search, whatever its fields
-- are.
data Mistake
  = LoneOperator Text
    -- ^ An operator (@or@, @and@, @not@, @-@) without the term or
    -- terms that it joins or negates.
  | LoneComma
    -- ^ A comma without a value on each side of it.
  | RangeWithoutEnds
    -- ^ Two dots with a value neither before nor after them.
  | UnseparatedValue
    -- ^ Something directly after the values of a field: a third end of
    -- a range (@2015..2018..2020@), a parenthesis (@country:(italy)@),
    -- text after a phrase (@city:"new"york@).
  | EmptyParentheses
  | UnclosedParenthesis
  | UnopenedParenthesis
  | Unreadable
    -- ^ Anything else. No text is known to give this: every way in
    -- which the grammar can't go on is one of the mistakes above.
  deriving (Show, Eq, Ord)

-- | A mistake in words, for the person who wrote the search.
mistakeText :: Mistake -> Text
mistakeText (LoneOperator operator)
  | operator `elem` ["or", "and"] =
      "\"" <> operator <> "\" needs a term before it and one after it"
  | otherwise =
      "\"" <> operator <> "\" needs a term after it"
mistakeText LoneComma =
  "a comma needs a value before it and one after it"
mistakeText RangeWithoutEnds =
  "a range (..) needs a value before it, after it, or both"
mistakeText UnseparatedValue =
  "nothing follows the values of a field directly: several values are \
  \separated by commas (country:italy,france), a range has two ends \
  \(2015..2018), and the next term comes after a space"
mistakeText EmptyParentheses = "there is nothing between ( and )"
mistakeText UnclosedParenthesis = "a ( is never closed"
mistakeText UnopenedParenthesis = "there is a ) without a ( before it"
mistakeText Unreadable = "the search could not be read"

type Parser = Parsec Mistake Text

-- | Reads the text of a search. Every text is either a search or has
-- one of the 'Mistake's; the first one found is returned.
parseSearch :: Text -> Either Mistake Term
parseSearch = first firstMistake . parse wholeSearch ""

-- | The mistake that stopped the parser. It only ever stops with one
-- of ours ('customFailure'); 'Unreadable' stands for the errors of
-- its own, should one get through.
firstMistake :: ParseErrorBundle Text Mistake -> Mistake
firstMistake bundle =
  case bundleErrors bundle of
    FancyError _ fancy :| _
      | ErrorCustom mistake : _ <- Set.toList fancy -> mistake
    _ -> Unreadable

wholeSearch :: Parser Term
wholeSearch = do
  space
  terms <- sideBySide
  -- The terms end at the end of the text or at a closing parenthesis.
  eof `orMistake` UnopenedParenthesis
  return terms

-- | Terms side by side, up to the end of the text or to a closing
-- parenthesis, which no term starts with. An @and@ between two terms
-- changes nothing.
sideBySide :: Parser Term
sideBySide = joined TermAll <$> many (alternatives <* optional andWord)
  where andWord = wordOperator "and" (pure ())

-- | Terms joined by @or@.
alternatives :: Parser Term
alternatives = do
  term <- negation
  others <- many (wordOperator "or" negation)
  return $ joined TermAny (term : others)

-- | One term alone stands for itself.
joined :: ([Term] -> Term) -> [Term] -> Term
joined _ [term] = term
joined together terms = together terms

negation :: Parser Term
negation = (TermNot <$> (wordOperator "not" negation <|> minus)) <|> oneTerm
  where
    -- Directly in front of a term; a minus on its own is a mistake,
    -- found when it is read as a word.
    minus = try (char '-' <* lookAhead (satisfy (not . isSpace)))
            *> neededAfter "-" negation

-- | An operator that is a word, in any case, and what has to follow
-- it.
wordOperator :: Text -> Parser a -> Parser a
wordOperator name next = keyword *> neededAfter name next
  where
    keyword = try (string' name *> notFollowedBy (satisfy wordChar)) *> space

-- | What has to follow an operator: it is a mistake for the terms to
-- end there.
neededAfter :: Text -> Parser a -> Parser a
neededAfter name next =
  (notFollowedBy termsEnd `orMistake` LoneOperator name) *> next
  where termsEnd = eof <|> void (char ')')

-- | The parser, or the mistake that it is for the text not to go on
-- that way. The parser has to fail where it starts, without having
-- looked further: of two failures, the one further on in the text is
-- reported, and it would not be the mistake.
orMistake :: Parser a -> Mistake -> Parser a
orMistake parser mistake = parser <|> customFailure mistake

oneTerm :: Parser Term
oneTerm = choice
  [ parentheses
  , field
  , TermWord <$> (phrase <|> word) <* space
  ]

parentheses :: Parser Term
parentheses = do
  char '(' *> space
  terms <- sideBySide
  void (char ')') `orMistake` UnclosedParenthesis
  space
  when (terms == TermAll []) $ customFailure EmptyParentheses
  return terms

-- | The characters of a word: all but white space, parentheses and
-- the double quote.
wordChar :: Char -> Bool
wordChar c = not (isSpace c) && c `notElem` ['(', ')', '"']

-- | A plain word. An operator where a term has to be is a mistake: an
-- @or@ or an @and@ with no term before it, or a minus on its own.
word :: Parser Text
word = do
  text <- takeWhile1P Nothing wordChar
  when (Text.toLower text `elem` ["or", "and", "-"]) $
    customFailure (LoneOperator (Text.toLower text))
  return text

-- | A phrase in double quotes, in which a backslash takes the next
-- character as it is. A phrase that is never closed runs to the end
-- of the text.
phrase :: Parser Text
phrase = fst <$> phraseEnd

-- | A phrase, and whether it is closed.
phraseEnd :: Parser (Text, Bool)
phraseEnd = do
  void (char '"')
  text <- many (escaped <|> satisfy (`notElem` ['"', '\\']))
  closed <- (True <$ char '"') <|> (False <$ eof)
  return (pack text, closed)
  where escaped = char '\\' *> option '\\' anySingle

-- | A term on a field: a name directly followed by a comparison, and
-- its values, up to white space, a closing parenthesis or the end.
-- Anything else with a colon in it (@12:30@) is a plain word.
field :: Parser Term
field = do
  (name, comparison) <- fieldSign
  choices <- fieldChoices
  space
  return (TermField name comparison choices)

-- | What a term on a field starts with: the field's name and the
-- comparison. Nothing is read of a text that starts otherwise.
fieldSign :: Parser (Text, Comparison)
fieldSign = try ((,) <$> fieldName <*> comparisonSign)

-- | The values of a term on a field, after its comparison: up to
-- white space, a closing parenthesis or the end.
fieldChoices :: Parser [Choice]
fieldChoices = do
  notFollowedBy (char ',') `orMistake` LoneComma
  choices <- option [] ((:) <$> fieldChoice <*> many (char ',' *> nextChoice))
  notFollowedBy (satisfy (not . endsField)) `orMistake` UnseparatedValue
  return choices
  where nextChoice = fieldChoice `orMistake` LoneComma

-- | Whether a term on a field ends before a character.
endsField :: Char -> Bool
endsField c = isSpace c || c == ')'

-- | The name of a field, in lower case. It is lowered letter by
-- letter, so that it stays a name: the lower case of a whole text can
-- have other characters (that of @İ@ is an @i@ and a combining dot).
fieldName :: Parser Text
fieldName = do
  letter <- satisfy isAlpha
  others <- takeWhileP Nothing (\c -> isAlphaNum c || c == '-' || c == '_')
  return (Text.map Char.toLower (Text.cons letter others))

comparisonSign :: Parser Comparison
comparisonSign = sign <|> (char ':' *> option Colon sign)
  where sign = choice
          [ NotEqual <$ (string "!=" <|> string "/=" <|> string "≠")
          , LessEqual <$ (string "<=" <|> string "≤")
          , GreaterEqual <$ (string ">=" <|> string "≥")
          , Less <$ char '<'
          , Greater <$ char '>'
          , Equal <$ char '='
          ]

fieldChoice :: Parser Choice
fieldChoice = upTo <|> fromValue
  where
    dots = string ".."
    upTo = dots *> ((UpTo <$> value) `orMistake` RangeWithoutEnds)
    fromValue = do
      low <- value
      range <- optional (dots *> optional value)
      return $ case range of
        Nothing          -> Single low
        Just Nothing     -> From low
        Just (Just high) -> Between low high

-- | A value of a field: a phrase, or the characters of a word up to a
-- comma or to the two dots of a range.
value :: Parser Text
value = phrase <|> bareValue

-- | A value of a field that is no phrase.
bareValue :: Parser Text
bareValue = pack <$> some valueChar
  where
    valueChar = satisfy (\c -> wordChar c && c /= ',' && c /= '.') <|> singleDot
    -- Looking ahead before the dot, so that a failure is at the dot
    -- and doesn't hide the mistake of a range without ends (see
    -- 'orMistake').
    singleDot = notFollowedBy (string "..") *> char '.'

-- | The term that a text ends with, when it may still be typed: what
-- a list of suggestions is for.
data Unfinished
  = UnfinishedWord Text
    -- ^ A plain word, or a phrase that is not closed, without its
    -- quote.
  | UnfinishedValue Text Comparison Text
    -- ^ A term on a field with a single value or none yet: the
    -- field's name in lower case, the comparison, and the value so
    -- far, without the quote of a phrase that is not closed.
  deriving (Show, Eq)

-- | Splits a text into what stands before its last term and that
-- term, if the text ends with a term that may still be typed.
--
-- It does not when the text ends otherwise: with white space, a
-- parenthesis or the minus of a negation; with a phrase that is
-- closed, as a word or as a value; with one of the words that are
-- operators (@or@, @and@, @not@); or with a term on a field that has
-- several values or a range. Nor does it when the text has a mistake
-- in the values of a field, or when the last term follows another
-- one with nothing between them (@rome\"kyo@, which is the word and
-- a phrase): what replaces it would run into the term before it.
--
-- The text is the start of a search and not a whole one, so an
-- operator may lack its terms and a parenthesis its other half.
-- The terms are read as 'parseSearch' reads them: by the same readers
-- of a field and of a phrase, and with the same characters of a word.
unfinishedTerm :: Text -> Maybe (Text, Unfinished)
unfinishedTerm text = do
  (start, unfinished) <- join (parseMaybe lastPiece text)
  return (take start text, unfinished)

-- | The last term of a text and how many characters stand before it,
-- if the text ends with one that may still be typed.
lastPiece :: Parser (Maybe (Int, Unfinished))
lastPiece = lastPieceAfter True

-- | 'lastPiece' of the rest of a text, given whether its first term
-- would stand apart from what is before the rest: nothing is, or
-- what is between terms.
lastPieceAfter :: Bool -> Parser (Maybe (Int, Unfinished))
lastPieceAfter apart = do
  from <- getOffset
  skipMany betweenTerms
  start <- getOffset
  nothingLeft <- atEnd
  if nothingLeft
    then return Nothing
    else do
      piece <- termPiece
      wasLast <- atEnd
      if wasLast
        then return $ if apart || start > from
                        then (,) start <$> piece
                        else Nothing
        else lastPieceAfter False

-- | What stands between the terms of a search, and before one: white
-- space, parentheses and the minus of a negation. A minus is only
-- met where a term starts, as a term takes the ones inside it.
betweenTerms :: Parser ()
betweenTerms = space1 <|> void (satisfy (`elem` ['(', ')', '-']))

-- | A term, and what it is when it may still be typed.
termPiece :: Parser (Maybe Unfinished)
termPiece = choice
  [ fieldPiece
  , openPhrase <$> phraseEnd
  , typedWord <$> takeWhile1P Nothing wordChar
  ]
  where
    openPhrase (text, closed)
      | closed    = Nothing
      | otherwise = Just (UnfinishedWord text)
    typedWord text
      | Text.toLower text `elem` ["or", "and", "not"] = Nothing
      | otherwise = Just (UnfinishedWord text)

-- | A term on a field. It may still be typed when the text ends with
-- it and it has no value yet, or a single one that is no closed
-- phrase; any other is read to its end as 'field' reads it.
fieldPiece :: Parser (Maybe Unfinished)
fieldPiece = do
  (name, comparison) <- fieldSign
  try (singleValue name comparison) <|> (Nothing <$ fieldChoices)
  where
    singleValue name comparison = do
      (text, closed) <- option ("", False) (phraseEnd <|> typed)
      eof
      return $ if closed
                 then Nothing
                 else Just (UnfinishedValue name comparison text)
    typed = (, False) <$> bareValue
