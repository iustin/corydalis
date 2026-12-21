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

-- | Suggestions for a search that is being typed: what the term that
-- the text ends with could become.
--
-- A plain word of two characters or more is offered the fields whose
-- names start with it. After the name of a field and its sign, the
-- field's own words are offered, and at once: with nothing typed
-- yet, all of them.
--
-- Each suggestion carries the whole text that the search is once it
-- is picked, up to where the typing was, so that whoever shows the
-- suggestions needs to know nothing of the language.
--
-- Nothing is offered in a list of values (@month:june,ju@) or in a
-- range, after a phrase that is closed, and for a field without
-- words of its own.

module SearchLanguage.Completion
  ( Suggestion (..)
  , Offer (..)
  , suggestions
  , minWordLength
  , maxCompletedLength
  ) where

import           ClassyPrelude
import qualified Data.Text              as Text

import           Indexer                (Symbol)
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.Printer (printSearch)

-- | What a suggestion offers.
data Offer
  = OfferField Text Text
    -- ^ A field: its name, and what a search by it is for.
  | OfferWord Text Text
    -- ^ One of a field's own words: the field's name and the word.
  deriving (Show, Eq)

-- | A suggestion: what it offers, and the text of the search up to
-- where the typing was, once it is picked.
data Suggestion = Suggestion
  { sgOffer  :: !Offer
  , sgWrites :: !Text
  } deriving (Show, Eq)

-- | From how many characters on a plain word gets suggestions. One
-- character says too little of what is meant.
minWordLength :: Int
minWordLength = 2

-- | The longest text, in characters, that gets suggestions. The text
-- is read on every pause in the typing, and no search that a person
-- types is that long.
maxCompletedLength :: Int
maxCompletedLength = 500

-- | The suggestions for the text of a search up to where it is being
-- typed, given which fields the one who types may search by. A field
-- that may not be searched by is not offered, and neither are its
-- words.
suggestions :: (Symbol -> Bool) -> Text -> [Suggestion]
suggestions allowed typed
  | length typed > maxCompletedLength = []
  | otherwise =
      case unfinishedTerm typed of
        Nothing -> []
        Just (ahead, unfinished) ->
          [ Suggestion offer (ahead <> written)
          | (offer, written) <- termOffers allowed unfinished ]

-- | What a term that is being typed is offered, each with the text
-- that replaces the term.
termOffers :: (Symbol -> Bool) -> Unfinished -> [(Offer, Text)]
termOffers allowed (UnfinishedWord word)
  | length word < minWordLength = []
  | otherwise = fieldOffers allowed word
termOffers allowed (UnfinishedValue name comparison text) =
  case find ((== name) . fst) wordFieldsHelp of
    Just _  -> ownWordOffers name comparison text (filter mayBeNamed offered)
    Nothing -> case find (isNamed name) fieldsHelp of
      Just field | allowed (fhSymbol field) ->
        namedFieldOffers field comparison text
      _ -> []
  where
    offered = ownWords name
    -- After has: and no: the words are the names of fields.
    mayBeNamed word =
      all (allowed . fhSymbol) (find ((== word) . fhName) fieldsHelp)

-- | The fields whose name starts with a word, under any of their
-- names: first those that are about other fields or about several
-- (@has@, @no@, @is@), then the others in their order. Picking one
-- writes its own name and a colon, after which its words are
-- offered.
fieldOffers :: (Symbol -> Bool) -> Text -> [(Offer, Text)]
fieldOffers allowed word =
  [ (OfferField name purpose, name <> ":")
  | (name, purpose, names) <- aboutFields ++ ofSymbols
  , any (lowered `isPrefixOf`) names ]
  where
    lowered = Text.toLower word
    aboutFields = [ (name, purpose, [name])
                  | (name, purpose) <- wordFieldsHelp ]
    ofSymbols = [ (fhName field, fhPurpose field, fieldNamesOf field)
                | field <- fieldsHelp, allowed (fhSymbol field) ]

-- | The names of a field: its own, and the other ones.
fieldNamesOf :: FieldHelp -> [Text]
fieldNamesOf field = fhName field : fhOtherNames field

-- | Whether a name is one of a field's names.
isNamed :: Text -> FieldHelp -> Bool
isNamed name field = name `elem` fieldNamesOf field

-- | What is offered after the name and the sign of a field that
-- names a symbol: the field's own words, written with the field's
-- own name, whichever of its names was typed. A field without words
-- of its own is offered nothing.
namedFieldOffers :: FieldHelp -> Comparison -> Text -> [(Offer, Text)]
namedFieldOffers field comparison text =
  case fhValues field of
    ValuesAreFixed ->
      ownWordOffers (fhName field) comparison text (ownWords (fhName field))
    _ -> []

-- | Whether a sign takes a word; those that compare numbers don't.
takesWord :: Comparison -> Bool
takesWord Colon        = True
takesWord Equal        = True
takesWord NotEqual     = True
takesWord Less         = False
takesWord LessEqual    = False
takesWord Greater      = False
takesWord GreaterEqual = False

-- | Those of a field's own words that start with a text, in their
-- order; all of them for no text. Picking one writes the term with
-- the given name and with the sign that was typed. Nothing is
-- offered after a sign that compares numbers.
ownWordOffers :: Text -> Comparison -> Text -> [Text] -> [(Offer, Text)]
ownWordOffers name comparison text offered =
  [ (OfferWord name word, writtenTerm name comparison word)
  | takesWord comparison
  , word <- offered
  , Text.toLower text `isPrefixOf` word ]

-- | A term on a field with one value as the search language writes
-- it, and the space that ends it, so that the next term can follow.
writtenTerm :: Text -> Comparison -> Text -> Text
writtenTerm name sign value =
  printSearch (TermField name sign [Single value]) <> " "
