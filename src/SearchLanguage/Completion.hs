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
-- names start with it, and the values of the library that hold it,
-- from the fields with short values (see 'valueFields'). The names of
-- the technical fields come last, after the values
-- ('technicalFieldOffers'). After the name of a field and its sign,
-- the values of that field alone are offered, or the field's own
-- words, and at once: with nothing typed yet, the values that the
-- most pictures have.
--
-- Each suggestion carries the whole text that the search is once it
-- is picked, up to where the typing was, so that whoever shows the
-- suggestions needs to know nothing of the language. A value is
-- written as the term that finds exactly it (@city=Kyoto@), in quotes
-- where it needs them, by the language's printer.
--
-- Nothing is offered in a list of values (@month:june,ju@) or in a
-- range, after a phrase that is closed, and for a field of numbers
-- or of dates.
-- A value that is the empty text or has a line break is not offered
-- either (see 'canBeOffered').
--
-- Why the suggestions are worked out here, what is offered and what
-- is not, and what was measured, is in the design record of the
-- suggestions for a search that is being typed.

module SearchLanguage.Completion
  ( Suggestion (..)
  , Offer (..)
  , suggestions
  , valueFields
  , minWordLength
  , maxValuesOffered
  , maxValuesOfField
  , maxCompletedLength
  ) where

import           ClassyPrelude
import qualified Data.Text              as Text
import qualified Data.Text.Short        as TS

import           Indexer                (Symbol (..), atomSymbols, symbolName)
import           Repository.ValueIndex
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.Printer (printSearch)
import           Utils.TextFolding      (foldText, foldsByCharacter)

-- | What a suggestion offers.
data Offer
  = OfferField Text Text
    -- ^ A field: its name, and what a search by it is for.
  | OfferWord Text Text
    -- ^ One of a field's own words: the field's name and the word.
  | OfferValue Symbol (Text, Text, Text) Int
    -- ^ A value of the library: its field, the value as it is spelled
    -- and its count. The value is in three parts: what is before the
    -- typed text, the part that is the typed text, and what is after
    -- it. Where the parts can't be told (see 'aroundTyped') the first
    -- has the whole value.
  deriving (Show, Eq)

-- | A suggestion: what it offers, and the text of the search up to
-- where the typing was, once it is picked.
data Suggestion = Suggestion
  { sgOffer  :: !Offer
  , sgWrites :: !Text
  } deriving (Show, Eq)

-- | From how many characters on a plain word gets suggestions. One
-- character says too little of what is meant: nearly every field has
-- a value that holds it.
minWordLength :: Int
minWordLength = 2

-- | How many values are offered at most, of all fields together for
-- a plain word and of the field that a term names.
maxValuesOffered :: Int
maxValuesOffered = 10

-- | How many values of one field are offered at most for a plain
-- word, so that a field with many values that hold the word leaves
-- room for the other fields.
maxValuesOfField :: Int
maxValuesOfField = 4

-- | The longest text, in characters, that gets suggestions. The text
-- is read on every pause in the typing, and no search that a person
-- types is that long.
maxCompletedLength :: Int
maxCompletedLength = 500

-- | The fields whose values are offered, in the order of the fields,
-- each with its values in the library's index: the text fields in
-- which a plain word is searched, without the titles and the
-- captions. A title or a caption is a sentence of its own, which a
-- suggestion can't show in a row, and is still found by a plain
-- word.
valueFields :: [(Symbol, ValueIndex -> CountedValues)]
valueFields =
  [ (TCountry, viCountries)
  , (TProvince, viProvinces)
  , (TCity, viCities)
  , (TLocation, viLocations)
  , (TPerson, viPeople)
  , (TKeyword, viKeywords)
  , (TCamera, viCameras)
  , (TLens, viLenses)
  , (TFolder, viFolders)
  , (TEvent, viEvents)
  ]

-- | The suggestions for the text of a search up to where it is being
-- typed, given which fields the one who types may search by, and the
-- values of the library. A field that may not be searched by is not
-- offered, and neither are its values or words.
suggestions :: (Symbol -> Bool) -> ValueIndex -> Text -> [Suggestion]
suggestions allowed values typed
  | length typed > maxCompletedLength = []
  | otherwise =
      case unfinishedTerm typed of
        Nothing -> []
        Just (ahead, unfinished) ->
          [ Suggestion offer (ahead <> written)
          | (offer, written) <- termOffers allowed values unfinished ]

-- | What a term that is being typed is offered, each with the text
-- that replaces the term.
termOffers :: (Symbol -> Bool) -> ValueIndex -> Unfinished -> [(Offer, Text)]
termOffers allowed values (UnfinishedWord word)
  | length word < minWordLength = []
  | otherwise = fieldOffers allowed word
                ++ wordValueOffers allowed values word
                ++ technicalFieldOffers allowed word
termOffers allowed values (UnfinishedValue name comparison text) =
  case find ((== name) . fst) wordFieldsHelp of
    Just _  -> ownWordOffers name comparison text (filter mayBeAsked offered)
    Nothing -> case find (isNamed name) fieldsHelp of
      Just field | allowed (fhSymbol field) ->
        namedFieldOffers values field comparison text
      _ -> []
  where
    offered = ownWords name
    -- A word after has:, no: or is: stands for a field or for a value
    -- of one. It is offered when the search that it writes may be
    -- asked, by the symbols that the pages check a search by.
    mayBeAsked word =
      either (const False) (all allowed . atomSymbols)
        (termAtom (TermField name Colon [Single word]))

-- | The fields whose name starts with a word, under any of their
-- names, without the technical ones ('fhTechnical'): first those
-- that are about other fields or about several (@has@, @no@, @is@),
-- then the others in their order. Picking one writes its own name
-- and a colon, after which its values or words are offered.
fieldOffers :: (Symbol -> Bool) -> Text -> [(Offer, Text)]
fieldOffers allowed word =
  startingWith word (aboutFields ++ namedFields (not . fhTechnical) allowed)
  where aboutFields = [ (name, purpose, [name])
                      | (name, purpose) <- wordFieldsHelp ]

-- | The technical fields ('fhTechnical') whose name starts with a
-- word, as 'fieldOffers' gives the other fields. They are offered
-- after the values that hold the word (see 'termOffers'), so that
-- a word typed for a place or a person shows those first.
technicalFieldOffers :: (Symbol -> Bool) -> Text -> [(Offer, Text)]
technicalFieldOffers allowed word =
  startingWith word (namedFields fhTechnical allowed)

-- | Those fields that name a symbol, that a test picks and that may
-- be searched by, in their order: each with its own name, what a
-- search by it is for, and all its names.
namedFields :: (FieldHelp -> Bool) -> (Symbol -> Bool)
            -> [(Text, Text, [Text])]
namedFields picked allowed =
  [ (fhName field, fhPurpose field, fieldNamesOf field)
  | field <- fieldsHelp, picked field, allowed (fhSymbol field) ]

-- | The offers of those fields that have a name starting with a
-- word. A field is given as 'namedFields' gives it.
--
-- A field is offered by its own name. Where the word is the start of
-- another of its names only (@sta@ of @stars@, for the rating), what
-- the field is for also says that name, so that the offer explains
-- itself.
startingWith :: Text -> [(Text, Text, [Text])] -> [(Offer, Text)]
startingWith word fields =
  [ (OfferField name (purpose <> alsoWritten name started), name <> ":")
  | (name, purpose, names) <- fields
  , let started = filter (lowered `isPrefixOf`) names
  , not (null started) ]
  where
    lowered = Text.toLower word
    alsoWritten name started = case started of
      other : _ | name `notElem` started -> " (also written " <> other <> ":)"
      _                                  -> ""

-- | The names of a field: its own, and the other ones.
fieldNamesOf :: FieldHelp -> [Text]
fieldNamesOf field = fhName field : fhOtherNames field

-- | Whether a name is one of a field's names.
isNamed :: Text -> FieldHelp -> Bool
isNamed name field = name `elem` fieldNamesOf field

-- | The values that hold a plain word, from every field whose values
-- are offered: the best few of each field, and of those the best,
-- which are those that hold the word in a better place, then those
-- that more pictures have. Picking one writes the term that finds
-- exactly that value.
wordValueOffers :: (Symbol -> Bool) -> ValueIndex -> Text -> [(Offer, Text)]
wordValueOffers allowed values word =
  [ valueOffer symbol Equal folded held
  | (held, symbol) <- take maxValuesOffered (sortOn bestFirst found) ]
  where
    folded = foldText word
    found = [ (held, symbol)
            | (symbol, field) <- valueFields
            , allowed symbol
            , held <- valuesHolding maxValuesOfField folded (field values) ]
    -- The fields are in their order, which the sort keeps among the
    -- values of one place and one count.
    bestFirst (held, _) = (hvPlace held, Down (hvCount held))

-- | What is offered after the name and the sign of a field that
-- names a symbol: the field's own words, or its values that hold the
-- text that follows. A value is written with the sign that takes it
-- whole: after @:@ and @=@ as the term that finds exactly it, after
-- @!=@ as the one that finds everything else. Either is written
-- with the field's own name, whichever of its names was typed. A
-- field of numbers, of dates or of days of the year is offered
-- nothing, and neither is any field after a sign that compares.
namedFieldOffers :: ValueIndex -> FieldHelp -> Comparison -> Text
                 -> [(Offer, Text)]
namedFieldOffers values field comparison text =
  case (fhValues field, lookup (fhSymbol field) valueFields) of
    (ValuesAreFixed, _) ->
      ownWordOffers (fhName field) comparison text (ownWords (fhName field))
    (ValuesAreText, Just ofField) ->
      [ valueOffer (fhSymbol field) sign folded held
      | sign <- toList (wholeValueSign comparison)
      , held <- valuesHolding maxValuesOffered folded (ofField values) ]
    _ -> []
  where folded = foldText text

-- | The sign that a value picked after a sign is written with, if
-- that sign takes a text.
wholeValueSign :: Comparison -> Maybe Comparison
wholeValueSign Colon        = Just Equal
wholeValueSign Equal        = Just Equal
wholeValueSign NotEqual     = Just NotEqual
wholeValueSign Less         = Nothing
wholeValueSign LessEqual    = Nothing
wholeValueSign Greater      = Nothing
wholeValueSign GreaterEqual = Nothing

-- | Those of a field's own words that start with a text, in their
-- order; all of them for no text. Picking one writes the term with
-- the given name and with the sign that was typed. Nothing is
-- offered after a sign that compares numbers.
ownWordOffers :: Text -> Comparison -> Text -> [Text] -> [(Offer, Text)]
ownWordOffers name comparison text offered =
  [ (OfferWord name word, writtenTerm name comparison word)
  | isJust (wholeValueSign comparison)
  , word <- offered
  , Text.toLower text `isPrefixOf` word ]

-- | The offer of a value that holds a text, which must be folded
-- ('foldText'), written with the given sign.
valueOffer :: Symbol -> Comparison -> Text -> HeldValue -> (Offer, Text)
valueOffer symbol sign folded held =
  ( OfferValue symbol (aroundTyped folded held) (hvCount held)
  , writtenTerm (symbolName symbol) sign (TS.toText (hvValue held)) )

-- | A term on a field with one value as the search language writes
-- it, and the space that ends it, so that the next term can follow.
writtenTerm :: Text -> Comparison -> Text -> Text
writtenTerm name sign value =
  printSearch (TermField name sign [Single value]) <> " "

-- | A value in three parts: what is before the typed text where the
-- value holds it, the part that is the typed text, and what is after
-- it.
--
-- The place is known in the value as it is folded. That is the same
-- place in the value as it is spelled when the value folds character
-- by character ('foldsByCharacter'), as nearly every value does. A
-- value that doesn't (@Straße@, which folding makes longer) is given
-- whole as the first part.
aroundTyped :: Text -> HeldValue -> (Text, Text, Text)
aroundTyped folded held
  | not (foldsByCharacter spelled) = (spelled, "", "")
  | otherwise = (ahead, typed, behind)
  where
    spelled = TS.toText (hvValue held)
    (ahead, rest) = Text.splitAt (hvAhead held) spelled
    (typed, behind) = Text.splitAt (length folded) rest
