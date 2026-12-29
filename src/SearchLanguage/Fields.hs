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

-- | The fields of the search language: what a search that was written
-- means, as atoms.
--
-- The parser gives the tree of what was written ('Term'), in which a
-- field is a name and its values are text. Every symbol is a field,
-- under its name, and the symbol says how its values are read and
-- compared ('AtomBuilder'):
--
-- * A text field (@country@, @person@, @title@). A colon finds the
--   values that contain the text, in any case and with or without
--   accents (@country:ita@). An equals sign finds the value that is
--   the text, capital letters and accents included
--   (@country=Italy@), and @!=@ finds what doesn't have that value.
-- * A number field (@year@, @iso@, @rating@). A colon and an equals
--   sign mean the same, @!=@ finds the other numbers, and the other
--   signs compare. A range holds both its ends (@year:2015..2018@),
--   and one with a single end has no limit on the other side
--   (@iso:3200..@ is @iso>=3200@).
-- * A field of dates (@date@). A value is a year, a month of a year
--   or a day (@2019@, @2019-06@, @2019-06-15@), and stands for all
--   its days. The signs are those of a number field. Each compares
--   with the first or the last day of the date: @date<2019-06@ is
--   before June, and @date<=2019-06@ is June or before. A range runs
--   from the first day of one date to the last day of the other.
-- * A field of days of the year, whatever the year (@on@). A value
--   is a month or a day of a month, written with the month's name
--   (@december@, @december-23@), and stands for its days in every
--   year. A colon and an equals sign mean the same, and @!=@ finds
--   what was not taken on these days, a picture without a date
--   included. A range runs from the first day of one value to the
--   last day of the other, and over the end of the year when the
--   first comes later (@on:december-24..january-6@).
-- * A field with a fixed set of values (@month@, @type@, @kind@),
--   which are read in any case. A colon and an equals sign mean the
--   same, and @!=@ finds what doesn't have that value. Three such
--   fields are no symbols: @has:person@ and @no:country@ find what
--   has a value of a field and what has none, and @is:movie@ names a
--   value without its field; @is:anything@ and @is:nothing@ find
--   everything and nothing.
--
-- Some fields can be written with another name as well (@kw@,
-- @aperture@, see 'otherNames').
--
-- Of several values, any one may match (@country:italy,france@);
-- after @!=@, none of them may.
--
-- A plain word, or a phrase in quotes, names no field (@beach@). It
-- is searched in the fields that a search doesn't have to name (see
-- 'plainWordAtoms'), as after a colon, and any one of them may match.
-- A word that is a year is not searched as a date as well.
--
-- Everything else that can be written is a 'Misuse' of the fields,
-- with a sentence for the person who wrote it. None of this needs the
-- library: a search means the same whatever the library holds.
--
-- The other direction is 'atomTerm': the tree of a text that means
-- an atom, which the printer writes. For every atom that 'termAtom'
-- gives, it reads back as that atom.

module SearchLanguage.Fields
  ( Misuse (..)
  , termAtom
  , atomTerm
  , misuseText
  , otherNames
  , FieldValues (..)
  , FieldHelp (..)
  , fieldsHelp
  , wordFieldsHelp
  , isSymbols
  , isExtraWords
  , ownWords
  ) where

import           ClassyPrelude
import qualified Data.Text              as Text
import qualified Data.Text.Short        as TS

import           Indexer
import           Indexer.CalendarDay
import           Indexer.DateValue
import           SearchLanguage.Parser
import           SearchLanguage.Printer (signText)
import           Utils.EditDistance     (editDistance)
import           Utils.TextFolding      (foldText)

-- | How a search can misuse the fields, whatever its text was. A
-- field is named by the name that was written, in lower case.
data Misuse
  = UnknownField Text [Text]
    -- ^ No field has this name; with the names of the fields that it
    -- is near, if any (see 'nearestFields').
  | MissingValue Text
    -- ^ Nothing follows the field's sign (@country:@), or an empty
    -- text does, as the end of a range (@year:\"\"..2018@) or as a
    -- value of a field that is not a text field (@year:\"\"@).
  | UnreadableValue Text Text
    -- ^ The text is no value of the field: no number that the field
    -- reads (@year:soon@), or none of its fixed values (@month:13@).
  | UnreadableDate Text Text
    -- ^ The text is no date, as a field of dates reads them
    -- (@date:06/07/2019@).
  | UnreadableCalendarDay Text Text
    -- ^ The text is no day and no month of the year, as a field of
    -- days of the year reads them (@on:23.12@).
  | UnfitComparison Text Comparison
    -- ^ A comparison of numbers on a field that takes none
    -- (@country<italy@).
  | UnfitRange Text
    -- ^ A range on a field that takes none (@country:a..b@).
  | RangeAfterSign Text Comparison
    -- ^ A range of numbers or of dates after a sign that is not a
    -- colon or an equals sign (@year>2015..2018@).
  deriving (Show, Eq)

-- | A misuse in words, for the person who wrote the search.
misuseText :: Misuse -> Text
misuseText (UnknownField name near) =
  "there is no field named " <> inQuotes name <> case near of
    [] -> ""
    _  -> "; did you mean " <> intercalate " or " (map inQuotes near) <> "?"
misuseText (MissingValue field) =
  inQuotes field <> " needs a value after it"
misuseText (UnreadableValue field value) =
  inQuotes value <> " is not a value that " <> inQuotes field <> " can have"
misuseText (UnreadableDate field value) =
  inQuotes value <> " is not a date that " <> inQuotes field
  <> " can read: a day is written as 2019-06-15, a month as 2019-06 \
     \and a year as 2019"
misuseText (UnreadableCalendarDay field value) =
  inQuotes value <> " is not a day of the year that " <> inQuotes field
  <> " can read: a day is written as june-15 and a month as june, or \
     \with the short names as jun-15 and jun"
misuseText (UnfitComparison field comparison) =
  inQuotes field <> " can't be compared with " <> signText comparison
  <> ", only with : = and !="
misuseText (UnfitRange field) =
  inQuotes field <> " takes no range (..); a value with two dots in it \
  \goes in quotes"
misuseText (RangeAfterSign field comparison) =
  "a range (..) of " <> inQuotes field <> " goes after : or =, not after "
  <> signText comparison

inQuotes :: Text -> Text
inQuotes text = "\"" <> text <> "\""

-- | The atom that a search means, in canonical form, or the first
-- misuse of the fields in it. The terms are looked at in their order.
-- In a term on a field, the name comes first, then whether a value is
-- missing, then the values in their order; for one value, a range
-- that the field doesn't take comes before the sign, and the sign
-- before the value itself.
termAtom :: Term -> Either Misuse Atom
termAtom (TermAll terms) = allAtom <$> traverse termAtom terms
termAtom (TermAny terms) = anyAtom <$> traverse termAtom terms
termAtom (TermNot term) = notAtom <$> termAtom term
termAtom (TermWord word) = Right (anyAtom (plainWordAtoms word))
termAtom (TermField field comparison choices) = do
  builder <- maybe (Left (UnknownField field (nearestFields field))) Right
               (fieldAtoms field)
  when (null choices || any (lacksValue builder) choices) $
    Left (MissingValue field)
  atoms <- traverse (choiceAtom field builder comparison) choices
  -- Any of the values; after !=, none of them.
  return $ if comparison == NotEqual then allAtom atoms else anyAtom atoms

-- | What a plain word may mean: for every field that a search
-- doesn't have to name ('symbolNamedOnly'), in the order of the
-- symbols, the atom of the field for the word after a colon, if the
-- field reads it. A text field reads every word, and finds the
-- values that contain it, in any case and with or without accents; a
-- year reads a number, and a month, a season, a day or a kind of
-- event one of its values. So @2018@ is the year, and also a title
-- or a folder with 2018 in it. The field of dates reads a month of a
-- year and a day (@2018-06@, @2018-06-15@), and leaves a year to the
-- field of years (see 'leavesWord'). The empty phrase (@\"\"@) is a
-- word as any other: every text has it, so it finds what has a value
-- in one of the text fields.
--
-- The word is folded before any field reads it ('foldText'), so it
-- means the same with or without its capitals and accents, for every
-- field. The text of the search has the folded word (see
-- 'atomTerm').
--
-- The library is not asked which of them find something: a word
-- means the same whatever the library holds.
plainWordAtoms :: Text -> [Atom]
plainWordAtoms typed = mapMaybe reading [minBound .. maxBound]
  where
    word = foldText typed
    reading symbol
      | symbolNamedOnly symbol = Nothing
      | leavesWord (symbolAtoms symbol) word = Nothing
      | otherwise = either (const Nothing) Just $
          choiceAtom (symbolName symbol) (symbolAtoms symbol) Colon
            (Single word)

-- | Whether a field doesn't search a plain word although it reads
-- the word as a value. A field of dates leaves a word that is a year
-- (@2018@) to the field of years. The days of a year find what the
-- year finds, so the word would have two alternatives that mean the
-- same.
leavesWord :: AtomBuilder -> Text -> Bool
leavesWord (TextAtoms _) _       = False
leavesWord (NumberAtoms _ _) _   = False
leavesWord (ChoiceAtoms {}) _    = False
leavesWord (DateAtoms _) word    = case readDateValue word of
  Just (YearValue _)  -> True
  Just (MonthValue _) -> False
  Just (DayValue _)   -> False
  Nothing             -> False
leavesWord (CalendarAtoms _) _   = False

-- | Whether a choice of a term lacks a value, or an end: an empty
-- text is none. Only a text field has it as a value, written in
-- quotes: @country=\"\"@ finds the country that is the empty text, as
-- the atom for it does.
lacksValue :: AtomBuilder -> Choice -> Bool
lacksValue (TextAtoms _) (Single _) = False
lacksValue _ choice                 = any Text.null (choiceEnds choice)

-- | How the atoms of a field are built: as those of the symbol that
-- it names, or as one of the 'wordFields' says.
fieldAtoms :: Text -> Maybe AtomBuilder
fieldAtoms name =
  (snd <$> lookup name wordFields) <|> (symbolAtoms <$> fieldSymbol name)

-- | The words that a field has for its values, as a search writes
-- them and in the order in which to offer them: those of a field
-- with a fixed set of values, under any of its names (@month@), and
-- of @has@, @no@ and @is@. Any other field has none, and so has a
-- name that is no field's.
ownWords :: Text -> [Text]
ownWords = maybe [] builderWords . fieldAtoms

-- | The symbol that a field names, by the symbol's own name or by
-- one of the other names.
fieldSymbol :: Text -> Maybe Symbol
fieldSymbol name = parseSymbol name <|> lookup name otherNames

-- | The other names that some fields can be written with: the word
-- that a person may think of first (@people@ for @person@), and short
-- ones for long names (@mp@ for @megapixels@). A field means the same
-- under each of its names.
otherNames :: [(Text, Symbol)]
otherNames =
  [ ("people", TPerson)
  , ("kw", TKeyword)
  , ("tag", TKeyword)
  , ("state", TProvince)
  , ("region", TProvince)
  , ("place", TLocation)
  , ("aperture", TFStop)
  , ("f", TFStop)
  , ("shutter", TShutterSpeed)
  , ("focal", TFocalLength)
  , ("mp", TMegapixels)
  , ("stars", TRating)
  , ("file", TFileName)
  , ("flash", TFlashSrc)
  ]

-- | The fields that are no symbols, each with fixed values of
-- its own: @has@ and @no@ take the name of a field (@has:person@,
-- @no:country@, see 'missingAtom'), and @is@ takes a word (see
-- 'whatItIs'). Each comes with what a search by it is for, as
-- 'fhPurpose' has it of the other fields.
wordFields :: [(Text, (Text, AtomBuilder))]
wordFields =
  [ ("has", ( "search where a field is set, such as has:person"
            , ChoiceAtoms canLack missingAtom Not ))
  , ("no", ( "search where a field is missing, such as no:country"
           , ChoiceAtoms canLack missingAtom id ))
  , ("is", ( "search by type, status or kind of event, such as is:movie"
           , ChoiceAtoms isWords whatItIs id ))
  ]
  where
    -- The fields under their own names; the other names are read too.
    canLack = [ name | (symbol, name) <- symbolNames
                     , isJust (buildMissingAtom symbol) ]
    isWords = concatMap (builderWords . symbolAtoms) isSymbols
              ++ map fst extraWordAtoms

-- | The atom for what has no value of the field of that name (any of
-- its names), if the field's symbol has such an atom. A field that
-- nothing is without has none (@folder@), and neither has the kind of
-- an event: a folder without an event is found by @no:event@. The
-- shape, the aspect ratio and the role have none either, as their
-- symbols say ('symbolDef').
missingAtom :: Text -> Maybe Atom
missingAtom = fieldSymbol >=> buildMissingAtom

-- | What a word after @is:@ says that a picture or a folder is: a
-- value of its type (@movie@), of its status (@processed@), or of the
-- kind of its event, which is a kind or a category of kinds
-- (@vacation@, @trip@), tried in that order; or the part of the week
-- that it was taken in (@weekday@, @weekend@). So @is:movie@ is
-- @type:movie@. The value that stands for none (the unknown type) is
-- no such word: that is @no:type@.
--
-- Two words are about no field at all: @anything@ is the search that
-- finds everything ('ConstTrue'), and @nothing@ the one that finds
-- nothing (the 'Any' of no alternatives). With them, these two have a
-- text wherever a term can stand.
whatItIs :: Text -> Maybe Atom
whatItIs word =
  asum (map valueOf isSymbols)
  <|> join (lookup word extraWordAtoms)
  where valueOf symbol = do
          atom <- fixedAtom symbol word
          guard (Just atom /= buildMissingAtom symbol)
          return atom

-- | The symbols whose values @is:@ takes, in the order in which a
-- word is tried as a value of theirs.
isSymbols :: [Symbol]
isSymbols = [TType, TStatus, TEventKind]

-- | The words of @is:@ that are no value of one of the 'isSymbols',
-- with the atom of each: the two halves of the week, which the day
-- reads as values of its own (so their atoms are those that it gives,
-- if any), and the two searches that no field is asked for.
extraWordAtoms :: [(Text, Maybe Atom)]
extraWordAtoms =
  [ ("weekday", fixedAtom TDay "weekday")
  , ("weekend", fixedAtom TDay "weekend")
  , ("anything", Just ConstTrue)
  , ("nothing", Just (Any []))
  ]

-- | The atom of a symbol with fixed values for one of them.
fixedAtom :: Symbol -> Text -> Maybe Atom
fixedAtom symbol value = case symbolAtoms symbol of
  ChoiceAtoms _ fixed atom -> atom <$> fixed value
  TextAtoms _              -> Nothing
  NumberAtoms _ _          -> Nothing
  DateAtoms _              -> Nothing
  CalendarAtoms _          -> Nothing

-- | A search as the tree of a text that means it, which
-- 'SearchLanguage.Printer.printSearch' writes: the other direction of
-- 'termAtom'. A search in canonical form reads back as itself, and
-- any other one as its canonical form.
--
-- Of the texts that mean a search, the tree is of one, always the
-- same. A field is written under its symbol's name. A text field has
-- @=@ for its whole value and a colon for the values that contain a
-- text; a number, a date, a day of the year or a fixed value follows
-- a colon, a comparison of numbers or of dates has its sign, and a
-- range both its ends. What has no value of a field is @no:@ with
-- the field's name, and its negation @has:@. Some negations are
-- written with @!=@ (see 'negatedValueTerm'): that of a whole value
-- of a text field or of a field with fixed values, and that of a
-- value or a range of days of the year. Every other negation is
-- written with a minus. Several values of a field are written as
-- alternatives, one term each, and not after one name with commas.
--
-- The search for everything ('ConstTrue') is the empty search, and
-- @is:anything@ as a term among others. Alternatives that are all
-- that a plain word may mean, in their order, are written as the word
-- (see 'alternativeTerms').
--
-- An atom that no text means gets a tree as well, which 'termAtom'
-- refuses: an atom for the missing value of a field that nothing is
-- without (@no:folder@), or for a value that the field's reader
-- doesn't give.
atomTerm :: Atom -> Term
atomTerm ConstTrue = TermAll []
atomTerm atom      = partTerm atom

-- | An atom as a term among others.
partTerm :: Atom -> Term
partTerm atom = case atomParts atom of
  SymbolValue symbol value -> valueTerm symbol (valueSearch value)
  Negated other            -> negationTerm other
  AllOf []                 -> isTerm "anything"
  AllOf atoms              -> TermAll (map partTerm atoms)
  AnyOf []                 -> isTerm "nothing"
  AnyOf atoms              -> case alternativeTerms atoms of
    [term] -> term
    terms  -> TermAny terms
  where isTerm word = TermField "is" Colon [Single word]

-- | The terms of alternatives, in their order. Where the next ones
-- are all that a plain word may mean ('plainWordAtoms'), in that
-- order, they are written as the word, and not as a term on each of
-- its fields. The word to try is the text of the first of them, if
-- that one finds the values that contain a text ('containedText'): it
-- is the word in the case that the fields compare in, so @Beach@ is
-- written back as @beach@.
alternativeTerms :: [Atom] -> [Term]
alternativeTerms [] = []
alternativeTerms atoms@(atom : others) =
  case wordAhead of
    Just (word, rest) -> TermWord word : alternativeTerms rest
    Nothing           -> partTerm atom : alternativeTerms others
  where
    wordAhead = do
      word <- containedText atom
      rest <- stripPrefix (plainWordAtoms word) atoms
      return (word, rest)

-- | The text of an atom that finds the values containing a text;
-- nothing for any other atom.
containedText :: Atom -> Maybe Text
containedText atom = case atomParts atom of
  SymbolValue _ value -> case valueSearch value of
    ValueHolds text -> Just text
    _               -> Nothing
  Negated _           -> Nothing
  AllOf _             -> Nothing
  AnyOf _             -> Nothing

-- | The term on a symbol's field for a search for a value. Where a
-- colon and an equals sign mean the same, it has the colon.
valueTerm :: Symbol -> ValueSearch -> Term
valueTerm symbol search = case search of
  ValueIs text         -> field wholeValue [Single text]
  ValueHolds text      -> field Colon [Single text]
  ValueOther text      -> field NotEqual [Single text]
  ValueBelow text      -> field Less [Single text]
  ValueAtMost text     -> field LessEqual [Single text]
  ValueAtLeast text    -> field GreaterEqual [Single text]
  ValueAbove text      -> field Greater [Single text]
  ValueWithin low high -> field Colon [Between low high]
  ValueMissing         -> TermField "no" Colon [Single (symbolName symbol)]
  where
    field = TermField (symbolName symbol)
    wholeValue = case symbolAtoms symbol of
      TextAtoms _       -> Equal
      NumberAtoms _ _   -> Colon
      ChoiceAtoms {}    -> Colon
      DateAtoms _       -> Colon
      CalendarAtoms _   -> Colon

-- | The term for the negation of an atom: a term on a field where the
-- language has one for it ('negatedValueTerm'), and the atom's own
-- term after a minus otherwise.
negationTerm :: Atom -> Term
negationTerm atom = case atomParts atom of
  SymbolValue symbol value ->
    fromMaybe minus (negatedValueTerm symbol (valueSearch value))
  Negated _                -> minus
  AllOf _                  -> minus
  AnyOf _                  -> minus
  where minus = TermNot (partTerm atom)

-- | The term on a symbol's field for the negation of a search for a
-- value, if the language has one. What has no value of the field is
-- negated with @has:@. A whole value of a text field or of a field
-- with fixed values is negated with @!=@. So is a value or a range
-- of a field of days of the year. The @!=@ of a field of numbers or
-- of dates is a search of its own ('ValueOther', and for a date of
-- several days what is before it or after it), so the negation of
-- its @=@ is not written with it.
negatedValueTerm :: Symbol -> ValueSearch -> Maybe Term
negatedValueTerm symbol search = case search of
  ValueMissing     -> Just (TermField "has" Colon [Single name])
  ValueIs text     -> case symbolAtoms symbol of
    TextAtoms _       -> Just (TermField name NotEqual [Single text])
    ChoiceAtoms {}    -> Just (TermField name NotEqual [Single text])
    CalendarAtoms _   -> Just (TermField name NotEqual [Single text])
    NumberAtoms _ _   -> Nothing
    DateAtoms _       -> Nothing
  ValueHolds _     -> Nothing
  ValueOther _     -> Nothing
  ValueBelow _     -> Nothing
  ValueAtMost _    -> Nothing
  ValueAtLeast _   -> Nothing
  ValueAbove _     -> Nothing
  ValueWithin low high -> case symbolAtoms symbol of
    CalendarAtoms _   -> Just (TermField name NotEqual [Between low high])
    TextAtoms _       -> Nothing
    ChoiceAtoms {}    -> Nothing
    NumberAtoms _ _   -> Nothing
    DateAtoms _       -> Nothing
  where name = symbolName symbol

-- | What the values of a field are, for the one who writes a search.
data FieldValues
  = ValuesAreText
    -- ^ Any text: found as a part of a value after a colon, and as
    -- the whole value after an equals sign.
  | ValuesAreNumbers
    -- ^ Numbers, which can be compared and given as ranges.
  | ValuesAreFixed
    -- ^ One of the field's own words, such as the names of the months.
  | ValuesAreDates
    -- ^ Years, months of a year and days, which can be compared and
    -- given as ranges.
  | ValuesAreCalendarDays
    -- ^ Months and days of a month, whatever the year, which can be
    -- given as ranges.
  deriving (Show, Eq)

-- | What the help of the language tells of a field.
data FieldHelp = FieldHelp
  { fhSymbol     :: !Symbol
    -- ^ The symbol that the field names.
  , fhName       :: !Text
    -- ^ The field's own name.
  , fhOtherNames :: ![Text]
    -- ^ The other names that it can be written with.
  , fhPurpose    :: !Text
    -- ^ What a search by the field is for, in a few words for the
    -- one who doesn't know its name: @search by province or state@.
  , fhValues     :: !FieldValues
  , fhPlainWord  :: !Bool
    -- ^ Whether a word without a field is searched in it.
  , fhCanLack    :: !Bool
    -- ^ Whether @no:@ and @has:@ take it (see 'missingAtom').
  , fhTechnical  :: !Bool
    -- ^ Whether it is about a technical detail of a picture (see
    -- 'sdTechnical').
  } deriving (Show, Eq)

-- | The help of every field that names a symbol, in the symbols'
-- order. It is worked out from what reads the fields, so that the
-- help can't say something else than the language does.
fieldsHelp :: [FieldHelp]
fieldsHelp =
  [ FieldHelp
      { fhSymbol     = symbol
      , fhName       = name
      , fhOtherNames = [ other | (other, named) <- otherNames, named == symbol ]
      , fhPurpose    = "search by " <> symbolSearchBy symbol
      , fhValues     = builderValues (symbolAtoms symbol)
      , fhPlainWord  = not (symbolNamedOnly symbol)
      , fhCanLack    = isJust (missingAtom name)
      , fhTechnical  = symbolIsTechnical symbol
      }
  | (symbol, name) <- symbolNames ]

-- | The fields that name no symbol (@has@, @no@ and @is@), each with
-- what a search by it is for, as 'fhPurpose' has it of the others.
wordFieldsHelp :: [(Text, Text)]
wordFieldsHelp = [ (name, purpose) | (name, (purpose, _)) <- wordFields ]

-- | What the values are that a builder of atoms reads.
builderValues :: AtomBuilder -> FieldValues
builderValues (TextAtoms _)       = ValuesAreText
builderValues (NumberAtoms _ _)   = ValuesAreNumbers
builderValues ChoiceAtoms {}      = ValuesAreFixed
builderValues (DateAtoms _)       = ValuesAreDates
builderValues (CalendarAtoms _)   = ValuesAreCalendarDays

-- | The words that @is:@ takes besides the values of some fields (see
-- 'isSymbols' and 'whatItIs').
isExtraWords :: [Text]
isExtraWords = map fst extraWordAtoms

-- | The names of the fields, the other names of some included.
fieldNames :: [Text]
fieldNames =
  map snd symbolNames ++ map fst wordFields ++ map fst otherNames

-- | The fields that a name that no field has was probably meant to
-- be: those that it is nearest to, in the order of the fields, if it
-- is near enough. How near is counted in slips of typing (see
-- 'slipsBetween'), and near enough is fewer slips than half of the
-- name's characters, and two at most: none in a name of one or two
-- characters, which is near too many fields, one in a name of three
-- or four, and two from five on.
--
-- A field that is longer or shorter than the name by more than those
-- slips is at least as many slips away, so it is left out before its
-- slips are counted: a name of any length then costs little.
nearestFields :: Text -> [Text]
nearestFields name =
  case sortOn fst [ (slipsBetween name field, field)
                  | field <- fieldNames
                  , abs (length field - size) <= allowed ] of
    measured@((nearest, _) : _)
      | nearest <= allowed -> map snd (takeWhile ((== nearest) . fst) measured)
    _ -> []
  where size = length name
        allowed = min 2 ((size - 1) `div` 2)

-- | The slips of typing between a name and a field: the single
-- characters added, dropped or replaced ('editDistance'). A name
-- that is the field with two neighbours swapped, and nothing else,
-- is one slip from it, not the two replacements that the distance
-- counts. Swapped neighbours next to another slip stay two.
slipsBetween :: Text -> Text -> Int
slipsBetween name field
  | name `elem` neighboursSwapped field = 1
  | otherwise = editDistance name field

-- | A text with two of its neighbours swapped, for each two of them.
neighboursSwapped :: Text -> [Text]
neighboursSwapped text =
  [ pack (start ++ next : one : end)
  | (start, one : next : end) <- zip (inits letters) (tails letters) ]
  where letters = unpack text

-- | The texts of a choice: its value, or the ends of its range.
choiceEnds :: Choice -> [Text]
choiceEnds (Single value)     = [value]
choiceEnds (From low)         = [low]
choiceEnds (UpTo high)        = [high]
choiceEnds (Between low high) = [low, high]

-- | The atom of a field for one of the choices of a term.
choiceAtom :: Text -> AtomBuilder -> Comparison -> Choice -> Either Misuse Atom
choiceAtom field builder comparison choice =
  case builder of
    TextAtoms atom -> do
      text <- single
      named (Right (atom (OpFuzzy (makeFuzzy text))))
            (Right (atom (OpEqual (TS.fromText text))))
    ChoiceAtoms _ fixed atom -> do
      text <- single
      -- In any case. An accent counts here.
      let value = maybe (unreadable text) (Right . atom)
                    (fixed (Text.toCaseFold text))
      named value value
    NumberAtoms number atom ->
      let numberOf text = either (const (unreadable text)) Right (number text)
      in atom <$> case choice of
        Single value     -> numberSearch <$> numberOf value
        From low         -> ranged $ OpGe <$> numberOf low
        UpTo high        -> ranged $ OpLe <$> numberOf high
        Between low high -> ranged $ numRange <$> numberOf low <*> numberOf high
    DateAtoms atom ->
      let dateOf text = maybe (Left (UnreadableDate field text)) Right
                          (readDateValue text)
          between low high = atom (uncurry numRange (daysFromTo low high))
      in case choice of
        Single value     -> dateSearch atom <$> dateOf value
        From low         -> ranged $ atom . OpGe . firstDay <$> dateOf low
        UpTo high        -> ranged $ atom . OpLe . lastDay <$> dateOf high
        Between low high -> ranged $ between <$> dateOf low <*> dateOf high
    CalendarAtoms atom ->
      let valueOf text = maybe (Left (UnreadableCalendarDay field text)) Right
                           (readCalendarValue text)
          -- A range with one end runs to the end of the year, or
          -- from its start.
          days = case choice of
            Single value     -> valueSpan <$> valueOf value
            From low         -> (`spanFromTo` WholeMonth 12) <$> valueOf low
            UpTo high        -> spanFromTo (WholeMonth 1) <$> valueOf high
            Between low high -> spanFromTo <$> valueOf low <*> valueOf high
          onThem = atom . OnDays <$> days
      in named onThem onThem
  where
    unreadable :: Text -> Either Misuse a
    unreadable = Left . UnreadableValue field
    -- The value of a field that takes no ranges.
    single = case choice of
      Single value -> Right value
      From _       -> Left (UnfitRange field)
      UpTo _       -> Left (UnfitRange field)
      Between _ _  -> Left (UnfitRange field)
    -- The atom of a field without numbers, given the one for values
    -- that hold the text and the one for the whole value. The sign is
    -- looked at before the value is read.
    named holding whole = case comparison of
      Colon        -> holding
      Equal        -> whole
      NotEqual     -> notAtom <$> whole
      Less         -> Left (UnfitComparison field comparison)
      LessEqual    -> Left (UnfitComparison field comparison)
      Greater      -> Left (UnfitComparison field comparison)
      GreaterEqual -> Left (UnfitComparison field comparison)
    numberSearch :: (Ord a) => a -> NumOp a
    numberSearch = case comparison of
      Colon        -> OpEq
      Equal        -> OpEq
      NotEqual     -> OpNe
      Less         -> OpLt
      LessEqual    -> OpLe
      Greater      -> OpGt
      GreaterEqual -> OpGe
    -- The atom of a field of dates for a comparison with one date. A
    -- date stands for all its days: what is before it is before its
    -- first day, and what is after it is after its last. @!=@
    -- becomes two alternatives: before the date, or after it. For a
    -- date of one day, 'OpNe' alone says that.
    dateSearch :: (NumOp Day -> Atom) -> DateValue -> Atom
    dateSearch atom date = case comparison of
      Colon        -> atom (daysOfDate date)
      Equal        -> atom (daysOfDate date)
      NotEqual
        | firstDay date == lastDay date -> atom (OpNe (firstDay date))
        | otherwise -> anyAtom [ atom (OpLt (firstDay date))
                               , atom (OpGt (lastDay date)) ]
      Less         -> atom (OpLt (firstDay date))
      LessEqual    -> atom (OpLe (lastDay date))
      Greater      -> atom (OpGt (lastDay date))
      GreaterEqual -> atom (OpGe (firstDay date))
    -- A range of numbers or of dates, which only a colon and an
    -- equals sign take. The sign is looked at before the ends are
    -- read.
    ranged range = case comparison of
      Colon        -> range
      Equal        -> range
      NotEqual     -> Left (RangeAfterSign field comparison)
      Less         -> Left (RangeAfterSign field comparison)
      LessEqual    -> Left (RangeAfterSign field comparison)
      Greater      -> Left (RangeAfterSign field comparison)
      GreaterEqual -> Left (RangeAfterSign field comparison)
