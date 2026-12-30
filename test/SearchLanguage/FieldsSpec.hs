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
{-# LANGUAGE PatternSynonyms   #-}
{-# LANGUAGE TupleSections     #-}

module SearchLanguage.FieldsSpec (spec) where

import           Data.Char                      (isAlphaNum, isDigit)
import           Data.Either                    (isRight)
import qualified Data.List                      as List
import qualified Data.Text                      as Text
import qualified Data.Text.Short                as TS
import           Data.Time.Calendar             (addDays,
                                                 gregorianMonthLength)
import           Data.Time.Calendar.Month       (pattern YearMonth)
import           Formatting                     (fixed, sformat)
import           Test.QuickCheck                (Gen, arbitrary, choose,
                                                 conjoin, elements, forAll,
                                                 frequency, listOf, oneof,
                                                 shuffle, sized, sublistOf,
                                                 suchThat, suchThatMap,
                                                 vectorOf, (===))

import           AtomTypes                      (KindOp (..), kindOpKeyword,
                                                 kindOps, showDay, showFlash,
                                                 showMonth, showSeason)
import           CanonicalSearches
import           Indexer
import           Indexer.CalendarDay
import           Indexer.DateValue
import           Repository                     (MediaType (..))
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.Printer         (printSearch, signText)
import           SearchLanguage.WrittenSearches
import           TestImport                     hiding (Event (..))
import           Utils.EditDistance             (editDistance)
import           Utils.TextFolding               (foldText)

-- | What the text of a search means.
meaning :: Text -> Either Mistake (Either Misuse Atom)
meaning = map termAtom . parseSearch

means :: HasCallStack => Text -> Atom -> Expectation
means text atom = meaning text `shouldBe` Right (Right atom)

misuses :: HasCallStack => Text -> Misuse -> Expectation
misuses text misuse = meaning text `shouldBe` Right (Left misuse)

holding :: Text -> StrOp
holding = OpFuzzy . makeFuzzy

-- | How the values of a field are read and compared.
data FieldKind
  = OfText
  | OfNumbers
  | OfFixedValues
  | OfDates
  | OfCalendarDays
  deriving (Show, Eq)

kindOf :: Symbol -> FieldKind
kindOf symbol = case symbolAtoms symbol of
  TextAtoms _       -> OfText
  NumberAtoms _ _   -> OfNumbers
  ChoiceAtoms {}    -> OfFixedValues
  DateAtoms _       -> OfDates
  CalendarAtoms _   -> OfCalendarDays

fields :: [Symbol]
fields = [minBound .. maxBound]

fieldsOf :: [FieldKind] -> [Symbol]
fieldsOf kinds = filter ((`elem` kinds) . kindOf) fields

comparisons :: [Comparison]
comparisons = [Colon, Equal, NotEqual, Less, LessEqual, Greater, GreaterEqual]

numberComparisons :: [Comparison]
numberComparisons = [Less, LessEqual, Greater, GreaterEqual]

-- | The comparisons that the fields of a kind have.
comparisonsOf :: FieldKind -> [Comparison]
comparisonsOf OfText        = [Colon, Equal, NotEqual]
comparisonsOf OfNumbers     = comparisons
comparisonsOf OfFixedValues = [Colon, Equal, NotEqual]
comparisonsOf OfDates       = comparisons
comparisonsOf OfCalendarDays = [Colon, Equal, NotEqual]

-- | Values of the fields that read their values: numbers in the
-- forms that the fields read, the fixed values of some fields, both
-- also in other cases and with a blank, numbers at the edges (zero,
-- negative, divided by zero, too large), which some fields read and
-- others refuse, dates, with some that no calendar has or that are
-- spelled in another way, and days of the year, alike.
valuePool :: [Text]
valuePool =
  [ "1", "3", "5", "12", "24", "100", "400", "2018", "2.8", "f/5.6", "12.5"
  , "1/250", "30s", "24mm", "12MP", "june", "7", "monday", "15th", "weekend"
  , "winter", "summer", "movie", "image", "unknown", "none", "internal"
  , "any", "vacation", "trip", "orphaned", "processed", "raw", "mixed"
  , "Movie", "None", "JUNE", "Processed", " 2018", "2018 "
  , "F/5.6", "24MM", "30S", "12Mp", "1E3", " june", "movie "
  , "0", "-1", "1/0", "f/0", "0mm", "1e999", "0e1000", "1e-999", "NaN"
  , "Infinity", "99999999999999999999", "18446744073709551621"
  , "2019", "2019-06", "2019-06-15", "2019-12-31", "2020-02-29", "0000"
  , "2019-13", "2019-02-30", "2019-6-5", "06/07/2019", "20190615"
  , "december", "december-23", "feb-29", "Jan-01", "DEC-31", "february-30"
  , "06", "12-23", "13", "december-5th", "23.12"
  , "portrait", "square", "Landscape"
  , "3:2", "16:9", "2:3", "wide", "Ultra-Wide", "other", "3:1", "3x2"
  , "plain", "composite", "Component", "hidden" ]

-- | Whether a field reads a text as a value, asked of the reader of
-- a value alone ('buildAtom'), which reads the fixed values of some
-- fields in lower case only; the language reads all of them in any
-- case.
readsValue :: Symbol -> Text -> Bool
readsValue symbol value = isJust (buildAtom symbol written)
  where written | kindOf symbol == OfFixedValues = Text.toCaseFold value
                | otherwise = value

-- | The values of the pool that a field reads; all of them for a text
-- field.
readValues :: Symbol -> [Text]
readValues symbol = filter (readsValue symbol) valuePool

-- | The signs that the reader of a value alone ('buildAtom') reads
-- in front of a number, as its comparison.
comparisonSigns :: [Text]
comparisonSigns =
  ["=", "/=", "!=", "≠", "<", "<=", "≤", ">=", "≥", ">"]

-- | Whether a value means the same alone, after a sign and at the end
-- of a range, in the language and for the reader of a value alone:
-- it is not empty, has none of that reader's signs first, and no two
-- dots.
isPlainValue :: Text -> Bool
isPlainValue value =
  not (null value) && not (".." `Text.isInfixOf` value)
  && not (any (`Text.isPrefixOf` value) comparisonSigns)

-- | Any text that is a value: not empty.
genValue :: Gen Text
genValue = oneof [elements valuePool, genSearchText] `suchThat` (not . null)

-- | A value to try on a field: one that it reads, any of the pool,
-- or any text.
genValueFor :: Symbol -> Gen Text
genValueFor symbol = oneof [elements (readValues symbol), genValue]

-- | A value to try on a field in the language and with the reader
-- of a value alone.
genPlainValue :: Symbol -> Gen Text
genPlainValue symbol = genValueFor symbol `suchThat` isPlainValue

-- | A value that the reader of a value alone would read as something
-- else: a value for the field after one of that reader's signs, or
-- two with two dots between them.
genComparedValue :: Symbol -> Gen Text
genComparedValue symbol = oneof
  [ (<>) <$> elements comparisonSigns <*> value
  , (\low high -> low <> ".." <> high) <$> value <*> value ]
  where value = genValueFor symbol

genRange :: Gen Text -> Gen Choice
genRange value =
  oneof [From <$> value, UpTo <$> value, Between <$> value <*> value]

genChoice :: Gen Text -> Gen Choice
genChoice value = oneof [Single <$> value, genRange value]

-- | The choices of a term that lacks a value: none at all, or
-- choices of which one has an empty end, or is empty, for a field
-- that is not a text field.
genChoicesWithoutValue :: FieldKind -> Gen [Choice]
genChoicesWithoutValue kind = oneof [pure [], amongOthers]
  where
    others = listOf (genChoice genValue)
    amongOthers = do
      hollow <- elements $
        [Single "" | kind /= OfText]
        ++ [ From "", UpTo "", Between "" "1", Between "1" ""
           , Between "" "" ]
      (\earlier later -> earlier ++ [hollow] ++ later) <$> others <*> others

-- | The value of a term as the reader of a value alone ('buildAtom')
-- takes the term whole, for the fields whose comparison that reader
-- finds in the value: a number after the sign (none for a colon), a
-- fixed value alone, in lower case. A text field has no such form:
-- that reader takes any text as the whole value.
valueWithSign :: FieldKind -> Comparison -> Text -> Maybe Text
valueWithSign OfNumbers Colon value     = Just value
valueWithSign OfNumbers sign value      = Just (signText sign <> value)
valueWithSign OfFixedValues Colon value = Just (Text.toCaseFold value)
valueWithSign OfFixedValues Equal value = Just (Text.toCaseFold value)
-- A date alone is all its days, as after a colon or an equals sign.
valueWithSign OfDates Colon value       = Just value
valueWithSign OfDates Equal value       = Just value
-- A day of the year alone reads as it does after a colon or an
-- equals sign, too.
valueWithSign OfCalendarDays Colon value = Just value
valueWithSign OfCalendarDays Equal value = Just value
valueWithSign _ _ _                     = Nothing

-- | A field of numbers, of fixed values, of dates or of days of the
-- year, one of its comparisons that the reader of a value alone has
-- as well, a value, and the value as that reader takes the term (see
-- 'valueWithSign').
genSignedTerm :: Gen (Symbol, Comparison, Text, Text)
genSignedTerm = do
  symbol <- elements
    (fieldsOf [OfNumbers, OfFixedValues, OfDates, OfCalendarDays])
  value <- genPlainValue symbol
  (comparison, written) <- elements
    [ (comparison, written)
    | comparison <- comparisons
    , Just written <- [valueWithSign (kindOf symbol) comparison value] ]
  return (symbol, comparison, value, written)

-- | The fields that are no symbols.
wordFields :: [Text]
wordFields = ["has", "no", "is"]

-- | The other names of the fields, each with the name of its symbol.
ownNameOfOthers :: [(Text, Text)]
ownNameOfOthers =
  [ ("people", "person")
  , ("kw", "keyword")
  , ("tag", "keyword")
  , ("state", "province")
  , ("region", "province")
  , ("place", "location")
  , ("aperture", "f-stop")
  , ("f", "f-stop")
  , ("shutter", "shutter-speed")
  , ("focal", "focal-length")
  , ("mp", "megapixels")
  , ("stars", "rating")
  , ("file", "filename")
  , ("flash", "flash-source")
  ]

-- | The names that a symbol's field can be written with: its own,
-- and its other names.
namesOf :: Symbol -> [Text]
namesOf symbol =
  own : [other | (other, named) <- ownNameOfOthers, named == own]
  where own = symbolName symbol

-- | The names of all fields: of the symbols, of the fields that are
-- no symbols, and the other names.
fieldNames :: [Text]
fieldNames = map symbolName fields ++ wordFields ++ map fst ownNameOfOthers

-- | The names of the fields of which the symbol has an atom for a
-- missing value.
canBeMissing :: [Text]
canBeMissing = concatMap namesOf (filter (isJust . buildMissingAtom) fields)

-- | The words after @is:@, each with the field that it is a value of:
-- the types but the unknown one, the statuses, the kinds of events
-- and their categories, and the two parts of the week.
isWordsByField :: [(Text, Text)]
isWordsByField =
  map ("type",) ["image", "movie"]
  ++ map (("status",) . showImageStatus) [minBound .. maxBound]
  ++ map (("kind",) . kindOpKeyword) kindOps
  ++ map ("day",) ["weekday", "weekend"]

-- | The words after @is:@ that are about no field.
isWordsOfNoField :: [Text]
isWordsOfNoField = ["anything", "nothing"]

isWords :: [Text]
isWords = map snd isWordsByField ++ isWordsOfNoField

isField :: Text -> Bool
isField = (`elem` fieldNames)

-- | A text after at most one slip of typing: a character added,
-- dropped or replaced, or two neighbours swapped, which can leave the
-- text as it was.
genSlip :: Text -> Gen Text
genSlip text = do
  position <- choose (0, length text)
  new <- arbitrary
  let (start, end) = Text.splitAt position text
  elements
    [ start <> Text.cons new end
    , start <> Text.drop 1 end
    , start <> Text.take 1 (Text.singleton new <> end) <> Text.drop 1 end
    , start <> Text.reverse (Text.take 2 end) <> Text.drop 2 end ]

-- | The name of a field, and the name after one slip of typing, which
-- is no field's.
genMisspeltField :: Gen (Text, Text)
genMisspeltField = misspelt `suchThat` (not . isField . snd)
  where misspelt = do
          field <- elements fieldNames
          (,) field <$> genSlip field

-- | The slips of typing between a name and a field, counted in
-- another way than the module does: two texts of one length differ
-- by two neighbours swapped if the characters in which they differ
-- are one run of two places, with each other's characters.
slipsTo :: Text -> Text -> Int
slipsTo name field
  | length name == length field
  , [[(one, other), (next, otherNext)]] <- differing
  , one == otherNext, next == other = 1
  | otherwise = editDistance name field
  where
    places = zip (unpack name) (unpack field)
    differing = [ run | run@((own, others) : _) <- runs, own /= others ]
    runs = List.groupBy ((==) `on` uncurry (==)) places

-- | The slips of typing that a name of so many characters can have
-- and still be near a field.
allowedSlips :: Int -> Int
allowedSlips characters
  | characters <= 2 = 0
  | characters <= 4 = 1
  | otherwise = 2

-- | The fields suggested for a term on a field, if it is refused for
-- its name, which is no field's.
nearTo :: Term -> Maybe [Text]
nearTo term@(TermField name _ _) = case termAtom term of
  Left (UnknownField unknown near) | unknown == name -> Just near
  _                                                  -> Nothing
nearTo _ = Nothing

-- | The misuse that it is for a field not to read a text: a field
-- of dates and one of days of the year have their own, which say how
-- their values are written.
unreadBy :: Symbol -> Text -> Misuse
unreadBy symbol = unreadByKind (kindOf symbol) (symbolName symbol)

unreadByKind :: FieldKind -> Text -> Text -> Misuse
unreadByKind OfText         = UnreadableValue
unreadByKind OfNumbers      = UnreadableValue
unreadByKind OfFixedValues  = UnreadableValue
unreadByKind OfDates        = UnreadableDate
unreadByKind OfCalendarDays = UnreadableCalendarDay

-- | The first of the texts that a field doesn't read, as the misuse
-- that it is.
firstUnread :: Symbol -> [Text] -> Maybe Misuse
firstUnread symbol = map (unreadBy symbol) . find (not . readsValue symbol)

-- | A misuse of a field, for the field under another name.
underName :: Text -> Misuse -> Misuse
underName name (MissingValue _)               = MissingValue name
underName name (UnreadableValue _ value)      = UnreadableValue name value
underName name (UnreadableDate _ value)       = UnreadableDate name value
underName name (UnreadableCalendarDay _ value) =
  UnreadableCalendarDay name value
underName name (UnfitComparison _ comparison) = UnfitComparison name comparison
underName name (UnfitRange _)                 = UnfitRange name
underName name (RangeAfterSign _ comparison)  = RangeAfterSign name comparison
underName _ misuse@(UnknownField _ _)         = misuse

-- | A term on a field that means something: a comparison that the
-- field has, and up to three values that it reads; ranges where the
-- field has them.
genMeantField :: Gen Term
genMeantField = oneof [genSymbolField, genSymbolField, genWordField]

-- | A term on one of the fields that are no symbols: a comparison
-- that it has, and up to three of its values.
genWordField :: Gen Term
genWordField = do
  (field, known) <- elements
    [("has", canBeMissing), ("no", canBeMissing), ("is", isWords)]
  comparison <- elements (comparisonsOf OfFixedValues)
  values <- choose (1, 3)
  TermField field comparison <$> vectorOf values (Single <$> elements known)

-- | A term on the field of a symbol, under any of its names.
genSymbolField :: Gen Term
genSymbolField = do
  symbol <- elements fields
  name <- elements (namesOf symbol)
  comparison <- elements (comparisonsOf (kindOf symbol))
  let value = elements (readValues symbol)
      choice | kindOf symbol `elem` [OfNumbers, OfDates]
               && comparison `elem` [Colon, Equal] = genChoice value
             -- A field of days of the year takes a range after each
             -- of its signs.
             | kindOf symbol == OfCalendarDays = genChoice value
             | otherwise = Single <$> value
  values <- choose (1, 3)
  TermField name comparison <$> vectorOf values choice

-- | A search that means something: terms on fields and plain words,
-- in lists of up to three terms and in negations, up to four deep.
genMeantSearch :: Gen Term
genMeantSearch = sized (go . min 4)
  where
    go :: Int -> Gen Term
    go depth
      | depth <= 0 = leaf
      | otherwise = oneof
          [ leaf, TermNot <$> inner, TermAll <$> several
          , TermAny <$> several ]
      where inner = go (depth - 1)
            several = choose (0, 3) >>= flip vectorOf inner
    leaf = frequency [(4, genMeantField), (1, TermWord <$> genAtomText)]

-- | The text fields that a plain word is searched in, each with its
-- atom for a text operation: those before the fields of a date, in
-- the order of the symbols, and those after them.
searchedTextsBeforeDate, searchedTextsAfterDate :: [(Text, StrOp -> Atom)]
searchedTextsBeforeDate =
  [ ("country", Country), ("province", Province), ("city", City)
  , ("location", Location), ("person", Person), ("keyword", Keyword)
  , ("title", Title), ("caption", Caption) ]
searchedTextsAfterDate =
  [("camera", Camera), ("lens", Lens), ("folder", Folder), ("event", Event)]

-- | The fields of a date that a plain word is searched in.
searchedDateFields :: [Text]
searchedDateFields = ["year", "season", "month", "day", "date"]

-- | The fields that a plain word is searched in, in their order.
searchedByWord :: [Text]
searchedByWord =
  map fst searchedTextsBeforeDate ++ searchedDateFields
  ++ map fst searchedTextsAfterDate ++ ["kind"]

-- | What a plain word means that is no kind of event: the atoms of
-- the text fields for it, and between them the given ones, which are
-- those of the fields of a date that read the word.
wordInTexts :: Text -> [Atom] -> Atom
wordInTexts word dated =
  Any (texts searchedTextsBeforeDate ++ dated ++ texts searchedTextsAfterDate)
  where texts named = [atom (holding word) | (_, atom) <- named]

-- | A term on a field with a colon and one value.
colon :: Text -> Text -> Term
colon field value = TermField field Colon [Single value]

-- | The alternatives that a plain word means: for each field of the
-- list that reads it, the atom of the word after a colon. The word
-- is read without its capitals and accents, by every field. A word
-- that the field of years reads is not searched as a date as well.
wordAlternatives :: Text -> [Atom]
wordAlternatives typed =
  [ atom | field <- searchedByWord
         , not (field == "date" && isYear)
         , Right atom <- [termAtom (colon field word)] ]
  where word = foldText typed
        isYear = isRight (termAtom (colon "year" word))

-- | What a plain word means.
plainWord :: Text -> Atom
plainWord = Any . wordAlternatives

-- | The text that a search is written as.
textOf :: Atom -> Text
textOf = printSearch . atomTerm

writtenAs :: HasCallStack => Atom -> Text -> Expectation
writtenAs atom text = textOf atom `shouldBe` text

-- | A text that may be a number of a field: of the pool, or any
-- whole or real number, as it is shown, a number with one decimal or
-- a fraction of one, which the fields read between them.
genNumberText :: Gen Text
genNumberText = oneof
  [ elements valuePool
  , tshow <$> (arbitrary :: Gen Integer)
  , tshow <$> (arbitrary :: Gen Double)
  , tshow <$> choose (0, 100000 :: Integer)
  , sformat (fixed 1) <$> choose (0, 1000 :: Double)
  , ("1/" <>) . tshow <$> choose (1, 100000 :: Integer) ]

-- | The fixed values of each field that has them, as they are shown
-- and in their order: every value of the field's type, also the one
-- that stands for no value.
fixedValueNames :: [(Text, [Text])]
fixedValueNames =
  [ ("season", map showSeason [minBound .. maxBound])
  , ("month", map showMonth [minBound .. maxBound])
  , ("day", map showDay [ Monday, Tuesday, Wednesday, Thursday, Friday
                        , Saturday, Sunday, Weekday, Weekend, DayUnknown ])
  , ("flash-source", map showFlash [minBound .. maxBound])
  , ("type", map showMedia [MediaImage, MediaMovie, MediaUnknown])
  , ("status", map showImageStatus [minBound .. maxBound])
  , ("shape", map showImageShape [minBound .. maxBound])
  , ("aspect", map showImageAspect [minBound .. maxBound])
  , ("role", map showRoleName [minBound .. maxBound])
  , ("folder-class", map showFolderClass [minBound .. maxBound])
  , ("kind", map kindOpKeyword kindOps) ]

-- | The fixed values of all the fields, as they are shown.
fixedValueTexts :: [Text]
fixedValueTexts = concatMap snd fixedValueNames

-- | A text that may be one of the fixed values of a field: one of
-- them, a text of the pool, or a number, as the months and the days
-- of a month have.
genFixedText :: Gen Text
genFixedText = oneof
  [ elements fixedValueTexts
  , elements valuePool
  , tshow <$> choose (0, 40 :: Int)
  , (<> "th") . tshow <$> choose (0, 40 :: Int) ]

-- | A comparison with numbers of a generator: each one that an atom
-- has, without the one for a missing number, which is the symbol's to
-- give ('buildMissingAtom').
genNumberSearch :: (Ord a) => Gen a -> Gen (NumOp a)
genNumberSearch number = do
  one <- number
  other <- number
  elements [ OpEq one, OpNe one, OpLt one, OpLe one, OpGe one, OpGt one
           , numRange one other ]

-- | An atom of a symbol that a search can mean: for a value that the
-- symbol's own reader gives, a text field's from texts of the given
-- generator; or for the missing value, if the symbol has that atom.
genAtomOf :: Gen Text -> Symbol -> Gen Atom
genAtomOf text symbol =
  oneof (valued : map pure (maybeToList (buildMissingAtom symbol)))
  where
    valued = case symbolAtoms symbol of
      TextAtoms atom -> atom <$> oneof
        [OpEqual . TS.fromText <$> text, holding <$> text]
      NumberAtoms number atom -> atom <$> genNumberSearch
        ((number <$> genNumberText) `suchThatMap` either (const Nothing) Just)
      ChoiceAtoms _ value atom ->
        atom <$> ((value . Text.toCaseFold <$> genFixedText) `suchThatMap` id)
      DateAtoms atom -> atom <$> genNumberSearch genWrittenDay
      CalendarAtoms atom -> atom . OnDays <$> genCalendarSpan

-- | A span of days of the year. Its ends are often the first or the
-- last day of a month, so that some spans are written with months.
genCalendarSpan :: Gen CalendarSpan
genCalendarSpan = CalendarSpan <$> calendarDay <*> calendarDay
  where calendarDay = calendarDayOf <$> genWrittenDay

-- | A day that a date writes: of a year of four digits, and often
-- at an end of a year or of a month, where a date is written
-- shorter.
genWrittenDay :: Gen Day
genWrittenDay = oneof
  [ ModifiedJulianDay <$> choose (-678941, 2973483)
  , do year <- choose (2018, 2020)
       month <- choose (1, 12)
       -- A day that a month doesn't have is its last one.
       fromGregorian year month <$> elements [1, 15, 31] ]

-- | A date of a day of the generator as it is written, in any of
-- its three forms, with its first and its last day.
genDateText :: Gen Day -> Gen (Text, Day, Day)
genDateText genDay = do
  date <- genDay
  let (year, month, _) = toGregorian date
  value <- elements
    [YearValue year, MonthValue (YearMonth year month), DayValue date]
  return (showDateValue value, firstDay value, lastDay value)

-- | A search by days: any comparison of days, the days of one date,
-- or the days from the start of a date to the end of a later one.
genDateSearch :: Gen (NumOp Day)
genDateSearch = oneof
  [ genNumberSearch genWrittenDay
  , do (_, start, end) <- genDateText genWrittenDay
       (_, _, laterEnd) <- genDateText ((`addDays` end) <$> choose (0, 400))
       elements [numRange start end, numRange start laterEnd] ]

-- | The three forms of a date.
data DateForm = DayForm | MonthForm | YearForm
  deriving (Show, Eq, Ord)

-- | The form of a date.
formOf :: DateValue -> DateForm
formOf (YearValue _)  = YearForm
formOf (MonthValue _) = MonthForm
formOf (DayValue _)   = DayForm

-- | Whether a search by date finds a picture taken on a day: for
-- the atoms that a term on a field of dates means, which are a
-- comparison of days or alternatives of them.
findsDay :: Atom -> Day -> Bool
findsDay (Date search) taken = evalNum search (Just taken)
findsDay (Any searches) taken = any (`findsDay` taken) searches
findsDay atom _ = error ("not a search by date: " <> show atom)

-- | A day, by its year, its month and its day of the month.
day :: Integer -> Int -> Int -> Day
day = fromGregorian

-- | The search for the days of every year from one to another, each
-- a month and a day of it.
everyYear :: (Int, Int) -> (Int, Int) -> Atom
everyYear from to =
  EveryYear (OnDays (CalendarSpan (inYear from) (inYear to)))
  where inYear (month, monthDay) = calendarDayOf (day 2000 month monthDay)

-- | A value of a field of days of the year as it is written, made
-- from a generated day: its month (@june@) or the day itself
-- (@june-15@), in one of the spellings that are read. It comes with
-- the first and the last day that the value covers, each as a pair
-- of month and day. The pairs compare in the order of the year.
genCalendarText :: Gen Day -> Gen (Text, (Int, Int), (Int, Int))
genCalendarText genDay = do
  (_, month, monthDay) <- toGregorian <$> genDay
  name <- elements (concat [ names | (m, names) <- monthSpellings, m == month ])
  inCase <- elements [id, Text.toUpper, Text.toTitle]
  digits <- elements [tshow monthDay, Text.justifyRight 2 '0' (tshow monthDay)]
  elements
    [ (inCase name, (month, 1), (month, gregorianMonthLength 2000 month))
    , (inCase name <> "-" <> digits, (month, monthDay), (month, monthDay)) ]

-- | Whether a search by the day of the year finds a picture taken
-- on a day: for the atoms that a term on such a field means.
findsOn :: Atom -> Day -> Bool
findsOn (EveryYear search) taken = onDays search (Just taken)
findsOn (Not search) taken = not (findsOn search taken)
findsOn atom _ = error ("not a search by the day of the year: " <> show atom)

-- | A search that a text can mean, of atoms of every symbol and of
-- what plain words mean, joined in any way: in canonical form or not,
-- with terms that repeat, up to four deep. The texts of its text
-- fields and its words are of the given generator.
genAtom :: Gen Text -> Gen Atom
genAtom text = sized (go . min 4)
  where
    go :: Int -> Gen Atom
    go depth
      | depth <= 0 = leaf
      | otherwise = frequency
          [ (4, leaf), (1, Not <$> inner), (1, All <$> several)
          , (1, Any <$> several) ]
      where inner = go (depth - 1)
            several = do
              terms <- choose (0, 3) >>= flip vectorOf inner
              elements [terms, terms, terms ++ terms]
    leaf = frequency
      [ (9, elements fields >>= genAtomOf text), (1, pure ConstTrue)
      , (2, plainWord <$> text), (1, genNearWord text) ]

-- | Alternatives that are nearly what a plain word means: some of
-- its atoms, in their order, or all of them in another order.
genNearWord :: Gen Text -> Gen Atom
genNearWord text = do
  atoms <- wordAlternatives <$> text
  Any <$> oneof [sublistOf atoms, shuffle atoms]

-- | Any text, as the value of a text field.
genAtomText :: Gen Text
genAtomText = oneof
  [ genSearchText, elements valuePool
  , elements ["", "Italy", "New York", "ann lee", "é", "İ"] ]

-- | The texts of the atoms among alternatives that find the values
-- containing a text.
containedTexts :: Atom -> [Text]
containedTexts (Any atoms) =
  [ text | atom <- atoms, (_, ValueHolds text) <- valuesOf atom ]
  where valuesOf atom = case atomParts atom of
          SymbolValue symbol value -> [(symbol, valueSearch value)]
          Negated _                -> []
          AllOf _                  -> []
          AnyOf _                  -> []
containedTexts _ = []

-- | Whether a tree has no plain word in it.
hasNoWord :: Term -> Bool
hasNoWord (TermAll terms)   = all hasNoWord terms
hasNoWord (TermAny terms)   = all hasNoWord terms
hasNoWord (TermNot term)    = hasNoWord term
hasNoWord (TermWord _)      = False
hasNoWord TermField {}      = True

genMisuse :: Gen (Misuse, [Text])
genMisuse = do
  symbol <- elements fields
  -- Signs that both misuses of a sign can have, and which are not in
  -- the words of their sentences.
  comparison <- elements numberComparisons
  text <- genValue
  let name = symbolName symbol
  elements
    [ (UnknownField text [], [text])
    , (UnknownField text [name, "iso"], [text, name, "iso"])
    , (MissingValue name, [name])
    , (UnreadableValue name text, [name, text])
    , (UnreadableDate name text, [name, text])
    , (UnreadableCalendarDay name text, [name, text])
    , (UnfitComparison name comparison, [name, signText comparison])
    , (UnfitRange name, [name])
    , (RangeAfterSign name comparison, [name, signText comparison]) ]

spec :: Spec
spec = parallel $ do
  describe "termAtom" $ do
    it "finds the values of a text field that hold the text, in any \
       \case and with or without accents" $ do
      "country:ita" `means` Country (holding "ita")
      "country:ITA" `means` Country (holding "ita")
      "city:Zürich" `means` City (holding "zurich")
      "city:TŌKYŌ" `means` City (holding "tokyo")
      "Person:\"Ann Lee\"" `means` Person (holding "ann lee")
      "title:\"wait..what\"" `means` Title (holding "wait..what")

    it "finds the whole value of a text field after an equals sign" $ do
      "country=Italy" `means` Country (OpEqual "Italy")
      "country=italy" `means` Country (OpEqual "italy")
      -- A whole value keeps its accents: it is compared as it is.
      "city=Zürich" `means` City (OpEqual "Zürich")
      "country!=Italy" `means` Not (Country (OpEqual "Italy"))

    it "takes an empty text in quotes as a value of a text field" $ do
      "country=\"\"" `means` Country (OpEqual "")
      "country:\"\"" `means` Country (holding "")
      "country!=\"\"" `means` Not (Country (OpEqual ""))
      "country=Italy,\"\"" `means`
        Any [Country (OpEqual "Italy"), Country (OpEqual "")]
      "country<\"\"" `misuses` UnfitComparison "country" Less

    it "compares the numbers of a number field" $ do
      "year:2018" `means` Year (OpEq 2018)
      "year=2018" `means` Year (OpEq 2018)
      "year!=2018" `means` Year (OpNe 2018)
      "-year:2018" `means` Not (Year (OpEq 2018))
      "year<2018" `means` Year (OpLt 2018)
      "year<=2018" `means` Year (OpLe 2018)
      "year>2018" `means` Year (OpGt 2018)
      "year>=2018" `means` Year (OpGe 2018)
      "year:18446744073709551621" `means` Year (OpEq 18446744073709551621)
      "rating:>=4" `means` Rating (OpGe 4)

    it "finds the numbers of a range, both ends included" $ do
      "year:2015..2018" `means` Year (OpRange 2015 2018)
      "year=2015..2018" `means` Year (OpRange 2015 2018)
      "year:2018..2015" `means` Year (OpRange 2015 2018)
      "year:2018..2018" `means` Year (OpEq 2018)
      "year:2018.." `means` Year (OpGe 2018)
      "year:..2018" `means` Year (OpLe 2018)

    it "finds the days of a date, which is a year, a month or a day" $ do
      "date:2019" `means` Date (OpRange (day 2019 1 1) (day 2019 12 31))
      "date=2019" `means` Date (OpRange (day 2019 1 1) (day 2019 12 31))
      "date:2019-06" `means` Date (OpRange (day 2019 6 1) (day 2019 6 30))
      "DATE:2020-02" `means` Date (OpRange (day 2020 2 1) (day 2020 2 29))
      "date:2019-06-15" `means` Date (OpEq (day 2019 6 15))
      "-date:2019-06-15" `means` Not (Date (OpEq (day 2019 6 15)))

    it "compares with the first or with the last day of a date" $ do
      "date<2019" `means` Date (OpLt (day 2019 1 1))
      "date<=2019" `means` Date (OpLe (day 2019 12 31))
      "date>2019" `means` Date (OpGt (day 2019 12 31))
      "date>=2019" `means` Date (OpGe (day 2019 1 1))
      "date<2019-06" `means` Date (OpLt (day 2019 6 1))
      "date<=2019-06" `means` Date (OpLe (day 2019 6 30))
      "date>2019-06" `means` Date (OpGt (day 2019 6 30))
      "date>=2019-06" `means` Date (OpGe (day 2019 6 1))
      "date<2019-06-15" `means` Date (OpLt (day 2019 6 15))
      "date:>=2019-06-15" `means` Date (OpGe (day 2019 6 15))

    it "finds after != what is before a date or after it" $ do
      "date!=2019-06-15" `means` Date (OpNe (day 2019 6 15))
      "date!=2019" `means`
        Any [Date (OpLt (day 2019 1 1)), Date (OpGt (day 2019 12 31))]
      "date!=2019-06" `means`
        Any [Date (OpLt (day 2019 6 1)), Date (OpGt (day 2019 6 30))]
      "date!=2019-06-15,2019-06-16" `means`
        All [Date (OpNe (day 2019 6 15)), Date (OpNe (day 2019 6 16))]

    it "finds the days from the first of a date to the last of another" $ do
      "date:2019-06..2019-08" `means`
        Date (OpRange (day 2019 6 1) (day 2019 8 31))
      "date=2019-12-20..2020-01-05" `means`
        Date (OpRange (day 2019 12 20) (day 2020 1 5))
      "date:2018..2019" `means`
        Date (OpRange (day 2018 1 1) (day 2019 12 31))
      "date:2019..2019-06-15" `means`
        Date (OpRange (day 2019 1 1) (day 2019 6 15))
      "date:2019-06-15..2019" `means`
        Date (OpRange (day 2019 6 15) (day 2019 12 31))
      -- The dates in the other order.
      "date:2020..2019" `means`
        Date (OpRange (day 2019 1 1) (day 2020 12 31))
      "date:2019-06-15..2019-06-15" `means` Date (OpEq (day 2019 6 15))
      "date:2019-06.." `means` Date (OpGe (day 2019 6 1))
      "date:..2019-06" `means` Date (OpLe (day 2019 6 30))
      "date:2019,2021-06.." `means`
        Any [ Date (OpRange (day 2019 1 1) (day 2019 12 31))
            , Date (OpGe (day 2021 6 1)) ]

    it "refuses a date that is spelled in another way, or that no calendar has" $ do
      "date:06/07/2019" `misuses` UnreadableDate "date" "06/07/2019"
      "date:2019-6-5" `misuses` UnreadableDate "date" "2019-6-5"
      "date:soon" `misuses` UnreadableDate "date" "soon"
      "date:2019-02-30" `misuses` UnreadableDate "date" "2019-02-30"
      "date>june" `misuses` UnreadableDate "date" "june"
      "date:2019..soon" `misuses` UnreadableDate "date" "soon"
      "date:\"<2019\"" `misuses` UnreadableDate "date" "<2019"
      "date:\"2018..2019\"" `misuses` UnreadableDate "date" "2018..2019"
      "date:" `misuses` MissingValue "date"
      "date>2018..2019" `misuses` RangeAfterSign "date" Greater
      "date!=2018..2019" `misuses` RangeAfterSign "date" NotEqual

    it "names the text and the field, and shows a date of each form" $ do
      let text = misuseText (UnreadableDate "date" "soon")
          -- The dates in the sentence. A day is not taken for the
          -- month or the year that its text starts with.
          inDate char = isDigit char || char == '-'
          shown = mapMaybe readDateValue (Text.split (not . inDate) text)
      forM_ ["\"soon\"", "\"date\""] $ \named ->
        text `shouldSatisfy` (named `Text.isInfixOf`)
      List.sort (List.nub (map formOf shown))
        `shouldBe` [DayForm, MonthForm, YearForm]

    prop "finds, after each sign, the days that the sign says of a date" $
      forAll (genDateText genWrittenDay) $ \(text, start, end) ->
      forAll (oneof [ genWrittenDay
                    , elements [pred start, start, end, succ end] ]) $ \taken -> do
        let found comparison =
              map (`findsDay` taken)
                  (termAtom (TermField "date" comparison [Single text]))
        map found comparisons `shouldBe` map Right
          [ start <= taken && taken <= end   -- Colon
          , start <= taken && taken <= end   -- Equal
          , taken < start || taken > end     -- NotEqual
          , taken < start                    -- Less
          , taken <= end                     -- LessEqual
          , taken > end                      -- Greater
          , taken >= start ]                 -- GreaterEqual

    prop "finds, by a range of dates, the days from one to the other" $
      forAll (genDateText genWrittenDay) $ \(low, lowFirst, lowLast) ->
      -- Any date, or one around an end of the first.
      forAll (genDateText (oneof [ genWrittenDay
                                 , elements [lowFirst, lowLast] ])) $
        \(high, highFirst, highLast) ->
      forAll (oneof [ genWrittenDay
                    , elements [ pred lowFirst, lowFirst, lowLast
                               , highFirst, highLast, succ highLast ] ]) $ \taken -> do
        let found choice =
              map (`findsDay` taken)
                  (termAtom (TermField "date" Colon [choice]))
            -- From the first day of one to the last of the other,
            -- whichever of the two orders has days.
            within | lowFirst <= highLast = lowFirst <= taken && taken <= highLast
                   | otherwise            = highFirst <= taken && taken <= lowLast
        found (Between low high) `shouldBe` Right within
        found (From low) `shouldBe` Right (taken >= lowFirst)
        found (UpTo high) `shouldBe` Right (taken <= highLast)

    it "reads a month or a day of the year as its days in every year" $ do
      "on:december-23" `means` everyYear (12, 23) (12, 23)
      "on=december-23" `means` everyYear (12, 23) (12, 23)
      "ON:december" `means` everyYear (12, 1) (12, 31)
      "on:february" `means` everyYear (2, 1) (2, 29)
      "on:february-29" `means` everyYear (2, 29) (2, 29)
      "on!=december-23" `means` Not (everyYear (12, 23) (12, 23))
      "-on:december-23" `means` Not (everyYear (12, 23) (12, 23))
      "on:december-23,june" `means`
        Any [everyYear (12, 23) (12, 23), everyYear (6, 1) (6, 30)]
      "on!=december-23,june" `means`
        All [ Not (everyYear (12, 23) (12, 23))
            , Not (everyYear (6, 1) (6, 30)) ]

    it "reads the short name of a month, a name in any case, and a day \
       \with a zero before it" $ do
      "on:dec-23" `means` everyYear (12, 23) (12, 23)
      "on:dec" `means` everyYear (12, 1) (12, 31)
      "on:December-23" `means` everyYear (12, 23) (12, 23)
      "on:DEC-23" `means` everyYear (12, 23) (12, 23)
      "on:june-5" `means` everyYear (6, 5) (6, 5)
      "on:jun-05" `means` everyYear (6, 5) (6, 5)
      "on:\"Dec-23\"" `means` everyYear (12, 23) (12, 23)

    it "reads a range of days of the year, which runs over the end of \
       \the year when its first day comes later" $ do
      "on:june..august" `means` everyYear (6, 1) (8, 31)
      "on=june-15..aug" `means` everyYear (6, 15) (8, 31)
      "on:jun..august-15" `means` everyYear (6, 1) (8, 15)
      "on:december-24..january-6" `means` everyYear (12, 24) (1, 6)
      "on:december..february" `means` everyYear (12, 1) (2, 29)
      "on:june-15..june-15" `means` everyYear (6, 15) (6, 15)
      "on!=dec-24..jan-06" `means` Not (everyYear (12, 24) (1, 6))

    it "reads a range with one end to the end of the year, or from its \
       \start" $ do
      "on:december-24.." `means` everyYear (12, 24) (12, 31)
      "on:..january-6" `means` everyYear (1, 1) (1, 6)
      "on:november.." `means` everyYear (11, 1) (12, 31)
      "on:..february" `means` everyYear (1, 1) (2, 29)

    it "refuses a day of the year that is spelled in another way, or \
       \that no year has" $ do
      "on:23.12" `misuses` UnreadableCalendarDay "on" "23.12"
      "on:23-december" `misuses` UnreadableCalendarDay "on" "23-december"
      "on:decem-23" `misuses` UnreadableCalendarDay "on" "decem-23"
      "on:february-30" `misuses` UnreadableCalendarDay "on" "february-30"
      "on:2019-12-23" `misuses` UnreadableCalendarDay "on" "2019-12-23"
      "on:december..soon" `misuses` UnreadableCalendarDay "on" "soon"
      "on:\"june..august\"" `misuses`
        UnreadableCalendarDay "on" "june..august"
      "on:" `misuses` MissingValue "on"

    it "refuses a month that is written as a number" $ do
      "on:12" `misuses` UnreadableCalendarDay "on" "12"
      "on:12-23" `misuses` UnreadableCalendarDay "on" "12-23"
      "on:06..08" `misuses` UnreadableCalendarDay "on" "06"
      "on:december..01-06" `misuses` UnreadableCalendarDay "on" "01-06"

    it "refuses to compare a day of the year, before it reads the value" $ do
      "on<december" `misuses` UnfitComparison "on" Less
      "on>=december-23" `misuses` UnfitComparison "on" GreaterEqual
      "on>soon" `misuses` UnfitComparison "on" Greater
      "on<=june..august" `misuses` UnfitComparison "on" LessEqual

    it "names the text and the field, and shows a day and a month of \
       \the year, each as it is written and in a shorter spelling" $ do
      let text = misuseText (UnreadableCalendarDay "on" "soon")
          inValue char = isAlphaNum char || char == '-'
          shown = [ (isDay value, showCalendarValue value == word)
                  | word <- Text.split (not . inValue) text
                  , value <- toList (readCalendarValue word) ]
          isDay (OneDay _)     = True
          isDay (WholeMonth _) = False
      forM_ ["\"soon\"", "\"on\""] $ \named ->
        text `shouldSatisfy` (named `Text.isInfixOf`)
      List.sort (List.nub shown)
        `shouldBe` [(False, False), (False, True), (True, False), (True, True)]

    prop "finds, by a day or a month of the year, its days in any year" $
      forAll (genCalendarText genWrittenDay) $ \(text, start, end) ->
      forAll genWrittenDay $ \taken -> do
        let (_, month, monthDay) = toGregorian taken
            found comparison =
              map (`findsOn` taken)
                  (termAtom (TermField "on" comparison [Single text]))
            its = (month, monthDay)
            within = start <= its && its <= end
        map found [Colon, Equal, NotEqual]
          `shouldBe` map Right [within, within, not within]

    prop "finds, by a range of days of the year, the days from one to \
         \the other, over the end of the year when the first comes \
         \later" $
      forAll (genCalendarText genWrittenDay) $ \(low, lowFirst, _) ->
      forAll (genCalendarText genWrittenDay) $ \(high, _, highLast) ->
      forAll genWrittenDay $ \taken -> do
        let (_, month, monthDay) = toGregorian taken
            its = (month, monthDay)
            found choice =
              map (`findsOn` taken) (termAtom (TermField "on" Colon [choice]))
            within | lowFirst <= highLast = lowFirst <= its && its <= highLast
                   | otherwise            = lowFirst <= its || its <= highLast
        found (Between low high) `shouldBe` Right within
        found (From low) `shouldBe` Right (its >= lowFirst)
        found (UpTo high) `shouldBe` Right (its <= highLast)

    it "reads a number in the forms that its field reads" $
      -- Each with the field, and the value with its sign as the
      -- reader of a value alone takes them.
      forM_ [ ("f-stop:f/2.8", "f-stop", "f/2.8")
            , ("shutter-speed<1/1000", "shutter-speed", "<1/1000")
            , ("focal-length:24mm", "focal-length", "24mm")
            , ("megapixels>=12MP", "megapixels", ">=12MP")
            , ("f-stop:1.4..2.8", "f-stop", "1.4..2.8")
            ] $ \(text, name, written) -> do
        let alone = parseSymbol name >>= (`buildAtom` written)
        alone `shouldSatisfy` isJust
        map (either (const Nothing) Just) (meaning text)
          `shouldBe` Right alone

    it "finds one of the fixed values of a field, read in any case" $ do
      "month:june" `means` Month June
      "month=6" `means` Month June
      "month!=june" `means` Not (Month June)
      "type:movie" `means` Type MediaMovie
      "type:Movie" `means` Type MediaMovie
      "shape:portrait" `means` Shape (Just ShapePortrait)
      "shape=Landscape" `means` Shape (Just ShapeLandscape)
      "shape!=square" `means` Not (Shape (Just ShapeSquare))
      "shape:portrait,square" `means` Any [Shape (Just ShapePortrait), Shape (Just ShapeSquare)]
      "role:composite" `means` Role CompositeRole
      "role=Component" `means` Role ComponentRole
      "role:plain" `means` Role PlainRole
      "role!=plain" `means` Not (Role PlainRole)
      "role:composite,component" `means` Any [Role CompositeRole, Role ComponentRole]
      -- A colon inside a value is part of the value.
      "aspect:3:2" `means` Aspect (Just Aspect3x2)
      "aspect=16:9" `means` Aspect (Just Aspect16x9)
      "aspect!=1:1" `means` Not (Aspect (Just Aspect1x1))
      "aspect:3:2,4:3" `means` Any [Aspect (Just Aspect3x2), Aspect (Just Aspect4x3)]
      "aspect:Wide" `means` Aspect (Just AspectWide)
      "-aspect:ultra-wide" `means` Not (Aspect (Just AspectUltraWide))
      -- What has no shape, and what has no aspect ratio.
      "no:shape" `means` Shape Nothing
      "has:shape" `means` Not (Shape Nothing)
      "no:aspect" `means` Aspect Nothing
      "has:aspect" `means` Not (Aspect Nothing)
      -- The shorter side first is the same ratio.
      "aspect:2:3" `means` Aspect (Just Aspect3x2)
      "MONTH=JUNE" `means` Month June
      -- A letter that has no lower case of its own, but compares as
      -- one that has: the case is that of the text fields.
      "season:ſummer" `means` Season Summer
      "country:ſummer" `means` Country (holding "summer")

    it "finds any of several values, and none of them after !=" $ do
      "country:italy,france" `means`
        Any [Country (holding "italy"), Country (holding "france")]
      "year:2015,2018..2020,2022.." `means`
        Any [Year (OpEq 2015), Year (OpRange 2018 2020), Year (OpGe 2022)]
      "rating<2,4" `means` Any [Rating (OpLt 2), Rating (OpLt 4)]
      "country!=Italy,France" `means`
        All [Not (Country (OpEqual "Italy")), Not (Country (OpEqual "France"))]
      "year!=2015,2016" `means` All [Year (OpNe 2015), Year (OpNe 2016)]
      "month!=june,july" `means` All [Not (Month June), Not (Month July)]

    it "joins the terms as they are written" $ do
      "" `means` ConstTrue
      "country:italy year:2018" `means`
        All [Country (holding "italy"), Year (OpEq 2018)]
      "country:italy or country:france year:2018" `means`
        All [ Any [Country (holding "italy"), Country (holding "france")]
            , Year (OpEq 2018) ]
      "-country:italy" `means` Not (Country (holding "italy"))
      "not (year:2018 month:june)" `means`
        Not (All [Year (OpEq 2018), Month June])

    it "gives the canonical form of a search" $ do
      "(year:2018 month:june) type:movie" `means`
        All [Year (OpEq 2018), Month June, Type MediaMovie]
      "year:2018 or (month:june or type:movie)" `means`
        Any [Year (OpEq 2018), Month June, Type MediaMovie]
      "year:2018 year=2018" `means` Year (OpEq 2018)
      "month:june,6" `means` Month June
      "--country:italy" `means` Country (holding "italy")
      "-country!=Italy" `means` Country (OpEqual "Italy")

    prop "gives the canonical form of every search that means something" $
      forAll genMeantSearch $ \search ->
        termAtom search `shouldSatisfy` either (const False) isCanonical

    it "has values to try for every field" $
      forM_ fields $ \symbol ->
        (symbol, length (readValues symbol)) `shouldSatisfy` ((>= 2) . snd)

    prop "means, for a number, a fixed value or a date, what the value with its sign means alone" $
      forAll genSignedTerm $ \(symbol, comparison, value, written) -> do
        let name = symbolName symbol
        termAtom (TermField name comparison [Single value])
          `shouldBe` maybe (Left (unreadBy symbol value)) Right
                       (buildAtom symbol written)

    prop "means by a range what the range in one value means alone" $
      forAll (elements (fieldsOf [OfNumbers])) $ \symbol ->
      forAll (elements [Colon, Equal]) $ \comparison ->
      forAll (genPlainValue symbol) $ \low ->
      forAll (genPlainValue symbol) $ \high -> do
        let name = symbolName symbol
            -- The atom is that of the reader of a value alone, and
            -- without one, the misuse is the first value that the
            -- field doesn't read.
            agrees choice values written = do
              let meant = termAtom (TermField name comparison [choice])
              either (const Nothing) Just meant
                `shouldBe` buildAtom symbol written
              either Just (const Nothing) meant
                `shouldBe` firstUnread symbol values
        agrees (Between low high) [low, high] (low <> ".." <> high)
        agrees (From low) [low] (">=" <> low)
        agrees (UpTo high) [high] ("<=" <> high)

    it "takes a value as it is, with no sign and no range read inside it" $ do
      "country:~ita" `means` Country (holding "~ita")
      "country=~ita" `means` Country (OpEqual "~ita")
      "title=\">3\"" `means` Title (OpEqual ">3")
      "year==2018" `misuses` UnreadableValue "year" "=2018"
      "year=>2018" `misuses` UnreadableValue "year" ">2018"
      "year:\"<3\"" `misuses` UnreadableValue "year" "<3"
      "year:\"2015..2018\"" `misuses` UnreadableValue "year" "2015..2018"

    prop "takes any text as the value of a text field, also the empty one" $
      forAll (elements (fieldsOf [OfText])) $ \symbol ->
      forAll (oneof [ genValue, genComparedValue symbol
                    , ("~" <>) <$> genValue, pure "" ]) $ \value -> do
        let meant comparison =
              termAtom (TermField (symbolName symbol) comparison [Single value])
        case symbolAtoms symbol of
          TextAtoms atom -> do
            meant Colon `shouldBe` Right (atom (holding value))
            meant Equal `shouldBe` Right (atom (OpEqual (TS.fromText value)))
          _ -> expectationFailure "not a text field"

    prop "reads no sign and no range inside a value of a number field" $
      forAll (elements (fieldsOf [OfNumbers])) $ \symbol ->
      forAll (elements comparisons) $ \comparison ->
      forAll (genComparedValue symbol) $ \value -> do
        let name = symbolName symbol
        termAtom (TermField name comparison [Single value])
          `shouldBe` Left (UnreadableValue name value)

    prop "negates the whole value after != on a field without numbers" $
      forAll (elements (fieldsOf [OfText, OfFixedValues, OfCalendarDays])) $
        \symbol ->
      forAll (genValueFor symbol) $ \value -> do
        let meant comparison =
              termAtom (TermField (symbolName symbol) comparison [Single value])
        meant NotEqual `shouldBe` Not <$> meant Equal

    it "finds what has a value of a field, and what has none" $ do
      "no:country" `means` Country OpMissing
      "has:country" `means` Not (Country OpMissing)
      "NO:Country" `means` Country OpMissing
      "has:Person" `means` Not (Person OpMissing)
      "has=year" `means` Not (Year OpNa)
      -- Without a person, or without a keyword.
      "no:person,keyword" `means` Any [Person OpMissing, Keyword OpMissing]
      "-has:person" `means` Person OpMissing
      "has!=person" `means` Person OpMissing
      "no!=person" `means` Not (Person OpMissing)
      "has!=person,keyword" `means` All [Person OpMissing, Keyword OpMissing]

    it "has no symbol named has, no or is" $
      filter (isJust . parseSymbol) wordFields `shouldBe` []

    it "finds by has: and no: every field whose symbol has a missing value" $
      forM_ fields $ \symbol -> forM_ (namesOf symbol) $ \name -> do
        let meant field = termAtom (TermField field Colon [Single name])
        case buildMissingAtom symbol of
          Just missing -> do
            meant "no" `shouldBe` Right missing
            meant "has" `shouldBe` Right (Not missing)
          Nothing -> do
            meant "no" `shouldBe` Left (UnreadableValue "no" name)
            meant "has" `shouldBe` Left (UnreadableValue "has" name)

    prop "takes after has: and no: the names of those fields only" $
      forAll (oneof [ elements fieldNames, toUpper <$> elements fieldNames
                    , genValue ]) $ \value ->
      forAll (elements ["has", "no"]) $ \field ->
        termAtom (TermField field Colon [Single value]) `shouldSatisfy`
          if Text.toCaseFold value `elem` canBeMissing
            then isRight
            else (== Left (UnreadableValue field value))

    it "knows some fields by other names as well" $ do
      "kw:beach" `means` Keyword (holding "beach")
      "people=\"Ann Lee\"" `means` Person (OpEqual "Ann Lee")
      "stars>=4" `means` Rating (OpGe 4)
      "STARS:3..5" `means` Rating (OpRange 3 5)
      "has:people" `means` Not (Person OpMissing)
      "no:tag" `means` Keyword OpMissing

    it "has the other names of the list, and no more" $
      [(other, symbolName symbol) | (other, symbol) <- otherNames]
        `shouldBe` ownNameOfOthers

    it "has other names that are all different, and no field's own" $ do
      let names = map fst ownNameOfOthers
      List.nub names `shouldBe` names
      filter (isJust . parseSymbol) names `shouldBe` []
      filter (`elem` wordFields) names `shouldBe` []

    it "means the same by every other name of a field as by its own" $
      forM_ ownNameOfOthers $ \(other, own) -> case parseSymbol own of
        Nothing -> expectationFailure (unpack own <> " is no symbol's name")
        Just symbol ->
          forM_ (comparisonsOf (kindOf symbol)) $ \comparison ->
            forM_ (readValues symbol) $ \value -> do
              let meant name =
                    termAtom (TermField name comparison [Single value])
              meant other `shouldSatisfy` isRight
              meant other `shouldBe` meant own

    prop "misuses a field alike under every one of its names" $
      forAll (elements ownNameOfOthers) $ \(other, own) ->
      forAll (elements comparisons) $ \comparison ->
      forAll (listOf (genChoice genValue)) $ \choices ->
        termAtom (TermField other comparison choices)
          `shouldBe` first (underName other)
                       (termAtom (TermField own comparison choices))

    it "names a misused field as it was written, in lower case" $ do
      "kw:" `misuses` MissingValue "kw"
      "stars:many" `misuses` UnreadableValue "stars" "many"
      "PEOPLE<ann" `misuses` UnfitComparison "people" Less
      "has:file" `misuses` UnreadableValue "has" "file"

    it "finds by is: a value without its field" $ do
      "is:movie" `means` Type MediaMovie
      "is:Movie" `means` Type MediaMovie
      "is:weekend" `means` Day Weekend
      "is!=movie" `means` Not (Type MediaMovie)
      "is:movie,weekend" `means` Any [Type MediaMovie, Day Weekend]
      forM_ isWordsByField $ \(field, word) ->
        termAtom (TermField "is" Colon [Single word])
          `shouldBe` termAtom (TermField field Colon [Single word])
      isWords `shouldSatisfy` ((> 10) . length)

    it "finds everything by is:anything, and nothing by is:nothing" $ do
      "is:anything" `means` ConstTrue
      "is:nothing" `means` Any []
      "is:Anything" `means` ConstTrue
      "-is:anything" `means` Not ConstTrue
      "is!=nothing" `means` Not (Any [])
      "is:anything year:2018" `means` Year (OpEq 2018)
      "is:nothing or year:2018" `means` Year (OpEq 2018)
      "is:nothing year:2018" `means` All [Any [], Year (OpEq 2018)]
      "is:anything or year:2018" `means` Any [ConstTrue, Year (OpEq 2018)]
      "(is:anything)" `means` ConstTrue
      forM_ isWordsOfNoField $ \word ->
        forM_ (map symbolName fields) $ \field ->
          termAtom (TermField field Colon [Single word])
            `shouldNotBe` termAtom (TermField "is" Colon [Single word])

    it "takes no other word after is:" $ do
      "is:monday" `misuses` UnreadableValue "is" "monday"
      "is:unknown" `misuses` UnreadableValue "is" "unknown"
      -- The values of the other fields among them.
      let otherWords = filter ((`notElem` isWords) . Text.toCaseFold) valuePool
      forM_ otherWords $ \word ->
        termAtom (TermField "is" Colon [Single word])
          `shouldBe` Left (UnreadableValue "is" word)

    it "refuses what any field with fixed values refuses" $ do
      "has:folder" `misuses` UnreadableValue "has" "folder"
      "no:kind" `misuses` UnreadableValue "no" "kind"
      "no:contry" `misuses` UnreadableValue "no" "contry"
      "has:person,folder" `misuses` UnreadableValue "has" "folder"
      "has:\" person\"" `misuses` UnreadableValue "has" " person"
      "is:\"movie \"" `misuses` UnreadableValue "is" "movie "
      "has:" `misuses` MissingValue "has"
      "is>movie" `misuses` UnfitComparison "is" Greater
      "no:country..city" `misuses` UnfitRange "no"

    it "gives the first misuse of a search" $ do
      "contry:italy year:soon" `misuses` UnknownField "contry" ["country"]
      "year:soon contry:italy" `misuses` UnreadableValue "year" "soon"
      "year:2018,soon,later" `misuses` UnreadableValue "year" "soon"
      "-(beach or year:soon)" `misuses` UnreadableValue "year" "soon"
      -- A missing value before the values, a range before the sign,
      -- the sign before the value.
      "year:soon,\"\"" `misuses` MissingValue "year"
      "country<a..b" `misuses` UnfitRange "country"
      "month<soon" `misuses` UnfitComparison "month" Less
      "year<soon..later" `misuses` RangeAfterSign "year" Less
      -- The first of the values that has a misuse, whatever the
      -- misuses of the later ones are.
      "country<a,b..c" `misuses` UnfitComparison "country" Less
      "country<a..b,c" `misuses` UnfitRange "country"
      "year>soon,1..2" `misuses` UnreadableValue "year" "soon"
      "year>1..2,soon" `misuses` RangeAfterSign "year" Greater
      "year:soon or month:13" `misuses` UnreadableValue "year" "soon"

    prop "gives, of several values, the misuse of the first that has one" $
      forAll (elements fields) $ \symbol ->
      forAll (elements comparisons) $ \comparison ->
      forAll (listOf (genChoice (genValueFor symbol))
                `suchThat` (not . null)) $ \choices -> do
        let meant = termAtom . TermField (symbolName symbol) comparison
        either Just (const Nothing) (meant choices)
          `shouldBe` listToMaybe (lefts (map (meant . singleton) choices))

    prop "refuses, as an unknown field, every name that is no field's" $
      forAll (genValue `suchThat` (not . isField)) $ \name ->
      forAll (elements comparisons) $ \comparison ->
      forAll (listOf (genChoice genValue)) $ \choices ->
        nearTo (TermField name comparison choices) `shouldSatisfy` isJust

    it "suggests the field that an unknown name is near" $ do
      "contry:italy" `misuses` UnknownField "contry" ["country"]
      "keywords:beach" `misuses` UnknownField "keywords" ["keyword"]
      "isoo>=3200" `misuses` UnknownField "isoo" ["iso"]
      "yea:2018" `misuses` UnknownField "yea" ["year"]
      -- Two neighbours swapped, also in a short name.
      "coutnry:italy" `misuses` UnknownField "coutnry" ["country"]
      "yaer:2018" `misuses` UnknownField "yaer" ["year"]
      -- Two slips, in a name of five characters and in a longer one.
      "titxx:beach" `misuses` UnknownField "titxx" ["title"]
      "contri:italy" `misuses` UnknownField "contri" ["country"]

    it "suggests the nearest field only, and every field that is as near" $ do
      -- One slip from a person and two from a season, then one from
      -- both.
      "peson:ann" `misuses` UnknownField "peson" ["person"]
      "peason:ann" `misuses` UnknownField "peason" ["person", "season"]

    it "suggests the fields that are no symbols as well" $ do
      "iss:movie" `misuses` UnknownField "iss" ["iso", "is"]
      "ios:400" `misuses` UnknownField "ios" ["iso", "is"]
      "hass:person" `misuses` UnknownField "hass" ["has"]

    it "suggests the other names of the fields as well" $ do
      "aperure:2.8" `misuses` UnknownField "aperure" ["aperture"]
      -- A symbol's own name, a field that is no symbol, another name.
      "statu:new" `misuses` UnknownField "statu" ["status", "state"]
      "hag:person" `misuses` UnknownField "hag" ["has", "tag"]
      -- One slip from a name of one character.
      "g:2.8" `misuses` UnknownField "g" []

    it "suggests nothing for a name that is near no field" $ do
      "qwxz:1" `misuses` UnknownField "qwxz" []
      -- One slip is too many in two characters, two in three or
      -- four, and three in any name.
      "da:5" `misuses` UnknownField "da" []
      "iz:movie" `misuses` UnknownField "iz" []
      "dxx:5" `misuses` UnknownField "dxx" []
      "lezz:50mm" `misuses` UnknownField "lezz" []
      "tixxx:beach" `misuses` UnknownField "tixxx" []
      "keywordxyz:beach" `misuses` UnknownField "keywordxyz" []
      -- Two neighbours swapped next to another slip are three.
      "yaers:2018" `misuses` UnknownField "yaers" []

    prop "suggests the field of a name with one slip of typing" $
      forAll (genMisspeltField `suchThat` ((>= 3) . length . snd)) $
        \(field, name) ->
          nearTo (TermField name Colon [Single "1"])
            `shouldSatisfy` maybe False (field `elem`)

    prop "suggests the nearest fields, all of them, if they are near" $
      forAll (oneof [ snd <$> genMisspeltField
                    , genMisspeltField >>= genSlip . snd
                    , genMisspeltField >>= genSlip . snd >>= genSlip
                    , genValue ] `suchThat` (not . isField)) $ \name ->
        case nearTo (TermField name Colon [Single "1"]) of
          Nothing -> expectationFailure "not refused for its name"
          Just near -> do
            let slips = slipsTo name
                allowed = allowedSlips (length name)
                nearest = maybe allowed slips (listToMaybe near)
            near `shouldSatisfy` all (`elem` fieldNames)
            nearest `shouldSatisfy` (<= allowed)
            forM_ near $ \field -> slips field `shouldBe` nearest
            forM_ (filter (`notElem` near) fieldNames) $ \other ->
              slips other `shouldSatisfy` (> nearest)

    it "refuses a field without a value" $ do
      "country:" `misuses` MissingValue "country"
      "country:\"\"..b" `misuses` MissingValue "country"
      "year>=" `misuses` MissingValue "year"
      "year:\"\"" `misuses` MissingValue "year"
      "month:\"\"" `misuses` MissingValue "month"
      "year:2018,\"\"" `misuses` MissingValue "year"
      "year:\"\"..2018" `misuses` MissingValue "year"

    prop "refuses every field without a value, or with an empty one" $
      forAll (elements fields) $ \symbol ->
      forAll (elements comparisons) $ \comparison ->
      forAll (genChoicesWithoutValue (kindOf symbol)) $ \choices ->
        termAtom (TermField (symbolName symbol) comparison choices)
          `shouldBe` Left (MissingValue (symbolName symbol))

    it "refuses a value that the field can't have" $ do
      "year:soon" `misuses` UnreadableValue "year" "soon"
      "year:2015..soon" `misuses` UnreadableValue "year" "soon"
      "year:\" 2018\"" `misuses` UnreadableValue "year" " 2018"
      "year:\"2018 \"" `misuses` UnreadableValue "year" "2018 "
      "month:\" june\"" `misuses` UnreadableValue "month" " june"
      "type:\"movie \"" `misuses` UnreadableValue "type" "movie "
      "shape:round" `misuses` UnreadableValue "shape" "round"
      "shape<square" `misuses` UnfitComparison "shape" Less
      -- Hidden is no role, and the role has no missing value.
      "role:hidden" `misuses` UnreadableValue "role" "hidden"
      "role>plain" `misuses` UnfitComparison "role" Greater
      "no:role" `misuses` UnreadableValue "no" "role"
      forM_ [minBound .. maxBound] $ \role ->
        ("is:" <> showRoleName role)
          `misuses` UnreadableValue "is" (showRoleName role)
      "aspect:3:1" `misuses` UnreadableValue "aspect" "3:1"
      "aspect:1.5" `misuses` UnreadableValue "aspect" "1.5"
      "aspect>3:2" `misuses` UnfitComparison "aspect" Greater
      "aspect:3:2..16:9" `misuses` UnfitRange "aspect"
      "is:wide" `misuses` UnreadableValue "is" "wide"
      -- A shape is asked by its field, and is no word of is.
      forM_ [minBound .. maxBound] $ \shape ->
        ("is:" <> showImageShape shape)
          `misuses` UnreadableValue "is" (showImageShape shape)
      "month:13" `misuses` UnreadableValue "month" "13"
      "month!=13" `misuses` UnreadableValue "month" "13"

    it "refuses a number that the field can't hold" $ do
      -- 2^64 + 5 and 2^64 + 6, which would wrap around to 5 and to 6.
      forM_ ["rating", "people-count", "keyword-count", "day"] $ \field ->
        termAtom (TermField field Colon [Single "18446744073709551621"])
          `shouldBe` Left (UnreadableValue field "18446744073709551621")
      "month:18446744073709551622" `misuses`
        UnreadableValue "month" "18446744073709551622"
      -- An exponent of 2^64 + 1, which would wrap around to 1.
      "physical-focal-length:1e18446744073709551617" `misuses`
        UnreadableValue "physical-focal-length" "1e18446744073709551617"
      "physical-focal-length:1e999" `misuses`
        UnreadableValue "physical-focal-length" "1e999"
      "physical-focal-length:0e1000" `misuses`
        UnreadableValue "physical-focal-length" "0e1000"

    it "refuses a comparison of numbers on a field that takes none" $ do
      "country<italy" `misuses` UnfitComparison "country" Less
      "month>6" `misuses` UnfitComparison "month" Greater

    prop "refuses a comparison of numbers on every field that takes none" $
      forAll (elements (fieldsOf [OfText, OfFixedValues, OfCalendarDays])) $
        \symbol ->
      forAll (elements numberComparisons) $ \comparison ->
      forAll (genValueFor symbol) $ \value ->
        termAtom (TermField (symbolName symbol) comparison [Single value])
          `shouldBe` Left (UnfitComparison (symbolName symbol) comparison)

    it "refuses a range on a field that takes none" $ do
      "country:a..b" `misuses` UnfitRange "country"
      "month:1..3" `misuses` UnfitRange "month"

    prop "refuses a range on every field that takes none" $
      forAll (elements (fieldsOf [OfText, OfFixedValues])) $ \symbol ->
      forAll (elements comparisons) $ \comparison ->
      forAll (genRange (genValueFor symbol)) $ \range ->
        termAtom (TermField (symbolName symbol) comparison [range])
          `shouldBe` Left (UnfitRange (symbolName symbol))

    it "refuses a range after a sign other than a colon or an equals sign" $ do
      "year>2015..2018" `misuses` RangeAfterSign "year" Greater
      "year!=2015..2018" `misuses` RangeAfterSign "year" NotEqual
      "iso>=3200.." `misuses` RangeAfterSign "iso" GreaterEqual

    prop "refuses a range after every such sign" $
      forAll (elements (fieldsOf [OfNumbers, OfDates])) $ \symbol ->
      forAll (elements (NotEqual : numberComparisons)) $ \comparison ->
      forAll (genRange (genValueFor symbol)) $ \range ->
        termAtom (TermField (symbolName symbol) comparison [range])
          `shouldBe` Left (RangeAfterSign (symbolName symbol) comparison)

    it "searches a plain word in the text fields that need no name" $ do
      "beach" `means` wordInTexts "beach" []
      "Beach" `means` wordInTexts "beach" []
      "\"New York\"" `means` wordInTexts "new york" []
      "\"country:italy\"" `means` wordInTexts "country:italy" []

    it "searches a word as a year, a date or a kind too, where it is one" $ do
      "2018" `means` wordInTexts "2018" [Year (OpEq 2018)]
      "winter" `means` wordInTexts "winter" [Season Winter]
      "June" `means` wordInTexts "june" [Month June]
      -- With an accent too, which the month's own name doesn't have.
      "Jüne" `means` wordInTexts "june" [Month June]
      "month:jüne" `misuses` UnreadableValue "month" "jüne"
      "monday" `means` wordInTexts "monday" [Day Monday]
      "15th" `means` wordInTexts "15th" [Day (MonthDay 15)]
      "7" `means`
        wordInTexts "7" [Year (OpEq 7), Month July, Day (MonthDay 7)]
      "2018-06" `means`
        wordInTexts "2018-06" [Date (OpRange (day 2018 6 1) (day 2018 6 30))]
      "2018-06-15" `means`
        wordInTexts "2018-06-15" [Date (OpEq (day 2018 6 15))]
      -- No date that the calendar has, and none in the one spelling.
      "2018-13" `means` wordInTexts "2018-13" []
      "15.06.2018" `means` wordInTexts "15.06.2018" []
      "vacation" `means`
        anyAtom [ wordInTexts "vacation" []
                , EventKind (KindIs VacationEvent) ]
      -- No comparison and no range: these are for a named field.
      ">2018" `means` wordInTexts ">2018" []
      "2015..2018" `means` wordInTexts "2015..2018" []

    it "searches a word that is a year as the year, and not as a date" $ do
      -- The days of a year find what the year finds.
      "date:2018" `means` Date (OpRange (day 2018 1 1) (day 2018 12 31))
      "2018" `means` wordInTexts "2018" [Year (OpEq 2018)]
      "0000" `means` wordInTexts "0000" [Year (OpEq 0)]

    it "joins plain words as any other terms" $ do
      let word text = wordInTexts text []
      "beach sunset" `means` All [word "beach", word "sunset"]
      "beach or sunset" `means` anyAtom [word "beach", word "sunset"]
      "-beach" `means` Not (word "beach")
      "beach type:movie" `means` All [word "beach", Type MediaMovie]
      "beach beach" `means` word "beach"

    prop "searches a plain word in the fields of the list, as after a colon" $
      forAll genAtomText $ \word ->
        termAtom (TermWord word) `shouldBe` Right (plainWord word)

    it "shows a search with a plain word as pictures" $ do
      -- Some of a word's fields are about the single shot.
      atomShowsPictures (Year (OpEq 2018)) `shouldBe` False
      atomShowsPictures (plainWord "2018") `shouldBe` True

    it "searches a plain word in the fields that a search need not name" $
      searchedByWord
        `shouldBe` map symbolName (filter (not . symbolNamedOnly) fields)

  describe "atomTerm" $ do
    it "writes = for a text field's whole value, a colon for what it holds" $ do
      Country (holding "ita") `writtenAs` "country:ita"
      Country (OpEqual "Italy") `writtenAs` "country=Italy"
      Person (OpEqual "Ann Lee") `writtenAs` "person=\"Ann Lee\""
      Title (holding "wait..what") `writtenAs` "title:\"wait..what\""
      Country (OpEqual "") `writtenAs` "country=\"\""
      Country (holding "") `writtenAs` "country:\"\""

    it "writes a colon for a number, or the sign that compares it" $ do
      Year (OpEq 2018) `writtenAs` "year:2018"
      Year (OpNe 2018) `writtenAs` "year!=2018"
      Year (OpLt 2018) `writtenAs` "year<2018"
      Year (OpLe 2018) `writtenAs` "year<=2018"
      Year (OpGe 2018) `writtenAs` "year>=2018"
      Year (OpGt 2018) `writtenAs` "year>2018"
      Year (OpRange 2015 2018) `writtenAs` "year:2015..2018"
      Rating (OpGe 4) `writtenAs` "rating>=4"

    it "writes the days of a year, of a month or of a day as that date" $ do
      Date (OpRange (day 2019 1 1) (day 2019 12 31)) `writtenAs` "date:2019"
      Date (OpRange (day 2019 6 1) (day 2019 6 30)) `writtenAs` "date:2019-06"
      Date (OpRange (day 2020 2 1) (day 2020 2 29)) `writtenAs` "date:2020-02"
      Date (OpEq (day 2019 6 5)) `writtenAs` "date:2019-06-05"
      Date (OpNe (day 2019 6 5)) `writtenAs` "date!=2019-06-05"

    it "writes the negation of a date with a minus, and not with !=" $ do
      -- What is not of a date includes what has no date, which no
      -- comparison finds.
      Not (Date (OpEq (day 2019 6 15))) `writtenAs` "-date:2019-06-15"
      Not (Date (OpRange (day 2019 1 1) (day 2019 12 31)))
        `writtenAs` "-date:2019"
      Not (Date (OpNe (day 2019 6 5))) `writtenAs` "-date!=2019-06-05"

    it "writes other days as a range of two dates, both alike" $ do
      Date (OpRange (day 2018 1 1) (day 2019 12 31))
        `writtenAs` "date:2018..2019"
      Date (OpRange (day 2019 6 1) (day 2019 8 31))
        `writtenAs` "date:2019-06..2019-08"
      Date (OpRange (day 2019 12 20) (day 2020 1 5))
        `writtenAs` "date:2019-12-20..2020-01-05"
      Date (OpRange (day 2019 1 1) (day 2019 1 15))
        `writtenAs` "date:2019-01-01..2019-01-15"

    it "writes a comparison with the shortest date that means it" $ do
      Date (OpGe (day 2019 1 1)) `writtenAs` "date>=2019"
      Date (OpGe (day 2019 6 1)) `writtenAs` "date>=2019-06"
      Date (OpGe (day 2019 6 15)) `writtenAs` "date>=2019-06-15"
      Date (OpLt (day 2019 1 1)) `writtenAs` "date<2019"
      Date (OpLe (day 2019 12 31)) `writtenAs` "date<=2019"
      Date (OpLe (day 2019 6 30)) `writtenAs` "date<=2019-06"
      Date (OpGt (day 2019 12 31)) `writtenAs` "date>2019"
      -- The first day of a year ends no year, and the last starts
      -- none.
      Date (OpLe (day 2019 1 1)) `writtenAs` "date<=2019-01-01"
      Date (OpGt (day 2019 1 1)) `writtenAs` "date>2019-01-01"
      Date (OpLt (day 2019 12 31)) `writtenAs` "date<2019-12-31"
      Date (OpGe (day 2019 12 31)) `writtenAs` "date>=2019-12-31"

    it "writes the days of a date for every text that means them" $ do
      let writtenBack text = map (map textOf) (meaning text)
      writtenBack "date:2019-01-01..2019-12-31"
        `shouldBe` Right (Right "date:2019")
      writtenBack "date>=2019-01-01" `shouldBe` Right (Right "date>=2019")
      writtenBack "date:2019-06.." `shouldBe` Right (Right "date>=2019-06")
      writtenBack "date!=2019"
        `shouldBe` Right (Right "date<2019 or date>2019")

    it "writes a day of the year, a month, or a range of two of one \
       \form" $ do
      everyYear (12, 23) (12, 23) `writtenAs` "on:december-23"
      everyYear (12, 1) (12, 31) `writtenAs` "on:december"
      everyYear (2, 1) (2, 29) `writtenAs` "on:february"
      everyYear (6, 1) (8, 31) `writtenAs` "on:june..august"
      everyYear (12, 1) (2, 29) `writtenAs` "on:december..february"
      everyYear (12, 24) (1, 6) `writtenAs` "on:december-24..january-6"
      everyYear (6, 1) (8, 15) `writtenAs` "on:june-1..august-15"

    it "writes != for what is not on a day of the year, or not on a \
       \range of them" $ do
      Not (everyYear (12, 23) (12, 23)) `writtenAs` "on!=december-23"
      Not (everyYear (12, 1) (12, 31)) `writtenAs` "on!=december"
      Not (everyYear (12, 24) (1, 6))
        `writtenAs` "on!=december-24..january-6"

    it "writes the days of the year for every text that means them" $ do
      let writtenBack text = map (map textOf) (meaning text)
      writtenBack "on:december-1..december-31"
        `shouldBe` Right (Right "on:december")
      writtenBack "on:june-1..august-31"
        `shouldBe` Right (Right "on:june..august")
      writtenBack "on:december-24.."
        `shouldBe` Right (Right "on:december-24..december-31")
      writtenBack "on:..february"
        `shouldBe` Right (Right "on:january..february")
      writtenBack "-on:december-23" `shouldBe` Right (Right "on!=december-23")

    it "writes the long name of a month in small letters, and a day \
       \without a zero, whatever the spelling that was read" $ do
      let writtenBack text = map (map textOf) (meaning text)
      writtenBack "on:Dec-05" `shouldBe` Right (Right "on:december-5")
      writtenBack "on:DEC" `shouldBe` Right (Right "on:december")
      writtenBack "on:jun-01..AUG-15"
        `shouldBe` Right (Right "on:june-1..august-15")

    it "writes a colon for one of the fixed values of a field" $ do
      Type MediaMovie `writtenAs` "type:movie"
      Day Weekend `writtenAs` "day:weekend"
      FClass FolderProcessed `writtenAs` "folder-class:processed"

    it "writes no: for what has no value of a field, has: for the rest" $ do
      Country OpMissing `writtenAs` "no:country"
      Not (Country OpMissing) `writtenAs` "has:country"
      Year OpNa `writtenAs` "no:year"
      Not (Year OpNa) `writtenAs` "has:year"
      Season SeasonUnknown `writtenAs` "no:season"
      Not (Season SeasonUnknown) `writtenAs` "has:season"
      -- The atom of every field for a missing value, but for the
      -- type, whose unknown type is one of its values.
      forM_ fields $ \symbol -> forM_ (buildMissingAtom symbol) $ \atom ->
        unless (symbol == TType) $ do
          atom `writtenAs` ("no:" <> symbolName symbol)
          Not atom `writtenAs` ("has:" <> symbolName symbol)
      Type MediaUnknown `writtenAs` "type:unknown"
      Not (Type MediaUnknown) `writtenAs` "type!=unknown"
      "no:type" `means` Type MediaUnknown

    it "writes a field under its symbol's name, and one value in a term" $ do
      let writtenBack text = map (map textOf) (meaning text)
      writtenBack "kw:beach" `shouldBe` Right (Right "keyword:beach")
      writtenBack "stars>=4" `shouldBe` Right (Right "rating>=4")
      writtenBack "country=Italy,France"
        `shouldBe` Right (Right "country=Italy or country=France")
      writtenBack "is:movie" `shouldBe` Right (Right "type:movie")

    it "writes != for the negation of a whole value, a minus for others" $ do
      Not (Country (OpEqual "Italy")) `writtenAs` "country!=Italy"
      Not (Type MediaMovie) `writtenAs` "type!=movie"
      Not (Country (holding "ita")) `writtenAs` "-country:ita"
      -- A number field's != is another atom.
      Not (Year (OpEq 2018)) `writtenAs` "-year:2018"
      Not (Year (OpNe 2018)) `writtenAs` "-year!=2018"
      Not (All [Year (OpEq 2018), Type MediaMovie])
        `writtenAs` "-(year:2018 type:movie)"
      Not (Not (Year (OpEq 2018))) `writtenAs` "--year:2018"
      Not (Not (Country OpMissing)) `writtenAs` "-has:country"
      All [Not (Country (OpEqual "Italy")), Not (Country (OpEqual "France"))]
        `writtenAs` "country!=Italy country!=France"

    it "writes the terms of a list in their order" $ do
      All [Year (OpEq 2018), Type MediaMovie] `writtenAs` "year:2018 type:movie"
      Any [Year (OpEq 2018), Type MediaMovie]
        `writtenAs` "year:2018 or type:movie"
      All [Any [Year (OpEq 2018), Year (OpEq 2019)], Type MediaMovie]
        `writtenAs` "year:2018 or year:2019 type:movie"
      Any [All [Year (OpEq 2018), Type MediaMovie], Country OpMissing]
        `writtenAs` "(year:2018 type:movie) or no:country"

    it "writes the search for everything as no text, or as a word" $ do
      ConstTrue `writtenAs` ""
      Not ConstTrue `writtenAs` "-is:anything"
      Any [ConstTrue, Year (OpEq 2018)] `writtenAs` "is:anything or year:2018"
      All [ConstTrue, Year (OpEq 2018)] `writtenAs` "is:anything year:2018"
      All [] `writtenAs` "is:anything"

    it "writes the search for nothing as a word" $ do
      Any [] `writtenAs` "is:nothing"
      All [Any [], Year (OpEq 2018)] `writtenAs` "is:nothing year:2018"
      Not (Any []) `writtenAs` "-is:nothing"

    prop "writes a text that reads back as the canonical form of the search" $
      forAll (genAtom genAtomText) $ \atom ->
        meaning (textOf atom) `shouldBe` Right (Right (canonicalForm atom))

    prop "writes a text that reads back as the search, if it is canonical" $
      forAll (canonicalForm <$> genAtom genAtomText) $ \atom -> do
        atom `shouldSatisfy` isCanonical
        meaning (textOf atom) `shouldBe` Right (Right atom)

    prop "writes a search by date as a text that reads back as it" $
      forAll genDateSearch $ \search ->
      forAll (elements [Date search, Not (Date search)]) $ \atom ->
        meaning (textOf atom) `shouldBe` Right (Right atom)

    prop "writes one text for all the texts that mean a search" $
      forAll genMeantSearch $ \search ->
        case termAtom search of
          Left misuse -> expectationFailure (show misuse)
          Right atom -> do
            meaning (textOf atom) `shouldBe` Right (Right atom)
            map (map textOf) (meaning (textOf atom))
              `shouldBe` Right (Right (textOf atom))

    prop "has atoms to write for every field" $
      conjoin [ forAll (genAtomOf genAtomText symbol) $ \atom ->
                  atomSymbols atom === [symbol]
              | symbol <- fields ]

    it "writes what a plain word means as the word" $ do
      plainWord "beach" `writtenAs` "beach"
      plainWord "2018" `writtenAs` "2018"
      plainWord "2018-06" `writtenAs` "2018-06"
      plainWord "2018-06-15" `writtenAs` "2018-06-15"
      plainWord "new york" `writtenAs` "\"new york\""
      plainWord "or" `writtenAs` "\"or\""
      plainWord "country:italy" `writtenAs` "\"country:italy\""
      plainWord "" `writtenAs` "\"\""
      Not (plainWord "beach") `writtenAs` "-beach"
      All [plainWord "beach", Year (OpEq 2018)] `writtenAs` "beach year:2018"
      -- In the case that the text fields compare in.
      map (map textOf) (meaning "Beach") `shouldBe` Right (Right "beach")

    it "writes a word among other alternatives, where its atoms stand" $ do
      Any (wordAlternatives "beach" ++ wordAlternatives "sunset")
        `writtenAs` "beach or sunset"
      Any (Year (OpEq 2018) : wordAlternatives "beach" ++ [Type MediaMovie])
        `writtenAs` "year:2018 or beach or type:movie"

    it "writes a term on each field for what is not all of a word" $ do
      Any [Country (holding "beach"), Province (holding "beach")]
        `writtenAs` "country:beach or province:beach"
      let onTextFields = map ((<> ":2018") . fst)
            (searchedTextsBeforeDate ++ searchedTextsAfterDate)
      -- The text fields without the year, which the word is as well.
      wordInTexts "2018" [] `writtenAs` intercalate " or " onTextFields
      -- The fields in another order.
      anyAtom [Year (OpEq 2018), wordInTexts "2018" []]
        `writtenAs` intercalate " or " ("year:2018" : onTextFields)

    prop "writes every word as the word, as the text fields fold it" $
      forAll genAtomText $ \word ->
        atomTerm (plainWord word) `shouldBe` TermWord (foldText word)

    prop "writes no word for some of its atoms, or all in another order" $
      forAll (genNearWord genAtomText) $ \atom ->
        unless (atom `elem` map plainWord (containedTexts atom)) $
          atomTerm atom `shouldSatisfy` hasNoWord

    it "writes an atom that no text means as a text that is refused" $ do
      -- Nothing is without a folder, so the field has no such search.
      Folder OpMissing `writtenAs` "no:folder"
      "no:folder" `misuses` UnreadableValue "no" "folder"
      Not (PplCnt OpNa) `writtenAs` "has:people-count"
      "has:people-count" `misuses` UnreadableValue "has" "people-count"
      -- No month has such a day.
      Day (MonthDay 32) `writtenAs` "day:32nd"
      "day:32nd" `misuses` UnreadableValue "day" "32nd"
      -- A date has a year of four digits.
      Date (OpEq (day 12345 6 15)) `writtenAs` "date:12345-06-15"
      "date:12345-06-15" `misuses` UnreadableDate "date" "12345-06-15"

  describe "fieldsHelp" $ do
    it "tells of every field once, under its own name" $
      map (\field -> (fhSymbol field, fhName field)) fieldsHelp
        `shouldBe` symbolNames

    it "tells the other names of each field" $
      [ (other, fhName field)
      | field <- fieldsHelp, other <- fhOtherNames field ]
        `shouldMatchList` ownNameOfOthers

    it "says of every field what a search by it is for" $ do
      let purposes = [ (fhName field, fhPurpose field) | field <- fieldsHelp ]
      lookup "country" purposes `shouldBe` Just "search by country name"
      lookup "f-stop" purposes `shouldBe` Just "search by aperture"
      forM_ fieldsHelp $ \field ->
        (fhName field, fhPurpose field) `shouldBe`
          (fhName field, "search by " <> symbolSearchBy (fhSymbol field))

    it "says what a search by has, by no and by is is for" $ do
      map fst wordFieldsHelp `shouldBe` wordFields
      forM_ wordFieldsHelp $ \(name, purpose) ->
        (name, purpose) `shouldSatisfy` (("search " `Text.isPrefixOf`) . snd)
      let purposes = map snd wordFieldsHelp ++ map fhPurpose fieldsHelp
      purposes `shouldBe` List.nub purposes

    it "says that a field takes numbers or dates when it can be compared" $
      forM_ fieldsHelp $ \field -> do
        let name = fhName field
            compared = termAtom (TermField name Greater [Single "?"])
        (name, fhValues field `elem` [ValuesAreNumbers, ValuesAreDates])
          `shouldBe` (name, compared /= Left (UnfitComparison name Greater))

    it "says that a field takes dates when it reads a month of a year" $
      forM_ fieldsHelp $ \field -> do
        let name = fhName field
            month = termAtom (TermField name Greater [Single "2019-06"])
        (name, fhValues field == ValuesAreDates)
          `shouldBe` (name, isRight month)

    it "says that a field takes text when any text is a value of it" $
      forM_ fieldsHelp $ \field -> do
        let name = fhName field
            anyText = termAtom (TermField name Colon [Single "?"])
        (name, fhValues field == ValuesAreText)
          `shouldBe` (name, isRight anyText)

    it "says which fields a plain word is searched in" $
      [ fhName field | field <- fieldsHelp, fhPlainWord field ]
        `shouldMatchList` searchedByWord

    it "says which fields something can be without" $
      forM_ fieldsHelp $ \field -> do
        let name = fhName field
            without = termAtom (TermField "no" Colon [Single name])
        (name, fhCanLack field) `shouldBe` (name, isRight without)

  describe "the words after is:" $ do
    it "are the values of the type, the status and the kind" $
      map symbolName isSymbols `shouldBe` ["type", "status", "kind"]

    it "are also those that are no value of these, which are all read" $ do
      isExtraWords `shouldBe` ["weekday", "weekend"] ++ isWordsOfNoField
      forM_ isExtraWords $ \word ->
        termAtom (TermField "is" Colon [Single word]) `shouldSatisfy` isRight

  describe "ownWords" $ do
    let ownWordFields = [ field | field <- fieldsHelp
                                , fhValues field == ValuesAreFixed ]
        named = map fhName ownWordFields ++ ["has", "no", "is"]
        readsAs name word = termAtom (TermField name Colon [Single word])

    it "lists the words of a field in the order of its values" $ do
      ownWords "season" `shouldBe` ["spring", "summer", "autumn", "winter"]
      take 3 (ownWords "month") `shouldBe` ["january", "february", "march"]
      length (ownWords "month") `shouldBe` 12

    -- The names are those that the values are shown with, in the
    -- order of the values. Another spelling that a field reads (the
    -- number of a month, a day of the month) is no word of it.
    it "has the name of every value of a field, but the one for none" $ do
      map fst fixedValueNames `shouldMatchList` map fhName ownWordFields
      forM_ ownWordFields $ \field -> do
        let name = fhName field
            none = buildMissingAtom (fhSymbol field)
            shown = [ Text.toCaseFold text
                    | text <- concat (lookup name fixedValueNames)
                    , Right atom <- [readsAs name text]
                    , Just atom /= none ]
        (name, ownWords name) `shouldBe` (name, shown)

    it "has only words that the field reads, each once and in lower case" $
      forM_ named $ \name -> do
        let offered = ownWords name
        (name, offered) `shouldSatisfy` (not . null . snd)
        (name, offered) `shouldBe` (name, List.nub offered)
        (name, offered) `shouldBe` (name, map Text.toLower offered)
        forM_ offered $ \word ->
          (name, word, readsAs name word) `shouldSatisfy`
            (\(_, _, atom) -> isRight atom)

    it "has the same words under another name of the field" $
      ownWords "flash" `shouldBe` ownWords "flash-source"

    it "has none for a field of text or of numbers, nor for no field" $ do
      forM_ fieldsHelp $ \field ->
        (fhName field, null (ownWords (fhName field)))
          `shouldBe` (fhName field, fhValues field /= ValuesAreFixed)
      ownWords "nosuchfield" `shouldBe` []
      ownWords "" `shouldBe` []

    it "lists after has: and no: the fields that something can be without" $ do
      let canLack = [ fhName field | field <- fieldsHelp, fhCanLack field ]
      ownWords "has" `shouldBe` canLack
      ownWords "no" `shouldBe` canLack

    it "lists after is: the words of its fields, then its own" $
      ownWords "is" `shouldBe`
        concatMap (ownWords . symbolName) isSymbols ++ isExtraWords

  describe "misuseText" $
    prop "names what the misuse is about" $
      forAll genMisuse $ \(misuse, named) ->
        forM_ named $ \piece ->
          misuseText misuse `shouldSatisfy` (piece `Text.isInfixOf`)
