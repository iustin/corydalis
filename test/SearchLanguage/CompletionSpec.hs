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

module SearchLanguage.CompletionSpec (spec) where

import           Data.Default
import qualified Data.Map                       as Map
import qualified Data.Text                      as Text
import qualified Data.Text.Short                as TS
import           Test.QuickCheck

import           Exif
import           Indexer
import           Repository.ValueIndex
import           SearchLanguage.Completion
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.Printer         (printSearch)
import           SearchLanguage.WrittenSearches
import           TestImport
import           Utils.TextFolding              (foldText)

-- | The statistics of a field that count the given values.
counting :: [(Text, Integer)] -> NameStats SymbolizedItem
counting values =
  Map.fromList [ (Just (mkSym value), pictures) | (value, pictures) <- values ]

-- | The values of a small library. The word @ro@ is in several of
-- its fields, in each kind of place.
library :: ValueIndex
library =
  indexFolderNames [("2019 Rome", 40), ("2021 Kyoto", 12)] .
  indexEventNames [("Roman holiday", 2)] $
  indexStatistics
    def { gExifCountries = counting [("Italy", 60), ("Japan", 30)]
        , gExifCities    = counting [ ("Rome", 40), ("Verona", 25)
                                    , ("Kyoto", 30), ("New York", 5)
                                    , ("Rotterdam", 3) ]
        , gExifPeople    = counting [("Rosa", 9), ("Jane Roe", 4)]
        , gExifKeywords  = counting [("road", 7), ("macro", 80)]
        , gExifTitles    = counting [("Rooftops", 1)]
        , gExifCaptions  = counting [("A road in the rain", 1)]
        , gExifCameras   = counting [("Nikon Z6", 90)]
        , gExifLenses    = counting [("Summicron", 3)]
        , gExifLensSpecs = counting [("50mm f/2", 3)]
        } def

-- | The suggestions of the small library for someone who may search
-- by every field.
suggested :: Text -> [Suggestion]
suggested = suggestions (const True) library

-- | The texts that the suggestions write.
written :: [Suggestion] -> [Text]
written = map sgWrites

-- | Those of some suggestions that offer a field.
fieldsOf :: [Suggestion] -> [Text]
fieldsOf found = [ name | Suggestion (OfferField name _) _ <- found ]

-- | Those of some suggestions that offer a value: the field and the
-- value as it is spelled.
valuesOf :: [Suggestion] -> [(Symbol, Text)]
valuesOf found =
  [ (symbol, ahead <> typed <> behind)
  | Suggestion (OfferValue symbol (ahead, typed, behind) _) _ <- found ]

-- | Those of some suggestions that offer a word of a field.
wordsOf :: [Suggestion] -> [Text]
wordsOf found = [ word | Suggestion (OfferWord _ word) _ <- found ]

-- | The start of a word that someone may type for a field: the first
-- letters of a name of a technical field, of a name of another field,
-- or two letters of any kind. It is of two letters or more, as a
-- word of one letter is offered nothing. It is never @or@: that word
-- joins two alternatives of a search, so it is no plain word.
genFieldStart :: Gen Text
genFieldStart =
  oneof [startOf fhTechnical, startOf (not . fhTechnical), anyTwo]
    `suchThat` (/= "or")
  where
    startOf picked = do
      field <- elements (filter picked fieldsHelp)
      -- Only the names of two letters or more: another name of a
      -- field can be of one letter (@f@), which is offered nothing.
      name <- elements (filter ((>= 2) . length) (fieldNames field))
      size <- choose (2, length name)
      return (take size name)
    fieldNames field = fhName field : fhOtherNames field
    anyTwo = pack <$> vectorOf 2 (choose ('a', 'z'))

-- | A library that has the given values as its cities.
withCities :: [(ShortText, Int)] -> ValueIndex
withCities cities =
  indexStatistics
    def { gExifCities = Map.fromList
            [ (Just (mkSym (TS.toText city)), toInteger pictures)
            | (city, pictures) <- cities ] } def

-- | A value that a library could have: a few characters that mean
-- something to the search language or that fold to others (a letter
-- with an accent, one that folds to a plain letter, an accent of its
-- own), or any text, which may have a line break; not the empty one.
genValue :: Gen Text
genValue = oneof [few, pack <$> arbitrary] `suchThat` (not . Text.null)
  where few = pack <$> listOf1 (elements "ab \"\\:=,.-()\223\233\248\772")

-- | A value, and a part of it: from any place of the value, of any
-- length.
genValuePart :: Gen (Text, Text)
genValuePart = do
  value <- genValue
  from <- choose (0, length value)
  size <- choose (0, length value - from)
  return (value, Text.take size (Text.drop from value))

-- | A term on the cities as it is while its value is being typed: as
-- the language writes it, but without the quote that would close the
-- value.
typedSoFar :: Text -> Text
typedSoFar "" = "city:"
typedSoFar part = fromMaybe whole (Text.stripSuffix "\"" whole)
  where whole = printSearch (TermField "city" Colon [Single part])

-- | The last of the terms of a search that have no terms inside.
lastLeaf :: Term -> Maybe Term
lastLeaf (TermAll terms) = lastMay terms >>= lastLeaf
lastLeaf (TermAny terms) = lastMay terms >>= lastLeaf
lastLeaf (TermNot term)  = lastLeaf term
lastLeaf term            = Just term

-- | The terms that picking an offer may write: with the sign for
-- exactly a value or for everything else, or with a colon.
offeredTerms :: Offer -> [Term]
offeredTerms (OfferField _ _) = []
offeredTerms (OfferWord name word) =
  [ TermField name sign [Single word] | sign <- [Colon, Equal, NotEqual] ]
offeredTerms (OfferValue symbol (ahead, typed, behind) _) =
  [ TermField (symbolName symbol) sign [Single (ahead <> typed <> behind)]
  | sign <- [Equal, NotEqual] ]

spec :: Spec
spec = parallel $ do
  describe "suggestions for a plain word" $ do
    it "offers nothing for a single character" $ do
      suggested "r" `shouldBe` []
      suggested "year:2018 r" `shouldBe` []

    it "offers the fields whose name starts with it, then values" $ do
      -- No field starts with these letters, and a city does.
      fieldsOf (suggested "ve") `shouldBe` []
      fieldsOf (suggested "co") `shouldBe` ["country"]
      take 1 (suggested "ci") `shouldBe`
        [Suggestion (OfferField "city" "search by city name") "city:"]

    it "offers a field under another of its names, by its own name" $ do
      fieldsOf (suggested "sta") `shouldBe` ["province", "status", "rating"]
      fieldsOf (suggested "aper") `shouldBe` ["f-stop"]
      written (take 1 (suggested "aper")) `shouldBe` ["f-stop:"]

    it "says which other name of a field the word is the start of" $ do
      let purposes typed = [ (name, purpose)
                           | Suggestion (OfferField name purpose) _
                               <- suggested typed ]
          plain name = (name, concat [ fhPurpose field | field <- fieldsHelp
                                                       , fhName field == name ])
          under other name =
            (<> " (also written " <> other <> ":)") <$> plain name
      purposes "sta" `shouldBe`
        [under "state" "province", plain "status", under "stars" "rating"]
      purposes "tag" `shouldBe` [under "tag" "keyword"]
      purposes "coun" `shouldBe` [plain "country"]
      -- The field's own name starts with it too.
      purposes "fo" `shouldBe`
        [plain "focal-length", plain "folder", plain "folder-class"]

    it "offers has, no and is before the fields that name a symbol" $ do
      fieldsOf (suggested "is") `shouldBe` ["is", "iso"]
      fieldsOf (suggested "no") `shouldBe` ["no"]
      fieldsOf (suggested "ha") `shouldBe` ["has"]

    it "offers the fields before the values" $
      written (suggestions (const True) (withCities [("Como", 3)]) "co")
        `shouldBe` ["country:", "city=Como "]

    it "offers the technical fields after the values" $ do
      written (suggestions (const True) (withCities [("Flims", 3)]) "fl")
        `shouldBe` ["city=Flims ", "flash-source:", "flash-mode:"]
      -- Under another of its names too.
      written (suggestions (const True) (withCities [("Flashing", 3)]) "flash")
        `shouldBe` ["city=Flashing ", "flash-source:", "flash-mode:"]
      -- @ro@ is in a city of the test library (Rome): the value
      -- comes before the field @role@.
      take 1 (written (suggested "ro")) `shouldBe` ["city=Rome "]
      lastEx (written (suggested "ro")) `shouldBe` "role:"
      fieldsOf (suggested "ro") `shouldBe` ["role"]
      -- A field that is not technical stays before the values.
      written (suggestions (const True) (withCities [("Shanghai", 3)]) "sh")
        `shouldBe` ["shutter-speed:", "city=Shanghai ", "shape:"]

    prop "offers no technical field before a value or another field" $
      forAll genFieldStart $ \typed ->
        let city = TS.fromText (typed <> "ville")
            found = suggestions (const True) (withCities [(city, 3)]) typed
            technical (Suggestion (OfferField name _) _) =
              name `elem` map fhName (filter fhTechnical fieldsHelp)
            technical _ = False
            (ahead, behind) = break technical found
        in checkCoverage $
           counterexample (show (written found)) $
           cover 25 (not (null behind)) "offers a technical field" $
           cover 25 (length ahead > 1) "offers another field" $
           -- The value is always offered, so there is something to be
           -- behind.
           not (null ahead) .&&. all technical behind

    it "offers a field whatever the case of the word" $
      fieldsOf (suggested "COUN") `shouldBe` ["country"]

    it "doesn't offer a field that may not be searched by" $ do
      fieldsOf (suggested "pro") `shouldBe` ["province", "problem"]
      fieldsOf (suggestions (/= TProblem) library "pro")
        `shouldBe` ["province"]
      -- Nor a technical field.
      fieldsOf (suggested "flash") `shouldBe` ["flash-source", "flash-mode"]
      fieldsOf (suggestions (/= TFlashSrc) library "flash")
        `shouldBe` ["flash-mode"]

    it "offers the values that hold it, the best places first" $
      valuesOf (suggested "ro") `shouldBe`
        [ (TCity, "Rome"), (TPerson, "Rosa"), (TKeyword, "road")
        , (TCity, "Rotterdam"), (TEvent, "Roman holiday")
        , (TFolder, "2019 Rome"), (TPerson, "Jane Roe")
        , (TKeyword, "macro"), (TCity, "Verona"), (TLens, "Summicron") ]

    it "offers no title and no caption" $ do
      valuesOf (suggested "roof") `shouldBe` []
      valuesOf (suggested "rain") `shouldBe` []

    it "offers a lens by its name and by its specification" $ do
      valuesOf (suggested "summi") `shouldBe` [(TLens, "Summicron")]
      valuesOf (suggested "50mm") `shouldBe` [(TLens, "50mm f/2")]

    it "offers no value of a field that may not be searched by" $
      valuesOf (suggestions (/= TCity) library "kyo")
        `shouldBe` [(TFolder, "2021 Kyoto")]

    it "writes the term that finds exactly the value, and a space" $ do
      written (suggested "kyo")
        `shouldBe` ["city=Kyoto ", "folder=\"2021 Kyoto\" "]
      written (suggested "york") `shouldBe` ["city=\"New York\" "]

    it "keeps what stands before the word" $ do
      written (suggested "year:2019 -kyo")
        `shouldBe` [ "year:2019 -city=Kyoto "
                   , "year:2019 -folder=\"2021 Kyoto\" " ]
      written (suggested "(japan or york")
        `shouldBe` ["(japan or city=\"New York\" "]

    it "replaces a phrase that is not closed, with its quote" $
      written (suggested "is:movie \"new yo")
        `shouldBe` ["is:movie city=\"New York\" "]

    it "tells the count of a value and where the word is in it" $ do
      map sgOffer (suggested "york")
        `shouldBe` [OfferValue TCity ("New ", "York", "") 5]
      map sgOffer (suggested "eron")
        `shouldBe` [OfferValue TCity ("V", "eron", "a") 25]
      map sgOffer (suggested "ROMAN")
        `shouldBe` [OfferValue TEvent ("", "Roman", " holiday") 2]

    it "gives a value whole when folding its case changes its length" $ do
      let streets = withCities [("Stra\223e", 1)]
      map sgOffer (suggestions (const True) streets "strasse")
        `shouldBe` [OfferValue TCity ("Stra\223e", "", "") 1]
      map sgOffer (suggestions (const True) streets "tra")
        `shouldBe` [OfferValue TCity ("Stra\223e", "", "") 1]

    it "offers a value whatever the accents on its letters and on those \
       \typed, and tells where the word is in it" $ do
      let cities = withCities [("Tōkyō", 3), ("Zürich", 2)]
          offered = suggestions (const True) cities
      map sgOffer (offered "toky")
        `shouldBe` [OfferValue TCity ("", "Tōky", "ō") 3]
      map sgOffer (offered "URI")
        `shouldBe` [OfferValue TCity ("Z", "üri", "ch") 2]
      map sgOffer (offered "tokyō")
        `shouldBe` [OfferValue TCity ("", "Tōkyō", "") 3]
      -- Typed with accents that are characters of their own, so with
      -- more characters than the part of the value has.
      map sgOffer (offered "to\772ky")
        `shouldBe` [OfferValue TCity ("", "Tōky", "ō") 3]
      map sgOffer (offered "city:u\776RI")
        `shouldBe` [OfferValue TCity ("Z", "üri", "ch") 2]
      -- A pick writes the value as it is spelled.
      written (offered "zur") `shouldBe` ["city=Zürich "]
      written (offered "city:zur") `shouldBe` ["city=Zürich "]
      written (offered "city:ZÜR") `shouldBe` ["city=Zürich "]
      offered "zuer" `shouldBe` []

    it "gives a value whole when an accent is a character of its own" $ do
      -- An o and a combining macron.
      let cities = withCities [("To\772kyo", 1)]
      map sgOffer (suggestions (const True) cities "kyo")
        `shouldBe` [OfferValue TCity ("To\772kyo", "", "") 1]

    it "offers a few values of one field, and some of all together" $ do
      -- Nine values in each of three fields, which all hold the word
      -- inside, counted from one to nine.
      let named letter number =
            TS.fromText (pack [letter] <> "xx" <> tshow number)
          numbered letter = [ (named letter number, number)
                            | number <- [1 .. 9 :: Int] ]
          full = indexFolderNames (numbered 'f') .
                 indexEventNames (numbered 'e') $ withCities (numbered 'c')
          found = valuesOf (suggestions (const True) full "xx")
      filter ((== TCity) . fst) found `shouldBe`
        [(TCity, "cxx9"), (TCity, "cxx8"), (TCity, "cxx7"), (TCity, "cxx6")]
      found `shouldBe`
        [ (TCity, "cxx9"), (TFolder, "fxx9"), (TEvent, "exx9")
        , (TCity, "cxx8"), (TFolder, "fxx8"), (TEvent, "exx8")
        , (TCity, "cxx7"), (TFolder, "fxx7"), (TEvent, "exx7")
        , (TCity, "cxx6") ]
      (maxValuesOfField, maxValuesOffered) `shouldBe` (4, 10)

    it "offers no more than a few values of a field with better ones" $ do
      -- Every city is counted higher than every folder.
      let named letter number =
            TS.fromText (pack [letter] <> "xx" <> tshow number)
          full = indexFolderNames [ (named 'f' number, number)
                                  | number <- [1 .. 9 :: Int] ] $
                   withCities [ (named 'c' number, 10 + number)
                              | number <- [1 .. 9 :: Int] ]
      valuesOf (suggestions (const True) full "xx") `shouldBe`
        [ (TCity, "cxx9"), (TCity, "cxx8"), (TCity, "cxx7"), (TCity, "cxx6")
        , (TFolder, "fxx9"), (TFolder, "fxx8"), (TFolder, "fxx7")
        , (TFolder, "fxx6") ]

  describe "suggestions after the name of a field" $ do
    it "offers the values of the field with the highest counts at once" $ do
      valuesOf (suggested "city:") `shouldBe`
        [ (TCity, "Rome"), (TCity, "Kyoto"), (TCity, "Verona")
        , (TCity, "New York"), (TCity, "Rotterdam") ]
      valuesOf (suggested "country=") `shouldBe`
        [(TCountry, "Italy"), (TCountry, "Japan")]

    it "offers the values of the field that hold what follows" $ do
      valuesOf (suggested "city:ro")
        `shouldBe` [(TCity, "Rome"), (TCity, "Rotterdam"), (TCity, "Verona")]
      valuesOf (suggested "city:o") `shouldBe`
        [ (TCity, "Rome"), (TCity, "Kyoto"), (TCity, "Verona")
        , (TCity, "New York"), (TCity, "Rotterdam") ]
      valuesOf (suggested "person:ro")
        `shouldBe` [(TPerson, "Rosa"), (TPerson, "Jane Roe")]

    it "writes the term that finds exactly the value" $ do
      written (suggested "city:kyo") `shouldBe` ["city=Kyoto "]
      written (suggested "city=kyo") `shouldBe` ["city=Kyoto "]
      written (suggested "year:2019 -city:\"new") `shouldBe`
        ["year:2019 -city=\"New York\" "]

    it "keeps a sign that finds everything else" $ do
      written (suggested "city!=kyo") `shouldBe` ["city!=Kyoto "]
      written (suggested "city\8800kyo") `shouldBe` ["city!=Kyoto "]

    it "writes a field's own name for another of its names" $ do
      written (suggested "people:ros") `shouldBe` ["person=Rosa "]
      written (suggested "tag:mac") `shouldBe` ["keyword=macro "]

    it "offers more values of the one field than for a plain word" $ do
      let cities = withCities [ (TS.fromText ("cx" <> tshow number), number)
                              | number <- [1 .. 12 :: Int] ]
      length (suggestions (const True) cities "city:cx")
        `shouldBe` maxValuesOffered
      maxValuesOffered `shouldSatisfy` (> maxValuesOfField)

    it "offers nothing after a sign that compares numbers" $
      forM_ ["<", "<=", "\8804", ">", ">=", "\8805"] $ \sign -> do
        (sign, suggested ("city" <> sign <> "ro")) `shouldBe` (sign, [])
        (sign, suggested ("city" <> sign)) `shouldBe` (sign, [])
        (sign, suggested ("month" <> sign <> "ju")) `shouldBe` (sign, [])
        (sign, suggested ("is" <> sign <> "mo")) `shouldBe` (sign, [])

    it "offers nothing for a field of numbers, of days of the year or \
       \of long texts" $ do
      suggested "iso:" `shouldBe` []
      suggested "year:20" `shouldBe` []
      suggested "on:" `shouldBe` []
      suggested "on:dec" `shouldBe` []
      suggested "title:roof" `shouldBe` []
      suggested "caption:ro" `shouldBe` []
      suggested "filename:" `shouldBe` []
      suggested "problem:" `shouldBe` []

    it "offers nothing for a name that no field has" $
      suggested "town:ro" `shouldBe` []

    it "offers nothing of a field that may not be searched by" $ do
      suggestions (/= TCity) library "city:ro" `shouldBe` []
      suggestions (/= TMonth) library "month:ju" `shouldBe` []

    it "offers nothing in a list of values, a range or a closed phrase" $ do
      suggested "city:rome,ky" `shouldBe` []
      suggested "city:a..ky" `shouldBe` []
      suggested "city:\"kyoto\"" `shouldBe` []
      suggested "month:june,ju" `shouldBe` []
      suggested "month:may..ju" `shouldBe` []
      suggested "month:\"june\"" `shouldBe` []

    it "offers the field's own words that start with what follows" $ do
      wordsOf (suggested "month:ju") `shouldBe` ["june", "july"]
      wordsOf (suggested "month:JU") `shouldBe` ["june", "july"]
      wordsOf (suggested "season:") `shouldBe` ownWords "season"
      wordsOf (suggested "shape:") `shouldBe` ["portrait", "landscape", "square"]
      wordsOf (suggested "aspect:")
        `shouldBe` ["1:1", "5:4", "4:3", "3:2", "16:9", "wide", "ultra-wide"]
      wordsOf (suggested "aspect:1") `shouldBe` ["1:1", "16:9"]
      wordsOf (suggested "role:") `shouldBe` ["plain", "composite", "component"]
      wordsOf (suggested "role:co") `shouldBe` ["composite", "component"]
      written (suggested "aspect:16") `shouldBe` ["aspect:16:9 "]
      -- The colon of a value is part of the word that is typed.
      wordsOf (suggested "aspect:16:") `shouldBe` ["16:9"]
      wordsOf (suggested "aspect:3:") `shouldBe` ["3:2"]
      length (suggested "month:") `shouldBe` 12
      wordsOf (suggested "month:une") `shouldBe` []

    it "writes a word with the field's own name and the typed sign" $ do
      suggested "month:ju" `shouldBe`
        [ Suggestion (OfferWord "month" "june") "month:june "
        , Suggestion (OfferWord "month" "july") "month:july " ]
      written (suggested "-type!=mo") `shouldBe` ["-type!=movie "]
      written (suggested "flash=in") `shouldBe` ["flash-source=internal "]

    it "offers the words of is" $ do
      suggested "is:mo" `shouldBe`
        [Suggestion (OfferWord "is" "movie") "is:movie "]
      wordsOf (suggested "is:") `shouldBe` ownWords "is"

    it "offers after has and no the fields that something can lack" $ do
      written (suggested "has:co") `shouldBe` ["has:country "]
      written (suggested "no:ca") `shouldBe` ["no:caption ", "no:camera "]
      -- Every picture has a count of people, also when it is zero.
      written (suggested "no:pe") `shouldBe` ["no:person "]
      wordsOf (suggested "has:") `shouldBe` ownWords "has"

    it "offers after has and no only fields that may be searched by" $ do
      wordsOf (suggested "has:pro") `shouldBe` ["province", "problem"]
      wordsOf (suggestions (/= TProblem) library "has:pro")
        `shouldBe` ["province"]
      wordsOf (suggestions (/= TProblem) library "no:")
        `shouldBe` filter (/= "problem") (ownWords "no")

    it "offers after is only words of fields that may be searched by" $ do
      wordsOf (suggested "is:mo") `shouldBe` ["movie"]
      wordsOf (suggestions (/= TType) library "is:mo") `shouldBe` []
      wordsOf (suggested "is:week") `shouldBe` ["weekday", "weekend"]
      wordsOf (suggestions (/= TDay) library "is:week") `shouldBe` []
      -- A shape is no word of is.
      wordsOf (suggested "is:por") `shouldBe` []
      wordsOf (suggestions (/= TEventKind) library "is:")
        `shouldBe` filter (`notElem` ownWords "kind") (ownWords "is")
      wordsOf (suggestions (/= TProblem) library "is:") `shouldBe` ownWords "is"

  describe "suggestions" $ do
    it "offers nothing where no term is being typed" $ do
      suggested "" `shouldBe` []
      suggested "kyoto " `shouldBe` []
      suggested "(" `shouldBe` []
      suggested "rome or" `shouldBe` []

    it "offers nothing for a text that is too long" $ do
      let filled size = Text.replicate (size - 3) " " <> "kyo"
      valuesOf (suggested (filled maxCompletedLength))
        `shouldBe` [(TCity, "Kyoto"), (TFolder, "2021 Kyoto")]
      suggested (filled (maxCompletedLength + 1)) `shouldBe` []

    it "offers nothing from a library without values" $ do
      valuesOf (suggestions (const True) def "ro") `shouldBe` []
      suggestions (const True) def "city:" `shouldBe` []

    it "offers no value that is the empty text or has a line break" $ do
      let cities = withCities [ ("", 5), ("Oslo", 1), ("Rome\nOslo", 3)
                              , ("Os\rlo", 2) ]
          offered = written . suggestions (const True) cities
      offered "city:" `shouldBe` ["city=Oslo "]
      offered "os" `shouldBe` ["city=Oslo "]

    it "offers as many values as it can beside those" $ do
      let plain = [ (TS.fromText ("cx" <> tshow number), number)
                  | number <- [1 .. 12 :: Int] ]
          cities = withCities (("", 99) : ("cx\n0", 98) : plain)
      length (suggestions (const True) cities "city:")
        `shouldBe` maxValuesOffered
      length (suggestions (const True) cities "city:cx")
        `shouldBe` maxValuesOffered

    prop "writes a value so that it reads as the term for exactly it" $
      forAll genValue $ \value ->
      forAll (elements [(":", Equal), ("=", Equal), ("!=", NotEqual)]) $
        \(sign, exactly) ->
          let cities = withCities [(TS.fromText value, 1)]
              found = suggestions (const True) cities ("city" <> sign)
          in map (parseSearch . sgWrites) found ===
               [ Right (TermField "city" exactly [Single value])
               | canBeOffered (TS.fromText value) ]

    prop "writes a word of a field so that it reads as the field's term" $
      forAll (elements [ (name, word) | name <- ["month", "is", "has", "kind"]
                                      , word <- ownWords name ]) $
        \(name, word) ->
          [ termAtom <$> parseSearch (sgWrites found)
          | found <- suggested (name <> ":" <> word)
          , sgOffer found == OfferWord name word ]
            === [Right (termAtom (TermField name Colon [Single word]))]

    prop "keeps the text before the term that is typed, whatever it is" $
      forAll genSearchText $ \ahead ->
        -- Often the word after a search; a part of a phrase or of a
        -- value where the text leaves one open.
        let typed = ahead <> " kyo"
            kept = maybe "" fst (unfinishedTerm typed)
        in conjoin [ counterexample (show (kept, sgWrites found))
                       (kept `isPrefixOf` sgWrites found)
                   | found <- suggested typed ]

    prop "offers the same for a word after any search, which it keeps" $
      forAll genSearch $ \(ahead, _) ->
        let typed = ahead <> " kyo"
            terms | length typed > maxCompletedLength = []
                  | otherwise = ["city=Kyoto ", "folder=\"2021 Kyoto\" "]
        in written (suggested typed) === map ((ahead <> " ") <>) terms

    prop "writes a search that ends with the term that it offers" $
      forAll genSearch $ \(ahead, _) ->
      forAll (elements [ " kyo", " -kyo", " or kyo", " \"new yo", " city:ky"
                       , " city=\"new", " folder!=20", " is:mo"
                       , " -month:ju" ]) $ \term ->
        let typed = ahead <> term
            found = suggested typed
            lastWritten = either (const Nothing) lastLeaf . parseSearch
            ends pick = lastWritten (sgWrites pick)
                          `elem` map Just (offeredTerms (sgOffer pick))
        in counterexample (show found) $
             (length typed > maxCompletedLength || not (null found))
               && all ends found

    prop "tells where in a value the typed text is" $
      forAll genValuePart $ \(value, part) ->
        let cities = withCities [(TS.fromText value, 1)]
            found = suggestions (const True) cities (typedSoFar part)
            isTold (OfferValue _ (ahead, typed, behind) _) =
              ahead <> typed <> behind == value &&
              (Text.null typed && Text.null behind ||
               foldText typed == foldText part)
            isTold _ = False
        in counterexample (show found) $
             (null found /= canBeOffered (TS.fromText value))
               && all (isTold . sgOffer) found

    prop "offers nothing or something for any text, and never fails" $
      forAll genSearchText $ \typed ->
        length (show (suggested typed)) `shouldSatisfy` (>= 0)
