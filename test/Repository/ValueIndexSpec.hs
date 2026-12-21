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

module Repository.ValueIndexSpec (spec) where

import           Data.Default
import qualified Data.Map              as Map
import qualified Data.Text             as Text
import qualified Data.Text.Short       as TS
import           Test.QuickCheck

import           Exif
import           Repository.ValueIndex
import           TestImport

-- | Whether any of the values contains a text, asked of the values
-- one by one, as a search asks a folder or the library's statistics
-- (see 'Indexer.fuzzyMatch').
oneByOne :: Text -> [Text] -> Bool
oneByOne typed =
  any ((Text.toCaseFold typed `Text.isInfixOf`) . Text.toCaseFold)

-- | The answer of the index to the same question.
indexed :: Text -> [Text] -> Maybe Bool
indexed typed =
  valuesContain (Text.toCaseFold typed) . foldedValues . map TS.fromText

-- | The index answers as the values do one by one, or not at all for
-- a text with a line break.
answersAsOneByOne :: Text -> [Text] -> Property
answersAsOneByOne typed values =
  indexed typed values ===
    if Text.any (== '\n') typed
      then Nothing
      else Just (oneByOne typed values)

-- | A short text of a few characters, so that texts made of them
-- often contain each other: in upper and lower case, with a letter
-- whose folded form is two letters, and with a line break.
genShortOfFew :: Gen Text
genShortOfFew = do
  size <- choose (0, 4)
  Text.pack <$> vectorOf size (elements "abAB\223 \n")

-- | Some values, and a text taken from where one value ends and the
-- next begins, which no value contains unless by chance.
genAcrossValues :: Gen (Text, [Text])
genAcrossValues = do
  earlier <- listOf genShortOfFew
  one <- genShortOfFew
  next <- genShortOfFew
  later <- listOf genShortOfFew
  fromOne <- choose (0, Text.length one)
  fromNext <- choose (0, Text.length next)
  let typed = Text.takeEnd fromOne one <> Text.take fromNext next
  return (typed, earlier ++ [one, next] ++ later)

-- | The statistics of a field in which each of the values is counted
-- once.
counted :: [Text] -> NameStats SymbolizedItem
counted values = Map.fromList [ (Just (mkSym value), 1) | value <- values ]

-- | Statistics with a value of its own in each field that the index
-- reads, and two for the lenses: a name and a specification.
ownValues :: GroupExif
ownValues = def
  { gExifCountries = counted ["Spain"]
  , gExifProvinces = counted ["Andalusia"]
  , gExifCities    = counted ["Seville"]
  , gExifLocations = counted ["Alcazar"]
  , gExifPeople    = counted ["Jane"]
  , gExifKeywords  = counted ["castle"]
  , gExifTitles    = counted ["Summer trip"]
  , gExifCaptions  = counted ["A hot day"]
  , gExifCameras   = counted ["Nikon Z6"]
  , gExifLenses    = counted ["Summicron"]
  , gExifLensSpecs = counted ["50mm f/2"]
  }

-- | The fields of the index whose values are counted, each with a
-- name for a failed test.
countedFields :: [(String, ValueIndex -> CountedValues)]
countedFields =
  [ ("countries", viCountries), ("provinces", viProvinces)
  , ("cities", viCities), ("locations", viLocations)
  , ("people", viPeople), ("keywords", viKeywords)
  , ("cameras", viCameras), ("lenses", viLenses)
  , ("folders", viFolders), ("events", viEvents)
  ]

-- | The fields of the index as the texts of their folded values, each
-- with a name for a failed test.
indexFields :: [(String, ValueIndex -> FoldedValues)]
indexFields =
  [ (name, valuesAsFolded . field) | (name, field) <- countedFields ]
  ++ [("titles", viTitles), ("captions", viCaptions)]

-- | Values with their counts: often of a few characters and counts,
-- so that values are given twice, and sometimes any.
genCounted :: Gen [(ShortText, Int)]
genCounted = listOf ((,) <$> oneof [few, anyText] <*> oneof [low, arbitrary])
  where few = TS.fromText <$> genShortOfFew
        anyText = TS.fromText . Text.pack <$> arbitrary
        low = choose (0, 3)

-- | The names of the fields of an index that have a value.
fieldsWith :: Text -> ValueIndex -> [String]
fieldsWith value values =
  [ name | (name, field) <- indexFields
         , valuesContain (Text.toCaseFold value) (field values) == Just True ]

spec :: Spec
spec = parallel $ do
  describe "valuesContain" $ do
    it "finds a text inside a value, whatever the case of either" $ do
      indexed "EVI" ["Rome", "Seville"] `shouldBe` Just True
      indexed "rome" ["ROME"] `shouldBe` Just True
      indexed "oslo" ["Rome", "Seville"] `shouldBe` Just False
    it "folds the case of a value as a search does" $
      -- Folded, the sharp s is two letters.
      indexed "STRASSE" ["Stra\223e"] `shouldBe` Just True
    it "doesn't find a text across two values" $ do
      indexed "meos" ["Rome", "Oslo"] `shouldBe` Just False
      indexed "me" ["Rome", "Oslo"] `shouldBe` Just True
      indexed "os" ["Rome", "Oslo"] `shouldBe` Just True
    it "has no answer for a text with a line break" $ do
      indexed "me\nos" ["Rome", "Oslo"] `shouldBe` Nothing
      indexed "me\nos" ["Rome\nOslo"] `shouldBe` Nothing
      indexed "\n" [] `shouldBe` Nothing
    it "finds a text inside a value that has line breaks" $
      indexed "os" ["Rome\nOslo"] `shouldBe` Just True
    it "finds the empty text in any value, and not without a value" $ do
      indexed "" [] `shouldBe` Just False
      indexed "" ["Rome"] `shouldBe` Just True
      indexed "" [""] `shouldBe` Just True
    it "finds nothing in the index of an empty library" $
      fieldsWith "" def `shouldBe` []
    prop "answers as the values do one by one" answersAsOneByOne
    prop "does so for texts that often contain each other" $
      forAll genShortOfFew $ \typed ->
      forAll (listOf genShortOfFew) $ \values ->
        answersAsOneByOne typed values
    prop "does so for a text from the end of a value and the start of another" $
      forAll genAcrossValues (uncurry answersAsOneByOne)

  describe "countedValues" $ do
    it "keeps each value as it is spelled, with its count" $
      valuesWithCounts (countedValues [("Rome", 3), ("OSLO", 0), ("lima", 12)])
        `shouldBe` [("Rome", 3), ("OSLO", 0), ("lima", 12)]
    prop "keeps the values in the order given, also one given twice" $
      forAll genCounted $ \given ->
        valuesWithCounts (countedValues given) === given
    prop "has the same folded values as without the counts" $
      forAll genCounted $ \given ->
        valuesAsFolded (countedValues given)
          === foldedValues (map fst given)
    it "answers whether a value contains a text as the folded values do" $ do
      let cities = valuesAsFolded (countedValues [("Rome", 3), ("Oslo", 1)])
      valuesContain "me" cities `shouldBe` Just True
      valuesContain "meos" cities `shouldBe` Just False
    it "has no values when given none" $
      valuesWithCounts (countedValues []) `shouldBe` []

  describe "indexStatistics" $ do
    let own = indexStatistics ownValues def
    it "reads each field from its own statistics" $ do
      fieldsWith "Spain" own `shouldBe` ["countries"]
      fieldsWith "Andalusia" own `shouldBe` ["provinces"]
      fieldsWith "Seville" own `shouldBe` ["cities"]
      fieldsWith "Alcazar" own `shouldBe` ["locations"]
      fieldsWith "Jane" own `shouldBe` ["people"]
      fieldsWith "castle" own `shouldBe` ["keywords"]
      fieldsWith "Nikon Z6" own `shouldBe` ["cameras"]
      fieldsWith "Summer trip" own `shouldBe` ["titles"]
      fieldsWith "A hot day" own `shouldBe` ["captions"]
    it "reads the lenses from their names and from their specifications" $ do
      fieldsWith "Summicron" own `shouldBe` ["lenses"]
      fieldsWith "50mm f/2" own `shouldBe` ["lenses"]
    it "keeps every value of a field" $ do
      let cities = indexStatistics
                     def { gExifCities = counted ["Rome", "Oslo", "Lima"] } def
      map (`fieldsWith` cities) ["Rome", "Oslo", "Lima"]
        `shouldBe` [["cities"], ["cities"], ["cities"]]
    it "leaves out a value that no picture has" $ do
      let stats = Map.fromList [ (Just (mkSym "Rome"), 0)
                               , (Just (mkSym "Oslo"), 2)
                               , (Nothing, 5) ]
          cities = indexStatistics def { gExifCities = stats } def
      fieldsWith "Rome" cities `shouldBe` []
      fieldsWith "Oslo" cities `shouldBe` ["cities"]
      viCities cities `shouldBe` countedValues [("Oslo", 2)]
    it "counts each value with the pictures that have it" $ do
      let stats = Map.fromList [ (Just (mkSym "Lima"), 7)
                               , (Just (mkSym "Oslo"), 2) ]
          cities = indexStatistics def { gExifCities = stats } def
      valuesWithCounts (viCities cities)
        `shouldBe` [("Lima", 7), ("Oslo", 2)]
    it "counts the names of the lenses and their specifications" $ do
      let lenses = indexStatistics
                     def { gExifLenses = Map.fromList
                             [ (Just (mkSym "Summicron"), 3)
                             , (Just (mkSym "Elmarit"), 4) ]
                         , gExifLensSpecs = Map.fromList
                             [(Just (mkSym "50mm f/2"), 5)] } def
      valuesWithCounts (viLenses lenses)
        `shouldBe` [("50mm f/2", 5), ("Elmarit", 4), ("Summicron", 3)]
    -- A lens without a name of its own is named by its specification
    -- (see 'Exif.lensInfoFromObject').
    it "counts a text that names a lens and specifies one a single time" $ do
      let named = Map.fromList [ (Just (mkSym "50mm f/2"), 3)
                               , (Just (mkSym "Summicron"), 5) ]
          specified = Map.fromList [ (Just (mkSym "50mm f/2"), 8)
                                   , (Just (mkSym "Summicron"), 2) ]
          lenses = indexStatistics
                     def { gExifLenses = named, gExifLensSpecs = specified }
                     def
      valuesWithCounts (viLenses lenses)
        `shouldBe` [("50mm f/2", 8), ("Summicron", 5)]
    it "keeps the titles and the captions without their counts" $ do
      viTitles own `shouldBe` foldedValues ["Summer trip"]
      viCaptions own `shouldBe` foldedValues ["A hot day"]
    it "replaces the values that these fields had" $ do
      let redone = indexStatistics def { gExifCities = counted ["Oslo"] } own
      fieldsWith "Seville" redone `shouldBe` []
      fieldsWith "Spain" redone `shouldBe` []
      fieldsWith "Oslo" redone `shouldBe` ["cities"]
    it "leaves the names of the folders and of the events" $ do
      let named = indexEventNames [("Wedding", 1)] $
                    indexFolderNames [("2014 f", 9)] def
          both = indexStatistics ownValues named
      fieldsWith "2014 f" both `shouldBe` ["folders"]
      fieldsWith "Wedding" both `shouldBe` ["events"]
      fieldsWith "Spain" both `shouldBe` ["countries"]

  describe "the index" $ do
    -- An index with a value that can't be worked out must fail when
    -- it is built, not when it is first asked: a library is built in
    -- full before it is shown (see 'Repository.Scan').
    it "is built in full with the names of the folders" $
      evaluate (rnf (indexFolderNames
                       [("a", 1), (error "poisoned name", 1)] def))
        `shouldThrow` anyErrorCall
    it "is built in full with the names of the events" $
      evaluate (rnf (indexEventNames
                       [("a", 1), (error "poisoned name", 1)] def))
        `shouldThrow` anyErrorCall
    it "is built in full with the counts of the names" $ do
      evaluate (rnf (indexFolderNames [("a", error "poisoned count")] def))
        `shouldThrow` anyErrorCall
      evaluate (rnf (indexEventNames [("a", error "poisoned count")] def))
        `shouldThrow` anyErrorCall
    it "is built in full with the values of the statistics" $ do
      -- A map of one key, which is built without a look at the key.
      let poisoned = Map.singleton (Just (error "poisoned value")) 1
      forM_ [ def { gExifCountries = poisoned }
            , def { gExifCaptions = poisoned }
            , def { gExifLensSpecs = poisoned } ] $ \exif ->
        evaluate (rnf (indexStatistics exif def)) `shouldThrow` anyErrorCall

  describe "indexFolderNames and indexEventNames" $ do
    it "set the names of the folders, and nothing else" $ do
      let named = indexFolderNames [("2014 f", 3), ("2015 g", 0)] def
      fieldsWith "2014 f" named `shouldBe` ["folders"]
      fieldsWith "2015 g" named `shouldBe` ["folders"]
      named { viFolders = viFolders def } `shouldBe` def
    it "set the names of the events, and nothing else" $ do
      let named = indexEventNames [("Wedding", 2), ("Trip", 1)] def
      fieldsWith "Wedding" named `shouldBe` ["events"]
      fieldsWith "Trip" named `shouldBe` ["events"]
      named { viEvents = viEvents def } `shouldBe` def
    it "replace the names that were there, and leave the statistics" $ do
      let full = indexStatistics ownValues . indexEventNames [("Reunion", 1)] $
                   indexFolderNames [("2014 f", 1)] def
          renamed = indexEventNames [("Wedding", 1)] $
                      indexFolderNames [("2015 g", 1)] full
      fieldsWith "2014 f" renamed `shouldBe` []
      fieldsWith "Reunion" renamed `shouldBe` []
      fieldsWith "2015 g" renamed `shouldBe` ["folders"]
      fieldsWith "Wedding" renamed `shouldBe` ["events"]
      fieldsWith "Spain" renamed `shouldBe` ["countries"]
