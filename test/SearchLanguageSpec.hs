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

module SearchLanguageSpec (spec) where

import           Data.Either                    (isLeft, isRight)
import qualified Data.Text                      as Text
import           Test.QuickCheck                (counterexample, forAll,
                                                 suchThatMap, (===))

import           Indexer
import           Repository                     (MediaType (..))
import           SearchLanguage
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.WrittenSearches
import           TestImport

-- | A term on the year with the given number of values: the search
-- is one atom for each value and, for more than one value, the atom
-- that joins them.
yearsText :: Int -> Text
yearsText size = "year:" <> intercalate "," (map tshow [1 .. size])

-- | A search of the given number of plain words, no two the same.
wordsText :: Int -> Text
wordsText size = unwords (map (("word" <>) . tshow) [1 .. size])

-- | A search of the first numbers as plain words: of all words, the
-- ones that the most fields read, as a year, a month and a day.
numbersText :: Int -> Text
numbersText size = unwords (map tshow [1 .. size])

-- | A search with no term on any field, nested to the given depth:
-- each level joins the one inside it with the searches for
-- everything and for nothing, which no field knows.
nestedText :: Int -> Text
nestedText depth = foldr (const inside) "is:nothing" [1 .. depth]
  where inside inner = "(-is:anything or (" <> inner <> " -is:nothing))"

-- | The search that a text means, if it is one.
readable :: Text -> Maybe Atom
readable = either (const Nothing) Just . readSearch

spec :: Spec
spec = parallel $ do
  describe "readSearch" $ do
    it "reads a text as the search that it means" $ do
      readSearch "country=Italy year:2018" `shouldBe`
        Right (All [Country (OpEqual "Italy"), Year (OpEq 2018)])
      readSearch "type:movie or -rating>=4" `shouldBe`
        Right (Any [Type MediaMovie, Not (Rating (OpGe 4))])
      readSearch "" `shouldBe` Right ConstTrue
    it "refuses a mistake in the text, with its sentence" $ do
      readSearch "(country:italy" `shouldBe`
        Left (mistakeText UnclosedParenthesis)
      readSearch "country:italy or" `shouldBe`
        Left (mistakeText (LoneOperator "or"))
    it "refuses a misuse of a field, with its sentence" $ do
      readSearch "countri:italy" `shouldBe`
        Left (misuseText (UnknownField "countri" ["country"]))
      readSearch "2018 year:soon" `shouldBe`
        Left (misuseText (UnreadableValue "year" "soon"))
    prop "reads any text as the parser and the fields do, up to a size" $
      forAll genSearchText $ \text ->
        let term = first mistakeText (parseSearch text)
            atom = term >>= first misuseText . termAtom
        in case atom of
             Right large | searchSize large > maxSearchSize ->
               counterexample "a search past the largest size is read" $
                 isLeft (readSearch text)
             _ -> readSearch text === atom
    it "has the largest size that the design record gives" $
      maxSearchSize `shouldBe` 200
    it "reads the largest search, and refuses a larger one" $ do
      -- The values of the year, and the atom that joins them.
      let largest = yearsText (maxSearchSize - 1)
          larger = yearsText maxSearchSize
      map searchSize (readSearch largest) `shouldBe` Right maxSearchSize
      readSearch larger `shouldSatisfy` isLeft
    it "names the limit when it refuses a search for its size" $
      case readSearch (yearsText maxSearchSize) of
        Left message ->
          message `shouldSatisfy` (tshow maxSearchSize `Text.isInfixOf`)
        Right _ -> expectationFailure "not refused"
    it "reads twelve plain words, also those that the most fields read" $ do
      readSearch (wordsText 12) `shouldSatisfy` isRight
      readSearch (numbersText 12) `shouldSatisfy` isRight
    it "refuses a search of too many plain words" $
      readSearch (wordsText 16) `shouldSatisfy` isLeft
    it "refuses a large search of terms that are on no field" $ do
      readSearch (nestedText 3) `shouldSatisfy` isRight
      readSearch (nestedText maxSearchSize) `shouldSatisfy` isLeft
    it "limits the search that is left, not the terms written twice" $
      -- The canonical form has each term once.
      readSearch (unwords (map (const "word") [1 .. maxSearchSize]))
        `shouldBe` readSearch "word"

  describe "searchSize" $ do
    it "counts every atom of a search" $ do
      map searchSize (readSearch "year:2018") `shouldBe` Right 1
      map searchSize (readSearch "year:2018 -type:movie") `shouldBe` Right 4
      map searchSize (readSearch (yearsText 5)) `shouldBe` Right 6
    it "counts the atoms that are on no field" $ do
      map searchSize (readSearch "") `shouldBe` Right 1
      map searchSize (readSearch "is:nothing") `shouldBe` Right 1
      map searchSize (readSearch "-is:anything") `shouldBe` Right 2
      map searchSize (readSearch "is:nothing -is:anything")
        `shouldBe` Right 4
    it "counts a plain word once for each field that it is searched in" $ do
      map searchSize (readSearch "word") `shouldBe` Right 13
      map searchSize (readSearch "5") `shouldBe` Right 16
      map searchSize (readSearch (wordsText 3)) `shouldBe` Right (3 * 13 + 1)
    prop "counts at least the terms on fields" $
      forAll (genSearchText `suchThatMap` readable) $ \atom ->
        searchSize atom >= length (atomSymbols atom)

  describe "writeSearch" $ do
    it "writes a search as its text" $ do
      writeSearch (All [Country (OpEqual "Italy"), Year (OpEq 2018)])
        `shouldBe` "country=Italy year:2018"
      writeSearch (Any [Type MediaMovie, Not (Rating (OpGe 4))])
        `shouldBe` "type:movie or -rating>=4"
      writeSearch ConstTrue `shouldBe` ""
    it "writes what a plain word means as the word" $
      map writeSearch (readSearch "Beach 2018") `shouldBe` Right "beach 2018"
    it "writes a text that a value has to contain without its capitals \
       \and the accents on its letters, and a whole value as it is" $
      map writeSearch (readSearch "Tōkyō city:Zürich city=Zürich")
        `shouldBe` Right "tokyo city:zurich city=Zürich"
    -- The texts made here name few fields: every atom of every field
    -- is written and read back in the tests of the fields.
    prop "writes a search that was read as a text that reads back as it" $
      forAll (genSearchText `suchThatMap` readable) $ \atom ->
        readSearch (writeSearch atom) === Right atom
