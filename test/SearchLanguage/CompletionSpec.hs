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

import qualified Data.Text                      as Text
import           Test.QuickCheck

import           Indexer
import           SearchLanguage.Completion
import           SearchLanguage.Fields
import           SearchLanguage.Parser
import           SearchLanguage.WrittenSearches
import           TestImport

-- | The suggestions for someone who may search by every field.
suggested :: Text -> [Suggestion]
suggested = suggestions (const True)

-- | The texts that the suggestions write.
written :: [Suggestion] -> [Text]
written = map sgWrites

-- | Those of some suggestions that offer a field.
fieldsOf :: [Suggestion] -> [Text]
fieldsOf found = [ name | Suggestion (OfferField name _) _ <- found ]

-- | Those of some suggestions that offer a word of a field.
wordsOf :: [Suggestion] -> [Text]
wordsOf found = [ word | Suggestion (OfferWord _ word) _ <- found ]

spec :: Spec
spec = parallel $ do
  describe "suggestions for a plain word" $ do
    it "offers nothing for a single character" $ do
      suggested "r" `shouldBe` []
      suggested "year:2018 r" `shouldBe` []

    it "offers the fields whose name starts with it" $ do
      fieldsOf (suggested "ro") `shouldBe` []
      fieldsOf (suggested "co") `shouldBe` ["country"]
      suggested "ci" `shouldBe`
        [Suggestion (OfferField "city" "search by city name") "city:"]

    it "offers a field under another of its names, by its own name" $ do
      fieldsOf (suggested "sta") `shouldBe` ["province", "status", "rating"]
      fieldsOf (suggested "aper") `shouldBe` ["f-stop"]
      written (suggested "aper") `shouldBe` ["f-stop:"]

    it "offers has, no and is before the fields that name a symbol" $ do
      fieldsOf (suggested "is") `shouldBe` ["is", "iso"]
      fieldsOf (suggested "no") `shouldBe` ["no"]
      fieldsOf (suggested "ha") `shouldBe` ["has"]

    it "offers a field whatever the case of the word" $
      fieldsOf (suggested "COUN") `shouldBe` ["country"]

    it "doesn't offer a field that may not be searched by" $ do
      fieldsOf (suggested "pro") `shouldBe` ["province", "problem"]
      fieldsOf (suggestions (/= TProblem) "pro") `shouldBe` ["province"]

    it "keeps what stands before the word" $ do
      written (suggested "year:2019 -cou") `shouldBe` ["year:2019 -country:"]
      written (suggested "(japan or cou") `shouldBe` ["(japan or country:"]

    it "replaces a phrase that is not closed, with its quote" $
      written (suggested "is:movie \"cou") `shouldBe` ["is:movie country:"]

  describe "suggestions after the name of a field" $ do
    it "offers nothing after a sign that compares numbers" $
      forM_ ["<", "<=", "\8804", ">", ">=", "\8805"] $ \sign -> do
        (sign, suggested ("month" <> sign <> "ju")) `shouldBe` (sign, [])
        (sign, suggested ("is" <> sign <> "mo")) `shouldBe` (sign, [])

    it "offers nothing for a field without words of its own" $ do
      suggested "iso:" `shouldBe` []
      suggested "year:20" `shouldBe` []
      suggested "title:roof" `shouldBe` []

    it "offers nothing for a name that no field has" $
      suggested "town:ro" `shouldBe` []

    it "offers nothing of a field that may not be searched by" $
      suggestions (/= TMonth) "month:ju" `shouldBe` []

    it "offers nothing in a list of values, a range or a closed phrase" $ do
      suggested "month:june,ju" `shouldBe` []
      suggested "month:may..ju" `shouldBe` []
      suggested "month:\"june\"" `shouldBe` []

    it "offers the field's own words that start with what follows" $ do
      wordsOf (suggested "month:ju") `shouldBe` ["june", "july"]
      wordsOf (suggested "month:JU") `shouldBe` ["june", "july"]
      wordsOf (suggested "season:") `shouldBe` ownWords "season"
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
      wordsOf (suggestions (/= TProblem) "has:pro") `shouldBe` ["province"]
      wordsOf (suggestions (/= TProblem) "no:")
        `shouldBe` filter (/= "problem") (ownWords "no")

  describe "suggestions" $ do
    it "offers nothing where no term is being typed" $ do
      suggested "" `shouldBe` []
      suggested "kyoto " `shouldBe` []
      suggested "(" `shouldBe` []
      suggested "rome or" `shouldBe` []

    it "offers nothing for a text that is too long" $ do
      let filled size = Text.replicate (size - 3) " " <> "cou"
      fieldsOf (suggested (filled maxCompletedLength)) `shouldBe` ["country"]
      suggested (filled (maxCompletedLength + 1)) `shouldBe` []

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
        let typed = ahead <> " cou"
            kept = maybe "" fst (unfinishedTerm typed)
        in conjoin [ counterexample (show (kept, sgWrites found))
                       (kept `isPrefixOf` sgWrites found)
                   | found <- suggested typed ]

    prop "offers the same for a word after any search, which it keeps" $
      forAll genSearch $ \(ahead, _) ->
        let typed = ahead <> " cou"
            terms | length typed > maxCompletedLength = []
                  | otherwise = ["country:"]
        in written (suggested typed) === map ((ahead <> " ") <>) terms

    prop "offers nothing or something for any text, and never fails" $
      forAll genSearchText $ \typed ->
        length (show (suggested typed)) `shouldSatisfy` (>= 0)
