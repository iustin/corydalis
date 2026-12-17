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

module SearchLanguage.PrinterSpec (spec) where

import qualified Data.Char                      as Char
import qualified Data.Text                      as Text
import           Test.QuickCheck                (Gen, arbitrary, choose,
                                                 elements, forAll, frequency,
                                                 listOf, oneof, sized, suchThat,
                                                 suchThatMap, vectorOf)

import           SearchLanguage.Parser
import           SearchLanguage.Printer
import           SearchLanguage.WrittenSearches
import           TestImport

word :: Text -> Term
word = TermWord

-- | A tree as 'parseSearch' gives them, with any text for its words
-- and values: its lists have two terms or more, but for the empty
-- search.
genTree :: Gen Term
genTree = frequency [(1, pure (TermAll [])), (9, sized (genTerm . min 4))]

genTerm :: Int -> Gen Term
genTerm depth
  | depth <= 0 = oneof leaves
  | otherwise = oneof (leaves ++ [ TermNot <$> inner, TermAll <$> several
                                 , TermAny <$> several ])
  where
    inner = genTerm (depth - 1)
    several = choose (2, 3) >>= flip vectorOf inner
    leaves = [ TermWord <$> genSearchText
             , TermField <$> genName <*> elements (map snd signs)
                         <*> listOf genChoice ]

-- | The name of a field as the parser gives it: a letter and then
-- letters, digits, minus and underscore signs, in lower case.
genName :: Gen Text
genName = do
  letter <- oneof [elements "abcé", arbitrary `suchThat` Char.isAlpha]
  others <- listOf $ oneof
    [elements "abc019-_", arbitrary `suchThat` Char.isAlphaNum]
  return (Text.map Char.toLower (pack (letter : others)))

genChoice :: Gen Choice
genChoice = oneof
  [ Single <$> genSearchText, From <$> genSearchText, UpTo <$> genSearchText
  , Between <$> genSearchText <*> genSearchText ]

-- | What a text is written as, once read.
rewritten :: Text -> Either Mistake Text
rewritten = map printSearch . parseSearch

spec :: Spec
spec = parallel $ do
  describe "printSearch" $ do
    it "writes the empty search as no text" $
      printSearch (TermAll []) `shouldBe` ""

    it "writes terms side by side with one space, and without and" $
      map rewritten ["spain   2018", "spain and 2018", " spain\tAND 2018 "]
        `shouldBe` replicate 3 (Right "spain 2018")

    it "writes or in lower case" $
      rewritten "italy OR france  Or spain" `shouldBe`
        Right "italy or france or spain"

    it "writes a negation with a minus" $ do
      map rewritten ["not beach", "NOT  beach", "-beach"]
        `shouldBe` replicate 3 (Right "-beach")
      rewritten "not not (italy or not france)" `shouldBe`
        Right "--(italy or -france)"
      rewritten "not country:italy,france" `shouldBe`
        Right "-country:italy,france"

    it "writes parentheses only around a list inside another term" $ do
      map rewritten ["(spain)", "((spain) (2018))", "(spain 2018)"]
        `shouldBe` [Right "spain", Right "spain 2018", Right "spain 2018"]
      rewritten "(italy or france) 2018" `shouldBe` Right "italy or france 2018"
      -- These say something else without them.
      forM_ [ "italy or (france 2018)", "(italy 2017) (france 2018)"
            , "(italy or france) or spain", "-(italy france)"
            , "-(italy or france)" ] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes the sign of a comparison directly after the name" $ do
      map rewritten ["iso:>=3200", "ISO>=3200", "iso≥3200"]
        `shouldBe` replicate 3 (Right "iso>=3200")
      map rewritten ["rating/=3", "rating≠3", "rating:!=3"]
        `shouldBe` replicate 3 (Right "rating!=3")
      forM_ [ "country:spain", "rating=3", "rating<3", "rating<=3"
            , "rating>3", "country:", "country=" ] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes the choices of a field with commas between them" $
      forM_ ["country:italy,france", "year:2015,2017..2018,2020.."] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes a range with two dots, where it has an end" $
      forM_ ["rating:4..", "rating:..3", "f-stop:1.4..2.8"] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes a word without quotes where it needs none" $
      -- Also with an operator's letters or with signs inside it.
      forM_ [ "spain", "12:30", "work-trip", "oregon", "android", "nothing"
            , "rock,paper", "img.jpg", "a\\b", ">2019", "a..b" ] $ \text ->
        rewritten ("\"" <> Text.replace "\\" "\\\\" text <> "\"")
          `shouldBe` Right text

    it "writes a value without quotes where it needs none" $ do
      -- Also one that would be something else as a word.
      forM_ [ "spain", "-1", "or", "not", "a=b", "12:30", "img.jpg", "a/b"
            , "a\\b", ":x" ] $ \text ->
        rewritten ("title:\"" <> Text.replace "\\" "\\\\" text <> "\"")
          `shouldBe` Right ("title:" <> text)
      rewritten "year:\"2015\"..\"2018\",\"2020\".." `shouldBe`
        Right "year:2015..2018,2020.."

    it "writes in quotes a word that would be read as something else" $
      forM_ [ "\"new york\"", "\"or\"", "\"AND\"", "\"not\"", "\"-\""
            , "\"-beach\"", "\"country:spain\"", "\"(spain\"", "\"\""
            , "\"say \\\"hi\\\" \\\\ there\"" ] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes in quotes a value that would be read as something else" $
      forM_ [ "city:\"new york\"", "keyword:\"rock, paper\",scissors"
            , "keyword:\"a..b\"", "keyword:\"\"", "title:\"=3\""
            , "title:\"a.\"..b", "title:\"a.\"", "title:\"(a)\"" ] $ \text ->
        rewritten text `shouldBe` Right text

    it "writes the name of a field as it is" $
      printSearch (TermField "Country" Colon [Single "spain"])
        `shouldBe` "Country:spain"

    it "writes a list of one term so that it reads back as the term" $
      forM_ [TermAll [word "spain"], TermAny [word "spain"]] $ \list ->
        map (parseSearch . printSearch)
          [list, TermAll [list, word "2018"], TermNot list]
          `shouldBe` map Right
            [ word "spain", TermAll [word "spain", word "2018"]
            , TermNot (word "spain") ]

    it "writes a list of no terms inside a search as the mistake that it is" $
      map (parseSearch . printSearch)
        [ TermAny [], TermNot (TermAll []), TermAll [word "spain", TermAny []]
        , TermAny [word "spain", TermAll []] ]
        `shouldBe` replicate 4 (Left EmptyParentheses)

    prop "writes every tree so that it reads back as itself" $
      forAll genTree $ \tree ->
        parseSearch (printSearch tree) `shouldBe` Right tree

    prop "writes what was read from any text so that it reads back the same" $
      forAll (genSearchText `suchThatMap` (either (const Nothing) Just . parseSearch)) $
        \tree -> parseSearch (printSearch tree) `shouldBe` Right tree

    prop "writes every form of the grammar so that it reads back the same" $
      forAll genSearch $ \(_, tree) ->
        parseSearch (printSearch tree) `shouldBe` Right tree

    -- The texts of the generator have quotes only around their
    -- phrases, and none where a value would need them only in another
    -- place.
    prop "writes no quotes that the text of a search didn't have" $
      forAll genSearch $ \(text, tree) ->
        Text.count "\"" (printSearch tree) `shouldSatisfy`
          (<= Text.count "\"" text)
