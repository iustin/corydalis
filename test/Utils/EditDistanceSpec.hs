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

module Utils.EditDistanceSpec (spec) where

import qualified Data.Text          as Text
import           Test.QuickCheck    (Gen, arbitrary, choose, elements, forAll,
                                     listOf, oneof, resize)

import           TestImport
import           Utils.EditDistance

-- | Any text, or a text of a few letters; two of the second kind are
-- often near each other.
genText :: Gen Text
genText = pack <$> oneof [arbitrary, listOf (elements "abcé")]

-- | A text with at most one character changed: one added, dropped
-- or replaced by any character, which can leave the text as it was.
genChanged :: Text -> Gen Text
genChanged text = do
  position <- choose (0, length text)
  new <- arbitrary
  let (start, end) = Text.splitAt position text
  elements
    [ start <> Text.cons new end
    , start <> Text.drop 1 end
    , start <> Text.take 1 (Text.singleton new <> end) <> Text.drop 1 end ]

-- | A text, a number of changes up to five, and the text after that
-- many changes of one character.
genChanges :: Gen (Text, Int, Text)
genChanges = do
  text <- genText
  changes <- choose (0, 5)
  changed <- foldM (const . genChanged) text [1 .. changes]
  return (text, changes, changed)

-- | Two texts that are near each other, or any two.
genTwo :: Gen (Text, Text)
genTwo = oneof
  [(\(a, _, b) -> (a, b)) <$> genChanges, (,) <$> genText <*> genText]

-- | The distance as its definition says, which takes long for long
-- texts: nothing for two empty texts, the length of the other for
-- one empty text, and for two that begin alike that of their rests;
-- else one more than the least of the three ways to go on, by
-- dropping a character, by adding one, or by replacing one.
distanceByDefinition :: String -> String -> Int
distanceByDefinition [] to = length to
distanceByDefinition from [] = length from
distanceByDefinition from@(own : rest) to@(other : otherRest)
  | own == other = distanceByDefinition rest otherRest
  | otherwise = 1 + (distanceByDefinition rest to
                     `min` distanceByDefinition from otherRest
                     `min` distanceByDefinition rest otherRest)

spec :: Spec
spec = parallel $ describe "editDistance" $ do
  it "counts the characters to add, to drop and to replace" $ do
    editDistance "country" "country" `shouldBe` 0
    editDistance "contry" "country" `shouldBe` 1
    editDistance "countrry" "country" `shouldBe` 1
    editDistance "cointry" "country" `shouldBe` 1
    editDistance "kitten" "sitting" `shouldBe` 3
    editDistance "" "iso" `shouldBe` 3
    editDistance "iso" "" `shouldBe` 3
    editDistance "abc" "xyz" `shouldBe` 3

  it "counts two neighbours swapped as two" $
    editDistance "coutnry" "country" `shouldBe` 2

  it "tells a capital letter from a small one" $
    editDistance "ISO" "iso" `shouldBe` 3

  prop "is the distance that the definition gives, for short texts" $
    forAll (resize 7 genTwo) $ \(a, b) ->
      editDistance a b `shouldBe` distanceByDefinition (unpack a) (unpack b)

  prop "is zero for a text and itself, and for nothing else" $
    forAll genTwo $ \(a, b) ->
      (editDistance a b == 0) `shouldBe` (a == b)

  prop "is the same in both directions" $
    forAll genTwo $ \(a, b) ->
      editDistance a b `shouldBe` editDistance b a

  prop "is one for one character changed" $
    forAll genText $ \text -> forAll (genChanged text) $ \changed ->
      editDistance text changed `shouldBe` fromEnum (text /= changed)

  prop "is at most the number of characters changed one by one" $
    forAll genChanges $ \(text, changes, changed) ->
      editDistance text changed `shouldSatisfy` (<= changes)

  prop "is between the difference of the lengths and the longer length" $
    forAll genTwo $ \(a, b) -> do
      editDistance a b `shouldSatisfy` (>= abs (length a - length b))
      editDistance a b `shouldSatisfy` (<= max (length a) (length b))

  prop "is never shorter by way of a third text" $
    forAll genTwo $ \(a, b) -> forAll (oneof [genChanged b, genText]) $ \c ->
      editDistance a c `shouldSatisfy`
        (<= editDistance a b + editDistance b c)

  prop "is that of the texts without what they begin and end with alike" $
    forAll genTwo $ \(a, b) ->
    forAll genText $ \start -> forAll genText $ \end ->
      editDistance (start <> a <> end) (start <> b <> end)
        `shouldBe` editDistance a b
