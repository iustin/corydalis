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

module Utils.TextFoldingSpec (spec) where

import           Data.Char         (isAscii)
import qualified Data.Text         as Text
import           Test.QuickCheck   (Gen, arbitrary, elements, forAll, listOf,
                                    oneof)

import           TestImport
import           Utils.TextFolding

-- | Any text, or a text of letters with and without accents, of
-- accents and other marks that are characters of their own, and of
-- letters that fold to two.
genText :: Gen Text
genText = pack <$> oneof [arbitrary, listOf (elements letters)]
  where letters = "aAeEoOuUzZ áÁéöÖüÜōŌñçČșłŁøØæÆœßıİðþ\769\776\772"
                  <> "かが\12441क\2368"

-- | A text without capitals, marks or letters of the table: one that
-- folds to itself.
genPlainText :: Gen Text
genPlainText =
  pack <$> listOf (elements "abcdefghijklmnopqrstuvwxyz 0123456789-")

spec :: Spec
spec = parallel $ do
  describe "foldText" $ do
    it "drops the accents on letters" $ do
      foldText "Tōkyō" `shouldBe` "tokyo"
      foldText "Zürich" `shouldBe` "zurich"
      foldText "Malmö" `shouldBe` "malmo"
      foldText "São Paulo" `shouldBe` "sao paulo"
      foldText "Ålesund" `shouldBe` "alesund"
      foldText "Łódź" `shouldBe` "lodz"
      foldText "Đà Nẵng" `shouldBe` "da nang"
    it "folds the case" $ do
      foldText "ROME" `shouldBe` "rome"
      foldText "ÉCOLE" `shouldBe` foldText "école"
      foldText "İstanbul" `shouldBe` "istanbul"
    it "drops an accent that is a character of its own" $ do
      -- An o and a combining macron, and an u and a combining
      -- diaeresis.
      foldText "To\772kyo\772" `shouldBe` "tokyo"
      foldText "Zu\776rich" `shouldBe` "zurich"
    it "folds the letters that have no accent to drop to plain letters" $ do
      foldText "Tromsø" `shouldBe` "tromso"
      foldText "Diyarbakır" `shouldBe` "diyarbakir"
      foldText "Ærø" `shouldBe` "aero"
      foldText "Œuvre" `shouldBe` "oeuvre"
      foldText "Þingvellir" `shouldBe` "thingvellir"
      foldText "Seyðisfjörður" `shouldBe` "seydisfjordur"
      foldText "Ħamrun" `shouldBe` "hamrun"
    it "drops the accent before it folds such a letter" $ do
      foldText "ǿ" `shouldBe` "o"
      foldText "Ǽ" `shouldBe` "ae"
    it "drops the accents of Greek and of Cyrillic letters" $ do
      foldText "Αθήνα" `shouldBe` "αθηνα"
      foldText "Ёлка" `shouldBe` "елка"
      foldText "Йошкар" `shouldBe` "иошкар"
    it "folds a sharp s to two letters, as folding the case does" $
      foldText "Straße" `shouldBe` "strasse"
    it "doesn't write a letter as another spelling of its sound" $ do
      foldText "Zürich" `shouldNotBe` foldText "Zuerich"
      foldText "Malmö" `shouldNotBe` foldText "Malmoe"
    it "keeps what is no letter with an accent" $ do
      foldText "" `shouldBe` ""
      foldText "a-b_c 1/250 (x)" `shouldBe` "a-b_c 1/250 (x)"
      foldText "東京" `shouldBe` "東京"
      foldText "Москва" `shouldBe` "москва"
    it "keeps the marks that are no accents, which tell words apart" $ do
      -- Two kana that differ in the voiced mark, and two words of
      -- Hindi that differ in a vowel sign.
      foldText "が" `shouldBe` "が"
      foldText "が" `shouldNotBe` foldText "か"
      foldText "की" `shouldNotBe` foldText "का"
      foldText "서울" `shouldBe` "서울"
    it "folds a text alike whether such a mark is a character of its \
       \own or not" $ do
      -- The kana ka and the combining voiced mark.
      foldText "か\12441" `shouldBe` "が"
      foldText "か\12441" `shouldBe` foldText "が"
    prop "leaves a plain text as it is" $
      forAll genPlainText $ \text ->
        foldText text `shouldBe` text
    prop "folds a text of ASCII as folding its case does" $
      forAll (Text.filter isAscii <$> genText) $ \text ->
        foldText text `shouldBe` Text.toCaseFold text
    prop "gives a text that folds to itself" $
      forAll genText $ \text ->
        foldText (foldText text) `shouldBe` foldText text
    prop "gives a text without accents" $
      forAll genText $ \text ->
        Text.filter (`elem` ['\768' .. '\879']) (foldText text)
          `shouldBe` ""
    prop "folds two texts alike when they differ in case alone" $
      forAll genText $ \text -> do
        foldText (Text.toUpper text) `shouldBe` foldText text
        foldText (Text.toLower text) `shouldBe` foldText text
    prop "folds a text with an accent after each letter as the text \
         \without" $
      forAll genPlainText $ \text ->
      forAll (elements "\769\776\772\807") $ \accent ->
        foldText (Text.concatMap (\c -> pack [c, accent]) text)
          `shouldBe` text
    prop "folds any text with an accent after each character as the \
         \text without" $
      forAll genText $ \text ->
      forAll (elements "\769\776\772\807") $ \accent ->
        foldText (Text.concatMap (\c -> pack [c, accent]) text)
          `shouldBe` foldText text

  describe "foldsByCharacter" $ do
    it "holds for a text whose letters each fold to one" $ do
      "Rome" `shouldSatisfy` foldsByCharacter
      "Tōkyō" `shouldSatisfy` foldsByCharacter
      "Tromsø" `shouldSatisfy` foldsByCharacter
      "" `shouldSatisfy` foldsByCharacter
    it "doesn't hold for a text with a letter that folds to two" $ do
      "Straße" `shouldNotSatisfy` foldsByCharacter
      "Ærø" `shouldNotSatisfy` foldsByCharacter
    it "doesn't hold for a text with an accent of its own" $ do
      "To\772kyo" `shouldNotSatisfy` foldsByCharacter
      -- Not even when another letter makes up for the length.
      "ßo\772" `shouldNotSatisfy` foldsByCharacter
    it "doesn't hold for a text with a mark that folding joins to its \
       \letter" $
      -- Each of the two characters folds to one, and both to one.
      "か\12441" `shouldNotSatisfy` foldsByCharacter
    prop "tells that each place of the text is that place of the folded text" $
      forAll genText $ \text ->
        when (foldsByCharacter text) $
          forM_ (zip (inits (unpack text)) (unpack (foldText text))) $
            \(start, _) ->
              foldText (pack start)
                `shouldBe` Text.take (length start) (foldText text)
