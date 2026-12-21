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

module SearchLanguage.ParserSpec (spec) where

import qualified Data.Text                      as Text
import           Test.QuickCheck                (NonNegative (..), arbitrary,
                                                 forAll)

import           SearchLanguage.Parser
import           SearchLanguage.WrittenSearches
import           TestImport

word :: Text -> Term
word = TermWord

is :: Text -> Text -> Term
is name text = TermField name Colon [Single text]

spec :: Spec
spec = parallel $ do
  describe "parseSearch" $ do
    it "reads a text without terms as the empty search" $
      map parseSearch ["", "   ", "\t\n"]
        `shouldBe` replicate 3 (Right (TermAll []))

    it "reads terms side by side as all of them, with or without and" $ do
      parseSearch "spain" `shouldBe` Right (word "spain")
      map parseSearch
        ["spain 2018", "  spain   2018 ", "spain and 2018", "spain AND 2018"]
        `shouldBe` replicate 4 (Right (TermAll [word "spain", word "2018"]))

    it "reads or as binding tighter than side by side" $ do
      parseSearch "italy or france" `shouldBe`
        Right (TermAny [word "italy", word "france"])
      map parseSearch ["italy or france 2018", "italy OR france and 2018"]
        `shouldBe` replicate 2
          (Right (TermAll [TermAny [word "italy", word "france"], word "2018"]))
      parseSearch "2018 italy or france or spain beach" `shouldBe`
        Right (TermAll [ word "2018"
                       , TermAny [word "italy", word "france", word "spain"]
                       , word "beach" ])

    it "reads a minus in front of a term, and not, as its negation" $ do
      map parseSearch ["-beach", "not beach", "NOT beach"]
        `shouldBe` replicate 3 (Right (TermNot (word "beach")))
      parseSearch "spain -beach" `shouldBe`
        Right (TermAll [word "spain", TermNot (word "beach")])
      -- Tighter than or.
      parseSearch "-italy or france" `shouldBe`
        Right (TermAny [TermNot (word "italy"), word "france"])
      parseSearch "italy or -france or not spain" `shouldBe`
        Right (TermAny [ word "italy", TermNot (word "france")
                       , TermNot (word "spain") ])
      parseSearch "-(italy or france)" `shouldBe`
        Right (TermNot (TermAny [word "italy", word "france"]))
      map parseSearch ["--beach", "not -beach", "-not beach"]
        `shouldBe` replicate 3 (Right (TermNot (TermNot (word "beach"))))
      -- A not negates the one term after it, like the minus.
      parseSearch "not italy or france" `shouldBe`
        Right (TermAny [TermNot (word "italy"), word "france"])
      parseSearch "not italy france" `shouldBe`
        Right (TermAll [TermNot (word "italy"), word "france"])

    it "reads a minus or an operator's letters inside a word as the word" $ do
      map parseSearch ["work-trip", "nothing", "x-"]
        `shouldBe` map (Right . word) ["work-trip", "nothing", "x-"]
      map parseSearch ["spain orange", "spain android", "spain or-beach"]
        `shouldBe` map (\w -> Right (TermAll [word "spain", word w]))
          ["orange", "android", "or-beach"]
      parseSearch "spain or:x" `shouldBe`
        Right (TermAll [word "spain", "or" `is` "x"])

    it "reads parentheses as one term" $ do
      parseSearch "(italy or france) 2018" `shouldBe`
        Right (TermAll [TermAny [word "italy", word "france"], word "2018"])
      parseSearch "spain or (beach 2018)" `shouldBe`
        Right (TermAny [word "spain", TermAll [word "beach", word "2018"]])
      map parseSearch ["(spain)", "( spain )", "((spain))"]
        `shouldBe` replicate 3 (Right (word "spain"))
      parseSearch "(spain and beach) or 2018" `shouldBe`
        Right (TermAny [TermAll [word "spain", word "beach"], word "2018"])
      -- They need no space around them.
      parseSearch "(spain)(beach)not(2018)" `shouldBe`
        Right (TermAll [word "spain", word "beach", TermNot (word "2018")])

    it "reads a name followed by a comparison as a term on a field" $ do
      forM_ signs $ \(sign, comparison) ->
        parseSearch ("iso" <> sign <> "3200") `shouldBe`
          Right (TermField "iso" comparison [Single "3200"])
      -- A colon before another sign changes nothing.
      forM_ (filter ((/= Colon) . snd) signs) $ \(sign, comparison) ->
        parseSearch ("iso:" <> sign <> "3200") `shouldBe`
          Right (TermField "iso" comparison [Single "3200"])
      -- A name may have digits after its first letter.
      parseSearch "iso2:100" `shouldBe` Right ("iso2" `is` "100")
      -- After the comparison, its signs are characters of the value.
      parseSearch "time:12:30 a:b=c x<y>z" `shouldBe`
        Right (TermAll [ "time" `is` "12:30", "a" `is` "b=c"
                       , TermField "x" Less [Single "y>z"] ])
      parseSearch "f-stop<=2 people_count>3" `shouldBe`
        Right (TermAll [ TermField "f-stop" LessEqual [Single "2"]
                       , TermField "people_count" Greater [Single "3"] ])

    it "lowers the case of a field's name, not of its values" $ do
      parseSearch "Country:Spain" `shouldBe` Right ("country" `is` "Spain")
      -- Letter by letter: the name stays one, and reads the same again.
      map parseSearch ["İSO:İ", "iso:İ"] `shouldBe` replicate 2 (Right ("iso" `is` "İ"))

    it "reads a field with nothing after its comparison as having no values" $ do
      parseSearch "country:" `shouldBe` Right (TermField "country" Colon [])
      parseSearch "country= spain" `shouldBe`
        Right (TermAll [TermField "country" Equal [], word "spain"])

    it "reads as a word what has a comparison but no name before it" $
      map parseSearch ["12:30", ">2019", ":spain", "=", "_x:1", "a b:c"]
        `shouldBe` map Right
          [ word "12:30", word ">2019", word ":spain", word "=", word "_x:1"
          , TermAll [word "a", "b" `is` "c"] ]

    it "reads commas as the choices of a field" $ do
      parseSearch "country:italy,france" `shouldBe`
        Right (TermField "country" Colon [Single "italy", Single "france"])
      parseSearch "year:2015,2017..2018,2020.." `shouldBe`
        Right (TermField "year" Colon
                 [Single "2015", Between "2017" "2018", From "2020"])
      -- In a plain word, a comma is a character like any other.
      parseSearch "rock,paper" `shouldBe` Right (word "rock,paper")

    it "reads two dots as a range, of which one end may be missing" $ do
      map parseSearch ["year:2015..2018", "rating:4..", "rating:..3"]
        `shouldBe` map Right
          [ TermField "year" Colon [Between "2015" "2018"]
          , TermField "rating" Colon [From "4"]
          , TermField "rating" Colon [UpTo "3"] ]
      parseSearch "shutter-speed:1/1000..1/250" `shouldBe`
        Right (TermField "shutter-speed" Colon [Between "1/1000" "1/250"])
      -- A single dot is part of the value.
      parseSearch "f-stop:1.4..2.8 filename:img.jpg" `shouldBe`
        Right (TermAll [ TermField "f-stop" Colon [Between "1.4" "2.8"]
                       , "filename" `is` "img.jpg" ])

    it "reads a phrase in quotes as one word or value" $ do
      parseSearch "\"new york\" 2018" `shouldBe`
        Right (TermAll [word "new york", word "2018"])
      parseSearch "city:\"new yo\"" `shouldBe` Right ("city" `is` "new yo")
      parseSearch "keyword:\"rock, paper\",scissors,\"a..b\"" `shouldBe`
        Right (TermField "keyword" Colon
                 [Single "rock, paper", Single "scissors", Single "a..b"])
      parseSearch "year:\"2015\"..\"2018\"" `shouldBe`
        Right (TermField "year" Colon [Between "2015" "2018"])

    it "reads what a phrase holds as text, also operators and parentheses" $
      map parseSearch ["\"or\"", "\"-\"", "\"(spain\"", "\"country:spain\"", "\"\""]
        `shouldBe` map (Right . word) ["or", "-", "(spain", "country:spain", ""]

    it "takes the character after a backslash in a phrase as it is" $ do
      parseSearch "\"say \\\"hi\\\" \\\\ there\"" `shouldBe`
        Right (word "say \"hi\" \\ there")
      parseSearch "\"a\\nb\"" `shouldBe` Right (word "anb")
      -- Outside a phrase a backslash is a character like any other.
      parseSearch "a\\b" `shouldBe` Right (word "a\\b")

    it "reads a phrase that is never closed up to the end" $ do
      parseSearch "spain \"new york (2018" `shouldBe`
        Right (TermAll [word "spain", word "new york (2018"])
      parseSearch "city:\"new" `shouldBe` Right ("city" `is` "new")
      parseSearch "\"new\\" `shouldBe` Right (word "new\\")

    it "reads what directly follows a word or a phrase as the next term" $
      map parseSearch ["spain\"new york\"", "\"spain\"\"new york\"", "\"spain\"new\\ york"]
        `shouldBe` replicate 2 (Right (TermAll [word "spain", word "new york"]))
          ++ [Right (TermAll [word "spain", word "new\\", word "york"])]

    it "reads any white space between terms" $
      parseSearch "spain\tcountry:italy\n(beach\r\n)\160\&2018" `shouldBe`
        Right (TermAll [ word "spain", "country" `is` "italy", word "beach"
                       , word "2018" ])

    it "tells of text directly after the values of a field" $
      map parseSearch
        [ "year:2015..2018..2020", "year:2015....", "city:\"new\"york"
        , "country:(italy or france)", "country:italy(2018)"
        , "city:\"new\"\"york\"" ]
        `shouldBe` replicate 6 (Left UnseparatedValue)

    it "tells of an operator without its terms" $ do
      forM_ ["or", "and"] $ \operator ->
        map parseSearch
          [ "spain " <> operator, operator <> " spain", operator
          , "spain " <> operator <> " " <> operator <> " beach"
          , "(spain " <> operator <> ")", "(" <> operator <> " spain)"
          , "spain " <> toUpper operator, toUpper operator <> " spain"
          , "-" <> operator ]
          `shouldBe` replicate 9 (Left (LoneOperator operator))
      map parseSearch ["not", "spain not", "(not) spain", "spain NOT"]
        `shouldBe` replicate 4 (Left (LoneOperator "not"))
      map parseSearch ["-", "spain - beach", "spain -", "(-)", "-)"]
        `shouldBe` replicate 5 (Left (LoneOperator "-"))
      -- The operator that stands where a term has to be.
      parseSearch "spain or and beach" `shouldBe` Left (LoneOperator "and")
      parseSearch "spain and or beach" `shouldBe` Left (LoneOperator "or")
      parseSearch "spain not or beach" `shouldBe` Left (LoneOperator "or")
      -- The first mistake, where there are several.
      parseSearch "(spain or" `shouldBe` Left (LoneOperator "or")
      parseSearch "spain) or" `shouldBe` Left UnopenedParenthesis

    it "tells of parentheses that don't match or hold nothing" $ do
      map parseSearch ["(spain", "spain (beach or 2018", "((spain)", "("]
        `shouldBe` replicate 4 (Left UnclosedParenthesis)
      map parseSearch ["spain)", ")", "(spain))", "spain) (beach"]
        `shouldBe` replicate 4 (Left UnopenedParenthesis)
      map parseSearch ["()", "( )", "spain ()", "(())"]
        `shouldBe` replicate 4 (Left EmptyParentheses)

    it "tells of a comma without a value on each side" $
      map parseSearch
        [ "country:italy,", "country:,italy", "country:italy,,france"
        , "country:,", "country:italy, france" ]
        `shouldBe` replicate 5 (Left LoneComma)

    it "tells of a range without ends" $ do
      map parseSearch
        ["year:..", "year:2015,..", "year:.. 2018", "year:....", "or>=...."]
        `shouldBe` replicate 5 (Left RangeWithoutEnds)
      -- A third dot is a value.
      parseSearch "year:..." `shouldBe`
        Right (TermField "year" Colon [UpTo "."])

    -- Many texts: the ones that the parser can't explain are rare (one
    -- in thousands, when there was one), and reading a text is fast.
    modifyMaxSuccess (const 20000) $
      prop "reads every text as a search or as one of the known mistakes" $
        forAll genSearchText $ \text ->
          parseSearch text `shouldNotBe` Left Unreadable

    prop "reads every form of the grammar, however nested, as its tree" $
      forAll genSearch $ \(text, term) ->
        parseSearch text `shouldBe` Right term

  describe "unfinishedTerm" $ do
    let typing = unfinishedTerm
        aWord ahead text = Just (ahead, UnfinishedWord text)
        aValue ahead name comparison text =
          Just (ahead, UnfinishedValue name comparison text)

    it "gives a word that a text ends with, and what stands before it" $ do
      typing "kyo" `shouldBe` aWord "" "kyo"
      typing "italy 2018 kyo" `shouldBe` aWord "italy 2018 " "kyo"
      typing "italy\tor\nfra" `shouldBe` aWord "italy\tor\n" "fra"
      typing "12:30" `shouldBe` aWord "" "12:30"
      typing "notable" `shouldBe` aWord "" "notable"

    it "leaves a minus and a parenthesis before the word" $ do
      typing "-fra" `shouldBe` aWord "-" "fra"
      typing "italy --fra" `shouldBe` aWord "italy --" "fra"
      typing "(italy or (fra" `shouldBe` aWord "(italy or (" "fra"
      typing "(italy) fra" `shouldBe` aWord "(italy) " "fra"
      typing "not fra" `shouldBe` aWord "not " "fra"
      -- A minus inside a word is a part of it.
      typing "2019-04-kyo" `shouldBe` aWord "" "2019-04-kyo"

    it "gives a phrase that is not closed, without its quote" $ do
      typing "\"new y" `shouldBe` aWord "" "new y"
      typing "italy \"new (y or" `shouldBe` aWord "italy " "new (y or"
      typing "\"say \\\"hi" `shouldBe` aWord "" "say \"hi"
      typing "\"" `shouldBe` aWord "" ""

    it "gives a term on a field with no value yet or with one" $ do
      typing "country:" `shouldBe` aValue "" "country" Colon ""
      typing "year:2018 Country:ja" `shouldBe`
        aValue "year:2018 " "country" Colon "ja"
      typing "-(city=ky" `shouldBe` aValue "-(" "city" Equal "ky"
      typing "country!=" `shouldBe` aValue "" "country" NotEqual ""
      typing "iso:>=32" `shouldBe` aValue "" "iso" GreaterEqual "32"
      typing "person:\"ann l" `shouldBe` aValue "" "person" Colon "ann l"
      typing "person:\"" `shouldBe` aValue "" "person" Colon ""
      typing "title:a.b" `shouldBe` aValue "" "title" Colon "a.b"

    it "gives nothing where no term is being typed" $
      forM_ [ "", " ", "kyo ", "kyo\t", "(", "(kyo)", "kyo -", "-"
            , "country:ja ", "(country:ja)" ] $ \text ->
        (text, typing text) `shouldBe` (text, Nothing)

    it "gives nothing for a closed phrase and for an operator" $
      forM_ [ "\"kyo\"", "\"new york\"", "country:\"japan\""
            , "person=\"\"", "italy or", "italy OR", "italy and", "not"
            , "italy Not" ] $ \text ->
        (text, typing text) `shouldBe` (text, Nothing)

    it "gives nothing for several values, a range or a mistake in them" $
      forM_ [ "country:italy,fra", "country:italy,", "country:,"
            , "year:2015..", "year:2015..20", "year:..20", "year:.."
            , "country:\"italy\",fra", "country:italy,\"fra"
            , "city:\"new\"york", "year:2015..2018..20" ] $ \text ->
        (text, typing text) `shouldBe` (text, Nothing)

    it "gives nothing for a term that runs into the one before it" $ do
      -- A word and a phrase, or a phrase and a word: two terms with
      -- nothing between them.
      forM_ [ "rome\"kyo", "rome-\"kyo", "\"italy\"fra", "\"italy\"\"fra"
            , "year:2018 rome\"kyo" ] $ \text ->
        (text, typing text) `shouldBe` (text, Nothing)
      -- What may stand between terms keeps them apart.
      typing "\"italy\"-fra" `shouldBe` aWord "\"italy\"-" "fra"
      typing "rome(\"kyo" `shouldBe` aWord "rome(" "kyo"
      typing "(rome)kyo" `shouldBe` aWord "(rome)" "kyo"

    it "gives nothing after a mistake in the values of an earlier field" $
      forM_ ["country:, kyo", "city:\"new\"york kyo", "year:2015..2018..20 k"]
        $ \text -> (text, typing text) `shouldBe` (text, Nothing)

    it "reads a phrase among the values to its end" $
      -- The word is inside the phrase, and no word of its own.
      typing "country:italy,\"new y" `shouldBe` Nothing

    prop "gives a word typed after any search" $
      forAll ((,,) <$> genSearch <*> genBlank <*> genWord) $
        \((search, _), blank, typed) ->
          unfinishedTerm (search <> blank <> typed) `shouldBe`
            Just (search <> blank, UnfinishedWord typed)

    prop "gives a phrase opened after any search, whatever it holds" $
      forAll ((,,) <$> genSearch <*> genBlank <*> genPhrase) $
        \((search, _), blank, (written, held)) ->
          -- The phrase as it is written, without the quote that
          -- closes it.
          unfinishedTerm (search <> blank <> dropEnd 1 written) `shouldBe`
            Just (search <> blank, UnfinishedWord held)

    prop "gives a field with one value typed after any search" $
      forAll ((,,,) <$> genSearch <*> genBlank <*> genField <*> genBareValue) $
        \((search, _), blank, (_, onField), typed) ->
          case onField of
            TermField name comparison _ ->
              let sign = fromMaybe ":" (lookup comparison (map swap signs))
              in unfinishedTerm (search <> blank <> name <> sign <> typed)
                   `shouldBe` Just ( search <> blank
                                   , UnfinishedValue name comparison typed )
            other -> expectationFailure ("no field: " ++ show other)

    -- Every start of a search that is written: where one is read as
    -- a search, the term that is being typed is its last one.
    prop "gives the last term of the tree that the parser reads" $
      forAll ((,) <$> genSearch <*> arbitrary) $
        \((search, _), NonNegative cut) ->
          let text = take (cut `mod` (length search + 1)) search
          in case (parseSearch text, unfinishedTerm text) of
               (Right tree, Just (ahead, typed)) -> do
                 ahead `shouldSatisfy` (`isPrefixOf` text)
                 (text, lastTerm tree) `shouldSatisfy` (isTyped typed . snd)
               _ -> return ()

    prop "gives what stands before the term as a start of the text" $
      forAll genSearchText $ \text ->
        case unfinishedTerm text of
          Nothing          -> return ()
          Just (ahead, _) -> ahead `shouldSatisfy` (`isPrefixOf` text)

    -- Whatever the text, also one that is no search: the term is the
    -- same when nothing stands before it.
    prop "gives the same term for the rest of the text alone" $
      forAll genSearchText $ \text ->
        case unfinishedTerm text of
          Nothing -> return ()
          Just (ahead, typed) ->
            unfinishedTerm (drop (length ahead) text)
              `shouldBe` Just ("", typed)

  describe "mistakeText" $ do
    let mistakes = map LoneOperator ["or", "and", "not", "-"] ++
          [ LoneComma, RangeWithoutEnds, UnseparatedValue, EmptyParentheses
          , UnclosedParenthesis, UnopenedParenthesis, Unreadable ]
    it "names the operator" $
      forM_ ["or", "and", "not", "-"] $ \operator ->
        mistakeText (LoneOperator operator) `shouldSatisfy`
          (("\"" <> operator <> "\"") `Text.isInfixOf`)
    it "says the same of or and of and, and something else of not" $ do
      let said operator =
            Text.replace ("\"" <> operator <> "\"") "" (mistakeText (LoneOperator operator))
      said "or" `shouldBe` said "and"
      said "or" `shouldNotBe` said "not"
      said "not" `shouldBe` said "-"
    it "says something different for each mistake" $ do
      map mistakeText mistakes `shouldSatisfy` (not . any null)
      length (ordNub (map mistakeText mistakes)) `shouldBe` length mistakes

-- | The last term of a tree, if it has any.
lastTerm :: Term -> Maybe Term
lastTerm (TermAll terms) = lastMay terms >>= lastTerm
lastTerm (TermAny terms) = lastMay terms >>= lastTerm
lastTerm (TermNot term)  = lastTerm term
lastTerm term            = Just term

-- | Whether a term of a tree is the one that is being typed.
isTyped :: Unfinished -> Maybe Term -> Bool
isTyped (UnfinishedWord typed) (Just (TermWord text)) = typed == text
isTyped (UnfinishedValue name comparison typed)
        (Just (TermField field sign choices)) =
  name == field && comparison == sign &&
  (choices == [Single typed] || (null typed && null choices))
isTyped _ _ = False
