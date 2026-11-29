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
{-# LANGUAGE TupleSections     #-}

module Handler.FolderGroupsSpec (spec) where


import           AtomTypes            (EventKindOp (..))
import           Handler.FolderGroups
import           Handler.Utils        (atomIcon)
import           Indexer              (Symbol (..))
import           TestImport

-- | A folder for the grouping tests: its name, its date, and whether
-- it is an event.
type TestFolder = (Text, Maybe Day, Bool)

folderDate :: TestFolder -> Maybe Day
folderDate (_, d, _) = d

folderIsEvent :: TestFolder -> Bool
folderIsEvent (_, _, e) = e

grouped :: [TestFolder] -> [YearGroup TestFolder]
grouped = groupFolders folderDate folderIsEvent

-- | A month of folders that are all shown.
shownMonth :: Maybe Int -> [TestFolder] -> MonthGroup TestFolder
shownMonth month = MonthGroup month . map (, False)

-- | The name shown for a folder with pictures from the 11th to the
-- 19th of July 2024.
shownName :: Text -> Text
shownName =
  folderDisplayName $ Just (fromGregorian 2024 7 11, fromGregorian 2024 7 19)

names :: [TestFolder] -> [Text]
names = map (\(n, _, _) -> n)

-- | A folder on the given day of 2024.
on2024 :: Text -> Int -> Int -> Bool -> TestFolder
on2024 name month day event =
  (name, Just (fromGregorian 2024 month day), event)

-- | A year (2024) with the given number of day-to-day folders in each
-- of its first months, and one event in January.
yearWith :: [Int] -> [TestFolder]
yearWith counts =
  on2024 "event" 1 15 True :
  [ on2024 ("d" <> tshow month <> "-" <> tshow i) month (1 + i `mod` 28) False
  | (month, n) <- zip [1..] counts
  , i <- [1..n]
  ]

spec :: Spec
spec = parallel $ do
  describe "folderKinds" $ do
    it "lists every kind once" $
      sort folderKinds `shouldBe` [minBound .. maxBound]
    it "has the day-to-day folders last" $
      lastMay folderKinds `shouldBe` Just EKNoEvent
    it "has a name, a plural and an icon for every kind" $
      forM_ folderKinds $ \kind -> do
        kindName kind `shouldNotBe` ""
        kindPlural kind `shouldNotBe` ""
        kindIcon kind `shouldSatisfy` ("fa-" `isInfixOf`)
    it "names the kinds differently" $ do
      length (ordNub $ map kindName folderKinds) `shouldBe` length folderKinds
      length (ordNub $ map kindPlural folderKinds) `shouldBe` length folderKinds
    it "gives the events the icons their kinds have in searches" $
      forM_ [ (EKGrandVacation, TGrandVacation)
            , (EKGetaway, TGetaway)
            , (EKBirthday, TBirthday)
            , (EKWorkTrip, TWorkTrip)
            , (EKGeneric, TGenericEvent)
            ] $ \(kind, symbol) ->
        kindIcon kind `shouldBe` atomIcon symbol

  describe "folderDisplayName" $ do
    it "drops the date a name starts with" $ do
      shownName "2024-07-11 Norway" `shouldBe` "Norway"
      shownName "2024-07-11-norway-trip" `shouldBe` "norway-trip"
      shownName "2024-07-11_norway" `shouldBe` "norway"
      shownName "2024-07-11Norway" `shouldBe` "Norway"
    it "drops every separator after the date" $ do
      shownName "2024-07-11 - Norway" `shouldBe` "Norway"
      shownName "2024-07-11, Norway" `shouldBe` "Norway"
      shownName "2024-07-11._ Norway" `shouldBe` "Norway"
    it "drops all the dates a name starts with" $ do
      shownName "2024-07-11_2024-07-19 Norway" `shouldBe` "Norway"
      -- Only the first one is compared with the pictures.
      shownName "2024-07-11 - 2024-07-25 Norway" `shouldBe` "Norway"
    it "drops any date among the days of the folder's pictures" $ do
      shownName "2024-07-15 Norway" `shouldBe` "Norway"
      shownName "2024-07-19 Norway" `shouldBe` "Norway"
    it "keeps the date of another day than the pictures'" $ do
      shownName "2024-07-10 Norway" `shouldBe` "2024-07-10 Norway"
      shownName "2024-07-20 Norway" `shouldBe` "2024-07-20 Norway"
      shownName "2019-03-01 Scans" `shouldBe` "2019-03-01 Scans"
    it "keeps the name of a folder without dated pictures" $
      folderDisplayName Nothing "2024-07-11 Norway" `shouldBe`
        "2024-07-11 Norway"
    it "keeps a name that is only dates" $ do
      shownName "2024-07-11" `shouldBe` "2024-07-11"
      shownName "2024-07-11 " `shouldBe` "2024-07-11 "
      shownName "2024-07-11_2024-07-19" `shouldBe` "2024-07-11_2024-07-19"
    it "keeps a name that doesn't start with a date" $ do
      shownName "Norway 2024-07-11" `shouldBe` "Norway 2024-07-11"
      shownName "Norway" `shouldBe` "Norway"
      shownName "" `shouldBe` ""
    it "keeps what only looks like a date" $ do
      shownName "2024-7-11 Norway" `shouldBe` "2024-7-11 Norway"
      shownName "2024_07_11 Norway" `shouldBe` "2024_07_11 Norway"
      shownName "20240711 Norway" `shouldBe` "20240711 Norway"
      shownName "2024-13-11 Norway" `shouldBe` "2024-13-11 Norway"
      shownName "2024-07-32 Norway" `shouldBe` "2024-07-32 Norway"
    it "keeps the dates that come later in the name" $
      shownName "2024-07-11 Norway 2024-07-19" `shouldBe` "Norway 2024-07-19"
    it "keeps what follows a date that isn't one" $
      shownName "2024-07-11 2024-13-45 Norway" `shouldBe` "2024-13-45 Norway"

  describe "groupFolders" $ do
    it "gives no groups for no folders" $
      grouped [] `shouldBe` []
    it "groups by year and month, the oldest first" $ do
      let a = ("a", Just (fromGregorian 2023 12 31), False)
          b = on2024 "b" 1 1 True
          c = on2024 "c" 1 20 False
          d = on2024 "d" 3 5 False
      grouped [d, c, a, b] `shouldBe`
        [ YearGroup (Just 2023) [shownMonth (Just 12) [a]]
        , YearGroup (Just 2024) [ shownMonth (Just 1) [b, c]
                                , shownMonth (Just 3) [d]
                                ]
        ]
    it "keeps the order of the folders of a day" $ do
      let fs = [on2024 name 5 1 False | name <- ["c", "a", "b"]]
      map (names . yearFolders) (grouped fs) `shouldBe` [["c", "a", "b"]]
    it "puts the folders without a date in a last group" $ do
      let a = ("a", Nothing, False)
          b = on2024 "b" 2 2 False
          c = ("c", Nothing, True)
      grouped [a, b, c] `shouldBe`
        [ YearGroup (Just 2024) [shownMonth (Just 2) [b]]
        , YearGroup Nothing [shownMonth Nothing [a, c]]
        ]
    it "doesn't fold a year below the limit" $ do
      -- With the event, one folder below the limit.
      let fs = yearWith [foldMinFolders - 2]
      length fs `shouldBe` foldMinFolders - 1
      concatMap (concatMap mgFolded . ygMonths) (grouped fs) `shouldBe` []
    it "folds the day-to-day folders of a year at the limit" $ do
      let fs = yearWith [foldMinFolders - 1]
      case grouped fs of
        [YearGroup (Just 2024) [jan]] -> do
          mgMonth jan `shouldBe` Just 1
          names (mgShown jan) `shouldBe` ["event"]
          length (mgFolded jan) `shouldBe` foldMinFolders - 1
          mgFolded jan `shouldSatisfy` (not . any folderIsEvent)
        other -> expectationFailure $ "Unexpected groups: " ++ show other
    it "keeps the folded folders of a month in their place among the others" $ do
      let early = on2024 "early" 1 2 False
          trip = on2024 "trip" 1 10 True
          late = on2024 "late" 1 20 False
          party = on2024 "party" 1 25 True
          -- Enough folders in another month for the year to fold.
          rest = [ on2024 ("d" <> tshow i) 2 1 False | i <- [1..foldMinFolders] ]
      case grouped (party : late : trip : early : rest) of
        [YearGroup (Just 2024) [jan, _]] -> do
          mgFolders jan `shouldBe`
            [(early, True), (trip, False), (late, True), (party, False)]
          monthFolders jan `shouldBe` [early, trip, late, party]
        other -> expectationFailure $ "Unexpected groups: " ++ show other
    it "folds the folders without a date like a year of a single month" $ do
      let undated i event = ("u" <> tshow i, Nothing, event)
          few = undated (0 :: Int) True :
                [ undated i False | i <- [1..foldMinFolders - 2] ]
          enough = few ++ [undated foldMinFolders False]
      concatMap (concatMap mgFolded . ygMonths) (grouped few) `shouldBe` []
      case grouped enough of
        [YearGroup Nothing [mg]] -> do
          mgMonth mg `shouldBe` Nothing
          names (mgShown mg) `shouldBe` ["u0"]
          length (mgFolded mg) `shouldBe` foldMinFolders - 1
        other -> expectationFailure $ "Unexpected groups: " ++ show other
    it "folds month by month, and only several folders" $ do
      let fs = yearWith [foldMinFolders, 1, foldMinDayToDay]
      case grouped fs of
        [YearGroup (Just 2024) [jan, feb, mar]] -> do
          names (mgShown jan) `shouldBe` ["event"]
          length (mgFolded jan) `shouldBe` foldMinFolders
          -- A single day-to-day folder is shown as it is.
          names (mgShown feb) `shouldBe` ["d2-1"]
          mgFolded feb `shouldBe` []
          mgShown mar `shouldBe` []
          length (mgFolded mar) `shouldBe` foldMinDayToDay
        other -> expectationFailure $ "Unexpected groups: " ++ show other
    it "decides the folding for each year on its own" $ do
      let small = ("old", Just (fromGregorian 2023 6 1), False)
          also = ("old too", Just (fromGregorian 2023 6 2), False)
          fs = small : also : yearWith [foldMinFolders]
      case grouped fs of
        [y2023, y2024] -> do
          names (yearFolders y2023) `shouldBe` ["old", "old too"]
          concatMap mgFolded (ygMonths y2023) `shouldBe` []
          length (concatMap mgFolded (ygMonths y2024)) `shouldBe` foldMinFolders
        other -> expectationFailure $ "Unexpected groups: " ++ show other
    it "keeps every folder, once" $ do
      let fs = ("x", Nothing, True) : yearWith [50, 40, 3, 1, 60]
          allFolders = concatMap yearFolders (grouped fs)
      sort (names allFolders) `shouldBe` sort (names fs)
