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


import qualified Data.Text            as Text
import qualified Data.Text.Short      as TS
import           Data.Time.Calendar   (addDays)
import           Test.QuickCheck      (Gen, arbitrary, choose, conjoin,
                                       counterexample, elements, forAll,
                                       frequency, getNonNegative, listOf,
                                       oneof, shuffle, (===))

import           Handler.FolderGroups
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

-- | Names of images in a few sub-folders, so that sub-folders come
-- back after others, and one is below another.
genPooledName :: Gen ImageName
genPooledName = do
  sub <- elements ["", "a/", "b/", "a/b/", "day 1/"]
  base <- elements ["1", "2", "3", "img_0001"]
  return . ImageName . TS.fromText $ sub <> base

-- | Any name, as a path of any parts (empty ones too).
genAnyName :: Gen ImageName
genAnyName =
  ImageName . TS.fromText . Text.intercalate "/" . map pack <$>
    listOf (listOf (elements "ab /.0"))

genNames :: Gen [ImageName]
genNames = listOf (oneof [genPooledName, genAnyName])

-- | A day, and one at or after it: mostly near it (the same month,
-- the next one, or across the end of the year), sometimes any.
genDays :: Gen (Day, Day)
genDays = do
  begin <- fromGregorian <$> choose (2019, 2026) <*> choose (1, 12) <*> choose (1, 31)
  ahead <- frequency [ (1, pure 0), (4, choose (1, 45)), (2, choose (300, 800))
                     , (1, getNonNegative <$> arbitrary) ]
  return (begin, addDays ahead begin)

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
      sort folderKinds `shouldBe` map EventFolder [minBound .. maxBound] ++ [DayToDayFolder]
    it "has the day-to-day folders last" $
      lastMay folderKinds `shouldBe` Just DayToDayFolder
    it "offers the kinds of events from the biggest to the smallest" $ do
      map folderKindPlural folderKinds `shouldBe`
        [ "Vacations", "Getaways", "Work trips", "Birthdays", "Anniversaries"
        , "Occasions", "Day-to-day" ]
      -- The one order of the kinds, backwards.
      [ kind | EventFolder kind <- folderKinds ] `shouldBe` reverse [minBound .. maxBound]
    it "shows each kind with its own icon" $
      map (\kind -> (folderKindPlural kind, folderKindIcon kind)) folderKinds `shouldBe`
        [ ("Vacations", "fa-solid fa-mountain-sun")
        , ("Getaways", "fa-solid fa-car-side")
        , ("Work trips", "fa-solid fa-briefcase")
        , ("Birthdays", "fa-solid fa-cake-candles")
        , ("Anniversaries", "fa-solid fa-champagne-glasses")
        , ("Occasions", "fa-regular fa-calendar-check")
        , ("Day-to-day", "fa-regular fa-folder")
        ]
    it "has a name, a plural and an icon for every kind" $
      forM_ folderKinds $ \kind -> do
        folderKindName kind `shouldNotBe` ""
        folderKindPlural kind `shouldNotBe` ""
        folderKindIcon kind `shouldSatisfy` ("fa-" `isInfixOf`)
    it "names the kinds differently" $ do
      length (ordNub $ map folderKindIcon folderKinds) `shouldBe` length folderKinds
      length (ordNub $ map folderKindName folderKinds) `shouldBe` length folderKinds
      length (ordNub $ map folderKindPlural folderKinds) `shouldBe` length folderKinds
      length (ordNub $ map folderKindData folderKinds) `shouldBe` length folderKinds
    it "names the events in the pages' data by their keyword, and the day-to-day folders as no kind is named" $ do
      forM_ [minBound .. maxBound] $ \kind ->
        folderKindData (EventFolder kind) `shouldBe` eventKindKeyword kind
      folderKindData (EventFolder WorkTripEvent) `shouldBe` "work-trip"
      -- The scripts know this one (@DAY_TO_DAY@ in
      -- @js/folders-logic.ts@).
      folderKindData DayToDayFolder `shouldBe` "day-to-day"
      readKindKeyword (folderKindData DayToDayFolder) `shouldBe` Nothing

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
      shownName "2024-07-115 Norway" `shouldBe` "2024-07-115 Norway"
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
  describe "imageSubFolder" $ do
    it "is empty for an image of the folder itself" $ do
      imageSubFolder "img_0001" `shouldBe` ""
      imageBaseName "img_0001" `shouldBe` "img_0001"
    it "is the path of the image's name without its last part" $ do
      imageSubFolder "day1/img_0001" `shouldBe` "day1"
      imageSubFolder "day1/morning/img_0001" `shouldBe` "day1/morning"
      imageBaseName "day1/morning/img_0001" `shouldBe` "img_0001"
  describe "groupBySubFolder" $ do
    let bySub = groupBySubFolder id
    it "has no groups without images" $
      bySub [] `shouldBe` []
    it "has one group, of no sub-folder, for a folder without them" $
      bySub ["b", "a"] `shouldBe` [("", ["b", "a"])]
    it "keeps the order of the images, with the top level first and the sub-folders by name" $
      bySub ["z/1", "top", "a/1", "z/2", "a/2", "z/3", "later"] `shouldBe`
        [ ("", ["top", "later"])
        , ("a", ["a/1", "a/2"])
        , ("z", ["z/1", "z/2", "z/3"])
        ]
    it "orders the sub-folders' names by their numbers, and ignoring case" $
      map fst (bySub ["day10/1", "Day2/1", "day1/1", "b/1", "A/1", "day2/1"]) `shouldBe`
        ["A", "b", "day1", "Day2", "day2", "day10"]
    it "tells a sub-folder from the ones below it" $
      map fst (bySub ["a/1", "a/b/1", "a/2"]) `shouldBe` ["a", "a/b"]
    it "keeps a sub-folder's own sub-folders right after it" $
      map fst (bySub ["a-b/1", "a/b/1", "a1/1", "a b/1", "a/1", "a.x/1"])
        `shouldBe` ["a", "a/b", "a1", "a b", "a-b", "a.x"]
    it "groups by the name that the given function finds" $
      groupBySubFolder fst [("x/1" , 'a'), ("2", 'b'), ("x/3", 'c')] `shouldBe`
        [ ("", [("2", 'b')]), ("x", [("x/1", 'a'), ("x/3", 'c')]) ]
    prop "has each sub-folder once, with its images in order" $
      forAll genNames $ \images ->
        sortOn fst (bySub images) ===
          [ (sub, filter ((== sub) . imageSubFolder) images)
          | sub <- sort (ordNub (map imageSubFolder images)) ]
    prop "has the top level first, and the same sub-folders in the same order whatever the images' order" $
      forAll genNames $ \images -> forAll (shuffle images) $ \shuffled ->
        let subs = map fst . bySub
        in conjoin [ subs shuffled === subs images
                   , counterexample "the top level is not first" $
                       not (any Text.null (drop 1 (subs images))) ]
    prop "splits a name into a sub-folder and a name without a path" $
      forAll (oneof [genPooledName, genAnyName]) $ \name ->
        let sub = imageSubFolder name
            base = imageBaseName name
            whole = if Text.null sub && not ("/" `isPrefixOf` TS.toText (unImageName name))
                      then base else sub <> "/" <> base
        in conjoin [ counterexample "the base has a path" $ not ("/" `Text.isInfixOf` base)
                   , whole === TS.toText (unImageName name) ]
  describe "showDayRange" $ do
    let day = fromGregorian
    it "shows a single day once" $
      showDayRange True (day 2024 7 11) (day 2024 7 11) `shouldBe` "Thu 11 Jul 2024"
    it "says the month and the year once for days of one month" $
      showDayRange True (day 2024 7 11) (day 2024 7 14) `shouldBe`
        "Thu 11 – Sun 14 Jul 2024"
    it "says the year once for days of one year" $
      showDayRange True (day 2024 6 28) (day 2024 7 3) `shouldBe`
        "Fri 28 Jun – Wed 3 Jul 2024"
    it "says everything twice across years" $ do
      showDayRange True (day 2024 12 30) (day 2025 1 2) `shouldBe`
        "Mon 30 Dec 2024 – Thu 2 Jan 2025"
      -- Also for the same month of two years.
      showDayRange True (day 2024 7 11) (day 2025 7 11) `shouldBe`
        "Thu 11 Jul 2024 – Fri 11 Jul 2025"
    it "leaves the year out if asked to, unless the days are of two years" $ do
      showDayRange False (day 2024 7 11) (day 2024 7 11) `shouldBe` "Thu 11 Jul"
      showDayRange False (day 2024 7 11) (day 2024 7 14) `shouldBe` "Thu 11 – Sun 14 Jul"
      showDayRange False (day 2024 6 28) (day 2024 7 3) `shouldBe` "Fri 28 Jun – Wed 3 Jul"
      showDayRange False (day 2024 12 30) (day 2025 1 2) `shouldBe`
        "Mon 30 Dec 2024 – Thu 2 Jan 2025"
    prop "has two days only for two days, and both years only for two years" $
      forAll genDays $ \(begin, end) ->
        let year d = let (y, _, _) = toGregorian d in tshow y
            full = showDayRange True begin end
            short = showDayRange False begin end
            twoYears = year begin /= year end
        in conjoin
             [ counterexample "two days" $ (" – " `Text.isInfixOf` full) === (begin /= end)
             , counterexample "each year once" $
                 (Text.count (year begin) full, Text.count (year end) full) === (1, 1)
             , counterexample "without the year" $
                 if twoYears
                   then short === full
                   else short === Text.replace (" " <> year begin) "" full
             ]
