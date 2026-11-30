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

module Handler.EventsSpec (spec) where

import qualified Data.Map.Strict               as Map
import qualified Data.Text.Short               as TS
import           Data.Time                     (LocalTime (..), midnight)
import           Text.Blaze.Html.Renderer.Text (renderHtml)

import           Exif                          (Exif (..))
import           Handler.Events
import           Repository
import           Repository.Build              (hintMinPics)
import           Repository.Scan               (waitForScan)
import           TestImport

-- | A folder with the given number of pictures, without dates.
manyPics :: Config -> ShortText -> Int -> PicDir
manyPics config name n =
  picDirWith name [ exifImage config (TS.toText name) ("pic-" <> tshow i) id | i <- [1 .. n] ]

-- | A folder with two pictures, on the given days of June 2020.
datedPics :: Config -> ShortText -> Int -> Int -> PicDir
datedPics config name firstDay lastDay =
  picDirWith name [ exifImage config (TS.toText name) "first" (dated firstDay)
                  , exifImage config (TS.toText name) "last" (dated lastDay) ]
  where dated day e = e { exifCreateDate = Just (exifDate 2020 6 day) }

-- | A folder of the given year, with the given timestamp (day of
-- January).
yearDir :: ShortText -> Maybe Integer -> Maybe Int -> PicDir
yearDir name year day =
  (createTestPicDir name)
    { pdYear = year
    , pdTimestamp = (\d -> LocalTime (fromGregorian (fromMaybe 2000 year) 1 d) midnight) <$> day
    }

party :: Event
party = Event { eventKind = BirthdayEvent, eventName = "Party", eventPeople = [] }

spec :: Spec
spec = parallel $ do
  withConfig $ do
    describe "suggestedFolders" $ do
      it "lists the folders that look like an event and declare nothing" $ \config -> do
        let hinted = manyPics config "hinted" hintMinPics
            plain = manyPics config "plain" 1
            tagged = (manyPics config "tagged" hintMinPics) { pdEvent = Tagged "/t/corydalis.yaml" party }
            daily = (manyPics config "daily" hintMinPics) { pdEvent = DayToDay "/d/corydalis.yaml" }
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [hinted, plain, tagged, daily] ])
        map (first pdName) (suggestedFolders repo) `shouldBe` [("hinted", ManyPictures)]
      it "gives the hint of each folder" $ \config -> do
        let getaway = datedPics config "getaway" 1 5
            grand = datedPics config "grand" 1 10
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [getaway, grand] ])
        map (first pdName) (suggestedFolders repo) `shouldMatchList`
          [("getaway", SeveralDays), ("grand", AWeekOrMore)]
    describe "declaredFolders" $
      it "lists the folders with a file, with its path" $ \config -> do
        let hinted = manyPics config "hinted" hintMinPics
            tagged = (createTestPicDir "tagged") { pdEvent = Tagged "/t/corydalis.yaml" party }
            daily = (createTestPicDir "daily") { pdEvent = DayToDay "/d/corydalis.yaml" }
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [hinted, tagged, daily] ])
        map (first pdName) (declaredFolders repo) `shouldMatchList`
          [("tagged", "/t/corydalis.yaml"), ("daily", "/d/corydalis.yaml")]
    describe "folderDays" $
      it "counts the days of the pictures, the first and last included" $ \config -> do
        folderDays (createTestPicDir "none") `shouldBe` Nothing
        folderDays (datedPics config "one" 3 3) `shouldBe` Just 1
        folderDays (datedPics config "four" 1 4) `shouldBe` Just 4

  describe "byYear" $ do
    it "groups by year, oldest first, unknown last, by date within a year" $ \_ -> do
      let dirs = [ yearDir "late-2020" (Just 2020) (Just 20)
                 , yearDir "nodate" Nothing Nothing
                 , yearDir "2021" (Just 2021) (Just 1)
                 , yearDir "early-2020" (Just 2020) (Just 2)
                 , yearDir "undated-2020" (Just 2020) Nothing ]
          grouped = byYear [ (d, ()) | d <- dirs ]
      map (second (map (pdName . fst))) grouped `shouldBe`
        [ (Just 2020, ["early-2020", "late-2020", "undated-2020"])
        , (Just 2021, ["2021"])
        , (Nothing, ["nodate"]) ]
    it "orders folders of the same date by name" $ \_ -> do
      let dirs = [ yearDir "b" (Just 2020) (Just 1), yearDir "a" (Just 2020) (Just 1) ]
      map (second (map (pdName . fst))) (byYear [ (d, ()) | d <- dirs ])
        `shouldBe` [(Just 2020, ["a", "b"])]
    it "gives nothing for no folders" $ \_ ->
      null (byYear ([] :: [(PicDir, ())])) `shouldBe` True

  describe "hintReason" $
    it "says why for each hint" $ \_ -> do
      hintReason SeveralDays `shouldBe` "Its pictures span more than two days."
      hintReason AWeekOrMore `shouldBe` "Its pictures span a week or more."
      hintReason ManyPictures `shouldBe` "It has at least 52 pictures."

  withApp $ describe "the events page" $ do
    it "lists the suggested folders, with why" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      ctx <- appContext <$> getTestYesod
      _ <- liftIO $ waitForScan ctx
      injectImages [ exifImage config "2020-07-07-picnic" ("pic-" <> tshow i) id
                   | i <- [1 .. hintMinPics] ]
      login
      get CurateEventsR
      statusIs 200
      htmlAnyContain "#suggested a" "2020-07-07-picnic"
      htmlAnyContain "#suggested td" "It has at least 52 pictures."
      htmlNoneContain "#declared a" "2020-07-07-picnic"
    it "lists the declared folders, with their file" $ do
      dir <- addEventFolder "2020-08-08-party" "name: The party\nkind: birthday\n"
      day <- addEventFolder "2020-08-09-day" "kind: day-to-day\n"
      login
      get CurateEventsR
      statusIs 200
      htmlAnyContain "#declared a" "2020-08-08-party"
      htmlAnyContain "#declared td" "Birthday"
      htmlAnyContain "#declared td" "The party"
      htmlAnyContain "#declared td" (dir </> "corydalis.yaml")
      htmlAnyContain "#declared a" "2020-08-09-day"
      htmlAnyContain "#declared td" "Day-to-day"
      htmlAnyContain "#declared td" (day </> "corydalis.yaml")
      htmlNoneContain "#suggested a" "2020-08-08-party"
    it "says when there is nothing to list" $ do
      login
      get CurateEventsR
      statusIs 200
      bodyContains "No folder looks like an event without declaring what it is."
      bodyContains "No folder has a"
    it "shows anonymous users only the relative path of the files" $ do
      dir <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      page <- runAnonymousHandler [] getCurateEventsR
      let body = either (const "") (toStrict . renderHtml) page
      liftIO $ do
        body `shouldSatisfy` isInfixOf "output: 2020/2020-08-08-party/corydalis.yaml"
        body `shouldNotSatisfy` isInfixOf (pack dir)
