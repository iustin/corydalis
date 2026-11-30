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

module Handler.FolderSpec (spec) where

import qualified Data.Map.Strict               as Map
import qualified Data.Text.Short               as TS
import           Exif                          (Exif (..))
import           Repository                    (Repository (..))
import           Repository.Build              (folderHint, hintMinPics)
import           Repository.Scan               (waitForScan)
import           Text.Blaze.Html.Renderer.Text (renderHtml)

import           Handler.Folder                (getFolderR)
import           Handler.Utils                 (getStoragePathRenderer)
import           TestImport

-- | The files of a folder that looks like an event by its number of
-- pictures (their names make no ranges: @pic-1@ to @pic-9@ would be
-- parts of a @pic@ composite, making fewer pictures).
manyFiles :: [FilePath]
manyFiles = [ "img" <> show (1000 + i) <> ".jpg" | i <- [1 .. hintMinPics] ]

-- | Checks that a folder looks like an event, so that a test of what
-- hides it can fail.
shouldLookLikeEvent :: ShortText -> YesodExample App ()
shouldLookLikeEvent name = do
  ctx <- appContext <$> getTestYesod
  repo <- liftIO $ waitForScan ctx
  liftIO $ (folderHint <$> Map.lookup name (repoDirs repo)) `shouldBe` Just (Just ManyPictures)

spec :: Spec
spec = parallel $ withApp $ do
  describe "folder events" $ do
    forM_ [ ("generic" :: Text, "Event", "generic-event")
          , ("birthday", "Birthday", "birthday"), ("getaway", "Getaway" :: Text, "getaway")
          , ("grandvacation", "Grand vacation", "grand-vacation")
          , ("worktrip", "Work trip", "work-trip" :: String) ] $
      \(kind, label, atom) -> it ("shows " <> unpack kind <> " events") $ do
        dir <- addEventFolder "2020-02-02-event" $
               "name: The event\nkind: " <> encodeUtf8 kind <> "\npeople: [Ann]\n"
        login
        get $ FolderR "2020-02-02-event"
        statusIs 200
        bodyContains (unpack label <> ":")
        bodyContains "<span>The event</span>"
        bodyContains "Ann"
        -- The person links search the events of this kind with them.
        bodyContains (atom <> "=Ann")
        bodyContains "This event is declared in"
        bodyContains (dir </> "corydalis.yaml")
    it "names an unnamed event after the folder" $ do
      _ <- addEventFolder "2020-02-02-event" "kind: birthday\n"
      login
      get $ FolderR "2020-02-02-event"
      statusIs 200
      bodyContains "Birthday:"
      -- The whole span, as the folder name is in other spans too.
      bodyContains "<span>2020-02-02-event</span>"
    it "shows a day-to-day folder, and the file saying so, not what it looks like" $ do
      dir <- addEventFolderWith "2020-02-02-event" manyFiles "kind: day-to-day\n"
      shouldLookLikeEvent "2020-02-02-event"
      login
      get $ FolderR "2020-02-02-event"
      statusIs 200
      bodyContains "This folder is day-to-day, not an event."
      bodyContains "This is declared in"
      bodyContains (dir </> "corydalis.yaml")
      bodyNotContains "looks like"
    it "shows events without people" $ do
      _ <- addEventFolder "2020-02-02-event" "name: Alone\nkind: generic\n"
      login
      get $ FolderR "2020-02-02-event"
      statusIs 200
      bodyContains "No people annotated for this event."
    it "says what an undeclared folder looks like, and why" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "many-pictures" ("pic-" <> tshow i) id
                   | i <- [1 .. hintMinPics] ]
      login
      get $ FolderR "many-pictures"
      statusIs 200
      bodyContains "No event is declared for this folder."
      bodyContains "looks like an event"
      bodyContains (show hintMinPics <> " pictures")
    forM_ [ (5 :: Int, "looks like a getaway" :: String)
          , (10, "looks like a grand vacation") ] $ \(lastDay, text) ->
      it ("says when an undeclared folder " <> text) $ do
        config <- ctxConfig . appContext <$> getTestYesod
        let dated day e = e { exifCreateDate = Just (exifDate 2020 6 day) }
        injectImages [ exifImage config "dated" "first" (dated 1)
                     , exifImage config "dated" "last" (dated lastDay) ]
        login
        get $ FolderR "dated"
        statusIs 200
        bodyContains "No event is declared for this folder."
        bodyContains text
    it "shows the declared event, not what the folder looks like" $ do
      _ <- addEventFolderWith "2020-04-04-party" manyFiles "name: Party\nkind: birthday\n"
      shouldLookLikeEvent "2020-04-04-party"
      login
      get $ FolderR "2020-04-04-party"
      statusIs 200
      bodyContains "Birthday:"
      bodyNotContains "No event is declared"
      bodyNotContains "looks like"
    forM_ [ ("2020-09-09-hinted", Nothing, "Declare it")
          , ("2020-09-10-plain", Nothing, "Declare an event")
          , ("2020-09-11-party", Just "kind: birthday\n", "Change it")
          , ("2020-09-12-day", Just "kind: day-to-day\n", "Change it" :: Text) ] $
      \(name, yaml, text) -> it ("links to the event page: " <> unpack text) $ do
        let files = if name == "2020-09-09-hinted" then manyFiles else ["a.jpg"]
        _ <- maybe (addScannedFolder name files) (addEventFolderWith name files) yaml
        login
        get $ FolderR name
        statusIs 200
        bodyContains ("/curate/events/" <> unpack (TS.toText name) <> "\">" <> unpack text <> "</a>")
    it "says that an ordinary folder is no event" $ do
      _ <- addScannedFolder "2020-03-03-day" ["a.jpg"]
      login
      get $ FolderR "2020-03-03-day"
      statusIs 200
      bodyContains "This folder is not associated with an event."
  it "loads a folder page and checks it looks right" $ do
    login
    checkNotFound $ FolderR "foo"
  it "shows the full storage paths to logged in users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    login
    get $ FolderR "2020-01-01-trip"
    statusIs 200
    bodyContains dir
  it "shows anonymous users only the relative path of a folder's file" $
    forM_ [ ("2020-05-05-party", "name: Party\n", "This event is declared in")
          , ("2020-05-06-day", "kind: day-to-day\n", "This is declared in" :: Text) ] $
      \(name, yaml, intro) -> do
        dir <- addEventFolder name yaml
        page <- runAnonymousHandler [] (getFolderR name)
        let body = either (const "") (toStrict . renderHtml) page
        liftIO $ do
          body `shouldSatisfy` isInfixOf intro
          body `shouldSatisfy` isInfixOf ("output: 2020/" <> TS.toText name <> "/corydalis.yaml")
          body `shouldNotSatisfy` isInfixOf (pack dir)
  it "shows relative storage paths to anonymous users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    access <- runHandler hasAccessToStoragePaths
    liftIO $ access `shouldBe` False
    showPath <- runHandler getStoragePathRenderer
    liftIO $ showPath dir `shouldBe` "output: 2020/2020-01-01-trip"
