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

module Handler.CurateSpec (spec) where

import           TestImport

import           Exif       (Exif (..))
import           Handler.Curate (getCurateR)
import           Repository (Image (..))
import           Repository.Build (hintMinPics)
import           Yesod.Test.TransversingCSS (findBySelector)

-- | A picture taken with a camera whose name contains markup.
cameraWithMarkup :: Config -> Image
cameraWithMarkup config =
  let img = simpleRawImage config
  in img { imgExif = (imgExif img) { exifCamera = Just (mkSym "<b>Nikon</b>") } }

-- | Requests the given route's JSON (the charts' data).
getJson :: Route App -> YesodExample App ()
getJson route = request $ do
  setUrl route
  addRequestHeader ("Accept", "application/json")

spec :: Spec
spec = parallel $ do
  withApp pageSpec
  -- The tests of folder events scan folders of many pictures several
  -- times, and don't need their previews.
  withAppWithoutPreviews eventSpec

pageSpec :: SpecWith (TestApp App)
pageSpec = do
  it "escapes the names shown on the charts" $ do
    ctx <- appContext <$> getTestYesod
    injectImages [cameraWithMarkup (ctxConfig ctx)]
    login
    getJson CurateR
    statusIs 200
    bodyContains "&lt;b&gt;Nikon&lt;/b&gt;"
    bodyNotContains "<b>Nikon"
  it "escapes the names shown on the camera statistics' charts" $ do
    ctx <- appContext <$> getTestYesod
    injectImages [cameraWithMarkup (ctxConfig ctx)]
    login
    getJson CameraStatsR
    statusIs 200
    bodyContains "&lt;b&gt;Nikon&lt;/b&gt;"
    bodyNotContains "<b>Nikon"
  it "groups the cameras past the top ten as others" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "curate" (tshow n) $ \e ->
          e { exifCamera = Just (mkSym ("Camera" <> tshow n)) }
      | n <- [1 .. 12 :: Int] ]
    login
    getJson CurateR
    statusIs 200
    bodyContains "\"Others\""
    getJson CameraStatsR
    statusIs 200
    bodyContains "\"others\""
  it "loads the empty curate page and checks it looks right" $ do
    login
    checkRoute CurateR
    htmlAllContain "h1" "Corydalis"
    htmlCount "div#images" 0
    htmlNoneContain "div#images" "contains 0 images"
  it "links a class of folders to the search for that class" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages [exifImage config "curate" "one" id]
    login
    checkRoute CurateR
    htmlAnyContain "#folders li" "folders of type"
    htmlCount "#folders li a" 1
    htmlCount "#folders li a[href$=/search/folders/covers?q=folder-class%3Araw]" 1
    -- And the unprocessed files to the search for their status, and
    -- their folders to the search for either of the two classes that
    -- have them.
    htmlCount "a[href$=/images/list?q=status%3Aunprocessed]" 1
    htmlCount "a[href$=?q=folder-class%3Araw%20or%20folder-class%3Aunprocessed]" 1
  it "shows the problems to logged in users" $ do
    injectProblemImage
    login
    checkRoute CurateR
    bodyContains problemWarning
    -- Each problem links to its search, which chooses the page.
    htmlCount "a[href*=/search?q=problem%3D]" 1
  it "doesn't show the problems to anonymous users" $ do
    injectProblemImage
    page <- anonymousPage [] getCurateR
    liftIO $ do
      page `shouldNotSatisfy` (problemWarning `isInfixOf`)
      page `shouldNotSatisfy` ("/list/problems" `isInfixOf`)
      page `shouldNotSatisfy` ("No pictures with problems" `isInfixOf`)
      page `shouldSatisfy` ("Flash mode" `isInfixOf`)
  it "leads anonymous users from reload to the login page" $ do
    -- On public sites, where they can see the page: like the navigation
    -- bar's Rescan, rather than posting a rescan that would be refused.
    page <- anonymousPage [] getCurateR
    let matching sel = either (const (-1)) length $
          findBySelector (encodeUtf8 $ fromStrict page) sel
    liftIO $ do
      matching "a.no-padding[href$=/auth/login]" `shouldBe` 1
      matching "form[action$=/reload]" `shouldBe` 0

eventSpec :: SpecWith (TestApp App)
eventSpec =
  it "counts the folder events" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    -- Looking like events, so that what declares them can hide it.
    _ <- addEventFolderWith "2020-08-08-party" manyFiles "kind: birthday\n"
    _ <- addEventFolderWith "2020-08-09-day" manyFiles "kind: day-to-day\n"
    shouldLookLikeEvent "2020-08-08-party"
    _ <- addEventFolder "2020-08-10-other" "kind: day-to-day\n"
    _ <- addEventFolder "2020-08-11-more" "kind: day-to-day\n"
    _ <- addEventFolder "2020-08-12-trip" "kind: getaway\n"
    injectImages [ exifImage config "2020-07-07-picnic" ("img" <> tshow (1000 + i)) id
                 | i <- [1 .. hintMinPics] ]
    login
    get CurateR
    statusIs 200
    htmlAnyContain "#events li" "1 folders look like an event, but declare nothing"
    -- Different counts, so that none is shown for another.
    htmlAnyContain "#events li" "2 folders declare an event"
    htmlAnyContain "#events li" "3 folders are declared day-to-day"
    bodyContains "/curate/events>folder events</a>"
