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

module Handler.ImageSpec (spec) where

import           TestImport

import qualified Data.Set        as Set
import           Exif            (Exif (..))
import           Handler.Image   (getImageR)
import           Repository      (PicDir (pdImages))
import           System.FilePath (takeDirectory)

spec :: Spec
spec = parallel $ withApp $ do
  it "loads an image page and checks it looks right" $ do
    login
    checkNotFound $ ImageR "foo" "bar"
  it "shows the full paths and the record to logged in users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    login
    get $ ImageR "2020-01-01-trip" "a"
    statusIs 200
    bodyContains $ quotedPathHtml (dir </> "a.jpg")
    -- The file's name in its folder.
    bodyContains $ quotedPathHtml "a.jpg"
    bodyContains "imgName"
  it "shows paths quoted for a shell, with their spaces as they are" $ do
    dir <- addScannedFolder "2020-01-02 it's  odd" ["a.jpg"]
    login
    get $ ImageR "2020-01-02 it's  odd" "a"
    statusIs 200
    -- The parent of the folder's directory has no quote in it.
    bodyContains $ "<span class=\"shell-quoted\">&#39;" <> takeDirectory dir
      </> "2020-01-02 it&#39;\\&#39;&#39;s  odd/a.jpg&#39;</span>"
    get $ FolderDetailsR "2020-01-02 it's  odd"
    statusIs 200
    bodyContains $ quotedPathHtml dir
  it "shows the exif warnings to logged in users" $ do
    injectProblemImage
    login
    get $ ImageR "test" "a"
    statusIs 200
    bodyContains problemWarning
  it "doesn't show the exif warnings to anonymous users" $ do
    injectProblemImage
    page <- anonymousPage [] (getImageR "test" "a")
    liftIO $ do
      page `shouldNotSatisfy` (problemWarning `isInfixOf`)
      page `shouldSatisfy` ("MIME type" `isInfixOf`)
  it "links a composite image and its components both ways" $ do
    _ <- addScannedFolder "2020-01-02-pano" ["d_01.jpg", "d_02.jpg", "d_01-03.jpg"]
    login
    get $ ImageR "2020-01-02-pano" "d_01-03"
    statusIs 200
    htmlAnyContain "#composite-of" "d_01 to d_03 (3 names)"
    htmlCount "#components a" 2
    htmlAnyContain "#components a" "images/d_01"
    htmlAnyContain "#components a" "images/d_02"
    -- d_03 doesn't exist: only in the range.
    htmlNoneContain "#components" "d_03"
    htmlCount "#component-of" 0
    get $ ImageR "2020-01-02-pano" "d_02"
    statusIs 200
    htmlCount "#component-of a" 1
    htmlAnyContain "#component-of a" "images/d_01-03"
    htmlCount "#composite-of" 0
    htmlCount "#components" 0
  it "shows a composite image without components" $ do
    _ <- addScannedFolder "2020-01-03-stack" ["s_01-15.jpg"]
    login
    get $ ImageR "2020-01-03-stack" "s_01-15"
    statusIs 200
    htmlAnyContain "#composite-of" "s_01 to s_15 (15 names)"
    htmlCount "#components a" 0
    htmlAnyContain "#components" "none"
  it "lists only the first components of a composite image" $ do
    let components = ["s_" <> pad (n :: Int) <> ".jpg" | n <- [1..15]]
        pad n = (if n < 10 then "0" else "") <> show n
    _ <- addScannedFolder "2020-01-05-stack" ("s_01-15.jpg" : components)
    login
    get $ ImageR "2020-01-05-stack" "s_01-15"
    statusIs 200
    htmlCount "#components a" 10
    htmlAnyContain "#components a" "images/s_10"
    htmlNoneContain "#components a" "s_11"
    htmlAnyContain "#components" "and 5 more"
  it "lists only the first composite images covering a component" $ do
    let composites = ["a_01-" <> show (n :: Int) <> ".jpg" | n <- [10..20]]
    _ <- addScannedFolder "2020-01-04-many" ("a_01.jpg" : composites)
    login
    get $ ImageR "2020-01-04-many" "a_01"
    statusIs 200
    htmlCount "#component-of a" 10
    htmlAnyContain "#component-of" "and 1 more"
  describe "an image page reached with a search" $ do
    it "keeps the search on the viewer link only if the search finds the image" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "trip" "h1" $ \e ->
            e { exifPeople = Set.singleton (mkSym "Rudolf") }
        , exifImage config "trip" "h2" id
        ]
      login
      checkRouteIsWithParams (ImageR "trip" "h1") [("person", "Rudolf")] 200
      htmlCount "a[href$=/view/trip/h1?person=Rudolf]" 1
      checkRouteIsWithParams (ViewR "trip" "h1") [("person", "Rudolf")] 200
      checkRouteIsWithParams (ImageR "trip" "h2") [("person", "Rudolf")] 200
      htmlCount "a[href$=/view/trip/h2]" 1
      -- Only the button to the previous picture, which the search
      -- finds, and the table's link to the folder keep the search.
      htmlCount "a[href*=person=Rudolf]" 2
      htmlCount "h1 .btn-group a[href$=/folder/trip/images/h1?person=Rudolf]" 1
      htmlCount "table a[href$=/folder/trip?person=Rudolf]" 1
      checkRouteIsWithParams (ViewR "trip" "h2") [("person", "Rudolf")] 404
      -- The link has the search as it was read, not as the address
      -- had it: here, for Rudolf and for Rudolf again.
      checkRouteIsWithParams (ImageR "trip" "h1")
        [("and", ""), ("person", "Rudolf"), ("person", "Rudolf")] 200
      htmlCount "a[href$=/view/trip/h1?person=Rudolf]" 1
      checkRoute $ ViewR "trip" "h2"
    it "keeps the search for a hidden component of a composite image it finds" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dir = compositeFolder config
                  [[("d_01.nef", 10), ("d_02.nef", 10)]]
                  [[("d_01-02.jpg", 50)]]
      injectImages (toList (pdImages dir))
      login
      checkRouteIsWithParams (ImageR "f" "d_01") [("folder", "f")] 200
      htmlCount "a[href$=/view/f/d_01?folder=f]" 1
      checkRouteIsWithParams (ViewR "f" "d_01") [("folder", "f")] 200
    describe "the previous and next buttons" $ do
      -- Ann is in all the pictures but "a2". The pictures of "a" were
      -- taken in the reverse order of their names.
      let addImages = do
            config <- ctxConfig . appContext <$> getTestYesod
            let ann e = e { exifPeople = Set.singleton (mkSym "Ann") }
                onDay day e = e { exifCreateDate = Just (exifDate 2024 7 day) }
            injectImages
              [ exifImage config "a" "a1" (ann . onDay 3)
              , exifImage config "a" "a2" (onDay 2)
              , exifImage config "a" "a3" (ann . onDay 1)
              , exifImage config "b" "b1" ann ]
          leadTo = prevNextLeadTo "h1 .btn-group"
      it "step through the pictures of the folder by time, without a search" $ do
        addImages
        login
        checkRoute $ ImageR "a" "a2"
        leadTo (Just "/folder/a/images/a3") (Just "/folder/a/images/a1")
        checkRoute $ ImageR "a" "a3"
        leadTo Nothing (Just "/folder/a/images/a2")
        -- Not on into the next folder.
        checkRoute $ ImageR "a" "a1"
        leadTo (Just "/folder/a/images/a2") Nothing
      it "step through the pictures that the search finds, keeping it" $ do
        addImages
        login
        let withAnn route = checkRouteIsWithParams route [("person", "Ann")] 200
        -- On into the next folder, as the viewer goes.
        withAnn (ImageR "a" "a1")
        leadTo (Just "/folder/a/images/a3?person=Ann")
               (Just "/folder/b/images/b1?person=Ann")
        withAnn (ImageR "b" "b1")
        leadTo (Just "/folder/a/images/a1?person=Ann") Nothing
        -- From a picture that the search doesn't find, to its
        -- neighbours.
        withAnn (ImageR "a" "a2")
        leadTo (Just "/folder/a/images/a3?person=Ann")
               (Just "/folder/a/images/a1?person=Ann")
        -- The search for everything is a search too: on into the next
        -- folder.
        checkRouteIsWithParams (ImageR "a" "a1") [("all", "0")] 200
        leadTo (Just "/folder/a/images/a2?all=0")
               (Just "/folder/b/images/b1?all=0")
        -- A search that finds no pictures at all leads nowhere.
        checkRouteIsWithParams (ImageR "a" "a2") [("kind", "vacation")] 200
        leadTo Nothing Nothing
    it "refuses a search that is not valid, and problems for anonymous users" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "trip" "h1" id]
      login
      checkRouteIsWithParams (ImageR "trip" "h1") [("no-such-filter", "x")] 400
      r <- runAnonymousHandler [("problem", "bad")] (getImageR "trip" "h1")
      liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
